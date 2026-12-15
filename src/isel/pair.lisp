;;;; pair.lisp - what a pair is when it declares nothing: a DEFINSN guest on a host table, a lane guest on the SPIR-V host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Liz's choice 9: a pair declares only what it needs. Everything else is
;;;; here, the same for every pair of its kind:
;;;;
;;;;   - a DEFINSN guest (RV64, a MIPS model) on a host table: each
;;;;     instruction with one GPR result or one store (INSN-PAIR-RESULT, or
;;;;     the pair's own front) is covered with the host's tiles, only those
;;;;     that cannot trap when the guest instruction cannot
;;;;     (INSN-PAIR-TILINGS), checked on samples (VERIFY-INSN-PAIR) and
;;;;     proved (PROVE-INSN-PAIR);
;;;;   - a guest whose vector instructions are lane maps (LANE-MAP, guest.lisp)
;;;;     on a SPIR-V host table: each lane body covered (LANE-TILINGS).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(insn-pair-result insn-pair-result-from dest-target insn-pair-guards insn-pair-tilings
            verify-insn-pair prove-insn-pair
            simple-cover-strategy cover-or-egraph-strategy fixed-pair-tilings verify-fixed-pair
            print-pair-tilings
            lane-tilings define-pair-plans dump-pair-plans define-host-tiles dump-host-tiles))

  ;; ---- the plans a kit makes ahead -------------------------------------------------
  ;; A pair whose plans the kit makes before it lowers itself (cmake/kit.cmake, one rule for each pair of the
  ;; build onto its CPU host) declares the function that prints them: DEFINE-PAIR-PLANS in its own file, a line
  ;; of its own (kit.cmake finds the declaration there, with its :parts). A host whose tiles that search
  ;; takes from a file made once declares their printer the same way (DEFINE-HOST-TILES).

  (defvar *pair-plans* nil "((pair-name dumper parts) ...): DEFINE-PAIR-PLANS's")
  (defvar *host-tiles* nil "((host-name dumper) ...): DEFINE-HOST-TILES's")

  (defmacro define-pair-plans (name dumper &key (parts 1))
    "pair NAME's (the build's name, \"ppcx86\") plans printed ahead by DUMPER: with PARTS above 1, the search cut
     in that many parts that run at once, DUMPER called with the part and PARTS"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *pair-plans* (cons (list ,name ',dumper ,parts) (remove ,name *pair-plans* :key #'car :test #'string=)))))

  (defun dump-pair-plans (name &optional (part 0) (parts 1))
    "print pair NAME's plans (part PART of PARTS) as a file the kit loads"
    (let ((e (or (find name *pair-plans* :key #'car :test #'string=)
                 (error "the pair ~A declares no plans ahead (DEFINE-PAIR-PLANS; the pairs: ~{~A~^ ~})"
                        name (mapcar #'car *pair-plans*)))))
      (unless (= parts (third e))
        (error "the pair ~A's plans are in ~D parts, not ~D" name (third e) parts))
      (if (= parts 1) (funcall (second e)) (funcall (second e) part parts))))

  (defmacro define-host-tiles (name dumper)
    "host NAME's (the build's name, \"x86\") tiles printed once by DUMPER, for the searches of its pairs' plans"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *host-tiles* (cons (list ,name ',dumper) (remove ,name *host-tiles* :key #'car :test #'string=)))))

  (defun dump-host-tiles (name)
    (funcall (second (or (find name *host-tiles* :key #'car :test #'string=)
                         (error "the host ~A declares no tiles file (DEFINE-HOST-TILES)" name)))))

  ;; ---- a DEFINSN guest -------------------------------------------------------------

  (defun normalize-pair-result (insn key e traps &optional extra)
    "convert (KEY E TRAPS EXTRA) of INSN to INSN-PAIR-TILINGS's (dest expr traps extra) via WIDTH-NORMAL"
    (when key
      (values (case (car key)
                (:reg (second key))
                (:rf key)
                ;; a slot: its target with its width (a jump's next pc)
                (:slot (list :slot (second key) (cdr (assoc (second key) (guest-slots (insn-isa insn))))))
                (t nil))
              (width-normal e insn key)
              (mapcar (lambda (tr) (width-normal `(b2i ,tr) insn)) traps)
              extra)))

  (defun insn-pair-result (insn)
    "-> the register field INSN writes (nil for a store; the target (:rf F
     f) for a register of another operand file, host.lisp), its value in normal
     form (WIDTH-NORMAL), its trap conditions likewise; nil when it writes
     anything else (INSN-RESULT)"
    (multiple-value-bind (key e traps) (insn-result insn)
      (normalize-pair-result insn key e traps)))

  (defun insn-pair-result-from (raw-fn)
    "adapt RAW-FN (insn -> key, expr, traps, extra) into an INSN-PAIR-TILINGS
     :result callback normalizing EXPR and TRAPS with WIDTH-NORMAL"
    (lambda (insn)
      (multiple-value-bind (key e traps extra) (funcall raw-fn insn)
        (normalize-pair-result insn key e traps extra))))

  (defun dest-target (dest)
    "the target of a result's DEST: a register field (:gpr f), a target
     itself ((:rf F f): another operand file's), nil a store"
    (cond ((consp dest) dest) (dest (list :gpr dest)) (t '(:store))))

  (defun key-target (key &optional (isa *prove-isa*))
    "the target of a result KEY (INSN-RESULTS): (:gpr f) for (:reg f), the key of a register of another
     operand file, (:store) for a store"
    (case (car key)
      (:reg (list :gpr (second key)))
      (:rf key)
      (:slot (list :slot (second key) (cdr (assoc (second key) (guest-slots isa)))))
      (t '(:store))))

  (defun joint-cover (writes traps projections leaves)
    "-> cost and ((target . plan) ...) of WRITES ((key . value) ..., an instruction's results, INSN-RESULTS)
     taken by one host instruction whose results (PROJECTIONS: host.lisp's tiles of each, :op (name . k)) are
     the same values on the same kinds of register, its operands bound the same way in all of them (one
     unification); a host instruction that may trap only for an instruction that may. An operand that is no
     leaf of its kind is covered as any value is (COVER, LEAVES the free operands): another host instruction
     makes it first. Nil when none does: the instruction finds itself here, or a host instruction that does
     the same"
    (let ((best nil) (best-plans nil)
          (groups nil))
      (dolist (tl projections)
        (let ((g (assoc (car (getf tl :op)) groups)))
          (if g (push tl (cdr g)) (push (list (car (getf tl :op)) tl) groups))))
      (dolist (g groups (and best (values best best-plans)))
        (let ((tiles (sort (copy-list (cdr g)) #'< :key (lambda (tl) (cdr (getf tl :op))))))
          (when (and (= (length tiles) (length writes))
                     (or traps (notany (lambda (tl) (getf tl :traps)) tiles))
                     (every (lambda (w tl) (equal (car (key-target (car w))) (car (key-target (getf tl :key)))))
                            writes tiles))
            (let* ((params (getf (first tiles) :params))
                   (b (unify (mapcar (lambda (tl) (getf tl :body)) tiles) (mapcar #'cdr writes) params nil)))
              (when (and (not (eq b :fail)) (every (lambda (p) (assoc p b)) params))
                (let ((cost (funcall *tile-cost* (car (getf (first tiles) :op)) (getf (first tiles) :rkind)))
                      (args nil))
                  ;; each operand: a leaf of its kind, or what the cover makes of it
                  (loop for p in params for k in (getf (first tiles) :okinds)
                        do (multiple-value-bind (c plan) (cover (cdr (assoc p b)) k leaves (make-hash-table :test 'equal))
                             (if c (progn (incf cost c) (push plan args)) (return (setq cost nil)))))
                  (when (and cost (or (null best) (< cost best)))
                    (setq args (nreverse args)
                          best cost
                          best-plans
                          (loop for w in writes for tl in tiles
                                collect (cons (key-target (car w))
                                              ;; a plan node as the cover makes one (tile.lisp): op, kind, the
                                              ;; operands' kinds, the operands' plans
                                              (list* :op (getf tl :op) (getf tl :rkind) (getf tl :okinds) args)))))))))))))

  (defun insn-pair-guards (insn)
    "GUEST-GUARDS of what INSN writes when no trap condition holds"
    (guest-guards insn (lambda (i a) (guest-writes i a :traps t))))

  (defun insn-pair-tilings (guest host &key (result #'insn-pair-result) uwidth static-fields (static-pc static-fields))
    "for each GUEST instruction RESULT gives a value of (-> dest, value and
     trap conditions in HOST's terms): (name cost plan dest guards
     traps), cost and plan nil when no covering exists. HOST: a host table;
     its tiles that can trap are left out for an instruction that cannot;
     with UWIDTH t, a leaf's width is the guest's (GUEST-UWIDTH-LEAF), with
     a function, what it gives for the instruction (the pair's view of the
     guest's registers); with STATIC-FIELDS, the instruction's fields are
     known when it is translated (*FIELD-WIDTHS*: a recompiler's host takes
     them as immediates or constants); with STATIC-PC (defaulting to
     STATIC-FIELDS), DEFCONTROL's :pc place is also treated as the static
     field PC of width :addr-width"
    (let* ((all (funcall (host-entry host :tiles)))
           (safe (remove-if (lambda (tl) (getf tl :traps)) all))
           (out nil))
      (with-isel-host (host)
        (let ((*prove-isa* guest)
              (*port-cover-memo* (or *port-cover-memo* (make-hash-table :test 'equal))))
          (dolist (insn (isa-insn-list guest) (nreverse out))
            (multiple-value-bind (dest e traps) (funcall result insn)
              (when e
                (let* ((e (if static-pc (guest-static-pc guest e) e))
                       (e (if (getf host :memory) (host-memory-model e host guest) e))
                       (fwidths (guest-static-field-widths insn :include-pc static-pc))
                       (*tile-source* (if traps (lambda () all) (lambda () safe)))
                       (*uwidth-leaf* (cond ((functionp uwidth) (funcall uwidth insn))
                                            (uwidth (guest-uwidth-leaf insn))
                                            (t *uwidth-leaf*)))
                       (*field-widths* (if (or static-fields static-pc) fwidths *field-widths*)))
                  (multiple-value-bind (cost plan guards)
                      (one-write-result insn
                                        (lambda (i) (list (list (guest-assumptions i)
                                                                (list (cons (dest-target dest) e))
                                                                (lambda () (insn-pair-guards i)))))
                                        (normal-cover-strategy fwidths))
                    (push (list (insn-name insn) cost plan dest guards traps) out))))
              ;; an instruction of two or more results: a host instruction that makes them all, for a pair
              ;; that reads its instructions whole (*SX-STATE-VIEW*; its printer and verification take the
              ;; plans of every result)
              (when (and (not e) *sx-state-view*)
                (multiple-value-bind (ws traps) (insn-results insn)
                  (when ws
                    (let ((*uwidth-leaf* (cond ((functionp uwidth) (funcall uwidth insn))
                                               (uwidth (guest-uwidth-leaf insn))
                                               (t *uwidth-leaf*))))
                      (let ((ntraps (mapcar (lambda (tr) (width-normal `(b2i ,tr) insn)) traps)))
                        (multiple-value-bind (cost plans)
                            (joint-cover ws ntraps (funcall (host-entry host :projections (lambda () nil)))
                                         (mapcar (lambda (f) (cons (first f) (third f))) (insn-fields insn)))
                          (push (list (insn-name insn) cost (and plans (cons :writes plans)) :writes
                                      (and plans (insn-pair-guards insn)) ntraps)
                                out)))))))))))))

  (defun verify-insn-pair (guest host name plan dest traps samples &key image files slots clobbered)
    "how many of SAMPLES random runs of GUEST instruction NAME agree with
     PLAN on HOST (a host table) (VERIFY-PLANS): the trap conditions TRAPS
     hold exactly when the guest raises, and when it does not, the plan
     traps nowhere and gives the same value of register field DEST (IMAGE:
     a guest register's value as the host holds it, as PROVE-INSN-PAIR's: a
     form -> form, or a value -> value) or (DEST nil) the same bytes in
     memory. FILES, SLOTS and CLOBBERED as VERIFY-PLANS's"
    (let ((insn (find-insn guest name)))
      (values (verify-plans insn (if (eq dest :writes) (cdr plan) (list (cons (dest-target dest) plan))) samples
                            :guards (insn-pair-guards insn) :assume (guest-assumptions insn) :traps traps
                            :host host :image (image-function image) :files files :slots slots :clobbered clobbered))))

  (defun prove-insn-pair (guest host tilings &key image raw-fn assume-fn)
    "((name status microseconds) ...) for every covering of TILINGS
     (INSN-PAIR-TILINGS of GUEST on HOST, a host table), proved against what
     the guest instruction writes as symexec finds it (not its normal form:
     WIDTH-NORMAL is checked too), or against RAW-FN (insn -> dest, raw-expr,
     traps) when supplied; IMAGE as PROVE-WRITE's, ASSUME-FN (insn, traps,
     gwrite -> assume-form) overrides the default trap assumption"
    (loop for (name cost plan dest guards traps) in tilings
          when plan
            collect (multiple-value-bind (r us)
                        (timed
                          (let* ((insn (find-insn guest name))
                                 ;; what it writes where no trap condition holds, the plan's domain
                                 (fields (guest-field-widths guest insn))
                                 (slots (guest-slots guest)))
                            (if raw-fn
                                (multiple-value-bind (r-dest r-expr r-traps) (funcall raw-fn insn)
                                  (let ((assume (and assume-fn (funcall assume-fn insn r-traps r-expr))))
                                    (prove-write (dest-target r-dest) r-expr plan :host host :fields fields
                                                 :slots slots :assume assume :isa guest :image image)))
                                (multiple-value-bind (ws r-traps)
                                    (guest-writes insn (guest-assumptions insn) :traps t :static-pc t)
                                  (let* ((mem-p (and (getf host :memory)
                                                     (some (lambda (w) (mentions-p (cdr w) '(mem-read mem-write))) ws)))
                                         (no-trap (and mem-p r-traps `(and ,@(mapcar (lambda (tr) `(not ,tr)) r-traps))))
                                         (gwrite (and ws (cdr (first ws))))
                                         (assume (if assume-fn (funcall assume-fn insn traps gwrite) no-trap)))
                                    (if (eq dest :writes)
                                        ;; each result against its plan: the first that is not proved, else proved
                                        (or (loop for (target . p) in (cdr plan)
                                                  for w = (find target ws :key (lambda (x) (key-target (result-key x guest) guest))
                                                                          :test #'equal)
                                                  for r = (if w
                                                              (prove-write target (cdr w) p :host host :fields fields :slots slots
                                                                           :assume assume :isa guest :image image)
                                                              (list :unsupported (format nil "no write of ~S" target)))
                                                  unless (eq (car r) :proved) return r)
                                            '(:proved))
                                        (prove-write (dest-target dest) gwrite plan :host host :fields fields
                                                     :slots slots :assume assume :isa guest :image image)))))))
                      (list name r us))))

  ;; ---- fixed-target and generic pair drivers / printers -----------------------------

  (defun simple-cover-strategy (kind leaves)
    "tree cover strategy for fixed KIND and free operand LEAVES ((field . width) ...)"
    (lambda (tg x assume guards-fn)
      (declare (ignore tg assume guards-fn))
      (cover x kind leaves (make-hash-table :test 'equal))))

  (defun cover-or-egraph-strategy (kind leaves)
    "cheaper of tree cover and saturated e-graph (EG-TILE) for KIND and LEAVES ((field . width) ...)"
    (lambda (tg x assume guards-fn)
      (declare (ignore tg assume guards-fn))
      (multiple-value-bind (tc tp) (cover x kind leaves (make-hash-table :test 'equal))
        (multiple-value-bind (ec ep) (let ((*field-widths* leaves)) (eg-tile (static-split x) kind))
          (if (and ec (or (null tc) (< ec tc))) (values ec ep) (values tc tp))))))

  (defun fixed-pair-tilings (guest host &key result target kind (assume #'guest-assumptions)
                                           fixed-fields (strategy :cover-or-egraph) (memory-model t))
    "for each GUEST instruction RESULT gives a key and expression for:
     (name cost plan target), cost and plan nil when HOST's tiles cover none.
     RESULT (insn -> key, expr, ...); TARGET (key -> target, default DEST-TARGET);
     KIND (key -> cover kind); ASSUME (insn -> assumptions); FIXED-FIELDS
     (insn -> field symbols excluded from leaves); STRATEGY (:cover,
     :cover-or-egraph, or (kind leaves -> strategy fn))"
    (let ((out nil))
      (with-isel-host (host)
        (dolist (insn (isa-insn-list guest) (nreverse out))
          (multiple-value-bind (key e) (funcall result insn)
            (when key
              (let* ((tg (if target (funcall target key) (dest-target key)))
                     (k (funcall kind key))
                     (fixed (and fixed-fields (funcall fixed-fields insn)))
                     (leaves (loop for f in (insn-fields insn)
                                   unless (member (first f) fixed)
                                     collect (cons (first f) (third f))))
                     (expr (if (and memory-model (getf host :memory))
                               (host-memory-model e host guest)
                               e))
                     (strat (cond ((eq strategy :cover) (simple-cover-strategy k leaves))
                                  ((eq strategy :cover-or-egraph) (cover-or-egraph-strategy k leaves))
                                  ((functionp strategy) (funcall strategy k leaves))
                                  (t (error "fixed-pair-tilings: unknown strategy ~S" strategy)))))
                (multiple-value-bind (cost plan)
                    (one-write-result insn
                                      (lambda (i) (list (list (funcall assume i) (list (cons tg (simp expr))) nil)))
                                      strat)
                  (push (list (insn-name insn) cost plan tg) out)))))))))

  (defun verify-fixed-pair (guest host name plan target samples &key (assume #'guest-assumptions))
    "how many of SAMPLES random runs of GUEST instruction NAME agree with PLAN on HOST"
    (let ((insn (find-insn guest name)))
      (values (verify-plans insn (list (cons target plan)) samples
                            :assume (funcall assume insn) :host host))))

  (defun print-pair-tilings (guest tilings &key header verify-fn prove-fn note-fn (samples 0)
                                              (traps-p t) arrow-dest plan-fallback summary-label summary-fn
                                              (not-covered-p t) others-fn)
    "print TILINGS (either 6-tuples from INSN-PAIR-TILINGS or 4-tuples from FIXED-PAIR-TILINGS)
     for GUEST, optionally verifying each covered plan with VERIFY-FN (name plan dest traps samples)
     and annotating with PROVE-FN (name -> status) and NOTE-FN (insn -> string or nil)"
    (let ((*print-pretty* nil))
      (when header (format t "~A~%" header))
      (dolist (x tilings)
        (let ((name (first x)) (cost (second x)) (plan (third x))
              (dest (fourth x)) (guards (fifth x)) (traps (sixth x)))
          (when cost
            (let* ((ssa (if (eq dest :writes)
                            (loop for (tg . p) in (cdr plan) append (cons tg (plan-ssa p)))
                            (let ((s (plan-ssa plan)))
                              (if (and (null s) plan-fallback) (list plan) s))))
                   (traps-clean (and traps-p
                                     (mapcar (lambda (tr) (if (and (consp tr) (eq (car tr) 'b2i)) (second tr) tr)) traps)))
                   (note (and note-fn (funcall note-fn (find-insn guest name))))
                   (verified (and verify-fn (> samples 0)
                                  (format nil "~D/~D" (funcall verify-fn name plan dest traps samples) samples)))
                   (proved (and prove-fn (funcall prove-fn name))))
              (if arrow-dest
                  (format t "~(~A~) [~D] -> ~(~A~):~{ ~(~A~)~}~@[ when~{ ~(~A~)~}~]~@[ unless~{ ~(~A~)~}~]~@[ ~A~]~@[ verified ~A~]~@[ ~(~A~)~]~%"
                          name cost (or dest "memory") ssa guards traps-clean note verified proved)
                  (format t "~(~A~) [~D]~{ ~(~A~)~}~@[ when~{ ~(~A~)~}~]~@[ unless~{ ~(~A~)~}~]~@[ ~A~]~@[ verified ~A~]~@[ ~(~A~)~]~%"
                          name cost ssa guards traps-clean note verified proved))))))
      (if summary-fn
          (funcall summary-fn tilings)
          (format t "~(~A~): ~D ~A, ~D covered~%"
                  guest (length tilings) (or summary-label "instructions with one result")
                  (count-if #'second tilings)))
      (when not-covered-p
        (format t "not covered:~{ ~(~A~)~}~%" (mapcar #'first (remove-if #'second tilings))))
      (when others-fn
        (funcall others-fn
                 (remove-if (lambda (i) (find (insn-name i) tilings :key #'first))
                            (isa-insn-list guest))))))

  ;; ---- a lane guest -------------------------------------------------------------------

  (defun lane-param-uwidth (params kind)
    "the *UWIDTH-LEAF* of a lane body: each of PARAMS a lane of integer KIND :u32, 32 bits (so a rewrite
     whose :widths need a lane's width, tile.lisp's carry-out-compare, applies to it); nil for another
     kind"
    (and (eq kind :u32) (lambda (x) (and (member x params) 32))))

  (defun lane-tilings (insns lane-map host kind &key static-of)
    "for each of INSNS: (insn cost plan params args), PLAN covering the lane
     body LANE-MAP (insn -> lane variables, lane body, operands, or nil)
     gives with HOST's (a table) tiles as a result of lane KIND, its leaves
     the lane variables; nothing for an instruction LANE-MAP gives none.
     STATIC-OF (insn -> its fields ((name . width) ...) and its static
     leaves, *STATIC-LEAVES*, and optionally a function of the static atoms
     the body's tests read -> the assignments of them that can occur, or nil:
     WITH-STATIC-ROWS): the pair translates one word at a time, so
     a test on them is a choice made then (*STATIC-P*, a :static plan), and
     LANE-MAP may give a fourth value, the static tests under which the
     body writes its lanes (each a :static choice around the plan, the
     other way no plan). When ISEL-SUPEROPT-ENABLED-P and KIND is :u32 (and
     no STATIC-OF), also invokes the ported superoptimization engines
     (Pieces 2, 4, 5) with PROVE-SAME proof gating."
    (let ((out nil) (*port-cover-memo* (or *port-cover-memo* (make-hash-table :test 'equal))))
      (with-isel-host (host)
        (let ((*alternatives* (getf host :alternatives)) (*uwidth-leaf* nil))
          (dolist (insn insns (nreverse out))
            (multiple-value-bind (fields leaves rows-of) (and static-of (funcall static-of insn))
              (let ((*field-widths* (if static-of fields *field-widths*))
                    (*static-leaves* (if static-of leaves *static-leaves*))
                    (*static-p* (if static-of #'static-p *static-p*)))
                (multiple-value-bind (params body args conds) (funcall lane-map insn)
                  (when params
                    ;; the static tests lifted to the top, where the cover makes them choices
                    (let ((*uwidth-leaf* (lane-param-uwidth params kind))
                          (expr (explicit-conditions
                                 (if static-of
                                     (let* ((*static-split-depth* 40) (body (if-forms body))
                                            (atoms (and rows-of (static-test-atoms body))))
                                       (with-static-rows (atoms (and atoms (funcall rows-of atoms)))
                                         (static-split body)))
                                     body)))
                          (memo (make-hash-table :test 'equal)))
                      (multiple-value-bind (cost plan)
                          (cover expr kind params memo)
                        (when (and (eq kind :u32) (null static-of) (isel-superopt-enabled-p))
                          (multiple-value-bind (pc pp)
                              (port-improve-cover expr kind 32 cost plan
                                                  :memo memo :cover-leaves params
                                                  :fields (mapcar (lambda (p) (cons p 32)) params)
                                                  :reg-width 32 :allow-stoke t)
                            (setq cost pc plan pp)))
                        (when cost
                          (dolist (c (reverse conds))
                            (setq plan (list :static c plan nil))))
                        (push (list insn cost plan params args) out)))))))))))))
