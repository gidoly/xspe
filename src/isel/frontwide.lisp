;;;; frontwide.lisp - the generic front's guest registers wider than the host's: each value as host-word limbs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest whose general registers are wider than the host's (a 64-bit VR4300, PPU, A64 or RV64 on the
;;;; 32-bit IA-32; a 64-bit guest on the 60-bit CDC 6600) holds each such value as N limbs of the host's
;;;; word (split.lisp, WIDE-LIMB-SPEC: 64 on 32 is 2 x 32). The hand pairs did that each on its own
;;;; (mipsi386.lisp's VR4300 halves, ppci386.lisp); here the generic front (front.lisp) does it for every
;;;; DEFINSN guest and host, from their declarations alone (GUEST-WIDE-SPEC: the guest's :gpr width
;;;; against the host table's :gpr-width):
;;;;
;;;;   - guest register g is N host registers: (:reg g) its limb 0 and (:reg (+ (* k S) g)) its limb k,
;;;;     S the stride, the guest file's register count rounded up to a power of two (the recompiler's
;;;;     GPR numbers: 0-31 the low halves of MIPS's, 32-63 the high ones);
;;;;   - a slot wider than a limb (MIPS's HI and LO, PowerPC's LR and CTR) is N slots: (:slot s) its
;;;;     limb 0 and (:slot s-HI) (WIDE-HI-NAME) its limb 1, and so on. A write of it is N writes;
;;;;   - what an instruction writes to a register, V, is N writes, each limb of V covered alone
;;;;     (WIDE-GPR-WRITES); where the prover shows the upper limbs are the sign of limb 0 (most 32-bit
;;;;     operations of a 64-bit guest), each is a (:gpr-then ...) write: one SAR of the new limb 0
;;;;     (src/rec/gen.lisp);
;;;;   - a store of at most a limb's width (memory accesses are the host memory model's) takes the low
;;;;     limbs of its address and value;
;;;;   - a case with another write, or a value WIDE-SPLIT does not split (a 64-bit product's high half),
;;;;     is left out: the interpreter runs it, and the refusal says why.
;;;;
;;;; The proof (PROVE-GUEST-WIDE-VARIANT) holds each limb's plan to that limb of the guest's own value,
;;;; the guest's registers and wide slots viewed as their limbs (WIDE-REG-VIEW), by SAT, for every value
;;;; of the registers, slots and fields. The samples (VERIFY-GUEST-WIDE-VARIANT) put the limbs' plans
;;;; back together as one value of the guest's width for each place the guest writes, and run that
;;;; against the guest's interpreter (VERIFY-PLANS's :exprs).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(guest-wide-spec guest-wide-mode guest-wide-slots guest-wide-uwidth
            guest-wide-writes guest-wide-front guest-wide-joined-targets guest-wide-view
            prove-guest-wide-variant verify-guest-wide-variant)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun guest-wide-mode (isa limbs)
    "-> (values reg-limb sequential) for ISA with LIMBS > 1: SPU on a narrower
     host packs its 4 words sequentially per GPR ((:reg (* 4 f)) .. (+ (* 4 f) 3))
     and commits every word as (:gpr-then ...)."
    (let ((packed (and (> limbs 2) (string= (symbol-name (core::isa-key isa)) "SPU"))))
      (values (and packed (wide-packed-reg-limb limbs))
              (> limbs 2))))

  (defun guest-wide-spec (isa host)
    "-> (values limb-width limbs stride reg-limb sequential) when ISA's general
     registers are wider than HOST's (a table's :gpr-width), else nil."
    (let* ((gpr (find :gpr (core::find-regs isa nil) :key #'core::rf-role))
           (gw (and gpr (or (guest-gpr-held-width isa) (host-gpr-width isa))))
           (hw (host-entry host :gpr-width nil)))
      (when (and (integerp gw) (integerp hw) (> gw hw))
        (multiple-value-bind (l n) (wide-limb-spec gw hw)
          (let ((stride (let ((c (or (core::rf-count gpr) 32)))
                          (ash 1 (integer-length (1- c))))))
            (multiple-value-bind (reg-limb sequential) (guest-wide-mode isa n)
              (values l n stride reg-limb sequential)))))))

  (defun guest-wide-slots (slots limb-width limbs)
    "SLOTS ((name . width) ...) with each slot wider than LIMB-WIDTH as its LIMBS limbs: the slot itself and
     one of LIMB-WIDTH bits for each upper limb (WIDE-HI-NAME), the proof's and the cover's leaves"
    (append slots
            (loop for (s . w) in slots
                  when (and (integerp w) (> w limb-width))
                    append (loop for k from 1 below limbs collect (cons (wide-hi-name s k) limb-width)))))

  (defun guest-wide-slot-limbs (slots)
    "WIDE-SPLIT's :slot-limbs for SLOTS: a slot no wider than a limb is limb 0 alone, a wider one its limb 0
     and its upper limbs' slots (GUEST-WIDE-SLOTS)"
    (lambda (s l n)
      (let ((w (cdr (assoc s slots))))
        (if (and (integerp w) (<= w l))
            (cons (list :slot s) (make-list (1- n) :initial-element 0))
            (cons `(wrap ,l (:slot ,s))
                  (loop for k from 1 below n collect (list :slot (wide-hi-name s k))))))))

  (defun guest-wide-rf-limbs (isa)
    "WIDE-SPLIT's :rf-limbs for ISA: a register of a file at a static index, (:rf F n), as its limbs. A file
     no wider than a limb (the VR4300's COP0) is limb 0 alone; a wider one has its limb 0 and no upper limbs
     ((:none)): no plan reads them, and a write that needs them does not split. The proof
     (PROVE-GUEST-WIDE-VARIANT) and the samples (GUEST-WIDE-VIEW) both read such a leaf whole, at its file's
     width, so limb 0 is the same value in both"
    (lambda (x l n)
      (let* ((f (and (static-p (third x)) (core::regs-file isa (second x) nil)))
             (w (and f (let ((core::*isa-context* isa)) (core::static-value (core::rf-width f) nil)))))
        (cond ((not (integerp w)) nil)
              ((<= w l) (cons x (make-list (1- n) :initial-element 0)))
              (t (cons `(wrap ,l ,x) (make-list (1- n) :initial-element '(:none))))))))

  (defun guest-wide-uwidth (base limb-width slots)
    "*UWIDTH-LEAF* of a split guest: a register's limb and a wide slot's LIMB-WIDTH bits, a narrower slot
     its own width, the rest as BASE (GUEST-UWIDTH-LEAF-FOR) says"
    (lambda (x)
      (cond ((and (consp x) (eq (car x) :reg)) limb-width)
            ((and (consp x) (eq (car x) :slot))
             (let ((w (cdr (assoc (second x) slots))))
               (if (integerp w) (min w limb-width) limb-width)))
            (t (funcall base x)))))

  (defun guest-wide-writes (isa insn effects limb-width limbs stride slots
                            &key reg-limb (sequential nil seq-supplied-p) (allow-sext-then t))
    "-> (values writes guards) for EFFECTS ((target . expr) ..., GUEST-EFFECTS's)
     of INSN as host-word writes, or (values :fail nil) when a write does not
     split or violates sequential aliasing. GUARDS holds any (/= dest src)
     aliasing constraints required by sequential (:gpr-then ...) writes."
    (multiple-value-bind (def-reg def-seq) (guest-wide-mode isa limbs)
      (let* ((reg-fn (or reg-limb def-reg))
             (seq (if seq-supplied-p sequential def-seq))
             (fields (mapcar (lambda (f) (cons (first f) (third f))) (insn-fields insn)))
             (slot-limbs (guest-wide-slot-limbs slots))
             (rf-limbs (guest-wide-rf-limbs isa))
             (proof-slots (guest-wide-slots slots limb-width limbs))
             (norm (lambda (x) (wide-normal x insn :limb-width limb-width
                                                  :uwidth (guest-wide-uwidth (wide-uwidth insn limb-width)
                                                                             limb-width slots))))
             (split (lambda (x) (wide-split x :limb-width limb-width :limbs limbs :reg-stride stride
                                              :reg-limb reg-fn :slot-limbs slot-limbs :rf-limbs rf-limbs)))
             (scalar (lambda (x) (wide-scalar x :limb-width limb-width :limbs limbs :reg-stride stride
                                                :reg-limb reg-fn :slot-limbs slot-limbs :rf-limbs rf-limbs
                                                :slots proof-slots)))
             (out nil)
             (guards nil)
             (committed nil))
        (labels ((check-committed (expr)
                   (when committed
                     (loop for (src . j) in (wide-reads expr stride)
                           do (dolist (dst (cdr (assoc j committed)))
                                (if (equal src dst)
                                    (return-from guest-wide-writes (values :fail nil))
                                    (let ((g (list '/= dst src)))
                                      (unless (member g guards :test #'equal)
                                        (push g guards))))))))
                 (commit-limb (dst k)
                   (let ((entry (assoc k committed)))
                     (if entry
                         (pushnew dst (cdr entry) :test #'equal)
                         (push (list k dst) committed)))))
          (dolist (ef effects (values (nreverse out) (nreverse guards)))
            (let ((target (car ef)) (v (cdr ef)))
              (case (car target)
                (:gpr
                 (multiple-value-bind (ws gs)
                     (wide-gpr-writes insn (second target) v
                                      :limb-width limb-width :limbs limbs :reg-stride stride
                                      :reg-limb reg-fn :slot-limbs slot-limbs :rf-limbs rf-limbs
                                      :slots proof-slots :fields fields :isa isa :normalizer norm
                                      :allow-sext-then allow-sext-then :sequential seq)
                   (unless ws (return (values :fail nil)))
                   (dolist (w ws)
                     (check-committed (cdr w))
                     (push w out))
                   (dolist (g gs) (unless (member g guards :test #'equal) (push g guards)))
                   (when seq
                     (loop for k below limbs do (commit-limb (second target) k)))))
                (:slot
                 (let ((s (second target)) (sw (third target)))
                   (if (<= sw limb-width)
                       (let ((expr (or (funcall scalar v)
                                       (let ((parts (funcall split v)))
                                         (and parts (not (wide-split-none-p (first parts))) (first parts))))))
                         (unless expr (return (values :fail nil)))
                         (let ((normed (funcall norm `(wrap ,sw ,expr))))
                           (check-committed normed)
                           (push (cons target normed) out)))
                       (let ((parts (funcall split `(wrap ,sw ,v))))
                         (unless (and parts (not (wide-split-none-p parts))) (return (values :fail nil)))
                         (loop for k below limbs
                               for tg = (if (= k 0)
                                            (list :slot s limb-width)
                                            (list :slot (wide-hi-name s k) limb-width))
                               for normed = (funcall norm `(wrap ,limb-width ,(nth k parts)))
                               do (check-committed normed)
                                  (push (cons tg normed) out))))))
                (:store
                 (unless (and (consp v) (member (car v) '(le-store x86-sstore))
                              (integerp (second v))
                              (or (<= (second v) limb-width) (= (second v) (* limbs limb-width))))
                   (return (values :fail nil)))
                 (let* ((op (car v)) (bw (second v)) (sp (fifth v))
                        (a (or (funcall scalar (third v))
                               (let ((parts (funcall split (third v))))
                                 (and parts (not (wide-split-none-p (first parts))) (first parts)))))
                        (d (funcall split (fourth v))))
                   (unless (and a d (not (wide-split-none-p (first d)))) (return (values :fail nil)))
                   (flet ((mk-store (width addr data)
                            (if (eq op 'le-store)
                                (list op width addr data)
                                (list op width addr data sp))))
                     (if (<= bw limb-width)
                         (let ((st (mk-store bw
                                             (funcall norm `(wrap ,limb-width ,a))
                                             (funcall norm `(wrap ,bw ,(first d))))))
                           (check-committed st)
                           (push (cons target st) out))
                         (loop for k below limbs
                               do (when (wide-split-none-p (nth k d)) (return-from guest-wide-writes (values :fail nil)))
                                  (let ((st (mk-store limb-width
                                                      (funcall norm (if (= k 0) `(wrap ,limb-width ,a)
                                                                        `(wrap ,limb-width (+ ,a ,(* k (floor limb-width 8))))))
                                                      (funcall norm `(wrap ,limb-width ,(nth k d))))))
                                    (check-committed st)
                                    (push (cons (if (= k 0) target (list :store k)) st) out)))))))
                (:call (push ef out))
                ((:branch :trap :jump-reg)
                 (let ((expr (or (funcall scalar v)
                                 (let ((parts (funcall split v)))
                                   (and parts (not (wide-split-none-p (first parts)))
                                        (every (lambda (x) (eql x 0)) (cdr parts))
                                        (first parts))))))
                   (unless expr (return (values :fail nil)))
                   (let ((normed (funcall norm `(wrap ,limb-width ,expr))))
                     (check-committed normed)
                     (push (cons target normed) out))))
                (:call-arg
                 (let ((expr (and (<= (fourth target) limb-width)
                                  (or (funcall scalar v)
                                      (let ((parts (funcall split v)))
                                        (and parts (not (wide-split-none-p (first parts))) (first parts)))))))
                   (unless expr (return (values :fail nil)))
                   (let ((normed (funcall norm `(wrap ,(fourth target) ,expr))))
                     (check-committed normed)
                     (push (cons target normed) out))))
                (t (return (values :fail nil))))))))))

  (defun guest-wide-front (isa front limb-width limbs stride slots)
    "FRONT (GUEST-FRONT's) with each case's writes as host-word writes (GUEST-WIDE-WRITES)
     and any sequential aliasing guards appended to the case's guards; a case with
     a write that does not split is left out: *SEARCH-UNCOVERED* names it as
     (:wider-than-host target), so that the instruction's other cases are a
     partial plan, not a whole one, and *GUEST-EFFECTS-WHY* says so when no
     case is left"
    (lambda (insn)
      (let* (;; the guest's effects at the guest's widths (a register its 64 bits), not the limbs' that the
             ;; search binds: a value read at a limb's width would lose its sign extensions
             (items (let ((*uwidth-leaf* (guest-uwidth-leaf-for isa :slots slots))
                          (*uwidth-memo* (make-hash-table :test 'equal)))
                      (funcall front insn)))
             (lost nil)
             (*uwidth-memo* (make-hash-table :test 'equal))
             (out (loop for item in items
                        for (writes ago) = (multiple-value-list
                                            (guest-wide-writes isa insn (second item) limb-width limbs stride slots))
                        if (eq writes :fail)
                          do (push (list :wider-than-host
                                         (car (find-if (lambda (e)
                                                         (eq (guest-wide-writes isa insn (list e) limb-width limbs
                                                                                stride slots)
                                                             :fail))
                                                       (second item))))
                                   lost)
                        else collect (let ((orig-guards (third item)))
                                       (list* (first item)
                                              writes
                                              (cond ((null ago) orig-guards)
                                                    ((functionp orig-guards)
                                                     (let ((fn orig-guards) (ag ago))
                                                       (lambda () (append (funcall fn) ag))))
                                                    (t (append orig-guards ago)))
                                              (cdddr item))))))
        (when (and lost *search-uncovered*)
          (dolist (x (reverse lost)) (push x (car *search-uncovered*))))
        (when (and items (null out))
          (setq *guest-effects-why*
                (format nil "a write that does not split into ~D-bit words: ~S" limb-width (second (car (last lost))))))
        out)))

  ;; ---- the limbs of a written place, and the place again ------------------------------

  (defun guest-wide-limb-of (target stride slots limbs limb-width)
    "-> (values place k) for a host-word write TARGET: the guest's place it is limb K of, ((:gpr f) or
     (:slot s width) or (:store)), the guest's own width for a wide slot"
    (case (car target)
      ((:gpr :gpr-then)
       (multiple-value-bind (f k) (wide-reg-limb-of (second target) stride)
         (values (list :gpr f) k)))
      (:slot
       (let ((s (second target)))
         ;; an upper limb's slot (WIDE-HI-NAME): the wide slot it is a limb of
         (loop for (base . w) in slots
               when (and (integerp w) (> w limb-width))
                 do (loop for k from 1 below limbs
                          when (eq s (wide-hi-name base k))
                            do (return-from guest-wide-limb-of (values (list :slot base w) k))))
         (let ((w (cdr (assoc s slots))))
           (values (list :slot s (if (and (integerp w) (> w limb-width)) w (third target))) 0))))
      ;; a store of the guest's width as host words: (:store), then (:store k)
      (:store (values '(:store) (or (second target) 0)))
      (t (values target 0))))

  (defun guest-wide-joined-targets (writes stride slots limbs limb-width)
    "the guest's places WRITES ((target . plan) ..., host-word writes) write, in their order, each once"
    (let ((out nil))
      (dolist (w writes (nreverse out))
        (let ((p (guest-wide-limb-of (car w) stride slots limbs limb-width)))
          (unless (member p out :test #'equal) (push p out))))))

  (defun guest-wide-view (insn stride slots limbs limb-width &key reg-limb)
    "((host leaf) . its guest value) for each limb of INSN's register fields and of each wide slot: the
     samples' view of a plan, which reads the guest's places whole"
    (let ((reg-fn (or reg-limb (lambda (f k) (wide-reg-limb f k stride)))))
      (append (loop for f in (insn-fields insn)
                    append (loop for k below limbs
                                 collect (cons (funcall reg-fn (first f) k)
                                               `(wrap ,limb-width (ash (:reg ,(first f)) ,(- (* k limb-width)))))))
              (loop for (s . w) in slots
                    when (and (integerp w) (> w limb-width))
                      append (cons (cons (list :slot s) `(wrap ,limb-width (:slot ,s)))
                                   (loop for k from 1 below limbs
                                         collect (cons (list :slot (wide-hi-name s k))
                                                       `(wrap ,limb-width (ash (:slot ,s) ,(- (* k limb-width)))))))))))

  ;; ---- the proof and the samples --------------------------------------------------------

  (defun wide-subst-committed (x committed view stride limb-width)
    "rewrite (:reg ...) leaves in X: any leaf whose (field . limb) is in
     COMMITTED evaluates to the committed expression (or (if (= src dst) committed
     old) when src /= dst), and remaining leaves are mapped through VIEW when
     non-nil."
    (if (null committed)
        (if view (sublis view x :test #'equal) x)
        (labels ((walk (e)
                   (cond ((atom e) e)
                         ((eq (car e) 'quote) e)
                         ((eq (car e) :reg)
                          (multiple-value-bind (src j) (wide-reg-limb-of (second e) stride)
                            (let* ((base (or (and view (cdr (assoc e view :test #'equal))) e))
                                   (hits (remove-if-not (lambda (c) (= (cdar c) j)) committed))
                                   (exact (find src hits :key #'caar :test #'equal)))
                              (if exact
                                  `(wrap ,limb-width ,(cdr exact))
                                  (let ((res base))
                                    (dolist (c hits res)
                                      (setq res `(if (= ,src ,(caar c))
                                                     (wrap ,limb-width ,(cdr c))
                                                     ,res))))))))
                         ((let ((hit (and view (assoc e view :test #'equal))))
                            (and hit (return-from walk (cdr hit)))))
                         ((keywordp (car e)) e)
                         (t (cons (car e) (mapcar #'walk (cdr e)))))))
          (walk x))))

  (defun prove-guest-wide-variant (isa host name variant limb-width limbs stride &key slots files extra-readers fpr-compat)
    "-> (values status pinned-p): each host-word write of VARIANT (cost guards writes assume) of ISA
     instruction NAME proved equal to its limb of what the instruction writes (symexec, the raw memory
     model), the guest's registers and wide slots as their limbs (WIDE-REG-VIEW), by SAT, modeling
     sequential commits of (:gpr-then ...) writes and checking aliasing guards."
    (let ((sl (or slots (guest-slots isa)))
          (fl (if files files (guest-files isa)))
          (reg-fn (guest-wide-mode isa limbs)))
      (destructuring-bind (cost guards writes assume) variant
        (declare (ignore cost))
        (let* ((insn (find-insn isa name))
               (fields (guest-field-widths isa insn))
               (*field-widths* fields)
               (*uwidth-leaf* (guest-uwidth-leaf-for isa :slots sl))
               (proof-slots (guest-wide-slots sl limb-width limbs))
               (joined (guest-wide-joined-targets writes stride sl limbs limb-width))
               (view (wide-reg-view insn :limb-width limb-width :limbs limbs :reg-stride stride
                                         :reg-limb reg-fn :slots sl))
               (operand (host-entry host :operand))
               (wl (* limb-width limbs)))
          (multiple-value-bind (effects pin)
              (guest-proof-effects isa insn guards (mapcar #'list joined) assume :host host :slots sl :files fl
                                   :extra-readers extra-readers :fpr-compat fpr-compat)
            (if (or (eq effects :fail) (not (equal (mapcar #'car effects) joined)))
                (values (list :unsupported "symexec gives other writes") nil)
                (let* ((pre `(and ,@(remove-if #'seed-guard-p guards) ,@(and pin (list pin))))
                       ;; trap conditions (*TRAP-GUESTS*): their plan's value not 0 exactly where they hold,
                       ;; the other writes where none holds (PROVE-TRAP-WRITES)
                       (trap (let ((e (assoc *guest-trap-place* effects :test #'equal)))
                               (and e (sublis view (cdr e) :test #'equal))))
                       (quiet (if trap `(and ,pre (= ,trap 0)) pre))
                       (committed nil)
                       (pending nil)
                       (seen-then nil))
                  (values
                   (or (loop for (target . plan) in writes
                             for (place k) = (multiple-value-list (guest-wide-limb-of target stride sl limbs limb-width))
                             for v = (sublis view (cdr (assoc place effects :test #'equal)) :test #'equal)
                             for p = (catch 'unprovable (host-plan-expr plan host))
                             do (when (and (not seen-then) (eq (car target) :gpr-then))
                                  (setq seen-then t
                                        committed (append pending committed)
                                        pending nil))
                             for r = (cond
                                       ((eq (car target) :call)
                                        (prove-call-target target (cdr (assoc place effects :test #'equal)) plan))
                                       ((and (consp p) (eq (car p) :unsupported)) p)
                                       ((equal target *guest-trap-place*)
                                        (let ((got (wide-subst-committed (funcall operand :i64 p) committed nil stride limb-width)))
                                          (prove-same `(b2i (/= ,trap 0))
                                                      `(b2i (/= (wrap ,limb-width ,got) 0))
                                                      :fields fields :slots proof-slots :assume pre :isa isa :reg-width limb-width)))
                                       ;; a store: its limbs' stores together, once (limb 0's turn), as the guest's
                                       ((and (eq (car target) :store) (> k 0)) (list :proved))
                                       ((eq (car target) :store)
                                        (let ((ps (loop for (tg . pl) in writes
                                                        when (eq (car tg) :store)
                                                          collect (wide-subst-committed
                                                                   (funcall operand :effect
                                                                            (catch 'unprovable (host-plan-expr pl host)))
                                                                   committed nil stride limb-width))))
                                          (prove-store-same v (if (cdr ps) `(progn ,@ps) (first ps))
                                                            :fields fields :slots proof-slots :assume quiet :isa isa
                                                            :reg-width limb-width)))
                                       (t
                                        (let* ((x (funcall operand :i64 p))
                                               (got (wide-subst-committed x committed nil stride limb-width))
                                               (w (case (car place)
                                                    (:slot (min (third place) wl))
                                                    (:call-arg (fourth place))
                                                    (t wl)))
                                               (exp `(wrap ,(min limb-width w) (ash (wrap ,w ,v) ,(- (* k limb-width))))))
                                          (when (eq (car place) :gpr)
                                            (let ((commit (cons (cons (second place) k) exp)))
                                              (if (eq (car target) :gpr-then)
                                                  (push commit committed)
                                                  (push commit pending))))
                                          (prove-same exp
                                                      `(wrap ,(min limb-width w) ,got)
                                                      :fields fields :slots proof-slots :assume quiet :isa isa
                                                      :reg-width limb-width))))
                             unless (eq (car r) :proved) return (append r (list target)))
                       (list :proved))
                   pin))))))))

  (defun guest-wide-exprs (writes host stride slots limbs limb-width view)
    "((place . expression) ...): each guest place WRITES write, its limbs' plans (PLAN-EXPR, with the
     samples' keys) put back together sequentially, every leaf read through VIEW (GUEST-WIDE-VIEW)."
    (let ((parts nil)
          (committed nil)
          (pending nil)
          (seen-then nil))
      (dolist (w writes)
        (when (and (not seen-then) (eq (caar w) :gpr-then))
          (setq seen-then t
                committed (append pending committed)
                pending nil))
        (multiple-value-bind (place k) (guest-wide-limb-of (car w) stride slots limbs limb-width)
          (let* ((e (host-plan-expr (cdr w) host :uncovered '(throw 'uncovered :none) :traps t))
                 (ev (wide-subst-committed e committed view stride limb-width))
                 (hit (assoc place parts :test #'equal)))
            (when (eq (car place) :gpr)
              (let ((commit (cons (cons (second place) k) ev)))
                (if (eq (caar w) :gpr-then)
                    (push commit committed)
                    (push commit pending))))
            (unless hit (setq hit (list place)) (push hit parts))
            (push (list k ev) (cdr hit)))))
      (loop for (place . ls) in (nreverse parts)
            collect (cons place
                          (if (eq (car place) :store)
                              ;; the limbs' stores in their order (LS holds them last first)
                              (let ((ss (mapcar #'second (sort (copy-list ls) #'< :key #'first))))
                                (if (cdr ss) `(progn ,@ss) (first ss)))
                              (wide-reassemble
                               (loop for k below limbs
                                     collect (let ((x (find k ls :key #'first)))
                                               (if x (second x) 0)))
                               limb-width))))))

  (defun verify-guest-wide-variant (isa host name variant samples limb-width limbs stride &key slots files extra-readers)
    "VERIFY-PLANS of VARIANT of ISA instruction NAME on HOST, its host-word writes put back together as the
     guest's places (GUEST-WIDE-EXPRS)"
    (let ((sl (or slots (guest-slots isa)))
          (fl (if files files (guest-files isa)))
          (reg-fn (guest-wide-mode isa limbs)))
      (destructuring-bind (cost guards writes assume) variant
        (declare (ignore cost))
        (let* ((insn (find-insn isa name))
               (*pure-fns* (guest-readers isa :extra extra-readers))
               (all (guest-wide-exprs writes host stride sl limbs limb-width
                                      (guest-wide-view insn stride sl limbs limb-width :reg-limb reg-fn)))
               ;; the trap conditions' plan: where its value is not 0 the interpreter runs the instruction
               (trap (cdr (assoc *guest-trap-place* all :test #'equal)))
               (exprs (remove *guest-trap-place* all :key #'car :test #'equal)))
          (multiple-value-bind (canon base) (guest-address-map-sampling isa insn)
          (let ((*verify-base* (or base *verify-base*)))
          (verify-plans insn (mapcar (lambda (e) (list (car e))) exprs) samples
                        :canon canon
                        :traps (and trap (list `(b2i (/= (wrap ,limb-width ,trap) 0))))
                        :guards (remove-if #'seed-guard-p guards) :assume assume :host host :slots sl :files fl
                        :exprs exprs
                        :values (guest-branch-values isa insn assume (mapcar #'car exprs)
                                                     :slots sl :files fl :extra-readers extra-readers)
                        :clobbered (guest-branch-clobbered (mapcar #'car exprs))))))))))
