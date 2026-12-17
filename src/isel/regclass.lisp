;;;; regclass.lisp - multi-file guest-register placement solver (Gap 9/10) and
;;;;                 per-instruction register-class allocator with zero-cost renaming (Gap 13).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Host-neutral, declarative register placement and class allocation across all
;;;; host ISAs (CDC 6600, x86-64, PowerPC/Cell PPU, A64, MIPS, RV64 ...):
;;;;
;;;;   1. Multi-file placement (Gap 9 & Gap 10):
;;;;      A host declares its register files (widths, allocatable registers,
;;;;      hard-wired zero, per-role execution costs, subclass affinities, directed
;;;;      cross-file move costs, optional binary operand pair costs, and spill
;;;;      penalty) — either explicitly via MAKE-HOST-FILE-MODEL or introspected
;;;;      from DEFREGS via DERIVE-HOST-FILE-MODEL. Given a guest block's weighted
;;;;      register use profiles (loads, stores, indexed addressing, increments,
;;;;      arithmetic, compares, carry/flags, vectors, floats), SOLVE-REGISTER-PLACEMENT
;;;;      finds the minimum-cost host-file assignment respecting per-file capacity
;;;;      and width constraints (exact branch-and-bound with regret ordering and
;;;;      lower-bound pruning, plus greedy + local-search fallback for large blocks).
;;;;      EVALUATE-SINGLE-FILE-PLACEMENT prices the naive single-file regmap baseline
;;;;      under the identical cost function for direct before/after comparison.
;;;;
;;;;   2. Per-instruction register classes & zero-cost renaming (Gap 13):
;;;;      A host declares named register classes (subsets of physical registers,
;;;;      e.g. CDC 6600 load targets X1..X5 vs store sources X6..X7; x86 fixed
;;;;      RAX/RDX/RCX for MUL/DIV/SHL; PowerPC non-r0 base class). Given a block
;;;;      of instructions with :writes-class, :reads-class, :clobbers, and
;;;;      :tied-src constraints, ALLOCATE-REGCLASSES performs linear-interval
;;;;      allocation with zero-cost compile-time renaming, lookahead class
;;;;      targeting, furthest-next-use spilling, and exact copy/spill accounting.
;;;;      VERIFY-REGCLASS-ALLOCATION independently simulates and validates every
;;;;      allocated schedule.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(;; Gap 9 / Gap 10: multi-file placement solver
            make-regfile-spec make-host-file-model derive-host-file-model
            host-file-spec host-file-usable-regs host-file-capacity
            host-move-cost host-role-cost host-pair-cost
            make-guest-reg-profile
            solve-regret-greedy solve-register-placement evaluate-single-file-placement
            ;; Gap 13: per-instruction register classes & zero-cost renaming
            make-regclass-model make-rc-insn
            regclass-members regclass-member-p regclass-copy-cost
            allocate-regclasses verify-regclass-allocation)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defconstant +rc-inf+ 1000000000)

  (defparameter *rc-write-roles*
    '(:load-dst :inc :alu-write :logic-write :shift-write :const-small :fp-write :vec-write :vec-evex-write :flag-write)
    "operation roles that write back to the guest register (requiring a return cross-file move if executed in another file)")

  ;;; ============================================================================
  ;;; Part 1: Multi-File Host Model & Guest-Register Placement Solver (Gaps 9 & 10)
  ;;; ============================================================================

  (defun rc-same-name-p (a b)
    (and (symbolp a) (symbolp b) (string= (symbol-name a) (symbol-name b))))

  (defun make-regfile-spec (&key name width regs reserved zero roles subclasses default-role-cost)
    "Declarative descriptor of one host register file:
       NAME              file keyword/symbol (e.g. :x, :b, :gpr, :xmm, :fpr, :vr, :cr)
       WIDTH             bit width of each register in the file
       REGS              ordered list of register symbols in the file
       RESERVED          list of registers reserved/pinned (excluded from allocatable pool)
       ZERO              optional hard-wired zero register (excluded from allocatable pool)
       ROLES             alist ((role . native-cost) ...) directly supported by this file
       SUBCLASSES        alist ((role-or-class . (reg ...)) ...) preferred registers inside this file
       DEFAULT-ROLE-COST optional fallback native cost for unlisted roles (nil = unsupported)"
    (let* ((excluded (append (and zero (list zero)) reserved))
           (usable (remove-if (lambda (r) (member r excluded :test #'eq)) regs)))
      (list :name name
            :width width
            :regs regs
            :reserved reserved
            :zero zero
            :usable usable
            :capacity (length usable)
            :roles roles
            :subclasses subclasses
            :default-role-cost default-role-cost)))

  (defun host-file-spec (model file-name)
    (find file-name (getf model :files) :key (lambda (f) (getf f :name)) :test #'eq))

  (defun host-file-usable-regs (model file-name)
    (let ((f (host-file-spec model file-name)))
      (and f (getf f :usable))))

  (defun host-file-capacity (model file-name)
    (let ((f (host-file-spec model file-name)))
      (if f (getf f :capacity) 0)))

  (defun compute-move-matrix (file-names moves)
    "Shortest-path directed move-cost table (hash table of (from . to) -> cost) via Floyd-Warshall."
    (let ((dist (make-hash-table :test 'equal)))
      (dolist (a file-names)
        (dolist (b file-names)
          (setf (gethash (cons a b) dist) (if (eq a b) 0 +rc-inf+))))
      (dolist (m moves)
        (destructuring-bind (from to cost) m
          (let* ((k (cons from to))
                 (old (gethash k dist +rc-inf+)))
            (when (< cost old)
              (setf (gethash k dist) cost)))))
      (dolist (mid file-names)
        (dolist (a file-names)
          (let ((da (gethash (cons a mid) dist +rc-inf+)))
            (when (< da +rc-inf+)
              (dolist (b file-names)
                (let ((db (gethash (cons mid b) dist +rc-inf+)))
                  (when (< db +rc-inf+)
                    (let ((cand (+ da db))
                          (cur (gethash (cons a b) dist +rc-inf+)))
                      (when (< cand cur)
                        (setf (gethash (cons a b) dist) cand))))))))))
      dist))

  (defun make-host-file-model (&key name files moves (spill-cost 10) (same-file-copy-cost 1)
                                    pair-costs classes home-groups spill-roles share-write-costs)
    "Declarative multi-file host description for Gap 9/10 register placement."
    (let* ((fnames (mapcar (lambda (f) (getf f :name)) files))
           (mmat (compute-move-matrix fnames moves)))
      (list :name name
            :files files
            :file-names fnames
            :moves moves
            :move-matrix mmat
            :spill-cost spill-cost
            :same-file-copy-cost same-file-copy-cost
            :pair-costs pair-costs
            :classes classes
            :home-groups home-groups
            :spill-roles spill-roles
            :share-write-costs share-write-costs)))

  (defun infer-tile-file-roles (tiles gpr-file)
    "Infer operation-role support per register file from host DEFINSN tiles.
     Returns alist ((file-key . (role ...)) ...)."
    (let ((table (make-hash-table :test 'eq)))
      (labels ((kind-file (k)
                 (cond ((eq k :i64) gpr-file)
                       ((eq k :fpr) :fpr)
                       ((eq k :v128) :vr)
                       ((and (consp k) (eq (car k) :rf))
                        (intern (symbol-name (second k)) :keyword))
                       (t nil)))
               (note (f role)
                 (when f
                   (pushnew role (gethash f table)))))
        (dolist (tl tiles)
          (let ((rk (getf tl :rkind))
                (oks (getf tl :okinds))
                (body (getf tl :body)))
            (let ((rf (kind-file rk)))
              (when rf
                (cond ((and (consp body) (member (car body) '(le-mem word-mem mem-read)))
                       (note rf :load-dst))
                      ((and (consp body) (member (car body) '(logand logior logxor lognot)))
                       (note rf :logic))
                      ((and (consp body) (member (car body) '(ash rotl rotr)))
                       (note rf :shift))
                      (t (note rf :alu)))))
            (when (and (eq rk :effect) (consp body) (member (car body) '(le-store word-store mem-write)))
              (dolist (ok oks)
                (let ((sf (kind-file ok)))
                  (when sf (note sf :store-src)))))
            (dolist (ok oks)
              (let ((of (kind-file ok)))
                (when of (note of :operand))))))
        (let ((out nil))
          (maphash (lambda (k v) (push (cons k (sort (copy-list v) #'string< :key #'symbol-name)) out)) table)
          (sort out #'string< :key (lambda (e) (symbol-name (car e))))))))

  (defun derive-host-file-model (isa &key name include-files exclude-files
                                         prefixes reserved roles moves
                                         (spill-cost 10) (same-file-copy-cost 1)
                                         pair-costs subclasses classes tiles)
    "Introspect DEFREGS of ISA (via CORE:FIND-REGS) to construct a multi-file host model,
     automatically extracting register counts, bit widths, and hard-wired zero registers,
     optionally inferring role support from TILES and overlaying declarative ROLES/MOVES/SUBCLASSES."
    (let* ((rfs (find-regs isa))
           (gpr-rf (find :gpr rfs :key #'rf-role))
           (gpr-key (if gpr-rf (intern (symbol-name (rf-name gpr-rf)) :keyword) :gpr))
           (inferred (and tiles (infer-tile-file-roles tiles gpr-key)))
           (specs nil))
      (dolist (rf rfs)
        (unless (rf-scratch rf)
          (let* ((key (intern (symbol-name (rf-name rf)) :keyword))
                 (cnt (or (rf-count rf) 1))
                 (w (rf-width rf))
                 (w-int (if (integerp w) w 64)))
            (when (and (or (null include-files) (member key include-files :test #'eq))
                       (not (member key exclude-files :test #'eq)))
              (let* ((pfx (or (cdr (assoc key prefixes)) (symbol-name (rf-name rf))))
                     (regs (if (rf-count rf)
                               (loop for i from 0 below cnt
                                     collect (intern (format nil "~A~D" pfx i) :keyword))
                               (list (intern pfx :keyword))))
                     (zero-idx (rf-zero rf))
                     (zero-sym (and (integerp zero-idx) (< zero-idx (length regs)) (nth zero-idx regs)))
                     (res (cdr (assoc key reserved)))
                     (explicit-roles (cdr (assoc key roles)))
                     (inf-roles (cdr (assoc key inferred)))
                     (merged-roles
                       (append explicit-roles
                               (loop for r in inf-roles
                                     unless (assoc r explicit-roles)
                                       collect (cons r 1))))
                     (subs (cdr (assoc key subclasses))))
                (push (make-regfile-spec :name key :width w-int :regs regs
                                         :reserved res :zero zero-sym
                                         :roles merged-roles :subclasses subs)
                      specs))))))
      (make-host-file-model :name (or name (intern (symbol-name isa) :keyword))
                            :files (nreverse specs)
                            :moves moves
                            :spill-cost spill-cost
                            :same-file-copy-cost same-file-copy-cost
                            :pair-costs pair-costs
                            :classes classes)))

  (defun host-move-cost (model from-file to-file)
    "Directed transfer cost from FROM-FILE to TO-FILE (+RC-INF+ if unreachable)."
    (if (eq from-file to-file)
        0
        (gethash (cons from-file to-file) (getf model :move-matrix) +rc-inf+)))

  (defun native-role-cost (fspec role)
    (let ((e (assoc role (getf fspec :roles))))
      (if e (cdr e) (getf fspec :default-role-cost))))

  (defun role-write-p (role)
    (member role *rc-write-roles* :test #'eq))

  (defun host-role-cost (model file-name role &key (write-p nil wp))
    "Cost of executing ROLE on a guest register placed in FILE-NAME (or :spill).
     Returns (values cost moved-p exec-file)."
    (let ((is-write (if wp write-p (role-write-p role)))
          (files (getf model :files))
          (spill (getf model :spill-cost)))
      (cond
        ((eq file-name :spill)
         (let ((sr (assoc role (getf model :spill-roles))))
           (if sr
               (values (cdr sr) nil :spill)
               (let ((best +rc-inf+) (best-f nil))
                 (dolist (f files)
                   (let ((nc (native-role-cost f role)))
                     (when (and nc (< nc best))
                       (setq best nc best-f (getf f :name)))))
                 (if (< best +rc-inf+)
                     (values (+ spill best) t best-f)
                     (values (+ spill 1) t nil))))))
        (t
         (let* ((fspec (host-file-spec model file-name))
                (nc (and fspec (native-role-cost fspec role))))
           (if nc
               (values nc nil file-name)
               ;; Not natively supported: find cheapest target file + cross-file transfer(s)
               (let ((best +rc-inf+) (best-f nil))
                 (dolist (f files)
                   (let* ((fname (getf f :name))
                          (tc (native-role-cost f role)))
                     (when tc
                       (let* ((m-to (if (eq role :load-dst) 0 (host-move-cost model file-name fname)))
                              (m-back (if is-write (host-move-cost model fname file-name) 0)))
                         (when (and (< m-to +rc-inf+) (< m-back +rc-inf+))
                           (let ((tot (+ m-to tc m-back)))
                             (when (< tot best)
                               (setq best tot best-f fname))))))))
                 (if (< best +rc-inf+)
                     (values best t best-f)
                     ;; Fallback via spill if no register transfer path exists
                     (values (+ spill 2) t nil)))))))))

  (defun host-pair-cost (model op-role file-a file-b)
    "Cost of a binary operation OP-ROLE with operands in FILE-A and FILE-B."
    (let ((explicit (find-if (lambda (e)
                               (and (eq (first e) op-role)
                                    (eq (second e) file-a)
                                    (eq (third e) file-b)))
                             (getf model :pair-costs))))
      (if explicit
          (fourth explicit)
          ;; Derive from explicit entries by adding cross-file moves (or spill cost) to the best native pair
          (let ((best +rc-inf+)
                (spill (getf model :spill-cost)))
            (dolist (e (getf model :pair-costs))
              (when (eq (first e) op-role)
                (let ((ma (if (eq file-a :spill) spill (host-move-cost model file-a (second e))))
                      (mb (if (eq file-b :spill) spill (host-move-cost model file-b (third e)))))
                  (when (and (< ma +rc-inf+) (< mb +rc-inf+))
                    (let ((cand (+ ma mb (fourth e))))
                      (when (< cand best) (setq best cand)))))))
            (if (< best +rc-inf+) best 0)))))

  (defun make-guest-reg-profile (&key name (width 8) uses pinned-file live-start live-end home-role)
    "Declarative weighted use profile for one guest register in a block.
     USES is an alist ((role . weight) ...). Optional LIVE-START/LIVE-END enable
     interval-based register pressure; when omitted, the register is live across the block."
    (list :name name
          :width width
          :uses uses
          :pinned-file pinned-file
          :live-start live-start
          :live-end live-end
          :home-role home-role))

  (defun profile-unary-cost (model prof file-name)
    "Evaluate unary cost and count of cross-file moved uses for PROF placed in FILE-NAME.
     Returns (values cost moved-uses)."
    (let ((tot 0) (moved 0))
      (dolist (u (getf prof :uses))
        (let ((role (car u))
              (w (cdr u)))
          (multiple-value-bind (c mv) (host-role-cost model file-name role)
            (incf tot (* w c))
            (when mv (incf moved w)))))
      (values tot moved)))

  (defun profile-compatible-files (model prof)
    "Candidate files (including :spill) that can hold guest register PROF."
    (let ((pin (getf prof :pinned-file))
          (w (getf prof :width)))
      (if pin
          (list pin)
          (let ((cands nil))
            (dolist (f (getf model :files))
              (when (and (>= (getf f :width) w)
                         (> (getf f :capacity) 0))
                (push (getf f :name) cands)))
            (append (nreverse cands) (list :spill))))))

  (defun profiles-interfere-p (p1 p2)
    "Do guest register profiles P1 and P2 overlap in liveness?
     When live intervals are absent on either, conservatively assume simultaneous liveness."
    (let ((s1 (getf p1 :live-start)) (e1 (getf p1 :live-end))
          (s2 (getf p2 :live-start)) (e2 (getf p2 :live-end)))
      (if (and s1 e1 s2 e2)
          (and (<= s1 e2) (<= s2 e1))
          t)))

  (defun effective-file-capacity (model file-name reserve-temps)
    (if (eq file-name :spill)
        +rc-inf+
        (max 0 (- (host-file-capacity model file-name)
                  (or (cdr (assoc file-name reserve-temps)) 0)))))

  (defun choose-preferred-home (model file-name prof used-homes)
    "Select the best concrete physical home register in FILE-NAME for guest register PROF,
     honouring subclass affinities (e.g. :store-src -> X6/X7 on CDC 6600; :addr-base -> non-R0 on PPC)."
    (when (eq file-name :spill)
      (return-from choose-preferred-home :spill))
    (let* ((fspec (host-file-spec model file-name))
           (usable (getf fspec :usable))
           (subs (getf fspec :subclasses))
           (avail (remove-if (lambda (r) (member r used-homes :test #'eq)) usable))
           (hrole (getf prof :home-role)))
      (unless avail (return-from choose-preferred-home nil))
      ;; 1. Explicit :home-role subclass if specified
      (when hrole
        (let ((sregs (cdr (assoc hrole subs))))
          (dolist (r sregs)
            (when (member r avail :test #'eq)
              (return-from choose-preferred-home r)))))
      ;; 2. Score each available register by specificity-weighted subclass affinity:
      ;;    smaller subclasses (e.g. CDC 6600 :store-src X6..X7 vs :load-dst X1..X5,
      ;;    or x86 fixed :rax) carry higher weight per use because fewer registers can satisfy them.
      (let ((best-r (first avail)) (best-score -1) (n-usable (max 1 (length usable))))
        (dolist (r avail)
          (let ((score 0))
            (dolist (u (getf prof :uses))
              (let ((sregs (cdr (assoc (car u) subs))))
                (when (and sregs (member r sregs :test #'eq))
                  (incf score (floor (* (cdr u) n-usable 100) (max 1 (length sregs)))))))
            (when (> score best-score)
              (setq best-score score best-r r))))
        best-r)))

  (defun active-pair-ops (model pair-ops)
    "Filter PAIR-OPS to positive finite integer weights whose role has pair costs in MODEL;
     refuse negative or non-integer weights."
    (let ((pair-costs (getf model :pair-costs)))
      (loop for po in pair-ops
            for role = (first po)
            for w = (if (cdddr po) (fourth po) 1)
            do (unless (and (integerp w) (>= w 0))
                 (error "pair-ops weight ~S must be a finite non-negative integer" w))
            when (and (> w 0) (find role pair-costs :key #'first :test #'eq))
              collect (list role (second po) (third po) w))))

  (defun choose-paired-home (model fn prof used-homes partners homes assign-vec home-group group-free)
    "Select a concrete physical home in FN for PROF, preferring family-unit HOME-GROUPs shared with
     its pair-op PARTNERS (already placed or still having free slots in their assigned files)."
    (when (eq fn :spill)
      (return-from choose-paired-home :spill))
    (let* ((fspec (host-file-spec model fn))
           (avail (remove-if (lambda (r) (member r used-homes :test #'eq)) (getf fspec :usable))))
      (unless avail (return-from choose-paired-home nil))
      (let ((best-r (first avail)) (best-score -1))
        (dolist (r avail)
          (let ((g (gethash r home-group))
                (score 0))
            (when g
              (dolist (pw partners)
                (let* ((j (car pw))
                       (w (cdr pw))
                       (hj (svref homes j))
                       (fnj (svref assign-vec j)))
                  (cond ((and hj (not (eq hj :spill)))
                         (when (eql (gethash hj home-group) g)
                           (incf score (* 1000 w))))
                        ((not (eq fnj :spill))
                         (when (> (gethash (cons g fnj) group-free 0) 0)
                           (incf score w)))))))
            (when (> score best-score)
              (setq best-score score best-r r))))
        (if (<= best-score 0)
            (choose-preferred-home model fn prof used-homes)
            best-r))))

  (defun profile-share-write-weight (model prof)
    "Sum of write-role weights in PROF that trigger shared-unit lane-0 preservation in MODEL."
    (let* ((swc (getf model :share-write-costs))
           (wroles (getf swc :write-roles))
           (tot 0))
      (when wroles
        (dolist (u (getf prof :uses))
          (when (member (car u) wroles :test #'eq)
            (incf tot (cdr u)))))
      tot))

  (defun share-tier-cost (swc lane0-file upper-file)
    "Preservation cost per write of LANE0-FILE when sharing a wider unit with UPPER-FILE, or 0."
    (let ((tier (find upper-file (getf swc :tiers) :key #'first :test #'eq)))
      (if tier
          (or (cdr (assoc lane0-file (third tier))) 0)
          0)))

  (defun share-file-tiers (swc lane0-file)
    "Sorted ((upper-file slots cost) ...) for LANE0-FILE, ascending by positive cost."
    (let ((out nil))
      (dolist (tier (getf swc :tiers))
        (let ((c (cdr (assoc lane0-file (third tier)))))
          (when (and c (> c 0))
            (push (list (first tier) (second tier) c) out))))
      (sort out #'< :key #'third)))

  (defun share-lane0-file-p (swc file-name)
    "Is FILE-NAME a lane-0 file listed in SWC's tiers?"
    (and swc (some (lambda (tr) (assoc file-name (third tr))) (getf swc :tiers))))

  (defun placement-share-write-cost (model pvec assign-vec pair-list &optional fvec)
    "Additional lane-0 write preservation cost for ASSIGN-VEC due to lane-0 values sharing wider
     units with upper-lane values via PAIR-LIST or capacity overflow. If FVEC is provided, ASSIGN-VEC
     holds indices into FVEC; otherwise ASSIGN-VEC holds file names directly."
    (let ((swc (getf model :share-write-costs)))
      (unless swc (return-from placement-share-write-cost 0))
      (let* ((n (length pvec))
             (units (getf swc :units))
             (wvec (make-array n :initial-element 0))
             (fassign (if fvec
                          (let ((v (make-array n)))
                            (dotimes (i n v) (setf (svref v i) (svref fvec (svref assign-vec i)))))
                          assign-vec))
             (cur-cost (make-array n :initial-element 0))
             (covered (make-hash-table :test 'equal))
             (has-w nil))
        (dotimes (i n)
          (let ((w (profile-share-write-weight model (svref pvec i))))
            (when (> w 0)
              (setf (svref wvec i) w)
              (setq has-w t))))
        (unless has-w (return-from placement-share-write-cost 0))
        ;; 1. Explicit pairing via PAIR-LIST (each entry (op-role i1 i2 weight))
        (dolist (pe pair-list)
          (let ((i1 (second pe)) (i2 (third pe)))
            (flet ((note (l0 up)
                     (when (> (svref wvec l0) 0)
                       (let ((c (share-tier-cost swc (svref fassign l0) (svref fassign up))))
                         (when (> c 0)
                           (setf (gethash (cons l0 (svref fassign up)) covered) t)
                           (when (> c (svref cur-cost l0))
                             (setf (svref cur-cost l0) c)))))))
              (note i1 i2)
              (note i2 i1))))
        ;; 2. Capacity-forced overflow at each live point, dearest tier first
        (let* ((starts (remove-duplicates
                        (remove nil (loop for i below n
                                          for p = (svref pvec i)
                                          when (and (getf p :live-end) (getf p :live-start))
                                            collect (getf p :live-start)))))
               (times (or (sort starts #'<) (list nil)))
               (tiers-desc (sort (copy-list (getf swc :tiers)) #'>
                                 :key (lambda (tr)
                                        (reduce #'max (third tr) :key #'cdr :initial-value 0)))))
          (dolist (tm times)
            (let ((live nil))
              (dotimes (i n)
                (let ((p (svref pvec i)))
                  (when (or (null tm) (null (getf p :live-start)) (null (getf p :live-end))
                            (<= (getf p :live-start) tm (getf p :live-end)))
                    (push i live))))
              (dolist (tier tiers-desc)
                (let* ((tf (first tier))
                       (slots (second tier))
                       (fcosts (third tier))
                       (n-l0 0) (n-up 0) (n-cov 0) (uncov nil))
                  (dolist (i live)
                    (let ((fn (svref fassign i)))
                      (when (eq fn tf) (incf n-up))
                      (when (and (> (svref wvec i) 0) (assoc fn fcosts))
                        (incf n-l0)
                        (if (gethash (cons i tf) covered)
                            (incf n-cov)
                            (push i uncov)))))
                  (let ((excess (+ (* slots n-l0) n-up (- (* slots n-cov)) (- (* slots units)))))
                    (when (> excess 0)
                      (let ((need (ceiling excess slots)))
                        (setq uncov
                              (sort uncov #'<
                                    :key (lambda (i)
                                           (let ((tc (cdr (assoc (svref fassign i) fcosts))))
                                             (* (svref wvec i) (max 0 (- tc (svref cur-cost i))))))))
                        (loop for i in uncov repeat need
                              do (let ((tc (cdr (assoc (svref fassign i) fcosts))))
                                   (setf (gethash (cons i tf) covered) t)
                                   (when (> tc (svref cur-cost i))
                                     (setf (svref cur-cost i) tc))))))))))))
        (let ((tot 0))
          (dotimes (i n tot)
            (incf tot (* (svref wvec i) (svref cur-cost i))))))))

  (defun build-placement-result (model profiles assign-vec pair-ops reserve-temps method nodes)
    "Package solved assignment vector ASSIGN-VEC (index -> file-name) into a rich report."
    (let* ((pair-ops (active-pair-ops model pair-ops))
           (home-groups (getf model :home-groups))
           (swc (getf model :share-write-costs))
           (n (length profiles))
           (pvec (coerce profiles 'vector))
           (unary-tot 0)
           (pair-tot 0)
           (share-tot 0)
           (cross-moves 0)
           (spills 0)
           (used-by-file (make-hash-table :test 'eq))
           (count-by-file (make-hash-table :test 'eq))
           (assignments nil)
           (name-to-idx (make-hash-table :test 'eq))
           (pair-list nil))
      (dotimes (i n)
        (setf (gethash (getf (svref pvec i) :name) name-to-idx) i))
      ;; Assign concrete home registers: paired registers (when home-groups exist) & subclass affinities pick first
      (let ((order (loop for i from 0 below n collect i))
            (reg-pair-adj (make-array n :initial-element nil))
            (pair-weight (make-array n :initial-element 0))
            (home-group (and home-groups (or pair-ops swc) (make-hash-table :test 'eq)))
            (group-free (and home-groups (or pair-ops swc) (make-hash-table :test 'equal)))
            (group-writes (and home-groups swc (make-hash-table :test 'eql))))
        (when pair-ops
          (dolist (po pair-ops)
            (let ((i1 (gethash (second po) name-to-idx))
                  (i2 (gethash (third po) name-to-idx))
                  (w (fourth po)))
              (when (and i1 i2 (/= i1 i2))
                (push (list (first po) i1 i2 w) pair-list)
                (when home-group
                  (push (cons i2 w) (svref reg-pair-adj i1))
                  (push (cons i1 w) (svref reg-pair-adj i2))
                  (incf (svref pair-weight i1) w)
                  (incf (svref pair-weight i2) w))))))
        (when home-group
          (loop for grp in home-groups for gi from 0
                do (dolist (h grp) (setf (gethash h home-group) gi)))
          (dolist (f (getf model :files))
            (let ((fn (getf f :name)))
              (dolist (h (getf f :usable))
                (let ((gi (gethash h home-group)))
                  (when gi (incf (gethash (cons gi fn) group-free 0))))))))
        (setq order
              (stable-sort order #'>
                           :key (lambda (i)
                                  (let* ((p (svref pvec i))
                                         (fn (svref assign-vec i))
                                         (fspec (host-file-spec model fn))
                                         (subs (and fspec (getf fspec :subclasses)))
                                         (score (+ (if (> (svref pair-weight i) 0) 1000000 0)
                                                   (* 1000 (svref pair-weight i))
                                                   (if (share-lane0-file-p swc fn) 10000 0)
                                                   (if (getf p :home-role) 1000 0))))
                                    (dolist (u (getf p :uses) score)
                                      (when (assoc (car u) subs)
                                        (incf score (cdr u))))))))
        (let ((homes (make-array n :initial-element nil)))
          (dolist (i order)
            (let* ((p (svref pvec i))
                   (fn (svref assign-vec i))
                   (h (cond ((and home-group (svref reg-pair-adj i))
                             (choose-paired-home model fn p (gethash fn used-by-file)
                                                 (svref reg-pair-adj i) homes assign-vec home-group group-free))
                            ((and group-writes (find fn (getf swc :tiers) :key #'first :test #'eq))
                             (let* ((fspec (host-file-spec model fn))
                                    (avail (remove-if (lambda (r) (member r (gethash fn used-by-file) :test #'eq))
                                                      (getf fspec :usable)))
                                    (best-r (first avail))
                                    (best-w +rc-inf+))
                               (dolist (r avail best-r)
                                 (let* ((gi (gethash r home-group))
                                        (gw (if gi (gethash gi group-writes 0) 0)))
                                   (when (< gw best-w)
                                     (setq best-w gw best-r r))))))
                            (t (choose-preferred-home model fn p (gethash fn used-by-file))))))
              (setf (svref homes i) h)
              (when (and h (not (eq fn :spill)))
                (push h (gethash fn used-by-file))
                (when home-group
                  (let ((gi (gethash h home-group)))
                    (when gi
                      (decf (gethash (cons gi fn) group-free 0))
                      (when (and group-writes (share-lane0-file-p swc fn))
                        (incf (gethash gi group-writes 0) (profile-share-write-weight model p)))))))))
          (dotimes (i n)
            (let* ((p (svref pvec i))
                   (fn (svref assign-vec i)))
              (multiple-value-bind (uc mv) (profile-unary-cost model p fn)
                (incf unary-tot uc)
                (incf cross-moves mv)
                (if (eq fn :spill)
                    (incf spills)
                    (incf (gethash fn count-by-file 0)))
                (push (list :name (getf p :name)
                            :file fn
                            :home (svref homes i)
                            :cost uc
                            :moved-uses mv
                            :width (getf p :width))
                      assignments))))))
      ;; Sum pairwise costs & shared-unit lane-0 write costs
      (dolist (po pair-ops)
        (destructuring-bind (op-role r1 r2 &optional (w 1)) po
          (let ((i1 (gethash r1 name-to-idx))
                (i2 (gethash r2 name-to-idx)))
            (when (and i1 i2)
              (incf pair-tot (* w (host-pair-cost model op-role
                                                  (svref assign-vec i1)
                                                  (svref assign-vec i2))))))))
      (setq share-tot (placement-share-write-cost model pvec assign-vec pair-list))
      (let ((usage (mapcar (lambda (f)
                             (let ((fn (getf f :name)))
                               (list fn
                                     (gethash fn count-by-file 0)
                                     (effective-file-capacity model fn reserve-temps))))
                           (getf model :files))))
        (list :method method
              :total-cost (+ unary-tot pair-tot share-tot)
              :unary-cost unary-tot
              :pair-cost pair-tot
              :share-write-cost share-tot
              :cross-moves cross-moves
              :spills spills
              :assignments (nreverse assignments)
              :file-usage usage
              :nodes-explored nodes))))

  (defun build-placement-problem (model profiles pair-ops reserve-temps)
    "Precompute candidate files, unary/pair costs, interference, live-range cliques,
     regret ordering, and symmetry predecessors for placement search."
    (let* ((pair-ops (active-pair-ops model pair-ops))
           (n (length profiles))
           (pvec (coerce profiles 'vector))
           (fnames (append (getf model :file-names) (list :spill)))
           (nf (length fnames))
           (fvec (coerce fnames 'vector))
           (fidx (make-hash-table :test 'eq))
           (caps (make-array nf :initial-element 0))
           (cands (make-array n :initial-element nil))
           (ucost (make-array (* n nf) :initial-element +rc-inf+))
           (interf (make-array (* n n) :initial-element nil))
           (name-to-idx (make-hash-table :test 'eql))
           (pair-adj (make-array n :initial-element nil))
           (pair-list nil)
           (min-pair-cost (make-hash-table :test 'eq))
           (swc (getf model :share-write-costs))
           (wvec (make-array n :initial-element 0)))
      (dotimes (fi nf)
        (let ((fn (svref fvec fi)))
          (setf (gethash fn fidx) fi)
          (setf (svref caps fi) (effective-file-capacity model fn reserve-temps))))
      (dotimes (i n)
        (let* ((p (svref pvec i))
               (cf (profile-compatible-files model p))
               (cis nil))
          (setf (gethash (getf p :name) name-to-idx) i)
          (when swc
            (setf (svref wvec i) (profile-share-write-weight model p)))
          (dolist (fn cf)
            (let ((fi (gethash fn fidx)))
              (when (and fi (or (eq fn :spill) (> (svref caps fi) 0)))
                (multiple-value-bind (c mv) (profile-unary-cost model p fn)
                  (declare (ignore mv))
                  (setf (svref ucost (+ (* i nf) fi)) c)
                  (push fi cis)))))
          ;; Sort each register's candidate files cheapest first
          (setf (svref cands i)
                (sort (nreverse cis) #'< :key (lambda (fi) (svref ucost (+ (* i nf) fi)))))))
      (dotimes (i n)
        (dotimes (j n)
          (when (and (/= i j) (profiles-interfere-p (svref pvec i) (svref pvec j)))
            (setf (svref interf (+ (* i n) j)) t))))
      (dolist (po pair-ops)
        (destructuring-bind (op-role r1 r2 &optional (w 1)) po
          (let ((i1 (gethash r1 name-to-idx))
                (i2 (gethash r2 name-to-idx)))
            (when (and i1 i2 (/= i1 i2))
              (let ((entry (list op-role i1 i2 w)))
                (push entry pair-list)
                (push entry (svref pair-adj i1))
                (push entry (svref pair-adj i2)))))))
      (dolist (pe pair-list)
        (let ((op-role (first pe)) (i1 (second pe)) (i2 (third pe)) (w (fourth pe))
              (best +rc-inf+))
          (dolist (f1 (svref cands i1))
            (dolist (f2 (svref cands i2))
              (let ((c (* w (host-pair-cost model op-role (svref fvec f1) (svref fvec f2)))))
                (when (< c best) (setq best c)))))
          (setf (gethash pe min-pair-cost) (if (< best +rc-inf+) best 0))))
      ;; Order registers by descending regret (2nd-best unary minus best unary)
      (let* ((order
               (stable-sort (loop for i from 0 below n collect i)
                            #'>
                            :key (lambda (i)
                                   (let ((cs (svref cands i)))
                                     (if (cdr cs)
                                         (- (svref ucost (+ (* i nf) (second cs)))
                                            (svref ucost (+ (* i nf) (first cs))))
                                         1000000)))))
             (ord-vec (coerce order 'vector))
             (sym-prev (make-array n :initial-element nil))
             (sym-last (make-hash-table :test 'equal))
             (starts (remove-duplicates
                      (remove nil (loop for i below n
                                        for p = (svref pvec i)
                                        when (and (getf p :live-end) (getf p :live-start))
                                          collect (getf p :live-start)))))
             (times (or (sort starts #'<) (list nil)))
             (tm-regs
               (coerce
                (loop for tm in times
                      collect (coerce
                               (loop for i below n
                                     for p = (svref pvec i)
                                     when (or (null tm)
                                              (null (getf p :live-start))
                                              (null (getf p :live-end))
                                              (<= (getf p :live-start) tm (getf p :live-end)))
                                       collect i)
                               'vector))
                'vector)))
        (dotimes (k n)
          (let ((r (svref ord-vec k)))
            (unless (svref pair-adj r)
              (let* ((p (svref pvec r))
                     (sig (list (getf p :width) (getf p :uses) (getf p :pinned-file)
                                (getf p :live-start) (getf p :live-end)
                                (getf p :home-role) (svref cands r)))
                     (prev (gethash sig sym-last)))
                (when prev
                  (setf (svref sym-prev r) prev))
                (setf (gethash sig sym-last) r)))))
        (list :model model :profiles profiles :pair-ops pair-ops :reserve-temps reserve-temps
              :n n :pvec pvec :nf nf :fvec fvec :fidx fidx :caps caps :cands cands
              :ucost ucost :interf interf :pair-list pair-list :pair-adj pair-adj
              :min-pair-cost min-pair-cost :ord-vec ord-vec :sym-prev sym-prev
              :tm-regs tm-regs :swc swc :wvec wvec))))

  (defun placement-can-place-p (prob reg fi cur-assign)
    "Can REG be placed in file index FI given current partial assignment CUR-ASSIGN?"
    (let* ((caps (getf prob :caps))
           (cap (svref caps fi)))
      (if (>= cap +rc-inf+)
          t
          (let ((n (getf prob :n))
                (interf (getf prob :interf))
                (used 0))
            (dotimes (j n (< used cap))
              (when (and (= (svref cur-assign j) fi)
                         (svref interf (+ (* reg n) j)))
                (incf used)))))))

  (defun placement-inc-pair-cost (prob reg fi cur-assign)
    "Incremental pair cost when assigning REG to FI against already-assigned partners."
    (let ((model (getf prob :model))
          (fvec (getf prob :fvec))
          (pair-adj (getf prob :pair-adj))
          (tot 0))
      (dolist (pe (svref pair-adj reg) tot)
        (let* ((op-role (first pe))
               (i1 (second pe))
               (i2 (third pe))
               (w (fourth pe))
               (other (if (= reg i1) i2 i1))
               (fo (svref cur-assign other)))
          (when (>= fo 0)
            (let ((fa (if (= reg i1) fi fo))
                  (fb (if (= reg i1) fo fi)))
              (incf tot (* w (host-pair-cost model op-role
                                             (svref fvec fa)
                                             (svref fvec fb))))))))))

  (defun placement-inc-share-cost (prob reg fi cur-assign)
    "Incremental explicit-pair lane-0 write preservation estimate for regret-greedy seeding."
    (let ((swc (getf prob :swc)))
      (unless swc (return-from placement-inc-share-cost 0))
      (let ((fvec (getf prob :fvec))
            (wvec (getf prob :wvec))
            (pair-adj (getf prob :pair-adj))
            (fn (svref (getf prob :fvec) fi))
            (wr (svref (getf prob :wvec) reg))
            (tot 0))
        (dolist (pe (svref pair-adj reg) tot)
          (let* ((other (if (= reg (second pe)) (third pe) (second pe)))
                 (fo (svref cur-assign other)))
            (when (>= fo 0)
              (let ((fno (svref fvec fo))
                    (wo (svref wvec other)))
                (when (> wr 0)
                  (incf tot (* wr (share-tier-cost swc fn fno))))
                (when (> wo 0)
                  (incf tot (* wo (share-tier-cost swc fno fn)))))))))))

  (defun placement-total-cost (prob assign)
    "Exact total objective cost (unary + pair + shared lane-0 write) of complete ASSIGN."
    (let ((model (getf prob :model))
          (n (getf prob :n))
          (nf (getf prob :nf))
          (pvec (getf prob :pvec))
          (fvec (getf prob :fvec))
          (ucost (getf prob :ucost))
          (pair-list (getf prob :pair-list))
          (tot 0))
      (dotimes (i n)
        (incf tot (svref ucost (+ (* i nf) (svref assign i)))))
      (dolist (pe pair-list)
        (incf tot (* (fourth pe)
                     (host-pair-cost model (first pe)
                                     (svref fvec (svref assign (second pe)))
                                     (svref fvec (svref assign (third pe)))))))
      (+ tot (placement-share-write-cost model pvec assign pair-list fvec))))

  (defun placement-rem-lower-bound (prob depth cur-assign)
    "Consistent admissible lower bound on remaining cost from DEPTH onward:
     per-register best feasible unary cost + capacity-aware min-cost overflow across
     live-range time points + remaining pair-op lower bounds."
    (let* ((model (getf prob :model))
           (n (getf prob :n))
           (nf (getf prob :nf))
           (fvec (getf prob :fvec))
           (caps (getf prob :caps))
           (cands (getf prob :cands))
           (ucost (getf prob :ucost))
           (ord-vec (getf prob :ord-vec))
           (tm-regs (getf prob :tm-regs))
           (pair-list (getf prob :pair-list))
           (min-pair-cost (getf prob :min-pair-cost))
           (r-best-fi (make-array n :initial-element -1))
           (cand-ok (make-array (* n nf) :initial-element nil))
           (base-lb 0))
      (loop for k from depth below n do
        (let* ((r (svref ord-vec k))
               (best +rc-inf+)
               (bfi -1))
          (dolist (fi (svref cands r))
            (when (placement-can-place-p prob r fi cur-assign)
              (setf (svref cand-ok (+ (* r nf) fi)) t)
              (let ((c (svref ucost (+ (* r nf) fi))))
                (when (< c best)
                  (setq best c bfi fi)))))
          (when (>= best +rc-inf+)
            (return-from placement-rem-lower-bound +rc-inf+))
          (setf (svref r-best-fi r) bfi)
          (incf base-lb best)))
      ;; Capacity-aware unary overflow bound at each live-range time point
      (let ((max-overflow 0)
            (avail (make-array nf :initial-element 0))
            (fcount (make-array nf :initial-element 0))
            (fassign (make-array n :initial-element -1)))
        (dotimes (ti (length tm-regs))
          (let ((tregs (svref tm-regs ti))
                (unassigned nil)
                (has-excess nil))
            (dotimes (fi nf)
              (let ((cap (svref caps fi)))
                (setf (svref avail fi) (if (>= cap +rc-inf+) n cap))
                (setf (svref fcount fi) 0)))
            (dotimes (idx (length tregs))
              (let* ((r (svref tregs idx))
                     (assigned (svref cur-assign r)))
                (if (>= assigned 0)
                    (when (> (svref avail assigned) 0)
                      (decf (svref avail assigned)))
                    (let ((bfi (svref r-best-fi r)))
                      (push r unassigned)
                      (setf (svref fassign r) bfi)
                      (incf (svref fcount bfi))))))
            (dotimes (fi nf)
              (when (> (svref fcount fi) (svref avail fi))
                (setq has-excess t)))
            (when (and has-excess unassigned)
              (let ((extra 0)
                    (edge-cost (make-array (* nf nf) :initial-element +rc-inf+))
                    (dist (make-array nf :initial-element +rc-inf+))
                    (prev (make-array nf :initial-element -1)))
                (loop
                  (let ((src nil))
                    (dotimes (fi nf)
                      (when (> (svref fcount fi) (svref avail fi))
                        (setq src fi)
                        (return)))
                    (unless src (return))
                    (fill edge-cost +rc-inf+)
                    (fill dist +rc-inf+)
                    (fill prev -1)
                    (dolist (r unassigned)
                      (let* ((u (svref fassign r))
                             (cu (svref ucost (+ (* r nf) u))))
                        (dolist (v (svref cands r))
                          (when (and (/= u v) (svref cand-ok (+ (* r nf) v)))
                            (let ((dc (- (svref ucost (+ (* r nf) v)) cu))
                                  (idx (+ (* u nf) v)))
                              (when (< dc (svref edge-cost idx))
                                (setf (svref edge-cost idx) dc)))))))
                    (setf (svref dist src) 0)
                    (dotimes (iter (1- nf))
                      (declare (ignore iter))
                      (let ((changed nil))
                        (dotimes (u nf)
                          (let ((du (svref dist u)))
                            (when (< du +rc-inf+)
                              (dotimes (v nf)
                                (let ((ec (svref edge-cost (+ (* u nf) v))))
                                  (when (< ec +rc-inf+)
                                    (let ((nd (+ du ec)))
                                      (when (< nd (svref dist v))
                                        (setf (svref dist v) nd
                                              (svref prev v) u
                                              changed t)))))))))
                        (unless changed (return))))
                    (let ((best-dst nil)
                          (best-d +rc-inf+))
                      (dotimes (v nf)
                        (when (and (< (svref fcount v) (svref avail v))
                                   (< (svref dist v) best-d))
                          (setq best-d (svref dist v)
                                best-dst v)))
                      (unless best-dst
                        (return-from placement-rem-lower-bound +rc-inf+))
                      (let ((path nil)
                            (cur-v best-dst)
                            (steps 0))
                        (loop while (and (/= cur-v src) (< steps nf)) do
                          (let ((u (svref prev cur-v)))
                            (when (< u 0) (return-from placement-rem-lower-bound +rc-inf+))
                            (push (cons u cur-v) path)
                            (setq cur-v u)
                            (incf steps)))
                        (unless (= cur-v src)
                          (return-from placement-rem-lower-bound +rc-inf+))
                        (let ((batch (min (- (svref fcount src) (svref avail src))
                                          (- (svref avail best-dst) (svref fcount best-dst))))
                              (edge-regs nil))
                          (dolist (uv path)
                            (let* ((u (car uv))
                                   (v (cdr uv))
                                   (ec (svref edge-cost (+ (* u nf) v)))
                                   (cands-uv nil))
                              (dolist (r unassigned)
                                (when (and (= (svref fassign r) u)
                                           (svref cand-ok (+ (* r nf) v))
                                           (= (- (svref ucost (+ (* r nf) v))
                                                 (svref ucost (+ (* r nf) u)))
                                              ec))
                                  (push r cands-uv)))
                              (setq batch (min batch (length cands-uv)))
                              (push (list u v cands-uv) edge-regs)))
                          (when (<= batch 0)
                            (return-from placement-rem-lower-bound +rc-inf+))
                          (dolist (er edge-regs)
                            (let ((u (first er))
                                  (v (second er))
                                  (rs (third er)))
                              (loop for r in rs repeat batch do
                                (setf (svref fassign r) v))
                              (decf (svref fcount u) batch)
                              (incf (svref fcount v) batch)))
                          (incf extra (* batch best-d)))))))
                (when (> extra max-overflow)
                  (setq max-overflow extra))))))
        ;; Remaining pair-op lower bound
        (let ((pair-lb 0))
          (dolist (pe pair-list)
            (let* ((op-role (first pe))
                   (i1 (second pe))
                   (i2 (third pe))
                   (w (fourth pe))
                   (f1 (svref cur-assign i1))
                   (f2 (svref cur-assign i2)))
              (cond
                ((and (< f1 0) (< f2 0))
                 (incf pair-lb (gethash pe min-pair-cost 0)))
                ((and (>= f1 0) (< f2 0))
                 (let ((best +rc-inf+)
                       (fa (svref fvec f1)))
                   (dolist (cand2 (svref cands i2))
                     (when (svref cand-ok (+ (* i2 nf) cand2))
                       (let ((c (* w (host-pair-cost model op-role fa (svref fvec cand2)))))
                         (when (< c best) (setq best c)))))
                   (incf pair-lb (if (< best +rc-inf+) best 0))))
                ((and (< f1 0) (>= f2 0))
                 (let ((best +rc-inf+)
                       (fb (svref fvec f2)))
                   (dolist (cand1 (svref cands i1))
                     (when (svref cand-ok (+ (* i1 nf) cand1))
                       (let ((c (* w (host-pair-cost model op-role (svref fvec cand1) fb))))
                         (when (< c best) (setq best c)))))
                   (incf pair-lb (if (< best +rc-inf+) best 0)))))))
          (+ base-lb max-overflow pair-lb)))))

  (defun regret-greedy-assign (prob)
    "Build an initial placement vector using regret ordering and cheapest feasible domain choice."
    (let* ((n (getf prob :n))
           (nf (getf prob :nf))
           (fidx (getf prob :fidx))
           (cands (getf prob :cands))
           (ucost (getf prob :ucost))
           (ord-vec (getf prob :ord-vec))
           (assign (make-array n :initial-element -1)))
      (dotimes (k n assign)
        (let ((r (svref ord-vec k))
              (best-fi nil)
              (best-c +rc-inf+))
          (dolist (fi (svref cands r))
            (when (placement-can-place-p prob r fi assign)
              (let ((c (+ (svref ucost (+ (* r nf) fi))
                          (placement-inc-pair-cost prob r fi assign)
                          (placement-inc-share-cost prob r fi assign))))
                (when (< c best-c)
                  (setq best-c c best-fi fi)))))
          (unless best-fi
            (let ((sp (gethash :spill fidx)))
              (when (and sp (member sp (svref cands r)))
                (setq best-fi sp))))
          (when best-fi
            (setf (svref assign r) best-fi))))))

  (defun polish-placement-assign (prob cur)
    "1-opt move + 2-opt swap local refinement of placement vector CUR."
    (let* ((n (getf prob :n))
           (fidx (getf prob :fidx))
           (cands (getf prob :cands))
           (sp (gethash :spill fidx))
           (steps 0))
      (dotimes (i n)
        (when (< (svref cur i) 0)
          (let ((fallback (or (find-if (lambda (fi) (placement-can-place-p prob i fi cur)) (svref cands i))
                              (and sp (member sp (svref cands i)) sp)
                              (first (svref cands i)))))
            (setf (svref cur i) (or fallback 0)))))
      (loop
        (let ((improved nil)
              (base-cost (placement-total-cost prob cur)))
          ;; 1-opt moves
          (dotimes (i n)
            (let ((old (svref cur i)))
              (setf (svref cur i) -1)
              (dolist (fi (svref cands i))
                (when (and (/= fi old) (placement-can-place-p prob i fi cur))
                  (setf (svref cur i) fi)
                  (incf steps)
                  (let ((nc (placement-total-cost prob cur)))
                    (if (< nc base-cost)
                        (setq base-cost nc old fi improved t)
                        (setf (svref cur i) -1)))))
              (setf (svref cur i) old)))
          ;; 2-opt swaps
          (dotimes (i n)
            (loop for j from (1+ i) below n do
              (let ((fi (svref cur i)) (fj (svref cur j)))
                (when (and (/= fi fj)
                           (member fj (svref cands i))
                           (member fi (svref cands j)))
                  (setf (svref cur i) -1 (svref cur j) -1)
                  (if (and (placement-can-place-p prob i fj cur)
                           (progn (setf (svref cur i) fj)
                                  (placement-can-place-p prob j fi cur)))
                      (progn
                        (setf (svref cur j) fi)
                        (incf steps)
                        (let ((nc (placement-total-cost prob cur)))
                          (if (< nc base-cost)
                              (setq base-cost nc improved t)
                              (setf (svref cur i) fi (svref cur j) fj))))
                      (setf (svref cur i) fi (svref cur j) fj))))))
          (unless improved (return))))
      (values cur steps)))

  (defun solve-regret-greedy (model profiles &key pair-ops reserve-temps)
    "Solve placement via regret-ordered greedy seeding alone (-> :METHOD :GREEDY)."
    (let ((n (length profiles)))
      (when (= n 0)
        (return-from solve-regret-greedy
          (build-placement-result model profiles (make-array 0) pair-ops reserve-temps :greedy 0)))
      (let* ((prob (build-placement-problem model profiles pair-ops reserve-temps))
             (fvec (getf prob :fvec))
             (assign (regret-greedy-assign prob))
             (fname-assign (make-array n)))
        (dotimes (i n)
          (let ((fi (svref assign i)))
            (setf (svref fname-assign i) (if (>= fi 0) (svref fvec fi) :spill))))
        (build-placement-result model profiles fname-assign pair-ops reserve-temps :greedy n))))

  (defun solve-register-placement (model profiles &key pair-ops reserve-temps
                                                     (exact-limit nil exact-limit-p)
                                                     effort
                                                     (backend :search))
    "Solve host register-file placement for guest register PROFILES on MODEL subject to
     per-file capacity (Gap 10) and width constraints, minimising unary role + cross-file
     move + spill + pairwise operand + shared lane-0 write preservation costs (Gap 9).
     BACKEND :search runs ONE unified regret-ordered branch-and-bound search (no vertex-count
     cutoff cliff): seeded by regret-greedy ordering (SOLVE-REGRET-GREEDY), pruned by consistent
     admissible capacity-aware lower bounds, governed by the caller's ambient WITH-EFFORT budget
     (or optional EFFORT override, charging EFFORT-CHECK per node), and polished locally on
     budget exhaustion (:heuristic vs :exact).
     BACKEND :sat runs the exact 0-1 satcore solver (placesat.lisp, SOLVE-PLACEMENT-SAT).
     EXACT-LIMIT is accepted for caller compatibility and ignored."
    (declare (ignore exact-limit exact-limit-p))
    (unless (or (null effort) (and (integerp effort) (>= effort 0)))
      (error "solve-register-placement: effort ~S must be nil or a non-negative integer" effort))
    (setq pair-ops (active-pair-ops model pair-ops))
    (when (eq backend :sat)
      (return-from solve-register-placement
        (solve-placement-sat model profiles :pair-ops pair-ops :reserve-temps reserve-temps)))
    (let ((n (length profiles)))
      (when (= n 0)
        (return-from solve-register-placement
          (build-placement-result model profiles (make-array 0) pair-ops reserve-temps :exact 1)))
      (let* ((prob (build-placement-problem model profiles pair-ops reserve-temps))
             (nf (getf prob :nf))
             (pvec (getf prob :pvec))
             (fvec (getf prob :fvec))
             (cands (getf prob :cands))
             (ucost (getf prob :ucost))
             (ord-vec (getf prob :ord-vec))
             (sym-prev (getf prob :sym-prev))
             (pair-list (getf prob :pair-list))
             ;; 1. Seed initial incumbent using regret-greedy ordering
             (seed (regret-greedy-assign prob))
             (best-assign (make-array n :initial-element -1))
             (best-cost +rc-inf+)
             (cur (make-array n :initial-element -1))
             (nodes 0)
             (exhausted nil))
        (unless (find -1 seed)
          (dotimes (i n) (setf (svref best-assign i) (svref seed i)))
          (setq best-cost (placement-total-cost prob best-assign)))
        ;; 2. Unified regret-ordered branch-and-bound governed by WITH-EFFORT / EFFORT-CHECK
        (labels ((dfs (depth cost-so-far)
                   (effort-check)
                   (incf nodes)
                   (if (= depth n)
                       (let ((tot (+ cost-so-far
                                     (placement-share-write-cost model pvec cur pair-list fvec))))
                         (when (< tot best-cost)
                           (setq best-cost tot)
                           (dotimes (i n)
                             (setf (svref best-assign i) (svref cur i)))))
                       (let ((lb (placement-rem-lower-bound prob depth cur)))
                         (when (< (+ cost-so-far lb) best-cost)
                           (let* ((r (svref ord-vec depth))
                                  (prev-r (svref sym-prev r))
                                  (min-pos (if prev-r
                                               (or (position (svref cur prev-r) (svref cands r)) 0)
                                               0))
                                  (branch-cands nil))
                             (loop for fi in (svref cands r)
                                   for pos from 0
                                   when (and (>= pos min-pos)
                                             (placement-can-place-p prob r fi cur))
                                     do (push (cons fi (+ (svref ucost (+ (* r nf) fi))
                                                          (placement-inc-pair-cost prob r fi cur)))
                                              branch-cands))
                             (setq branch-cands (stable-sort (nreverse branch-cands) #'< :key #'cdr))
                             (dolist (bc branch-cands)
                               (let ((fi (car bc))
                                     (nc (+ cost-so-far (cdr bc))))
                                 (when (< nc best-cost)
                                   (setf (svref cur r) fi)
                                   (dfs (1+ depth) nc)
                                   (setf (svref cur r) -1))))))))))
          (setq exhausted (eq :past-budget
                              (with-effort (effort)
                                (dfs 0 0)
                                :done))))
        ;; 3. On budget exhaustion, polish incumbent greedily/locally and return cleanly
        (let ((method :exact)
              (total-steps nodes))
          (when exhausted
            (setq method :heuristic)
            (multiple-value-bind (polished psteps)
                (polish-placement-assign prob best-assign)
              (setq best-assign polished)
              (incf total-steps psteps)))
          (let ((fname-assign (make-array n)))
            (dotimes (i n)
              (let ((fi (svref best-assign i)))
                (setf (svref fname-assign i) (if (>= fi 0) (svref fvec fi) :spill))))
            (build-placement-result model profiles fname-assign pair-ops reserve-temps method total-steps))))))

  (defun evaluate-single-file-placement (model profiles primary-file &key pair-ops reserve-temps)
    "Evaluate the naive single-file regmap baseline: place as many guest registers as fit
     into PRIMARY-FILE (ordered by highest total use weight, honouring width limits), and
     spill any remaining guest registers."
    (let* ((n (length profiles))
           (pvec (coerce profiles 'vector))
           (cap (effective-file-capacity model primary-file reserve-temps))
           (fspec (host-file-spec model primary-file))
           (fw (if fspec (getf fspec :width) 0))
           (assign (make-array n :initial-element :spill))
           (order (sort (loop for i from 0 below n collect i)
                        #'>
                        :key (lambda (i)
                               (let ((tot 0))
                                 (dolist (u (getf (svref pvec i) :uses) tot)
                                   (incf tot (cdr u))))))))
      (dolist (i order)
        (let ((p (svref pvec i)))
          (when (<= (getf p :width) fw)
            (let ((used 0))
              (dotimes (j n)
                (when (and (eq (svref assign j) primary-file)
                           (profiles-interfere-p p (svref pvec j)))
                  (incf used)))
              (when (< used cap)
                (setf (svref assign i) primary-file))))))
      (build-placement-result model profiles assign pair-ops reserve-temps :single-file-baseline 1)))

  ;;; ============================================================================
  ;;; Part 2: Per-Instruction Register Classes & Zero-Cost Renaming (Gap 13)
  ;;; ============================================================================

  (defun make-regclass-model (&key name classes copy-costs (same-file-copy-cost 1)
                                   (spill-cost 6) (reload-cost 6))
    "Declarative per-instruction register class model:
       CLASSES             alist ((class-name . (phys-reg ...)) ...)
       COPY-COSTS          optional alist (((phys-or-class-a phys-or-class-b) . cost) ...)
                           or function (from-phys to-phys) -> cost
       SAME-FILE-COPY-COST default physical register-to-register move cost
       SPILL-COST          cost to spill a register to memory/context
       RELOAD-COST         cost to reload a spilled value back into a register"
    (list :name name
          :classes classes
          :copy-costs copy-costs
          :same-file-copy-cost same-file-copy-cost
          :spill-cost spill-cost
          :reload-cost reload-cost))

  (defun regclass-members (rc-model class-name)
    "Physical registers belonging to CLASS-NAME (a class keyword or an explicit list of regs)."
    (cond ((null class-name) nil)
          ((consp class-name) class-name)
          (t (or (cdr (assoc class-name (getf rc-model :classes)))
                 (error "regclass: unknown class ~S in model ~S" class-name (getf rc-model :name))))))

  (defun regclass-member-p (rc-model phys class-name)
    (and (member phys (regclass-members rc-model class-name) :test #'eq) t))

  (defun regclass-copy-cost (rc-model from-phys to-phys)
    (if (eq from-phys to-phys)
        0
        (let ((cc (getf rc-model :copy-costs)))
          (cond ((functionp cc) (funcall cc from-phys to-phys))
                ((consp cc)
                 (let ((e (assoc (list from-phys to-phys) cc :test #'equal)))
                   (if e (cdr e) (getf rc-model :same-file-copy-cost))))
                (t (getf rc-model :same-file-copy-cost))))))

  (defun make-rc-insn (&key op dst dsts writes-class srcs reads-class clobbers tied-src (cost 1))
    "Declarative instruction with per-operand and per-result register class constraints:
       OP           instruction mnemonic / op symbol
       DST / DSTS   virtual register(s) written (nil if none, symbol or list)
       WRITES-CLASS register class(es) for DST/DSTS
       SRCS         list of virtual registers read
       READS-CLASS  list of register classes matching SRCS
       CLOBBERS     optional list of physical registers clobbered by OP
       TIED-SRC     optional 0-based index into SRCS tied to first destination (two-address ISA)
       COST         base instruction cost"
    (let* ((dlist (cond (dsts dsts)
                        (dst (list dst))
                        (t nil)))
           (wlist (cond ((null dlist) nil)
                        ((and (consp writes-class) (= (length writes-class) (length dlist))
                              (not (member (car writes-class) '(nil))))
                         writes-class)
                        (t (list writes-class)))))
      (list :op op
            :dsts dlist
            :writes-class wlist
            :srcs srcs
            :reads-class reads-class
            :clobbers clobbers
            :tied-src tied-src
            :cost cost)))

  (defun compute-vreg-use-tables (insns live-out)
    "Compute per-vreg ordered use lists ((insn-idx . req-class) ...) and last-use index."
    (let ((n (length insns))
          (uses (make-hash-table :test 'eq))
          (last-use (make-hash-table :test 'eq))
          (defs (make-hash-table :test 'eq)))
      (let ((i 0))
        (dolist (ins insns)
          (loop for s in (getf ins :srcs)
                for rc in (getf ins :reads-class) do
                  (push (cons i rc) (gethash s uses))
                  (setf (gethash s last-use) i))
          (dolist (d (getf ins :dsts))
            (push i (gethash d defs)))
          (incf i)))
      ;; Live-out vregs stay live past the last instruction (index = n)
      (dolist (lo live-out)
        (let ((v (if (consp lo) (car lo) lo)))
          (setf (gethash v last-use) n)))
      (maphash (lambda (k v) (setf (gethash k uses) (nreverse v))) uses)
      (maphash (lambda (k v) (setf (gethash k defs) (nreverse v))) defs)
      (values uses last-use defs)))

  (defun next-use-after (vreg idx uses live-out n)
    "Earliest use index >= IDX of VREG (returns N if live-out, +RC-INF+ if dead)."
    (dolist (u (gethash vreg uses))
      (when (>= (car u) idx)
        (return-from next-use-after (car u))))
    (if (find vreg live-out :key (lambda (e) (if (consp e) (car e) e)))
        n
        +rc-inf+))

  (defun upcoming-target-regs (rc-model vreg def-idx req-class uses defs live-out)
    "Compute lookahead preferred subset of REQ-CLASS for VREG defined at DEF-IDX
     by intersecting with upcoming constrained reads (until VREG's next redefinition)
     and any constrained live-out home/class."
    (let* ((allowed (copy-list (regclass-members rc-model req-class)))
           (next-def (find-if (lambda (d) (> d def-idx)) (gethash vreg defs)))
           (limit (or next-def +rc-inf+)))
      ;; Intersect with upcoming reads of this definition while intersection stays non-empty
      (dolist (u (gethash vreg uses))
        (let ((ui (car u)) (ucls (cdr u)))
          (when (and (> ui def-idx) (<= ui limit))
            (let* ((umem (regclass-members rc-model ucls))
                   (inter (remove-if-not (lambda (r) (member r umem :test #'eq)) allowed)))
              (when inter (setq allowed inter))))))
      ;; If this definition reaches block exit, intersect with live-out target if possible
      (when (null next-def)
        (let ((lo (find vreg live-out :key (lambda (e) (if (consp e) (car e) e)))))
          (when (and (consp lo) (cdr lo) (not (member (cdr lo) '(t :any))))
            (let* ((target (cdr lo))
                   (tmem (if (assoc target (getf rc-model :classes))
                             (regclass-members rc-model target)
                             (list target)))
                   (inter (remove-if-not (lambda (r) (member r tmem :test #'eq)) allowed)))
              (when inter (setq allowed inter))))))
      allowed))

  (defun allocate-regclasses (rc-model insns &key live-in live-out (rename-p t))
    "Linear-interval per-instruction register-class allocator (Gap 13).
     LIVE-IN:  alist ((vreg . phys-reg) ...) of registers live on block entry.
     LIVE-OUT: alist ((vreg . target) ...) where TARGET is :any/t (keep renamed),
               a class keyword, or a required exit physical register.
     RENAME-P: when T, enables zero-cost renaming and lookahead class targeting;
               when NIL, enforces fixed-home allocation (baseline for comparison)."
    (let* ((n (length insns))
           (vloc (make-hash-table :test 'eq))       ; vreg -> phys-reg or :spilled
           (pocc (make-hash-table :test 'eq))       ; phys-reg -> vreg or nil
           (homes (make-hash-table :test 'eq))      ; vreg -> fixed home phys-reg (for rename-p = nil)
           (schedule nil)
           (copies 0) (copy-cost 0)
           (spills 0) (spill-cost 0)
           (reloads 0) (reload-cost 0)
           (renames 0))
      (multiple-value-bind (uses last-use defs) (compute-vreg-use-tables insns live-out)
        ;; Initialize live-in locations
        (dolist (li live-in)
          (let ((v (car li)) (p (cdr li)))
            (setf (gethash v vloc) p)
            (setf (gethash p pocc) v)
            (setf (gethash v homes) p)))
        (dolist (lo live-out)
          (when (and (consp lo) (cdr lo) (not (member (cdr lo) '(t :any)))
                     (not (assoc (cdr lo) (getf rc-model :classes)))
                     (not (gethash (car lo) homes)))
            (setf (gethash (car lo) homes) (cdr lo))))
        (labels
            ((free-reg (p)
               (let ((old (gethash p pocc)))
                 (when old
                   (when (eq (gethash old vloc) p)
                     (remhash old vloc))
                   (remhash p pocc))))
             (bind-reg (v p)
               (let ((old-p (gethash v vloc)))
                 (when (and old-p (not (eq old-p :spilled)) (eq (gethash old-p pocc) v))
                   (remhash old-p pocc)))
               (setf (gethash v vloc) p
                     (gethash p pocc) v))
             (all-model-regs ()
               (let ((all nil))
                 (dolist (e (getf rc-model :classes) (nreverse all))
                   (dolist (r (cdr e))
                     (pushnew r all :test #'eq)))))
             (vreg-live-after-p (v idx)
               (> (gethash v last-use -1) idx))
             (evict-one (candidates pinned-regs idx)
               "Free one physical register from CANDIDATES not in PINNED-REGS:
                prefer relocating a live occupant to another free register (copy) if available,
                otherwise spill the occupant with the furthest next use."
               (let ((victim-p nil) (victim-v nil) (farthest -1))
                 (dolist (p candidates)
                   (unless (member p pinned-regs :test #'eq)
                     (let ((occ (gethash p pocc)))
                       (when occ
                         (let ((nu (next-use-after occ idx uses live-out n)))
                           (when (> nu farthest)
                             (setq farthest nu victim-p p victim-v occ)))))))
                 (unless victim-p
                   (error "allocate-regclasses: no evictable register in ~S (pinned ~S) at insn ~D"
                          candidates pinned-regs idx))
                 ;; Try to relocate victim-v to a free register in any class it can use before spilling
                 (let ((alt (find-if (lambda (r)
                                       (and (not (gethash r pocc))
                                            (not (member r pinned-regs :test #'eq))
                                            (not (member r candidates :test #'eq))))
                                     (all-model-regs))))
                   (if (and rename-p alt)
                       (let ((cc (regclass-copy-cost rc-model victim-p alt)))
                         (incf copies)
                         (incf copy-cost cc)
                         (push (list :copy :vreg victim-v :from victim-p :to alt :cost cc :reason :evict-move)
                               schedule)
                         (bind-reg victim-v alt)
                         victim-p)
                       (let ((sc (getf rc-model :spill-cost)))
                         (incf spills)
                         (incf spill-cost sc)
                         (push (list :spill :vreg victim-v :from victim-p :cost sc) schedule)
                         (remhash victim-p pocc)
                         (setf (gethash victim-v vloc) :spilled)
                         victim-p)))))
             (pick-reg (preferred fallback pinned-regs idx)
               "Pick a free register from PREFERRED, else FALLBACK; if all occupied, evict one."
               (or (find-if (lambda (r) (and (not (gethash r pocc))
                                             (not (member r pinned-regs :test #'eq))))
                            preferred)
                   (find-if (lambda (r) (and (not (gethash r pocc))
                                             (not (member r pinned-regs :test #'eq))))
                            fallback)
                   (evict-one fallback pinned-regs idx))))
          ;; Main linear pass over instructions
          (let ((idx 0))
            (dolist (ins insns)
              (let* ((op (getf ins :op))
                     (srcs (getf ins :srcs))
                     (rclasses (getf ins :reads-class))
                     (dsts (getf ins :dsts))
                     (wclasses (getf ins :writes-class))
                     (clobbers (getf ins :clobbers))
                     (tied-src (getf ins :tied-src))
                     (src-phys nil)
                     (pinned-srcs nil)
                     (temp-src-regs nil))
                ;; Step 1: Satisfy every source operand's :reads-class
                ;; Pre-pin physical regs of sources already satisfied so sibling copies don't clobber them
                (loop for s in srcs for rc in rclasses do
                  (let ((cur (gethash s vloc)))
                    (when (and cur (not (eq cur :spilled)) (regclass-member-p rc-model cur rc))
                      (pushnew cur pinned-srcs :test #'eq))))
                (loop for s in srcs for rc in rclasses do
                  (let ((cur (gethash s vloc))
                        (allowed (regclass-members rc-model rc)))
                    (cond
                      ((and cur (not (eq cur :spilled)) (member cur allowed :test #'eq))
                       (push (cons s cur) src-phys)
                       (pushnew cur pinned-srcs :test #'eq))
                      ((or (null cur) (eq cur :spilled))
                       ;; Reload from spill/context into an allowed register
                       (let* ((p (pick-reg allowed allowed pinned-srcs idx))
                              (rlc (getf rc-model :reload-cost)))
                         (incf reloads)
                         (incf reload-cost rlc)
                         (push (list :reload :vreg s :to p :cost rlc) schedule)
                         (bind-reg s p)
                         (push (cons s p) src-phys)
                         (pushnew p pinned-srcs :test #'eq)))
                      (t
                       ;; Currently in physical reg CUR outside ALLOWED: emit copy!
                       (let* ((p (pick-reg allowed allowed pinned-srcs idx))
                              (cc (regclass-copy-cost rc-model cur p)))
                         (incf copies)
                         (incf copy-cost cc)
                         (push (list :copy :vreg s :from cur :to p :cost cc :reason :class-read)
                               schedule)
                         (if rename-p
                             ;; Zero-cost rename s -> p (freeing cur unless another operand needs it)
                             (progn
                               (bind-reg s p)
                               (push (cons s p) src-phys)
                               (pushnew p pinned-srcs :test #'eq))
                             ;; Fixed-home mode: keep s in its home cur; p is a transient copy
                             (progn
                               (push p temp-src-regs)
                               (push (cons s p) src-phys)
                               (pushnew p pinned-srcs :test #'eq))))))))
                (setq src-phys (nreverse src-phys))
                ;; Step 2: Handle two-address :tied-src preservation if tied source is still live after IDX
                (let ((tied-phys nil))
                  (when (and tied-src (< tied-src (length src-phys)) dsts)
                    (let* ((tp (nth tied-src src-phys))
                           (tv (car tp))
                           (tr (cdr tp))
                           (dst0 (first dsts))
                           (w0 (first wclasses)))
                      (cond
                        ;; If tied-src is not in writes-class, copy it into writes-class first
                        ((not (regclass-member-p rc-model tr w0))
                         (let* ((wmem (regclass-members rc-model w0))
                                (p (pick-reg wmem wmem pinned-srcs idx))
                                (cc (regclass-copy-cost rc-model tr p)))
                           (incf copies)
                           (incf copy-cost cc)
                           (push (list :copy :vreg tv :from tr :to p :cost cc :reason :tied-class)
                                 schedule)
                           (setf (cdr (nth tied-src src-phys)) p)
                           (setq tied-phys p)
                           (pushnew p pinned-srcs :test #'eq)))
                        ;; If tied-src is still live after IDX and not overwritten by same vreg, preserve it
                        ((and (not (eq tv dst0)) (vreg-live-after-p tv idx))
                         (let* ((wmem (regclass-members rc-model w0))
                                (p (pick-reg wmem wmem pinned-srcs idx))
                                (cc (regclass-copy-cost rc-model tr p)))
                           (incf copies)
                           (incf copy-cost cc)
                           (push (list :copy :vreg tv :from tr :to p :cost cc :reason :tied-preserve)
                                 schedule)
                           (setf (cdr (nth tied-src src-phys)) p)
                           (setq tied-phys p)
                           (pushnew p pinned-srcs :test #'eq)))
                        (t
                         (setq tied-phys tr)))))
                  ;; Step 3: Free source vregs that die at this instruction (their regs can hold dsts!)
                  (dolist (s srcs)
                    (unless (vreg-live-after-p s idx)
                      (let ((cur (gethash s vloc)))
                        (when (and cur (not (eq cur :spilled)))
                          (free-reg cur)))))
                  ;; Step 4: Protect live values sitting in physical registers clobbered by OP
                  (dolist (cp clobbers)
                    (let ((occ (gethash cp pocc)))
                      (when (and occ (not (member occ dsts :test #'eq)) (vreg-live-after-p occ idx))
                        (let ((alt (find-if (lambda (r)
                                              (and (not (gethash r pocc))
                                                   (not (member r clobbers :test #'eq))
                                                   (not (member r pinned-srcs :test #'eq))))
                                            (all-model-regs))))
                          (if alt
                              (let ((cc (regclass-copy-cost rc-model cp alt)))
                                (incf copies)
                                (incf copy-cost cc)
                                (push (list :copy :vreg occ :from cp :to alt :cost cc :reason :clobber-save)
                                      schedule)
                                (bind-reg occ alt))
                              (let ((sc (getf rc-model :spill-cost)))
                                (incf spills)
                                (incf spill-cost sc)
                                (push (list :spill :vreg occ :from cp :cost sc) schedule)
                                (remhash cp pocc)
                                (setf (gethash occ vloc) :spilled)))))))
                  ;; Step 5: Allocate destinations with zero-cost renaming + lookahead targeting
                  (let ((dst-phys nil)
                        (pinned-dsts nil)
                        (post-home-copies nil))
                    (loop for d in dsts
                          for wc in wclasses
                          for dpos from 0 do
                            (let* ((allowed (regclass-members rc-model wc))
                                   (old-loc (gethash d vloc))
                                   (home (gethash d homes))
                                   (chosen nil))
                              ;; Release old location of d (d is being redefined)
                              (when (and old-loc (not (eq old-loc :spilled)) (eq (gethash old-loc pocc) d))
                                (remhash old-loc pocc))
                              (cond
                                ((and (= dpos 0) tied-phys)
                                 (setq chosen tied-phys))
                                (rename-p
                                 ;; Zero-cost renaming with lookahead class intersection!
                                 (let* ((pref (upcoming-target-regs rc-model d idx wc uses defs live-out))
                                        ;; Prefer keeping old-loc if it's already in pref and free
                                        (ordered-pref (if (and old-loc (member old-loc pref :test #'eq))
                                                          (cons old-loc (remove old-loc pref :test #'eq))
                                                          pref)))
                                   (setq chosen (pick-reg ordered-pref allowed pinned-dsts idx))
                                   (when (and old-loc (not (eq old-loc :spilled)) (not (eq old-loc chosen)))
                                     (incf renames)
                                     (push (list :rename :vreg d :from old-loc :to chosen :cost 0 :reason :class-def)
                                           schedule))))
                                (t
                                 ;; Fixed-home baseline: if home is in allowed, use home; else temp + copy back!
                                 (if (and home (member home allowed :test #'eq)
                                          (not (member home pinned-dsts :test #'eq))
                                          (or (null (gethash home pocc)) (eq (gethash home pocc) d)))
                                     (setq chosen home)
                                     (progn
                                       (setq chosen (pick-reg allowed allowed pinned-dsts idx))
                                       (when (and home (not (eq home chosen)))
                                         (push (list d chosen home) post-home-copies))))))
                              (push (cons d chosen) dst-phys)
                              (pushnew chosen pinned-dsts :test #'eq)
                              (unless (and (not rename-p) home (not (eq home chosen)))
                                (bind-reg d chosen))
                              (when (and (not rename-p) (null home))
                                (setf (gethash d homes) chosen))))
                    (setq dst-phys (nreverse dst-phys))
                    ;; Emit the instruction itself
                    (push (list :insn :index idx :op op :dsts dst-phys :srcs src-phys :cost (getf ins :cost))
                          schedule)
                    ;; Fixed-home mode: emit mandatory copies back to fixed home registers
                    (dolist (hc (nreverse post-home-copies))
                      (destructuring-bind (dv from-p to-home) hc
                        (let ((cc (regclass-copy-cost rc-model from-p to-home)))
                          (incf copies)
                          (incf copy-cost cc)
                          (push (list :copy :vreg dv :from from-p :to to-home :cost cc :reason :fixed-home)
                                schedule)
                          (bind-reg dv to-home))))
                    ;; Free dead definitions immediately
                    (dolist (dp dst-phys)
                      (unless (vreg-live-after-p (car dp) idx)
                        (let ((cur (gethash (car dp) vloc)))
                          (when (and cur (not (eq cur :spilled)))
                            (free-reg cur))))))))
              (incf idx))))
        ;; Step 6: Reconcile any constrained live-out exit homes/classes
        (dolist (lo live-out)
          (when (and (consp lo) (cdr lo) (not (member (cdr lo) '(t :any))))
            (let* ((v (car lo))
                   (target (cdr lo))
                   (cur (gethash v vloc))
                   (is-cls (and (assoc target (getf rc-model :classes)) t))
                   (tmem (if is-cls (regclass-members rc-model target) (list target))))
              (cond
                ((or (null cur) (eq cur :spilled))
                 (let* ((p (first tmem))
                        (rlc (getf rc-model :reload-cost)))
                   (incf reloads)
                   (incf reload-cost rlc)
                   (push (list :reload :vreg v :to p :cost rlc) schedule)
                   (bind-reg v p)))
                ((not (member cur tmem :test #'eq))
                 (let* ((p (or (find-if (lambda (r) (null (gethash r pocc))) tmem) (first tmem)))
                        (cc (regclass-copy-cost rc-model cur p)))
                   (incf copies)
                   (incf copy-cost cc)
                   (push (list :copy :vreg v :from cur :to p :cost cc :reason :exit-reconcile)
                         schedule)
                   (bind-reg v p)))))))
        (let ((final-map nil))
          (maphash (lambda (v p) (push (cons v p) final-map)) vloc)
          (setq final-map (sort final-map #'string< :key (lambda (e) (symbol-name (car e)))))
          (list :rename-p rename-p
                :schedule (nreverse schedule)
                :copies copies
                :copy-cost copy-cost
                :spills spills
                :spill-cost spill-cost
                :reloads reloads
                :reload-cost reload-cost
                :renames renames
                :total-overhead (+ copy-cost spill-cost reload-cost)
                :final-map final-map)))))

  (defun verify-regclass-allocation (rc-model insns alloc &key live-in live-out)
    "Independently simulate ALLOC's emitted schedule on symbolic value tokens and verify:
       1. Every instruction reads each source from a physical register holding that vreg's
          exact current value AND belonging to the instruction's :reads-class.
       2. Every instruction writes each destination to a physical register belonging to its
          :writes-class (and matching :tied-src when specified).
       3. Every live-out vreg holds its final value in a register satisfying LIVE-OUT.
     Returns (values t :ok) or (values nil diagnostic-string)."
    (let ((phys-val (make-hash-table :test 'eq))    ; phys-reg -> (vreg . version)
          (vreg-ver (make-hash-table :test 'eq))    ; vreg -> current version integer
          (spill-val (make-hash-table :test 'eq))   ; vreg -> spilled version integer
          (ins-vec (coerce insns 'vector))
          (next-ins 0))
      ;; Initialize live-in values (version 0)
      (dolist (li live-in)
        (setf (gethash (car li) vreg-ver) 0)
        (setf (gethash (cdr li) phys-val) (cons (car li) 0)))
      (dolist (ev (getf alloc :schedule))
        (case (car ev)
          (:rename nil) ; compile-time metadata only (0 instructions emitted)
          (:copy
           (let* ((v (getf (cdr ev) :vreg))
                  (from (getf (cdr ev) :from))
                  (to (getf (cdr ev) :to))
                  (held (gethash from phys-val))
                  (want (gethash v vreg-ver)))
             (unless (and held (eq (car held) v) (eql (cdr held) want))
               (return-from verify-regclass-allocation
                 (values nil (format nil "copy of ~S from ~S: reg holds ~S, expected (~S . ~S)"
                                     v from held v want))))
             (setf (gethash to phys-val) held)))
          (:spill
           (let* ((v (getf (cdr ev) :vreg))
                  (from (getf (cdr ev) :from))
                  (held (gethash from phys-val))
                  (want (gethash v vreg-ver)))
             (unless (and held (eq (car held) v) (eql (cdr held) want))
               (return-from verify-regclass-allocation
                 (values nil (format nil "spill of ~S from ~S: reg holds ~S, expected (~S . ~S)"
                                     v from held v want))))
             (setf (gethash v spill-val) want)))
          (:reload
           (let* ((v (getf (cdr ev) :vreg))
                  (to (getf (cdr ev) :to))
                  (sver (gethash v spill-val))
                  (want (gethash v vreg-ver)))
             (cond
               ;; Reload of a previously spilled value
               ((and (not (null want)) (eql sver want))
                (setf (gethash to phys-val) (cons v want)))
               ;; Initial load of an undeclared live-in value from guest context
               ((null want)
                (setf (gethash v vreg-ver) 0)
                (setf (gethash to phys-val) (cons v 0)))
               (t
                (return-from verify-regclass-allocation
                  (values nil (format nil "reload of ~S into ~S: spilled ver ~S /= current ver ~S"
                                      v to sver want)))))))
          (:insn
           (let* ((idx (getf (cdr ev) :index))
                  (spec (svref ins-vec idx))
                  (src-pairs (getf (cdr ev) :srcs))
                  (dst-pairs (getf (cdr ev) :dsts))
                  (tied (getf spec :tied-src)))
             (unless (= idx next-ins)
               (return-from verify-regclass-allocation
                 (values nil (format nil "out-of-order instruction ~D (expected ~D)" idx next-ins))))
             (incf next-ins)
             ;; Check every source operand's value and register class
             (loop for sp in src-pairs
                   for want-v in (getf spec :srcs)
                   for rcls in (getf spec :reads-class) do
                     (let ((v (car sp)) (p (cdr sp)))
                       (unless (eq v want-v)
                         (return-from verify-regclass-allocation
                           (values nil (format nil "insn ~D: src vreg ~S /= ~S" idx v want-v))))
                       (unless (regclass-member-p rc-model p rcls)
                         (return-from verify-regclass-allocation
                           (values nil (format nil "insn ~D (~S): src ~S in ~S violates class ~S"
                                               idx (getf spec :op) v p rcls))))
                       (let ((held (gethash p phys-val))
                             (want-ver (gethash v vreg-ver)))
                         (unless (and held (eq (car held) v) (eql (cdr held) want-ver))
                           (return-from verify-regclass-allocation
                             (values nil (format nil "insn ~D (~S): src ~S in ~S holds ~S, expected (~S . ~S)"
                                                 idx (getf spec :op) v p held v want-ver)))))))
             ;; Check tied-src constraint
             (when (and tied dst-pairs)
               (let ((tp (cdr (nth tied src-pairs)))
                     (dp (cdr (first dst-pairs))))
                 (unless (eq tp dp)
                   (return-from verify-regclass-allocation
                     (values nil (format nil "insn ~D (~S): tied-src ~S /= dst ~S"
                                         idx (getf spec :op) tp dp))))))
             ;; Apply clobbers
             (dolist (cp (getf spec :clobbers))
               (remhash cp phys-val))
             ;; Check every destination's register class and update versions
             (loop for dp in dst-pairs
                   for want-d in (getf spec :dsts)
                   for wcls in (getf spec :writes-class) do
                     (let ((v (car dp)) (p (cdr dp)))
                       (unless (eq v want-d)
                         (return-from verify-regclass-allocation
                           (values nil (format nil "insn ~D: dst vreg ~S /= ~S" idx v want-d))))
                       (unless (regclass-member-p rc-model p wcls)
                         (return-from verify-regclass-allocation
                           (values nil (format nil "insn ~D (~S): dst ~S in ~S violates class ~S"
                                               idx (getf spec :op) v p wcls))))
                       (let ((nv (1+ (gethash v vreg-ver 0))))
                         (setf (gethash v vreg-ver) nv)
                         (setf (gethash p phys-val) (cons v nv)))))))))
      (unless (= next-ins (length insns))
        (return-from verify-regclass-allocation
          (values nil (format nil "only ~D of ~D instructions emitted" next-ins (length insns)))))
      ;; Verify every live-out value is present and satisfies its exit target
      (dolist (lo live-out)
        (let* ((v (if (consp lo) (car lo) lo))
               (target (if (consp lo) (cdr lo) :any))
               (want-ver (gethash v vreg-ver))
               (found-p nil))
          (maphash (lambda (p held)
                     (when (and held (eq (car held) v) (eql (cdr held) want-ver))
                       (when (or (member target '(t :any nil))
                                 (if (assoc target (getf rc-model :classes))
                                     (regclass-member-p rc-model p target)
                                     (eq p target)))
                         (setq found-p p))))
                   phys-val)
          (unless found-p
            (return-from verify-regclass-allocation
              (values nil (format nil "live-out ~S (ver ~S) missing from target ~S" v want-ver target))))))
      (values t :ok))))
