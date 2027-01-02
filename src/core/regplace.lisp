;;;; regplace.lisp - arch-neutral multi-file register placement, regclass allocation,
;;;;                 and DEFREGS/DEFABI/DEFINSN constraint derivation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative register-file specifications, cross-file move matrices, unary role
;;;; and barrier/clobber costs, binary pair costs, shared-unit lane-0 write
;;;; preservation costs, branch-and-bound + 1/2-opt placement search, per-instruction
;;;; register-class allocation with zero-cost renaming, and DEFREGS/DEFABI/DEFINSN
;;;; operand-constraint derivation.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+rc-inf+ *rc-write-roles*
            rc-same-name-p make-regfile-spec
            host-file-spec host-file-usable-regs host-file-capacity
            compute-move-matrix make-host-file-model
            host-move-cost native-role-cost role-write-p host-role-cost host-pair-cost
            make-guest-reg-profile profile-unary-cost profile-write-weight
            profile-compatible-files profiles-interfere-p effective-file-capacity
            active-pair-ops unit-share-tier-cost shared-write-cost-of
            choose-preferred-home choose-paired-home build-placement-result
            evaluate-single-file-placement
            ;; arch-neutral DEFREGS/DEFABI/DEFINSN derivation & multi-file placement solver
            regfile-reg-keywords abi-reserved-keywords abi-reserved-indices
            insn-fixed-gpr-indices insn-gpr-operand-constraints
            solve-register-placement-search
            ;; per-instruction register classes & zero-cost renaming
            make-regclass-model derive-abi-regclass-model derive-host-fixed-regs
            derive-regclass-model make-rc-insn derive-rc-insn
            regclass-members regclass-member-p regclass-copy-cost
            allocate-regclasses verify-regclass-allocation
            ;; lowered-C static-subset table-driven placement chooser
            +rp-max-regs+ +rp-max-files+ +rp-max-roles+ +rp-max-proles+ +rp-max-pairs+ +rp-max-tiers+
            *rp-nfiles* *rp-nroles* *rp-nproles* *rp-ntiers* *rp-share-units*
            *rp-fcap* *rp-role-cost* *rp-pair-cost* *rp-is-l0* *rp-tier-fu* *rp-tier-lpu* *rp-tier-cost*
            *rp-nregs* *rp-npairs* *rp-cap* *rp-uses* *rp-writes*
            *rp-pair-role* *rp-pair-a* *rp-pair-b* *rp-pair-w*
            *rp-assign* *rp-used*
            rp-rt-reset-block rp-rt-precompute rp-rt-shared-cost rp-rt-total-cost rp-rt-choose
            rp-compile-model rp-run-rt-chooser define-regplace-rt-table
            ;; lowered-C static-subset block/loop execution weight collector
            +rp-wt-max-scale+ +rp-wt-max-count+
            *rp-wt-nregs* *rp-wt-npairs* *rp-wt-scale*
            *rp-wt-reads* *rp-wt-writes* *rp-wt-calls* *rp-wt-uclobs* *rp-wt-first* *rp-wt-dirty*
            *rp-wt-pair-role* *rp-wt-pair-a* *rp-wt-pair-b* *rp-wt-pair-w*
            rp-wt-loop-scale rp-wt-add-sat rp-wt-begin
            rp-wt-read rp-wt-write rp-wt-call rp-wt-upper-clobber rp-wt-fusion
            rp-wt-emit-to-chooser rp-wt-to-profiles)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defconstant +rc-inf+ 1000000000)

  (defparameter *rc-write-roles*
    '(:load-dst :inc :alu-write :logic-write :shift-write :const-small
      :fp-write :vec-write :vec-evex-write :flag-write)
    "operation roles that write back to the guest register (requiring a return cross-file move if executed in another file)")

  (defun rc-same-name-p (a b)
    (and (symbolp a) (symbolp b) (string= (symbol-name a) (symbol-name b))))

  (defun make-regfile-spec (&key name width regs reserved zero roles subclasses default-role-cost)
    "Declarative descriptor of one host register file:
       NAME              file keyword/symbol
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
                                    pair-costs classes home-groups spill-roles unit-shares fusions)
    "Declarative multi-file host description for register placement."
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
            :unit-shares unit-shares
            :fusions fusions)))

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
                     (values (1+ spill) t nil))))))
        (t
         (let* ((fspec (host-file-spec model file-name))
                (nc (and fspec (native-role-cost fspec role))))
           (if nc
               (values nc nil file-name)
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

  (defun profile-write-weight (prof)
    "Sum of weights of write roles in PROF's :uses."
    (let ((tot 0))
      (dolist (u (getf prof :uses) tot)
        (when (role-write-p (car u))
          (incf tot (cdr u))))))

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

  (defun unit-share-tier-cost (tiers f0 tier-idx)
    "Lane-0 write preserve cost for file F0 at TIER-IDX (-1 for unshared -> 0)."
    (if (< tier-idx 0)
        0
        (or (cdr (assoc f0 (third (nth tier-idx tiers)) :test #'eq)) 0)))

  (defun shared-write-cost-of (model pvec assign-vec pair-ops)
    "Total lane-0 write preservation cost for ASSIGN-VEC (index -> file name) under MODEL's
     :UNIT-SHARES pools. A lane-0 resident whose wider family unit also holds a live upper-lane
     resident (either forced by PAIR-OPS or by unit pigeonhole at any live point) pays once per
     write at the cost of the widest occupied upper-lane tier sharing its unit."
    (let ((pools (getf model :unit-shares)))
      (unless pools (return-from shared-write-cost-of 0))
      (let* ((n (length pvec))
             (write-w (make-array n :initial-element 0))
             (name-to-idx (make-hash-table :test 'eq))
             (starts nil)
             (total 0))
        (dotimes (i n)
          (let ((p (svref pvec i)))
            (setf (svref write-w i) (profile-write-weight p))
            (setf (gethash (getf p :name) name-to-idx) i)
            (when (and (getf p :live-start) (getf p :live-end))
              (pushnew (getf p :live-start) starts))))
        (let ((times (if starts (sort starts #'<) (list nil))))
          (dolist (pool pools total)
            (let* ((l0-files (getf pool :lane0))
                   (units (getf pool :units))
                   (tiers (getf pool :tiers))
                   (nt (length tiers))
                   (tier-of (make-array n :initial-element -1)))
              ;; 1. Explicit shared-unit pairing from pair-ops
              (dolist (po pair-ops)
                (let ((i1 (gethash (second po) name-to-idx))
                      (i2 (gethash (third po) name-to-idx)))
                  (when (and i1 i2 (/= i1 i2))
                    (let ((f1 (svref assign-vec i1))
                          (f2 (svref assign-vec i2)))
                      (when (member f1 l0-files :test #'eq)
                        (loop for tr in tiers for ti from 0
                              when (eq f2 (first tr))
                                do (when (> ti (svref tier-of i1))
                                     (setf (svref tier-of i1) ti))))
                      (when (member f2 l0-files :test #'eq)
                        (loop for tr in tiers for ti from 0
                              when (eq f1 (first tr))
                                do (when (> ti (svref tier-of i2))
                                     (setf (svref tier-of i2) ti))))))))
              ;; 2. Pigeonhole unit sharing across each live point (highest tier first)
              (dolist (tm times)
                (let ((l0-live nil)
                      (live-all nil))
                  (dotimes (i n)
                    (let ((p (svref pvec i)))
                      (when (or (null tm) (null (getf p :live-start)) (null (getf p :live-end))
                                (<= (getf p :live-start) tm (getf p :live-end)))
                        (push i live-all)
                        (when (member (svref assign-vec i) l0-files :test #'eq)
                          (push i l0-live)))))
                  (loop for ti from (1- nt) downto 0
                        for tr = (nth ti tiers)
                        for fu = (first tr)
                        for lpu = (second tr)
                        for hi-cnt = (count-if (lambda (i) (eq (svref assign-vec i) fu)) live-all)
                        for hi-units = (if (> hi-cnt 0) (ceiling hi-cnt lpu) 0)
                        for need = (- (+ (length l0-live) hi-units) units)
                        when (> need 0) do
                          (let ((have (count-if (lambda (i) (>= (svref tier-of i) ti)) l0-live)))
                            (when (> need have)
                              (let* ((cands (remove-if (lambda (i) (>= (svref tier-of i) ti)) l0-live))
                                     (sorted (sort (copy-list cands) #'<
                                                   :key (lambda (i)
                                                          (let ((f0 (svref assign-vec i)))
                                                            (* (svref write-w i)
                                                               (- (unit-share-tier-cost tiers f0 ti)
                                                                  (unit-share-tier-cost tiers f0 (svref tier-of i)))))))))
                                (loop for i in sorted repeat (- need have)
                                      do (setf (svref tier-of i) ti))))))))
              ;; 3. Accumulate lane-0 write preserve cost once per resident
              (dotimes (i n)
                (let ((ti (svref tier-of i)))
                  (when (>= ti 0)
                    (incf total (* (svref write-w i)
                                   (unit-share-tier-cost tiers (svref assign-vec i) ti))))))))))))

  (defun choose-preferred-home (model file-name prof used-homes)
    "Select the best concrete physical home register in FILE-NAME for guest register PROF,
     honouring declared subclass affinities."
    (when (eq file-name :spill)
      (return-from choose-preferred-home :spill))
    (let* ((fspec (host-file-spec model file-name))
           (usable (getf fspec :usable))
           (subs (getf fspec :subclasses))
           (avail (remove-if (lambda (r) (member r used-homes :test #'eq)) usable))
           (hrole (getf prof :home-role)))
      (unless avail (return-from choose-preferred-home nil))
      (when hrole
        (let ((sregs (cdr (assoc hrole subs))))
          (dolist (r sregs)
            (when (member r avail :test #'eq)
              (return-from choose-preferred-home r)))))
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

  (defun build-placement-result (model profiles assign-vec pair-ops reserve-temps method nodes)
    "Package solved assignment vector ASSIGN-VEC (index -> file-name) into a rich report."
    (let* ((pair-ops (active-pair-ops model pair-ops))
           (home-groups (getf model :home-groups))
           (n (length profiles))
           (pvec (coerce profiles 'vector))
           (unary-tot 0)
           (pair-tot 0)
           (cross-moves 0)
           (spills 0)
           (used-by-file (make-hash-table :test 'eq))
           (count-by-file (make-hash-table :test 'eq))
           (assignments nil)
           (name-to-idx (make-hash-table :test 'eq)))
      (dotimes (i n)
        (setf (gethash (getf (svref pvec i) :name) name-to-idx) i))
      (let ((order (loop for i from 0 below n collect i))
            (reg-pair-adj (make-array n :initial-element nil))
            (pair-weight (make-array n :initial-element 0))
            (home-group (and pair-ops home-groups (make-hash-table :test 'eq)))
            (group-free (and pair-ops home-groups (make-hash-table :test 'equal))))
        (when (and pair-ops home-groups)
          (dolist (po pair-ops)
            (let ((i1 (gethash (second po) name-to-idx))
                  (i2 (gethash (third po) name-to-idx))
                  (w (fourth po)))
              (when (and i1 i2 (/= i1 i2))
                (push (cons i2 w) (svref reg-pair-adj i1))
                (push (cons i1 w) (svref reg-pair-adj i2))
                (incf (svref pair-weight i1) w)
                (incf (svref pair-weight i2) w))))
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
                                                   (if (getf p :home-role) 1000 0))))
                                    (dolist (u (getf p :uses) score)
                                      (when (assoc (car u) subs)
                                        (incf score (cdr u))))))))
        (let ((homes (make-array n :initial-element nil)))
          (dolist (i order)
            (let* ((p (svref pvec i))
                   (fn (svref assign-vec i))
                   (h (if (and home-group (svref reg-pair-adj i))
                          (choose-paired-home model fn p (gethash fn used-by-file)
                                              (svref reg-pair-adj i) homes assign-vec home-group group-free)
                          (choose-preferred-home model fn p (gethash fn used-by-file)))))
              (setf (svref homes i) h)
              (when (and h (not (eq fn :spill)))
                (push h (gethash fn used-by-file))
                (when home-group
                  (let ((gi (gethash h home-group)))
                    (when gi (decf (gethash (cons gi fn) group-free 0))))))))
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
      (dolist (po pair-ops)
        (destructuring-bind (op-role r1 r2 &optional (w 1)) po
          (let ((i1 (gethash r1 name-to-idx))
                (i2 (gethash r2 name-to-idx)))
            (when (and i1 i2)
              (incf pair-tot (* w (host-pair-cost model op-role
                                                  (svref assign-vec i1)
                                                  (svref assign-vec i2))))))))
      (let ((shared-tot (shared-write-cost-of model pvec assign-vec pair-ops))
            (usage (mapcar (lambda (f)
                             (let ((fn (getf f :name)))
                               (list fn
                                     (gethash fn count-by-file 0)
                                     (effective-file-capacity model fn reserve-temps))))
                           (getf model :files))))
        (list :method method
              :total-cost (+ unary-tot pair-tot shared-tot)
              :unary-cost unary-tot
              :pair-cost pair-tot
              :shared-write-cost shared-tot
              :cross-moves cross-moves
              :spills spills
              :assignments (nreverse assignments)
              :file-usage usage
              :nodes-explored nodes))))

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
  ;;; Arch-Neutral DEFREGS / DEFABI / DEFINSN Derivation Helpers
  ;;; ============================================================================

  (defun regfile-reg-keywords (rf &optional prefix abi)
    "Derive the ordered list of physical register keywords for DEFREGS file RF.
     Uses explicit PREFIX when given, else RF's declared :NAMES when matching RF-COUNT,
     else ABI's GPR names for a :GPR file, else RF's name as prefix."
    (let ((cnt (rf-count rf)))
      (cond
        ((and (null prefix) cnt (rf-names rf) (= (length (rf-names rf)) cnt))
         (mapcar (lambda (s) (intern (symbol-name s) :keyword)) (rf-names rf)))
        ((and (null prefix) abi (eq (rf-role rf) :gpr) (abi abi :isa))
         (mapcar (lambda (s) (intern (string-upcase s) :keyword))
                 (abi-isa-names (abi abi :isa) :gprs)))
        (cnt
         (let ((pfx (or prefix (symbol-name (rf-name rf)))))
           (loop for i from 0 below cnt
                 collect (intern (format nil "~A~D" pfx i) :keyword))))
        (t
         (list (intern (or prefix (symbol-name (rf-name rf))) :keyword))))))

  (defun abi-reserved-names (abi &optional own)
    "Derive reserved GPR name strings from DEFABI (fixed registers, link register, and OWN)."
    (let* ((fixed (abi-fixed-regs abi))
           (link (and (stringp (abi abi :link)) (list (abi abi :link))))
           (extra (loop for r in own
                        for resolved = (if (keywordp r) (abi abi r) r)
                        when resolved collect (string resolved))))
      (remove-duplicates (append fixed link extra) :test #'string-equal :from-end t)))

  (defun abi-reserved-keywords (abi &optional own)
    "Derive reserved GPR keywords from DEFABI (fixed registers, link register, and OWN)."
    (mapcar (lambda (s) (intern (string-upcase s) :keyword))
            (abi-reserved-names abi own)))

  (defun abi-reserved-indices (abi &optional own)
    "Derive reserved GPR encoding indices from DEFABI (prefix-independent)."
    (let ((gprs (and (abi abi :isa) (abi-isa-names (abi abi :isa) :gprs))))
      (when gprs
        (sort (remove-duplicates
               (loop for s in (abi-reserved-names abi own)
                     for pos = (position s gprs :test #'string-equal)
                     when pos collect pos))
              #'<))))

  (defun rc-expand-body-form (form)
    "Expand one layer of user helper macros while keeping core register/binding forms intact."
    (let ((head (and (consp form) (car form))))
      (if (and (symbolp head)
               (not (member (symbol-name head)
                            '("REG" "REG0" "SET-REG" "SET-REG-EXT" "SET-REG-FIELDS"
                              "REG-FIELD" "SET-REG-FIELD" "MEM" "SET-MEM" "RAISE"
                              "DECLARE" "QUOTE" "SETQ" "PSETQ" "LET" "LET*" "IF"
                              "WHEN" "UNLESS" "COND" "CASE" "PROGN" "AND" "OR" "NOT" "DOTIMES")
                            :test #'string=))
               (macro-function head))
          (macroexpand-1 form)
          form)))

  (defun rc-scan-body-rw (body tracked &optional bound)
    "Walk semantics BODY and return (values reads writes) for symbols in TRACKED
     (alist ((name-string . tag) ...)), ignoring symbols shadowed by BOUND, skipping
     (declare ...), and tracking unconditionally killed writes along sequential flow
     so post-write flag reads do not register as input reads."
    (let ((reads nil) (writes nil))
      (labels ((lookup (sym bnd)
                 (when (and (symbolp sym) (not (keywordp sym))
                            (not (member (symbol-name sym) bnd :test #'string=)))
                   (cdr (assoc (symbol-name sym) tracked :test #'string=))))
               (note-r (tag killed)
                 (when (and tag (not (member tag killed :test #'equal)))
                   (pushnew tag reads :test #'equal)))
               (note-w (tag killed)
                 (if tag
                     (progn (pushnew tag writes :test #'equal)
                            (adjoin tag killed :test #'equal))
                     killed))
               (walk-seq (forms bnd killed)
                 (let ((k killed))
                   (dolist (sub forms k)
                     (setq k (walk sub bnd k)))))
               (walk (f bnd killed)
                 (cond
                   ((null f) killed)
                   ((symbolp f) (note-r (lookup f bnd) killed) killed)
                   ((not (consp f)) killed)
                   ((member (car f) '(quote declare)) killed)
                   ((eq (car f) 'progn) (walk-seq (cdr f) bnd killed))
                   ((eq (car f) 'setq)
                    (let ((k killed))
                      (loop for tail on (cdr f) by #'cddr
                            for lhs = (car tail)
                            for rhs = (cadr tail)
                            do (setq k (walk rhs bnd k))
                               (when (symbolp lhs)
                                 (setq k (note-w (lookup lhs bnd) k))))
                      k))
                   ((eq (car f) 'psetq)
                    (let ((k-after killed) (written nil))
                      (loop for tail on (cdr f) by #'cddr
                            for lhs = (car tail)
                            for rhs = (cadr tail)
                            do (walk rhs bnd killed)
                               (when (symbolp lhs)
                                 (let ((tag (lookup lhs bnd)))
                                   (when tag (push tag written)))))
                      (dolist (tag written k-after)
                        (setq k-after (note-w tag k-after)))))
                   ((eq (car f) 'let)
                    (let ((new-bnd bnd) (k killed))
                      (dolist (b (second f))
                        (when (consp b) (setq k (walk (second b) bnd k)))
                        (push (symbol-name (if (consp b) (car b) b)) new-bnd))
                      (walk-seq (cddr f) new-bnd k)))
                   ((eq (car f) 'let*)
                    (let ((new-bnd bnd) (k killed))
                      (dolist (b (second f))
                        (when (consp b) (setq k (walk (second b) new-bnd k)))
                        (push (symbol-name (if (consp b) (car b) b)) new-bnd))
                      (walk-seq (cddr f) new-bnd k)))
                   ((eq (car f) 'if)
                    (let* ((k0 (walk (second f) bnd killed))
                           (k1 (walk (third f) bnd k0))
                           (k2 (if (cdddr f) (walk (fourth f) bnd k0) k0)))
                      (intersection k1 k2 :test #'equal)))
                   ((member (car f) '(when unless))
                    (let ((k0 (walk (second f) bnd killed)))
                      (walk-seq (cddr f) bnd k0)
                      k0))
                   ((eq (car f) 'cond)
                    (let ((k-cur killed) (branch-ks nil) (exhaustive nil))
                      (dolist (cl (cdr f))
                        (when (consp cl)
                          (let ((test (car cl)))
                            (when (member test '(t otherwise)) (setq exhaustive t))
                            (setq k-cur (walk test bnd k-cur))
                            (push (walk-seq (cdr cl) bnd k-cur) branch-ks))))
                      (if (and exhaustive branch-ks)
                          (reduce (lambda (a b) (intersection a b :test #'equal)) branch-ks)
                          k-cur)))
                   ((member (car f) '(case ecase))
                    (let ((k0 (walk (second f) bnd killed))
                          (branch-ks nil)
                          (exhaustive (eq (car f) 'ecase)))
                      (dolist (cl (cddr f))
                        (when (and (consp cl) (not (null (car cl))))
                          (when (and (eq (car f) 'case) (member (car cl) '(t otherwise))) (setq exhaustive t))
                          (push (walk-seq (cdr cl) bnd k0) branch-ks)))
                      (if (and exhaustive branch-ks)
                          (reduce (lambda (a b) (intersection a b :test #'equal)) branch-ks)
                          k0)))
                   ((member (car f) '(dotimes dolist))
                    (let* ((spec (second f))
                           (var (and (consp spec) (car spec)))
                           (k0 (if (and (consp spec) (cdr spec)) (walk (second spec) bnd killed) killed))
                           (new-bnd (if (symbolp var) (cons (symbol-name var) bnd) bnd)))
                      (walk-seq (cddr f) new-bnd k0)
                      (when (and (consp spec) (cddr spec)) (walk (third spec) new-bnd k0))
                      k0))
                   ((eq (car f) 'lambda)
                    (let ((new-bnd (append (loop for a in (second f)
                                                 when (and (symbolp a) (not (char= (char (symbol-name a) 0) #\&)))
                                                   collect (symbol-name a))
                                           bnd)))
                      (walk-seq (cddr f) new-bnd killed)
                      killed))
                   ((member (car f) '(flet labels))
                    (dolist (fn (second f))
                      (when (consp fn) (walk-seq (cddr fn) bnd killed)))
                    (walk-seq (cddr f) bnd killed))
                   (t
                    (walk-seq (cdr f) bnd killed)))))
        (walk-seq body bound nil)
        (values (nreverse reads) (nreverse writes)))))

  (defun insn-fixed-gpr-indices (info &optional gpr-rf (scan-body t))
    "Derive fixed GPR indices read and written by DEFINSN INFO from its :OPERANDS
     (:fixed GPR ... :fixed N) and, when SCAN-BODY is true and GPR-RF declares :NAMES
     matching RF-COUNT, implicit named GPR references in its semantics body.
     Returns (values read-indices write-indices)."
    (let ((ops (insn-operands info))
          (reads nil) (writes nil))
      (dolist (o ops)
        (when (and (eq (second o) :fixed)
                   (symbolp (third o))
                   (string= (symbol-name (third o)) "GPR"))
          (let ((idx (getf (nthcdr 5 o) :fixed))
                (acc (fifth o)))
            (when (integerp idx)
              (when (member acc '(:r :rw)) (pushnew idx reads))
              (when (member acc '(:w :rw)) (pushnew idx writes))))))
      (when (and scan-body gpr-rf (rf-count gpr-rf) (rf-names gpr-rf)
                 (= (length (rf-names gpr-rf)) (rf-count gpr-rf))
                 (insn-body info))
        (let* ((*isa-context* (insn-isa info))
               (op-names (mapcar (lambda (o) (symbol-name (first o))) ops))
               (tracked (loop for s in (rf-names gpr-rf)
                              for i from 0
                              unless (member (symbol-name s) op-names :test #'string=)
                                collect (cons (symbol-name s) i))))
          (when tracked
            (multiple-value-bind (br bw) (rc-scan-body-rw (insn-body info) tracked)
              (dolist (i br) (pushnew i reads))
              (dolist (i bw) (pushnew i writes))))))
      (values (sort reads #'<) (sort writes #'<))))

  (defun insn-gpr-operand-constraints (info gpr-rf &optional abi)
    "Derive per-operand register-class constraints directly from DEFINSN INFO, GPR-RF,
     and optional ABI. Returns plist (:reads :writes :tied-src :fixed-regs :uses-reg0)."
    (let* ((*isa-context* (insn-isa info))
           (ops (insn-operands info))
           (body (insn-body info))
           (regs (and gpr-rf (regfile-reg-keywords gpr-rf nil abi)))
           (idx-kw (lambda (i) (and (integerp i) regs (< i (length regs)) (nth i regs))))
           (named-gpr-p (and gpr-rf (rf-count gpr-rf) (rf-names gpr-rf)
                             (= (length (rf-names gpr-rf)) (rf-count gpr-rf)))))
      (if (or ops named-gpr-p)
          ;; Explicit-operand or named-GPR DEFINSN (including 0-operand implicit-GPR forms)
          (let* ((op-tracked (loop for o in ops
                                   when (and (symbolp (third o)) (string= (symbol-name (third o)) "GPR"))
                                     collect (cons (symbol-name (first o)) o)))
                 (op-reads nil) (op-writes nil))
            (when (and body op-tracked)
              (multiple-value-bind (br bw) (rc-scan-body-rw body op-tracked)
                (setq op-reads br op-writes bw)))
            (multiple-value-bind (fix-r fix-w) (insn-fixed-gpr-indices info gpr-rf t)
              (let ((reads nil) (writes nil) (fixed-all nil)
                    (explicit-fix-r nil) (explicit-fix-w nil))
                (dolist (o ops)
                  (when (and (eq (second o) :fixed) (symbolp (third o)) (string= (symbol-name (third o)) "GPR"))
                    (let ((idx (getf (nthcdr 5 o) :fixed)))
                      (when (integerp idx)
                        (when (or (member o op-reads :test #'eq) (member (fifth o) '(:r :rw)))
                          (pushnew idx explicit-fix-r))
                        (when (or (member o op-writes :test #'eq) (member (fifth o) '(:w :rw)))
                          (pushnew idx explicit-fix-w))))))
                (dolist (i fix-r)
                  (unless (member i explicit-fix-r)
                    (let ((kw (funcall idx-kw i)))
                      (when kw
                        (push (cons :fixed kw) reads)
                        (pushnew kw fixed-all :test #'eq)))))
                (dolist (o ops)
                  (when (and (symbolp (third o)) (string= (symbol-name (third o)) "GPR"))
                    (let* ((is-fix (eq (second o) :fixed))
                           (fidx (and is-fix (getf (nthcdr 5 o) :fixed)))
                           (fkw (and (integerp fidx) (funcall idx-kw fidx)))
                           (r-p (if body (member o op-reads :test #'eq) (member (fifth o) '(:r :rw))))
                           (w-p (if body (member o op-writes :test #'eq) (member (fifth o) '(:w :rw)))))
                      (when fkw (pushnew fkw fixed-all :test #'eq))
                      (when r-p (push (if is-fix (cons :fixed fkw) (cons :gpr (first o))) reads))
                      (when w-p (push (if is-fix (cons :fixed fkw) (cons :gpr (first o))) writes)))))
                (dolist (i fix-w)
                  (unless (member i explicit-fix-w)
                    (let ((kw (funcall idx-kw i)))
                      (when kw
                        (push (cons :fixed kw) writes)
                        (pushnew kw fixed-all :test #'eq)))))
                (setq reads (nreverse reads) writes (nreverse writes))
                (let* ((w0 (first writes))
                       (tied (and w0 (eq (car w0) :gpr)
                                  (position (cdr w0) reads
                                            :test (lambda (nm e) (and (eq (car e) :gpr) (eq (cdr e) nm)))))))
                  (list :reads reads :writes writes :tied-src tied
                        :fixed-regs (nreverse fixed-all) :uses-reg0 nil)))))
          ;; Field-encoded DEFINSN: walk body for (reg/reg0/set-reg[-ext] gpr IDX ...),
          ;; propagating simple let/let* symbol/integer aliases and recording constant indices as :fixed.
          (let ((read-kinds (make-hash-table :test 'equal))
                (read-order nil) (writes nil) (fixed-all nil) (uses-reg0 nil)
                (asm-syms (loop for x in (and (consp (insn-asm info)) (insn-asm info))
                                when (symbolp x) collect (symbol-name x)))
                (gpr-name (and gpr-rf (symbol-name (rf-name gpr-rf)))))
            (labels ((gpr-file-p (sym)
                       (and (symbolp sym) gpr-name (string= (symbol-name sym) gpr-name)))
                     (resolve (expr aliases)
                       (cond ((integerp expr) expr)
                             ((symbolp expr)
                              (let ((e (assoc expr aliases :test #'eq)))
                                (if e (cdr e) expr)))
                             (t nil)))
                     (note-read (idx kind aliases)
                       (let ((r (resolve idx aliases)))
                         (cond
                           ((integerp r)
                            (let ((kw (funcall idx-kw r)))
                              (when kw
                                (pushnew kw fixed-all :test #'eq)
                                (unless (gethash kw read-kinds) (push kw read-order))
                                (setf (gethash kw read-kinds) :fixed))))
                           ((and (symbolp r) (not (eq r :unknown)))
                            (let* ((fn (symbol-name r))
                                   (old (gethash fn read-kinds)))
                              (unless old (push fn read-order))
                              (when (or (null old) (eq kind :base))
                                (setf (gethash fn read-kinds) kind)))))))
                     (note-write (idx aliases)
                       (let ((r (resolve idx aliases)))
                         (cond
                           ((integerp r)
                            (let ((kw (funcall idx-kw r)))
                              (when kw
                                (pushnew kw fixed-all :test #'eq)
                                (pushnew (cons :fixed kw) writes :test #'equal))))
                           ((and (symbolp r) (not (eq r :unknown)))
                            (pushnew (cons :gpr (symbol-name r)) writes :test #'equal)))))
                     (walk (f aliases)
                       (when (consp f)
                         (let* ((exp (rc-expand-body-form f))
                                (head (and (consp exp) (car exp)))
                                (hname (and (symbolp head) (symbol-name head))))
                           (cond
                             ((not (eq exp f)) (walk exp aliases))
                             ((member head '(quote declare)) nil)
                             ((eq head 'let)
                              (let ((new-al aliases))
                                (dolist (b (second exp))
                                  (let ((var (if (consp b) (car b) b))
                                        (val (and (consp b) (second b))))
                                    (when (consp b) (walk val aliases))
                                    (push (cons var (or (resolve val aliases) :unknown)) new-al)))
                                (dolist (sub (cddr exp)) (walk sub new-al))))
                             ((eq head 'let*)
                              (let ((new-al aliases))
                                (dolist (b (second exp))
                                  (let ((var (if (consp b) (car b) b))
                                        (val (and (consp b) (second b))))
                                    (when (consp b) (walk val new-al))
                                    (push (cons var (or (resolve val new-al) :unknown)) new-al)))
                                (dolist (sub (cddr exp)) (walk sub new-al))))
                             ((member head '(dotimes dolist))
                              (let* ((spec (second exp))
                                     (var (and (consp spec) (car spec)))
                                     (new-al (if (symbolp var) (cons (cons var :unknown) aliases) aliases)))
                                (when (and (consp spec) (cdr spec)) (walk (second spec) aliases))
                                (dolist (sub (cddr exp)) (walk sub new-al))
                                (when (and (consp spec) (cddr spec)) (walk (third spec) new-al))))
                             ((member head '(case ecase))
                              (walk (second exp) aliases)
                              (dolist (cl (cddr exp))
                                (when (consp cl) (dolist (sub (cdr cl)) (walk sub aliases)))))
                             ((eq head 'lambda)
                              (let ((new-al (append (loop for a in (second exp)
                                                          when (symbolp a) collect (cons a :unknown))
                                                    aliases)))
                                (dolist (sub (cddr exp)) (walk sub new-al))))
                             ((member head '(flet labels))
                              (dolist (fn (second exp))
                                (when (consp fn) (dolist (sub (cddr fn)) (walk sub aliases))))
                              (dolist (sub (cddr exp)) (walk sub aliases)))
                             ((and hname (string= hname "REG0") (gpr-file-p (second exp)))
                              (setq uses-reg0 t)
                              (note-read (third exp) :base aliases))
                             ((and hname (string= hname "REG") (gpr-file-p (second exp)))
                              (note-read (third exp) :gpr aliases))
                             ((and hname (member hname '("SET-REG" "SET-REG-EXT") :test #'string=)
                                   (gpr-file-p (second exp)))
                              (note-write (third exp) aliases)
                              (dolist (sub (cdddr exp)) (walk sub aliases)))
                             (t (dolist (sub (cdr exp)) (walk sub aliases))))))))
              (dolist (form body) (walk form nil)))
            ;; Order read operands by :asm operand order when declared (preserving RV64 rs1,rs2
            ;; and PPC rs,ra), falling back to body-appearance order rather than MSB bitfield order.
            (let* ((order-list (nreverse read-order))
                   (ordered-reads
                     (if asm-syms
                         (stable-sort (copy-list order-list) #'<
                                      :key (lambda (k)
                                             (or (and (stringp k) (position k asm-syms :test #'string=))
                                                 9999)))
                         order-list))
                   (reads (mapcar (lambda (k)
                                    (let ((kind (gethash k read-kinds)))
                                      (if (eq kind :fixed) (cons :fixed k) (cons kind k))))
                                  ordered-reads)))
              (list :reads reads :writes (nreverse writes) :tied-src nil
                    :fixed-regs (nreverse fixed-all) :uses-reg0 uses-reg0))))))

  ;;; ============================================================================
  ;;; Arch-Neutral Multi-File Placement Search Solver (Branch-and-Bound + 1/2-Opt)
  ;;; ============================================================================

  (defun solve-register-placement-search (model profiles &key pair-ops reserve-temps (exact-limit 16))
    "Solve optimal host register-file placement for guest register PROFILES on MODEL
     subject to per-file capacity and width constraints, minimising unary role +
     cross-file move + spill + pairwise operand costs. Uses exact regret-ordered
     branch-and-bound for N <= EXACT-LIMIT, and regret-greedy + 1-opt/2-opt local
     search for larger blocks."
    (setq pair-ops (active-pair-ops model pair-ops))
    (let* ((n (length profiles))
           (pvec (coerce profiles 'vector)))
      (when (= n 0)
        (return-from solve-register-placement-search
          (build-placement-result model profiles (make-array 0) pair-ops reserve-temps :exact 1)))
      (let* ((fnames (append (getf model :file-names) (list :spill)))
             (nf (length fnames))
             (fvec (coerce fnames 'vector))
             (fidx (make-hash-table :test 'eq))
             (caps (make-array nf :initial-element 0))
             (cands (make-array n :initial-element nil))
             (ucost (make-array (* n nf) :initial-element +rc-inf+))
             (interf (make-array (* n n) :initial-element nil))
             (name-to-idx (make-hash-table :test 'eq))
             (pair-adj (make-array n :initial-element nil)))
        (dotimes (fi nf)
          (let ((fn (svref fvec fi)))
            (setf (gethash fn fidx) fi)
            (setf (svref caps fi) (effective-file-capacity model fn reserve-temps))))
        (dotimes (i n)
          (let* ((p (svref pvec i))
                 (cf (profile-compatible-files model p))
                 (cis nil))
            (setf (gethash (getf p :name) name-to-idx) i)
            (dolist (fn cf)
              (let ((fi (gethash fn fidx)))
                (when (and fi (or (eq fn :spill) (> (svref caps fi) 0)))
                  (multiple-value-bind (c mv) (profile-unary-cost model p fn)
                    (declare (ignore mv))
                    (setf (svref ucost (+ (* i nf) fi)) c)
                    (push fi cis)))))
            (setf (svref cands i)
                  (sort (nreverse cis) #'< :key (lambda (fi) (svref ucost (+ (* i nf) fi)))))))
        (dotimes (i n)
          (dotimes (j n)
            (when (and (/= i j) (profiles-interfere-p (svref pvec i) (svref pvec j)))
              (setf (svref interf (+ (* i n) j)) t))))
        (let ((pair-list nil))
          (dolist (po pair-ops)
            (destructuring-bind (op-role r1 r2 &optional (w 1)) po
              (let ((i1 (gethash r1 name-to-idx))
                    (i2 (gethash r2 name-to-idx)))
                (when (and i1 i2 (/= i1 i2))
                  (let ((entry (list op-role i1 i2 w)))
                    (push entry pair-list)
                    (push entry (svref pair-adj i1))
                    (push entry (svref pair-adj i2)))))))
          (let ((min-pair-cost (make-hash-table :test 'eq)))
            (dolist (pe pair-list)
              (let ((op-role (first pe)) (i1 (second pe)) (i2 (third pe)) (w (fourth pe))
                    (best +rc-inf+))
                (dolist (f1 (svref cands i1))
                  (dolist (f2 (svref cands i2))
                    (let ((c (* w (host-pair-cost model op-role (svref fvec f1) (svref fvec f2)))))
                      (when (< c best) (setq best c)))))
                (setf (gethash pe min-pair-cost) (if (< best +rc-inf+) best 0))))
            (let* ((order
                     (sort (loop for i from 0 below n collect i)
                           #'>
                           :key (lambda (i)
                                  (let ((cs (svref cands i)))
                                    (if (cdr cs)
                                        (- (svref ucost (+ (* i nf) (second cs)))
                                           (svref ucost (+ (* i nf) (first cs))))
                                        1000000)))))
                   (ord-vec (coerce order 'vector))
                   (pos-of (make-array n :initial-element 0)))
              (dotimes (k n)
                (setf (svref pos-of (svref ord-vec k)) k))
              (labels
                  ((can-place-p (reg fi cur-assign)
                     (let ((cap (svref caps fi)))
                       (if (>= cap +rc-inf+)
                           t
                           (let ((used 0))
                             (dotimes (j n (< used cap))
                               (when (and (= (svref cur-assign j) fi)
                                          (svref interf (+ (* reg n) j)))
                                 (incf used)))))))
                   (inc-pair-cost (reg fi cur-assign)
                     (let ((tot 0))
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
                   (rem-lower-bound (depth cur-assign)
                     (let ((lb 0))
                       (loop for k from depth below n do
                         (let* ((r (svref ord-vec k))
                                (best +rc-inf+))
                           (dolist (fi (svref cands r))
                             (when (and (< (svref ucost (+ (* r nf) fi)) best)
                                        (can-place-p r fi cur-assign))
                               (setq best (svref ucost (+ (* r nf) fi)))))
                           (incf lb best)))
                       (dolist (pe pair-list lb)
                         (when (or (< (svref cur-assign (second pe)) 0)
                                   (< (svref cur-assign (third pe)) 0))
                           (incf lb (gethash pe min-pair-cost 0))))))
                   (shared-cost-of (assign)
                     (if (null (getf model :unit-shares))
                         0
                         (let ((fa (make-array n :initial-element nil)))
                           (dotimes (i n)
                             (let ((fi (svref assign i)))
                               (when (>= fi 0) (setf (svref fa i) (svref fvec fi)))))
                           (shared-write-cost-of model pvec fa pair-ops))))
                   (total-cost-of (assign)
                     (let ((tot (shared-cost-of assign)))
                       (dotimes (i n)
                         (incf tot (svref ucost (+ (* i nf) (svref assign i)))))
                       (dolist (pe pair-list tot)
                         (incf tot (* (fourth pe)
                                      (host-pair-cost model (first pe)
                                                      (svref fvec (svref assign (second pe)))
                                                      (svref fvec (svref assign (third pe))))))))))
                (if (<= n exact-limit)
                    (let ((cur (make-array n :initial-element -1))
                          (best-assign (make-array n :initial-element -1))
                          (best-cost +rc-inf+)
                          (nodes 0))
                      (labels ((dfs (depth cost-so-far)
                                 (incf nodes)
                                 (if (= depth n)
                                     (let ((full-cost (+ cost-so-far (shared-cost-of cur))))
                                       (when (< full-cost best-cost)
                                         (setq best-cost full-cost)
                                         (dotimes (i n)
                                           (setf (svref best-assign i) (svref cur i)))))
                                     (when (< (+ cost-so-far (rem-lower-bound depth cur)) best-cost)
                                       (let ((r (svref ord-vec depth)))
                                         (dolist (fi (svref cands r))
                                           (when (can-place-p r fi cur)
                                             (let ((nc (+ cost-so-far (svref ucost (+ (* r nf) fi))
                                                          (inc-pair-cost r fi cur))))
                                               (when (< nc best-cost)
                                                 (setf (svref cur r) fi)
                                                 (dfs (1+ depth) nc)
                                                 (setf (svref cur r) -1))))))))))
                        (dfs 0 0))
                      (let ((fname-assign (make-array n)))
                        (dotimes (i n)
                          (setf (svref fname-assign i) (svref fvec (svref best-assign i))))
                        (build-placement-result model profiles fname-assign pair-ops reserve-temps :exact nodes)))
                    (let ((cur (make-array n :initial-element -1))
                          (steps 0))
                      (dotimes (k n)
                        (let ((r (svref ord-vec k))
                              (best-fi nil) (best-c +rc-inf+))
                          (dolist (fi (svref cands r))
                            (when (can-place-p r fi cur)
                              (let ((c (+ (svref ucost (+ (* r nf) fi)) (inc-pair-cost r fi cur))))
                                (when (< c best-c)
                                  (setq best-c c best-fi fi)))))
                          (setf (svref cur r) (or best-fi (gethash :spill fidx)))
                          (incf steps)))
                      (loop
                        (let ((improved nil)
                              (base-cost (total-cost-of cur)))
                          (dotimes (i n)
                            (let ((old (svref cur i)))
                              (setf (svref cur i) -1)
                              (dolist (fi (svref cands i))
                                (when (and (/= fi old) (can-place-p i fi cur))
                                  (setf (svref cur i) fi)
                                  (incf steps)
                                  (let ((nc (total-cost-of cur)))
                                    (if (< nc base-cost)
                                        (setq base-cost nc old fi improved t)
                                        (setf (svref cur i) -1)))))
                              (setf (svref cur i) old)))
                          (dotimes (i n)
                            (loop for j from (1+ i) below n do
                              (let ((fi (svref cur i)) (fj (svref cur j)))
                                (when (and (/= fi fj)
                                           (member fj (svref cands i))
                                           (member fi (svref cands j)))
                                  (setf (svref cur i) -1 (svref cur j) -1)
                                  (if (and (can-place-p i fj cur)
                                           (progn (setf (svref cur i) fj)
                                                  (can-place-p j fi cur)))
                                      (progn
                                        (setf (svref cur j) fi)
                                        (incf steps)
                                        (let ((nc (total-cost-of cur)))
                                          (if (< nc base-cost)
                                              (setq base-cost nc improved t)
                                              (setf (svref cur i) fi (svref cur j) fj))))
                                      (setf (svref cur i) fi (svref cur j) fj))))))
                          (unless improved (return))))
                      (let ((fname-assign (make-array n)))
                        (dotimes (i n)
                          (setf (svref fname-assign i) (svref fvec (svref cur i))))
                        (build-placement-result model profiles fname-assign pair-ops reserve-temps :heuristic steps)))))))))))

  ;;; ============================================================================
  ;;; Arch-Neutral Per-Instruction Register Classes & Zero-Cost Renaming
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

  (defun derive-abi-regclass-model (isa &key name abi own fixed-regs exclude-base-regs extra-classes
                                             (same-file-copy-cost 1) (spill-cost 4) (reload-cost 4)
                                             (non-zero-class :gpr-base) (prefer-non-fixed t))
    "Derive a MAKE-REGCLASS-MODEL directly from DEFREGS of ISA and optional DEFABI:
     excludes hard-wired zero (RF-ZERO) and ABI fixed/reserved/own registers from :GPR,
     creates singleton classes for every register in FIXED-REGS, and builds NON-ZERO-CLASS
     excluding EXCLUDE-BASE-REGS."
    (let* ((rfs (find-regs isa))
           (gpr (or (find :gpr rfs :key #'rf-role)
                    (error "derive-abi-regclass-model: ISA ~S has no :GPR file" isa)))
           (all (regfile-reg-keywords gpr nil abi))
           (zero-idx (rf-zero gpr))
           (zero-kw (and (integerp zero-idx) (< zero-idx (length all)) (nth zero-idx all)))
           (reserved (and abi (abi-reserved-keywords abi own)))
           (excluded (append (and zero-kw (list zero-kw)) reserved))
           (usable (remove-if (lambda (r) (member r excluded :test #'eq)) all))
           (fixed-kws (remove-duplicates
                       (loop for fr in fixed-regs
                             for kw = (if (integerp fr)
                                          (and (< fr (length all)) (nth fr all))
                                          (intern (string-upcase (string fr)) :keyword))
                             when (and kw (member kw all :test #'eq))
                               collect kw)
                       :test #'eq :from-end t))
           (gpr-order (if (and prefer-non-fixed fixed-kws)
                          (append (remove-if (lambda (r) (member r fixed-kws :test #'eq)) usable)
                                  (remove-if-not (lambda (r) (member r fixed-kws :test #'eq)) usable))
                          usable))
           (base-excl (loop for br in exclude-base-regs
                            for kw = (if (integerp br)
                                         (and (< br (length all)) (nth br all))
                                         (intern (string-upcase (string br)) :keyword))
                            when kw collect kw))
           (base-regs (remove-if (lambda (r) (member r base-excl :test #'eq)) gpr-order))
           (classes (append (list (cons :gpr gpr-order))
                            (when (and non-zero-class (or base-excl zero-kw))
                              (list (cons non-zero-class base-regs)))
                            (mapcar (lambda (kw) (list kw kw)) fixed-kws)
                            extra-classes)))
      (make-regclass-model :name (or name (intern (symbol-name isa) :keyword))
                           :classes classes
                           :same-file-copy-cost same-file-copy-cost
                           :spill-cost spill-cost
                           :reload-cost reload-cost)))

  (defvar *host-fixed-regs-cache* (make-hash-table :test 'equal)
    "cache of (isa abi scan-body insn-count) -> (fixed-kws . uses-reg0)")

  (defun derive-host-fixed-regs (isa &key forms abi (scan-body t))
    "Introspect DEFINSN FORMS (default: all DEFINSNs of ISA) and DEFREGS to derive:
     (values fixed-gpr-keywords uses-reg0-p).
     Fixed GPRs come from :FIXED operands, constant GPR indices in field-encoded bodies,
     and (when SCAN-BODY is true, the default) implicit named GPR reads/writes in bodies."
    (let* ((isa-info (gethash isa *isas*))
           (cache-key (and (null forms) isa-info
                           (list isa abi (and scan-body t) (isa-insn-count isa-info))))
           (cached (and cache-key (gethash cache-key *host-fixed-regs-cache*))))
      (when cached
        (return-from derive-host-fixed-regs (values (car cached) (cdr cached))))
      (let* ((rfs (find-regs isa))
             (gpr (find :gpr rfs :key #'rf-role))
             (regs (and gpr (regfile-reg-keywords gpr nil abi)))
             (infos (if forms
                        (mapcar (lambda (f) (if (symbolp f) (find-insn isa f) f)) forms)
                        (and isa-info (isa-insn-list isa))))
             (fixed-kws nil)
             (uses-reg0 nil))
        (dolist (info infos)
          (multiple-value-bind (fr fw) (insn-fixed-gpr-indices info gpr scan-body)
            (dolist (i (append fr fw))
              (when (and regs (< i (length regs)))
                (pushnew (nth i regs) fixed-kws :test #'eq))))
          (when (and (null (insn-operands info)) (insn-body info)
                     (not (and gpr (rf-count gpr) (rf-names gpr)
                               (= (length (rf-names gpr)) (rf-count gpr)))))
            (when (or (not uses-reg0) scan-body)
              (let ((c (insn-gpr-operand-constraints info gpr abi)))
                (when (getf c :uses-reg0) (setq uses-reg0 t))
                (when scan-body
                  (dolist (kw (getf c :fixed-regs))
                    (pushnew kw fixed-kws :test #'eq)))))))
        (let ((ordered (loop for r in regs when (member r fixed-kws :test #'eq) collect r)))
          (when cache-key
            (setf (gethash cache-key *host-fixed-regs-cache*) (cons ordered uses-reg0)))
          (values ordered uses-reg0)))))

  (defun derive-regclass-model (isa &key name abi own forms extra-classes (scan-body t)
                                         (same-file-copy-cost 1) (spill-cost 4) (reload-cost 4)
                                         (non-zero-class :gpr-base) (prefer-non-fixed t))
    "Derive a per-instruction register-class model directly from DEFREGS, DEFABI, and
     DEFINSN operand specs of ISA (fixed singleton classes and non-zero base classes
     without hand-written register tables)."
    (multiple-value-bind (fixed uses-reg0) (derive-host-fixed-regs isa :forms forms :abi abi :scan-body scan-body)
      (derive-abi-regclass-model isa
                                 :name name :abi abi :own own
                                 :fixed-regs fixed
                                 :exclude-base-regs (and uses-reg0 '(0))
                                 :extra-classes extra-classes
                                 :same-file-copy-cost same-file-copy-cost
                                 :spill-cost spill-cost
                                 :reload-cost reload-cost
                                 :non-zero-class non-zero-class
                                 :prefer-non-fixed prefer-non-fixed)))

  (defun derive-rc-insn (isa form &key abi dst dsts srcs (cost 1) (gpr-class :gpr) (base-class :gpr-base))
    "Derive a MAKE-RC-INSN directly from DEFINSN FORM of ISA: extracts :READS-CLASS,
     :WRITES-CLASS, :TIED-SRC, and implicit fixed :CLOBBERS from the form's operands
     and semantics body. Errors on operand arity mismatch."
    (let* ((info (if (symbolp form) (find-insn isa form) form))
           (gpr (find :gpr (find-regs isa) :key #'rf-role))
           (c (insn-gpr-operand-constraints info gpr abi))
           (dlist (cond (dsts dsts) (dst (list dst)) (t nil)))
           (entry-cls (lambda (e)
                        (case (car e)
                          (:fixed (cdr e))
                          (:base base-class)
                          (otherwise gpr-class))))
           (all-r (mapcar entry-cls (getf c :reads)))
           (all-w (mapcar entry-cls (getf c :writes)))
           (n-d (length dlist))
           (n-s (length srcs)))
      (unless (= n-s (length all-r))
        (error "derive-rc-insn ~S: got ~D srcs ~S, instruction reads ~D GPRs (~S)"
               (insn-name info) n-s srcs (length all-r) all-r))
      (when (> n-d (length all-w))
        (error "derive-rc-insn ~S: got ~D dsts ~S, instruction writes at most ~D GPRs (~S)"
               (insn-name info) n-d dlist (length all-w) all-w))
      (let* ((wcls (subseq all-w 0 n-d))
             (extra-w (nthcdr n-d (getf c :writes)))
             (bad-drop (find-if-not (lambda (e) (eq (car e) :fixed)) extra-w))
             (clobbers (loop for e in extra-w when (eq (car e) :fixed) collect (cdr e)))
             (tied (let ((ti (getf c :tied-src)))
                     (and ti dlist (< ti n-s) ti))))
        (when bad-drop
          (error "derive-rc-insn ~S: got ~D dsts ~S, missing non-fixed written GPR (~S)"
                 (insn-name info) n-d dlist bad-drop))
        (make-rc-insn :op (insn-name info)
                      :dsts dlist
                      :writes-class wcls
                      :srcs srcs
                      :reads-class all-r
                      :clobbers clobbers
                      :tied-src tied
                      :cost cost))))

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
      (dolist (u (gethash vreg uses))
        (let ((ui (car u)) (ucls (cdr u)))
          (when (and (> ui def-idx) (<= ui limit))
            (let* ((umem (regclass-members rc-model ucls))
                   (inter (remove-if-not (lambda (r) (member r umem :test #'eq)) allowed)))
              (when inter (setq allowed inter))))))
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
    "Linear-interval per-instruction register-class allocator.
     LIVE-IN:  alist ((vreg . phys-reg) ...) of registers live on block entry.
     LIVE-OUT: alist ((vreg . target) ...) where TARGET is :any/t (keep renamed),
               a class keyword, or a required exit physical register.
     RENAME-P: when T, enables zero-cost renaming and lookahead class targeting;
               when NIL, enforces fixed-home allocation (baseline for comparison)."
    (let* ((n (length insns))
           (vloc (make-hash-table :test 'eq))
           (pocc (make-hash-table :test 'eq))
           (homes (make-hash-table :test 'eq))
           (schedule nil)
           (copies 0) (copy-cost 0)
           (spills 0) (spill-cost 0)
           (reloads 0) (reload-cost 0)
           (renames 0))
      (multiple-value-bind (uses last-use defs) (compute-vreg-use-tables insns live-out)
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
             (evict-one (candidates pinned-regs idx &optional (no-write-regs pinned-regs))
               "Free one physical register from CANDIDATES not in PINNED-REGS:
                prefer relocating a live occupant to another free register not in NO-WRITE-REGS
                (copy) if available, otherwise spill the occupant with the furthest next use."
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
                 (let ((alt (find-if (lambda (r)
                                       (and (not (gethash r pocc))
                                            (not (member r no-write-regs :test #'eq))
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
             (pick-reg (preferred fallback pinned-regs idx &optional (no-write-regs pinned-regs))
               "Pick a free register from PREFERRED, else FALLBACK; if all occupied, evict one
                protecting NO-WRITE-REGS from relocation clobbers."
               (or (find-if (lambda (r) (and (not (gethash r pocc))
                                             (not (member r pinned-regs :test #'eq))))
                            preferred)
                   (find-if (lambda (r) (and (not (gethash r pocc))
                                             (not (member r pinned-regs :test #'eq))))
                            fallback)
                   (evict-one fallback pinned-regs idx no-write-regs))))
          (let ((idx 0))
            (dolist (ins insns)
              (let* ((op (getf ins :op))
                     (srcs (getf ins :srcs))
                     (rclasses (getf ins :reads-class))
                     (dsts (getf ins :dsts))
                     (wclasses (getf ins :writes-class))
                     (clobbers (getf ins :clobbers))
                     (tied-src (getf ins :tied-src))
                     (nsrcs (length srcs))
                     (src-phys-vec (make-array nsrcs :initial-element nil))
                     (src-phys nil)
                     (pinned-srcs nil)
                     (temp-src-regs nil)
                     (src-order (stable-sort (loop for i from 0 below nsrcs collect i)
                                             #'<
                                             :key (lambda (i)
                                                    (length (regclass-members rc-model (nth i rclasses))))))
                     (strict-needed nil))
                ;; Collect registers demanded by unsatisfied singleton source classes so wider
                ;; pre-pinned sources do not deadlock singleton eviction (e.g. SHL r/m64, CL).
                (loop for s in srcs for rc in rclasses do
                  (let* ((allowed (regclass-members rc-model rc))
                         (cur (gethash s vloc)))
                    (when (and (= (length allowed) 1)
                               (not (and cur (not (eq cur :spilled)) (eq cur (first allowed)))))
                      (pushnew (first allowed) strict-needed :test #'eq))))
                (dolist (si src-order)
                  (let* ((s (nth si srcs))
                         (rc (nth si rclasses))
                         (allowed (regclass-members rc-model rc))
                         (cur (gethash s vloc)))
                    (when (and cur (not (eq cur :spilled)) (member cur allowed :test #'eq)
                               (or (= (length allowed) 1)
                                   (not (member cur strict-needed :test #'eq))))
                      (pushnew cur pinned-srcs :test #'eq))))
                (dolist (si src-order)
                  (let* ((s (nth si srcs))
                         (rc (nth si rclasses))
                         (cur (gethash s vloc))
                         (allowed (regclass-members rc-model rc)))
                    (cond
                      ((and cur (not (eq cur :spilled)) (member cur allowed :test #'eq))
                       (setf (svref src-phys-vec si) (cons s cur))
                       (pushnew cur pinned-srcs :test #'eq))
                      ((or (null cur) (eq cur :spilled))
                       (let* ((p (pick-reg allowed allowed pinned-srcs idx))
                              (rlc (getf rc-model :reload-cost)))
                         (incf reloads)
                         (incf reload-cost rlc)
                         (push (list :reload :vreg s :to p :cost rlc) schedule)
                         (bind-reg s p)
                         (setf (svref src-phys-vec si) (cons s p))
                         (pushnew p pinned-srcs :test #'eq)))
                      (t
                       (let* ((p (pick-reg allowed allowed pinned-srcs idx))
                              (cc (regclass-copy-cost rc-model cur p)))
                         (incf copies)
                         (incf copy-cost cc)
                         (push (list :copy :vreg s :from cur :to p :cost cc :reason :class-read)
                               schedule)
                         (if rename-p
                             (progn
                               (bind-reg s p)
                               (setf (svref src-phys-vec si) (cons s p))
                               (pushnew p pinned-srcs :test #'eq))
                             (progn
                               (push p temp-src-regs)
                               (setf (svref src-phys-vec si) (cons s p))
                               (pushnew p pinned-srcs :test #'eq))))))))
                (setq src-phys (loop for i from 0 below nsrcs collect (svref src-phys-vec i)))
                (let ((tied-phys nil))
                  (when (and tied-src (< tied-src (length src-phys)) dsts)
                    (let* ((tp (nth tied-src src-phys))
                           (tv (car tp))
                           (tr (cdr tp))
                           (dst0 (first dsts))
                           (w0 (first wclasses)))
                      (cond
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
                  (dolist (s srcs)
                    (unless (vreg-live-after-p s idx)
                      (let ((cur (gethash s vloc)))
                        (when (and cur (not (eq cur :spilled)))
                          (free-reg cur)))))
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
                              (when (and old-loc (not (eq old-loc :spilled)) (eq (gethash old-loc pocc) d))
                                (remhash old-loc pocc))
                              (cond
                                ((and (= dpos 0) tied-phys)
                                 (setq chosen tied-phys))
                                (rename-p
                                 (let* ((pref (upcoming-target-regs rc-model d idx wc uses defs live-out))
                                        (ordered-pref (if (and old-loc (member old-loc pref :test #'eq))
                                                          (cons old-loc (remove old-loc pref :test #'eq))
                                                          pref)))
                                   (setq chosen (pick-reg ordered-pref allowed pinned-dsts idx
                                                          (append pinned-dsts pinned-srcs)))
                                   (when (and old-loc (not (eq old-loc :spilled)) (not (eq old-loc chosen)))
                                     (incf renames)
                                     (push (list :rename :vreg d :from old-loc :to chosen :cost 0 :reason :class-def)
                                           schedule))))
                                (t
                                 (if (and home (member home allowed :test #'eq)
                                          (not (member home pinned-dsts :test #'eq))
                                          (or (null (gethash home pocc)) (eq (gethash home pocc) d)))
                                     (setq chosen home)
                                     (progn
                                       (setq chosen (pick-reg allowed allowed pinned-dsts idx
                                                              (append pinned-dsts pinned-srcs)))
                                       (when (and home (not (eq home chosen)))
                                         (push (list d chosen home) post-home-copies))))))
                              (push (cons d chosen) dst-phys)
                              (pushnew chosen pinned-dsts :test #'eq)
                              (unless (and (not rename-p) home (not (eq home chosen)))
                                (bind-reg d chosen))
                              (when (and (not rename-p) (null home))
                                (setf (gethash d homes) chosen))))
                    (setq dst-phys (nreverse dst-phys))
                    (push (list :insn :index idx :op op :dsts dst-phys :srcs src-phys :cost (getf ins :cost))
                          schedule)
                    (let ((ordered-hc (nreverse post-home-copies)))
                      (loop for tail on ordered-hc
                            for hc = (car tail) do
                              (destructuring-bind (dv from-p to-home) hc
                                (let ((occ (gethash to-home pocc)))
                                  (when (and occ (not (eq occ dv)))
                                    (evict-one (list to-home)
                                               (mapcar #'second tail)
                                               idx)))
                                (let ((cc (regclass-copy-cost rc-model from-p to-home)))
                                  (incf copies)
                                  (incf copy-cost cc)
                                  (push (list :copy :vreg dv :from from-p :to to-home :cost cc :reason :fixed-home)
                                        schedule)
                                  (bind-reg dv to-home)))))
                    (dolist (dp dst-phys)
                      (unless (vreg-live-after-p (car dp) idx)
                        (let ((cur (gethash (car dp) vloc)))
                          (when (and cur (not (eq cur :spilled)))
                            (free-reg cur))))))))
              (incf idx)))
          (let ((settled nil))
            (dolist (pass '(:register :class :any))
              (let ((todo (loop for lo in live-out
                                for v = (if (consp lo) (car lo) lo)
                                for target = (if (and (consp lo) (not (member (cdr lo) '(nil t :any)))) (cdr lo) :any)
                                for is-cls = (and (assoc target (getf rc-model :classes)) t)
                                when (eq pass (cond ((eq target :any) :any) (is-cls :class) (t :register)))
                                  collect (cons v (cond ((eq target :any) (all-model-regs))
                                                        (is-cls (regclass-members rc-model target))
                                                        (t (list target)))))))
                (loop for (v . tmem) in todo
                      when (member (gethash v vloc) tmem :test #'eq) do (push (gethash v vloc) settled))
                (loop for (v . tmem) in todo
                      for cur = (gethash v vloc)
                      unless (or (member cur tmem :test #'eq)
                                 (and (eq pass :any) (every (lambda (r) (gethash r pocc)) tmem)))
                        do (let ((p (pick-reg tmem tmem settled n)))
                             (if (or (null cur) (eq cur :spilled))
                                 (let ((rlc (getf rc-model :reload-cost)))
                                   (incf reloads) (incf reload-cost rlc)
                                   (push (list :reload :vreg v :to p :cost rlc) schedule))
                                 (let ((cc (regclass-copy-cost rc-model cur p)))
                                   (incf copies) (incf copy-cost cc)
                                   (push (list :copy :vreg v :from cur :to p :cost cc :reason :exit-reconcile) schedule)))
                             (bind-reg v p)
                             (push p settled)))))))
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
    (let ((phys-val (make-hash-table :test 'eq))
          (vreg-ver (make-hash-table :test 'eq))
          (spill-val (make-hash-table :test 'eq))
          (ins-vec (coerce insns 'vector))
          (next-ins 0))
      (dolist (li live-in)
        (setf (gethash (car li) vreg-ver) 0)
        (setf (gethash (cdr li) phys-val) (cons (car li) 0)))
      (dolist (ev (getf alloc :schedule))
        (case (car ev)
          (:rename nil)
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
               ((and (not (null want)) (eql sver want))
                (setf (gethash to phys-val) (cons v want)))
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
             (when (and tied dst-pairs)
               (let ((tp (cdr (nth tied src-pairs)))
                     (dp (cdr (first dst-pairs))))
                 (unless (eq tp dp)
                   (return-from verify-regclass-allocation
                     (values nil (format nil "insn ~D (~S): tied-src ~S /= dst ~S"
                                         idx (getf spec :op) tp dp))))))
             (dolist (cp (getf spec :clobbers))
               (remhash cp phys-val))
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

;;; ============================================================================
;;; Lowered-C Static-Subset Table-Driven Placement Chooser (ctil --emit to C99)
;;; Zero conses, zero closures, fixed typed arrays driven by host-model tables.
;;; ============================================================================

(defconstant +rp-max-regs+ 64)
(defconstant +rp-max-files+ 8)
(defconstant +rp-max-roles+ 8)
(defconstant +rp-max-proles+ 8)
(defconstant +rp-max-pairs+ 64)
(defconstant +rp-max-tiers+ 4)
(defconstant +rp-inf+ 1000000000)

(declaim (type u8 *rp-nfiles* *rp-nroles* *rp-nproles* *rp-ntiers* *rp-share-units*
               *rp-nregs* *rp-npairs*)
         (type (simple-array u8 (8)) *rp-fcap* *rp-cap* *rp-is-l0* *rp-used*)
         (type (simple-array u8 (4)) *rp-tier-fu* *rp-tier-lpu*)
         (type (simple-array u32 (64)) *rp-role-cost*)
         (type (simple-array u32 (512)) *rp-pair-cost* *rp-ucost*)
         (type (simple-array u32 (32)) *rp-tier-cost*)
         (type (simple-array u16 (512)) *rp-uses*)
         (type (simple-array u16 (64)) *rp-writes* *rp-pair-w*)
         (type (simple-array u8 (64)) *rp-pair-role* *rp-pair-a* *rp-pair-b*
               *rp-assign* *rp-tier-of* *rp-chosen* *rp-order*))

;; Host model table (populated from MAKE-HOST-FILE-MODEL at build/load time)
(defparameter *rp-nfiles* 1)
(defparameter *rp-nroles* 0)
(defparameter *rp-nproles* 0)
(defparameter *rp-ntiers* 0)
(defparameter *rp-share-units* 0)
(defparameter *rp-fcap* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-role-cost* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rp-pair-cost* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rp-is-l0* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-tier-fu* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 255))
(defparameter *rp-tier-lpu* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *rp-tier-cost* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))

;; Per-block input & scratch arrays (thread-local for concurrent JIT block compilation)
(define-tls *rp-nregs* *rp-npairs* *rp-cap* *rp-uses* *rp-writes*
            *rp-pair-role* *rp-pair-a* *rp-pair-b* *rp-pair-w*
            *rp-ucost* *rp-assign* *rp-used* *rp-tier-of* *rp-chosen* *rp-order*)
(defparameter *rp-nregs* 0)
(defparameter *rp-npairs* 0)
(defparameter *rp-cap* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-uses* (make-array 512 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *rp-writes* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *rp-pair-role* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-pair-a* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-pair-b* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-pair-w* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *rp-ucost* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rp-assign* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-used* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-tier-of* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-chosen* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-order* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))

(defun rp-rt-reset-block (nregs)
  "Reset per-block inputs for NREGS live registers and restore default file capacities."
  (declare (type u8 nregs))
  (setq *rp-nregs* nregs *rp-npairs* 0)
  (let ((nf *rp-nfiles*))
    (declare (type u8 nf))
    (dotimes (f nf)
      (setf (aref *rp-cap* f) (aref *rp-fcap* f))))
  (dotimes (i nregs)
    (setf (aref *rp-writes* i) 0)
    (dotimes (r 8)
      (setf (aref *rp-uses* (+ (* i 8) r)) 0)))
  nil)

(defun rp-rt-precompute ()
  "Precompute per-(register, file) unary costs in *RP-UCOST*."
  (let ((n *rp-nregs*) (nf *rp-nfiles*) (nr *rp-nroles*))
    (declare (type u8 n nf nr))
    (dotimes (i n)
      (dotimes (f nf)
        (let ((tot 0))
          (declare (type u32 tot))
          (dotimes (r nr)
            (let ((w (aref *rp-uses* (+ (* i 8) r))))
              (declare (type u16 w))
              (when (> w 0)
                (let ((rc (aref *rp-role-cost* (+ (* f 8) r))))
                  (declare (type u32 rc))
                  (if (>= rc +rp-inf+)
                      (setq tot +rp-inf+)
                      (let ((add (* (the u32 w) rc)))
                        (declare (type u32 add))
                        (if (>= (+ tot add) +rp-inf+)
                            (setq tot +rp-inf+)
                            (setq tot (+ tot add)))))))))
          (setf (aref *rp-ucost* (+ (* i 8) f)) tot)))))
  nil)

(defun rp-rt-tier-cost-at (f t1)
  "Lane-0 preserve cost for file F at 1-based tier T1 (0 = unshared -> 0)."
  (declare (type u8 f t1))
  (if (= t1 0) 0 (aref *rp-tier-cost* (+ (* f 4) (- t1 1)))))

(defun rp-rt-shared-cost ()
  "Exact lowered-C shared-unit lane-0 write preserve cost matching SHARED-WRITE-COST-OF."
  (let ((nt *rp-ntiers*))
    (declare (type u8 nt))
    (if (= nt 0)
        0
        (let ((n *rp-nregs*) (np *rp-npairs*) (units *rp-share-units*) (l0-cnt 0) (tot 0))
          (declare (type u8 n np units l0-cnt) (type u32 tot))
          (dotimes (i n)
            (setf (aref *rp-tier-of* i) 0)
            (when (/= (aref *rp-is-l0* (aref *rp-assign* i)) 0)
              (setq l0-cnt (+ l0-cnt 1))))
          ;; 1. Pair-op forced upper-lane sharing
          (dotimes (k np)
            (let* ((a (aref *rp-pair-a* k))
                   (b (aref *rp-pair-b* k))
                   (fa (aref *rp-assign* a))
                   (fb (aref *rp-assign* b)))
              (declare (type u8 a b fa fb))
              (when (/= (aref *rp-is-l0* fa) 0)
                (dotimes (ti nt)
                  (when (= fb (aref *rp-tier-fu* ti))
                    (let ((t1 (1+ ti)))
                      (declare (type u8 t1))
                      (when (> t1 (aref *rp-tier-of* a))
                        (setf (aref *rp-tier-of* a) t1))))))
              (when (/= (aref *rp-is-l0* fb) 0)
                (dotimes (ti nt)
                  (when (= fa (aref *rp-tier-fu* ti))
                    (let ((t1 (1+ ti)))
                      (declare (type u8 t1))
                      (when (> t1 (aref *rp-tier-of* b))
                        (setf (aref *rp-tier-of* b) t1))))))))
          ;; 2. Pigeonhole unit sharing (highest tier down)
          (dotimes (rev nt)
            (let* ((ti (- (1- nt) rev))
                   (t1 (1+ ti))
                   (fu (aref *rp-tier-fu* ti))
                   (lpu (aref *rp-tier-lpu* ti))
                   (hi-cnt 0)
                   (have 0))
              (declare (type u8 ti t1 fu lpu hi-cnt have))
              (dotimes (i n)
                (when (= (aref *rp-assign* i) fu) (setq hi-cnt (1+ hi-cnt)))
                (when (and (/= (aref *rp-is-l0* (aref *rp-assign* i)) 0)
                           (>= (aref *rp-tier-of* i) t1))
                  (setq have (1+ have))))
              (let* ((hi-units (if (> hi-cnt 0) (truncate (+ hi-cnt (1- lpu)) lpu) 0))
                     (sum-u (+ l0-cnt hi-units)))
                (declare (type u8 hi-units sum-u))
                (when (> sum-u units)
                  (let ((need (- sum-u units)))
                    (declare (type u8 need))
                    (when (> need have)
                      (let ((rem (- need have)))
                        (declare (type u8 rem))
                        (dotimes (step rem)
                          (let ((best-i 255) (best-d +rp-inf+))
                            (declare (type u8 best-i) (type u32 best-d))
                            (dotimes (i n)
                              (let ((fi (aref *rp-assign* i)))
                                (declare (type u8 fi))
                                (when (and (/= (aref *rp-is-l0* fi) 0)
                                           (< (aref *rp-tier-of* i) t1))
                                  (let* ((c-new (rp-rt-tier-cost-at fi t1))
                                         (c-old (rp-rt-tier-cost-at fi (aref *rp-tier-of* i)))
                                         (d (* (the u32 (aref *rp-writes* i))
                                               (if (> c-new c-old) (- c-new c-old) 0))))
                                    (declare (type u32 c-new c-old d))
                                    (when (< d best-d)
                                      (setq best-d d best-i i))))))
                            (when (< best-i n)
                              (setf (aref *rp-tier-of* best-i) t1)))))))))))
          ;; 3. Sum write-preserve cost once per lane-0 resident
          (dotimes (i n)
            (let ((t1 (aref *rp-tier-of* i)))
              (declare (type u8 t1))
              (when (> t1 0)
                (setq tot (+ tot (* (the u32 (aref *rp-writes* i))
                                    (rp-rt-tier-cost-at (aref *rp-assign* i) t1)))))))
          tot))))

(defun rp-rt-total-cost ()
  "Exact total placement cost (unary + pair + shared-unit lane-0 write preserve) for *RP-ASSIGN*."
  (let ((n *rp-nregs*) (np *rp-npairs*) (tot 0))
    (declare (type u8 n np) (type u32 tot))
    (dotimes (i n)
      (setq tot (+ tot (aref *rp-ucost* (+ (* i 8) (aref *rp-assign* i))))))
    (dotimes (k np)
      (let* ((pr (aref *rp-pair-role* k))
             (fa (aref *rp-assign* (aref *rp-pair-a* k)))
             (fb (aref *rp-assign* (aref *rp-pair-b* k)))
             (w (aref *rp-pair-w* k)))
        (declare (type u8 pr fa fb) (type u16 w))
        (setq tot (+ tot (* (the u32 w) (aref *rp-pair-cost* (+ (* pr 64) (* fa 8) fb)))))))
    (+ tot (rp-rt-shared-cost))))

(defun rp-rt-choose ()
  "Table-driven lowered-C register placement chooser: regret-ordered greedy initialization
   followed by 1-opt move, 2-opt swap, and pair-joint-move local search to fixpoint.
   Leaves optimal file indices in *RP-ASSIGN* and returns the total cost."
  (let ((n *rp-nregs*) (nf *rp-nfiles*) (np *rp-npairs*) (spill (- *rp-nfiles* 1)))
    (declare (type u8 n nf np spill))
    (when (= n 0) (return-from rp-rt-choose 0))
    (rp-rt-precompute)
    (dotimes (f nf) (setf (aref *rp-used* f) 0))
    (dotimes (i n)
      (setf (aref *rp-assign* i) spill
            (aref *rp-chosen* i) 0))
    (setf (aref *rp-used* spill) n)
    ;; Compute descending regret order (2nd-best feasible unary minus best feasible unary)
    (dotimes (step n)
      (let ((best-i 0) (best-reg 0) (found 0))
        (declare (type u8 best-i found) (type u32 best-reg))
        (dotimes (i n)
          (when (= (aref *rp-chosen* i) 0)
            (let ((c1 +rp-inf+) (c2 +rp-inf+))
              (declare (type u32 c1 c2))
              (dotimes (f nf)
                (when (or (= f spill) (> (aref *rp-cap* f) 0))
                  (let ((c (aref *rp-ucost* (+ (* i 8) f))))
                    (declare (type u32 c))
                    (cond ((< c c1) (setq c2 c1 c1 c))
                          ((< c c2) (setq c2 c))))))
              (let ((reg (if (< c2 +rp-inf+) (- c2 c1) 0)))
                (declare (type u32 reg))
                (when (or (= found 0) (> reg best-reg))
                  (setq found 1 best-reg reg best-i i))))))
        (setf (aref *rp-order* step) best-i
              (aref *rp-chosen* best-i) 1)))
    ;; Phase 1: Regret-ordered greedy placement using exact total cost
    (dotimes (step n)
      (let* ((i (aref *rp-order* step))
             (best-f spill)
             (best-c (rp-rt-total-cost)))
        (declare (type u8 i best-f) (type u32 best-c))
        (dotimes (f spill)
          (when (< (aref *rp-used* f) (aref *rp-cap* f))
            (setf (aref *rp-assign* i) f
                  (aref *rp-used* spill) (- (aref *rp-used* spill) 1)
                  (aref *rp-used* f) (+ (aref *rp-used* f) 1))
            (let ((c (rp-rt-total-cost)))
              (declare (type u32 c))
              (when (< c best-c)
                (setq best-c c best-f f)))
            (setf (aref *rp-assign* i) spill
                  (aref *rp-used* f) (- (aref *rp-used* f) 1)
                  (aref *rp-used* spill) (+ (aref *rp-used* spill) 1))))
        (when (/= best-f spill)
          (setf (aref *rp-assign* i) best-f
                (aref *rp-used* spill) (- (aref *rp-used* spill) 1)
                (aref *rp-used* best-f) (+ (aref *rp-used* best-f) 1)))))
    ;; Phase 2: 1-opt moves, 2-opt swaps, and pair-joint moves to fixpoint
    (let ((base-c (rp-rt-total-cost)))
      (declare (type u32 base-c))
      (loop
        (let ((improved 0))
          (declare (type u8 improved))
          ;; 1-opt moves
          (dotimes (i n)
            (let ((old (aref *rp-assign* i)))
              (declare (type u8 old))
              (dotimes (f nf)
                (when (and (/= f old)
                           (or (= f spill) (< (aref *rp-used* f) (aref *rp-cap* f))))
                  (setf (aref *rp-assign* i) f
                        (aref *rp-used* old) (- (aref *rp-used* old) 1)
                        (aref *rp-used* f) (+ (aref *rp-used* f) 1))
                  (let ((c (rp-rt-total-cost)))
                    (declare (type u32 c))
                    (if (< c base-c)
                        (setq base-c c old f improved 1)
                        (setf (aref *rp-assign* i) old
                              (aref *rp-used* f) (- (aref *rp-used* f) 1)
                              (aref *rp-used* old) (+ (aref *rp-used* old) 1))))))))
          ;; 2-opt swaps
          (dotimes (i n)
            (let ((j (1+ i)))
              (declare (type u8 j))
              (loop
                (when (>= j n) (return))
                (let ((fi (aref *rp-assign* i)) (fj (aref *rp-assign* j)))
                  (declare (type u8 fi fj))
                  (when (/= fi fj)
                    (setf (aref *rp-assign* i) fj (aref *rp-assign* j) fi)
                    (let ((c (rp-rt-total-cost)))
                      (declare (type u32 c))
                      (if (< c base-c)
                          (setq base-c c improved 1)
                          (setf (aref *rp-assign* i) fi (aref *rp-assign* j) fj)))))
                (setq j (1+ j)))))
          ;; Pair-joint moves for active fusion pairs
          (dotimes (k np)
            (let* ((a (aref *rp-pair-a* k))
                   (b (aref *rp-pair-b* k))
                   (oa (aref *rp-assign* a))
                   (ob (aref *rp-assign* b)))
              (declare (type u8 a b oa ob))
              (when (/= a b)
                (setf (aref *rp-used* oa) (- (aref *rp-used* oa) 1)
                      (aref *rp-used* ob) (- (aref *rp-used* ob) 1))
                (let ((best-fa oa) (best-fb ob))
                  (declare (type u8 best-fa best-fb))
                  (dotimes (fa nf)
                    (when (or (= fa spill) (< (aref *rp-used* fa) (aref *rp-cap* fa)))
                      (setf (aref *rp-assign* a) fa
                            (aref *rp-used* fa) (+ (aref *rp-used* fa) 1))
                      (dotimes (fb nf)
                        (when (or (= fb spill) (< (aref *rp-used* fb) (aref *rp-cap* fb)))
                          (setf (aref *rp-assign* b) fb
                                (aref *rp-used* fb) (+ (aref *rp-used* fb) 1))
                          (let ((c (rp-rt-total-cost)))
                            (declare (type u32 c))
                            (when (< c base-c)
                              (setq base-c c best-fa fa best-fb fb improved 1)))
                          (setf (aref *rp-used* fb) (- (aref *rp-used* fb) 1))))
                      (setf (aref *rp-used* fa) (- (aref *rp-used* fa) 1))))
                  (setf (aref *rp-assign* a) best-fa
                        (aref *rp-assign* b) best-fb
                        (aref *rp-used* best-fa) (+ (aref *rp-used* best-fa) 1)
                        (aref *rp-used* best-fb) (+ (aref *rp-used* best-fb) 1)))))
            ;; Pair-with-eviction: when a file FA is full, evict resident C to free a slot for pair (A, B)
            (let ((a (aref *rp-pair-a* k))
                  (b (aref *rp-pair-b* k)))
              (declare (type u8 a b))
              (when (/= a b)
                (dotimes (side 2)
                  (let* ((u (if (= side 0) a b))
                         (v (if (= side 0) b a))
                         (ou (aref *rp-assign* u))
                         (ov (aref *rp-assign* v)))
                    (declare (type u8 u v ou ov))
                    (dotimes (c n)
                      (when (and (/= c u) (/= c v))
                        (let ((oc (aref *rp-assign* c)))
                          (declare (type u8 oc))
                          (when (and (/= oc spill) (/= oc ou)
                                     (= (aref *rp-used* oc) (aref *rp-cap* oc)))
                            (setf (aref *rp-used* ou) (- (aref *rp-used* ou) 1)
                                  (aref *rp-used* ov) (- (aref *rp-used* ov) 1)
                                  (aref *rp-used* oc) (- (aref *rp-used* oc) 1))
                            (let ((best-fu ou) (best-fv ov) (best-fc oc))
                              (declare (type u8 best-fu best-fv best-fc))
                              ;; Put u into c's freed file oc, move c to fc, move v to fv
                              (setf (aref *rp-assign* u) oc
                                    (aref *rp-used* oc) (+ (aref *rp-used* oc) 1))
                              (dotimes (fc nf)
                                (when (and (/= fc oc)
                                           (or (= fc spill) (< (aref *rp-used* fc) (aref *rp-cap* fc))))
                                  (setf (aref *rp-assign* c) fc
                                        (aref *rp-used* fc) (+ (aref *rp-used* fc) 1))
                                  (dotimes (fv nf)
                                    (when (or (= fv spill) (< (aref *rp-used* fv) (aref *rp-cap* fv)))
                                      (setf (aref *rp-assign* v) fv
                                            (aref *rp-used* fv) (+ (aref *rp-used* fv) 1))
                                      (let ((cost (rp-rt-total-cost)))
                                        (declare (type u32 cost))
                                        (when (< cost base-c)
                                          (setq base-c cost best-fu oc best-fv fv best-fc fc improved 1)))
                                      (setf (aref *rp-used* fv) (- (aref *rp-used* fv) 1))))
                                  (setf (aref *rp-used* fc) (- (aref *rp-used* fc) 1))))
                              (setf (aref *rp-used* oc) (- (aref *rp-used* oc) 1)
                                    (aref *rp-assign* u) best-fu
                                    (aref *rp-assign* v) best-fv
                                    (aref *rp-assign* c) best-fc
                                    (aref *rp-used* best-fu) (+ (aref *rp-used* best-fu) 1)
                                    (aref *rp-used* best-fv) (+ (aref *rp-used* best-fv) 1)
                                    (aref *rp-used* best-fc) (+ (aref *rp-used* best-fc) 1))
                              (setq ou best-fu ov best-fv)))))))))))
          (when (= improved 0) (return))))
      base-c)))

;;; ============================================================================
;;; Lowered-C Static-Subset Block/Loop Execution Weight Collector
;;; Zero allocation: accumulates weighted read, write, call-barrier,
;;; upper-clobber, and fusion-pair counts across straight-line blocks and loops
;;; and emits them directly into RP-RT-CHOOSE.
;;; ============================================================================

(defconstant +rp-wt-max-scale+ 1000)
(defconstant +rp-wt-max-count+ 10000)

(declaim (type u8 *rp-wt-nregs* *rp-wt-npairs*)
         (type u16 *rp-wt-scale*)
         (type (simple-array u16 (64)) *rp-wt-reads* *rp-wt-writes* *rp-wt-calls* *rp-wt-uclobs* *rp-wt-pair-w*)
         (type (simple-array u8 (64)) *rp-wt-first* *rp-wt-dirty* *rp-wt-pair-role* *rp-wt-pair-a* *rp-wt-pair-b*))

(defparameter *rp-wt-nregs* 0)
(defparameter *rp-wt-npairs* 0)
(defparameter *rp-wt-scale* 1)
(defparameter *rp-wt-reads* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *rp-wt-writes* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *rp-wt-calls* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *rp-wt-uclobs* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *rp-wt-first* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-wt-dirty* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-wt-pair-role* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-wt-pair-a* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-wt-pair-b* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rp-wt-pair-w* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))

(defun rp-wt-loop-scale (depth back-edge)
  "Static execution weight multiplier for loop nesting DEPTH and self/backward-branch BACK-EDGE (0 or 1):
   1 for straight-line, 8 for a single back-edge self-loop, 10^DEPTH (capped at +RP-WT-MAX-SCALE+)."
  (declare (type u8 depth back-edge))
  (case depth
    (0 (if (/= back-edge 0) 8 1))
    (1 10)
    (2 100)
    (t +rp-wt-max-scale+)))

(defun rp-wt-add-sat (cur delta)
  "Saturating u16 addition capped at +RP-WT-MAX-COUNT+ so weighted cost sums never overflow u32."
  (declare (type u16 cur delta))
  (let ((s (+ (the u32 cur) (the u32 delta))))
    (declare (type u32 s))
    (if (> s +rp-wt-max-count+) +rp-wt-max-count+ s)))

(defun rp-wt-begin (nregs scale)
  "Reset weight accumulators for NREGS active guest registers at execution weight SCALE."
  (declare (type u8 nregs) (type u16 scale))
  (let ((n (if (> nregs +rp-max-regs+) +rp-max-regs+ nregs)))
    (declare (type u8 n))
    (setq *rp-wt-nregs* n *rp-wt-npairs* 0 *rp-wt-scale* (if (= scale 0) 1 scale))
    (dotimes (i n)
      (setf (aref *rp-wt-reads* i) 0
            (aref *rp-wt-writes* i) 0
            (aref *rp-wt-calls* i) 0
            (aref *rp-wt-uclobs* i) 0
            (aref *rp-wt-first* i) 0
            (aref *rp-wt-dirty* i) 0)))
  nil)

(defun rp-wt-read (reg weight)
  "Record a read of active guest register REG with execution weight WEIGHT."
  (declare (type u8 reg) (type u16 weight))
  (when (and (< reg *rp-wt-nregs*) (> weight 0))
    (setf (aref *rp-wt-reads* reg) (rp-wt-add-sat (aref *rp-wt-reads* reg) weight))
    (when (= (aref *rp-wt-first* reg) 0)
      (setf (aref *rp-wt-first* reg) 1)))
  nil)

(defun rp-wt-write (reg weight)
  "Record a write of active guest register REG with execution weight WEIGHT."
  (declare (type u8 reg) (type u16 weight))
  (when (and (< reg *rp-wt-nregs*) (> weight 0))
    (setf (aref *rp-wt-writes* reg) (rp-wt-add-sat (aref *rp-wt-writes* reg) weight)
          (aref *rp-wt-dirty* reg) 1)
    (when (= (aref *rp-wt-first* reg) 0)
      (setf (aref *rp-wt-first* reg) 2)))
  nil)

(defun rp-wt-call (live-mask weight)
  "Record a call/helper barrier of execution weight WEIGHT across every register bit in LIVE-MASK."
  (declare (type u64 live-mask) (type u16 weight))
  (when (> weight 0)
    (let ((n *rp-wt-nregs*))
      (declare (type u8 n))
      (dotimes (i n)
        (when (logbitp i live-mask)
          (setf (aref *rp-wt-calls* i) (rp-wt-add-sat (aref *rp-wt-calls* i) weight))))))
  nil)

(defun rp-wt-upper-clobber (live-mask weight)
  "Record an upper-lane-zeroing barrier of execution weight WEIGHT across LIVE-MASK."
  (declare (type u64 live-mask) (type u16 weight))
  (when (> weight 0)
    (let ((n *rp-wt-nregs*))
      (declare (type u8 n))
      (dotimes (i n)
        (when (logbitp i live-mask)
          (setf (aref *rp-wt-uclobs* i) (rp-wt-add-sat (aref *rp-wt-uclobs* i) weight))))))
  nil)

(defun rp-wt-fusion (prole a b weight)
  "Record a fusible pair operation (PROLE, A, B) with execution weight WEIGHT (symmetric, summing duplicates)."
  (declare (type u8 prole a b) (type u16 weight))
  (when (and (< a *rp-wt-nregs*) (< b *rp-wt-nregs*) (/= a b) (> weight 0))
    (let ((lo (if (< a b) a b))
          (hi (if (< a b) b a))
          (np *rp-wt-npairs*)
          (found 0))
      (declare (type u8 lo hi np found))
      (dotimes (k np)
        (when (and (= (aref *rp-wt-pair-role* k) prole)
                   (= (aref *rp-wt-pair-a* k) lo)
                   (= (aref *rp-wt-pair-b* k) hi))
          (setf (aref *rp-wt-pair-w* k) (rp-wt-add-sat (aref *rp-wt-pair-w* k) weight))
          (setq found 1)))
      (when (and (= found 0) (< np +rp-max-pairs+))
        (setf (aref *rp-wt-pair-role* np) prole
              (aref *rp-wt-pair-a* np) lo
              (aref *rp-wt-pair-b* np) hi
              (aref *rp-wt-pair-w* np) (rp-wt-add-sat 0 weight)
              *rp-wt-npairs* (1+ np)))))
  nil)

(defun rp-wt-emit-to-chooser (read-role write-role call-role uclob-role)
  "Transfer collected block/loop weights from *RP-WT-* into *RP-* inputs for RP-RT-CHOOSE.
   Pass 255 for any unused role index."
  (declare (type u8 read-role write-role call-role uclob-role))
  (let ((n *rp-wt-nregs*) (np *rp-wt-npairs*))
    (declare (type u8 n np))
    (rp-rt-reset-block n)
    (dotimes (i n)
      (when (< read-role 8)
        (setf (aref *rp-uses* (+ (* i 8) read-role)) (aref *rp-wt-reads* i)))
      (when (< write-role 8)
        (setf (aref *rp-uses* (+ (* i 8) write-role)) (aref *rp-wt-writes* i)))
      (when (< call-role 8)
        (setf (aref *rp-uses* (+ (* i 8) call-role)) (aref *rp-wt-calls* i)))
      (when (< uclob-role 8)
        (setf (aref *rp-uses* (+ (* i 8) uclob-role)) (aref *rp-wt-uclobs* i)))
      (setf (aref *rp-writes* i) (aref *rp-wt-writes* i)))
    (dotimes (k np)
      (setf (aref *rp-pair-role* k) (aref *rp-wt-pair-role* k)
            (aref *rp-pair-a* k) (aref *rp-wt-pair-a* k)
            (aref *rp-pair-b* k) (aref *rp-wt-pair-b* k)
            (aref *rp-pair-w* k) (aref *rp-wt-pair-w* k)))
    (setq *rp-npairs* np))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun rp-compile-model (model roles pair-roles)
    "Compile declarative HOST-FILE-MODEL into the lowered-C static tables (*RP-*).
     Returns (values file-vec role-vec pair-role-vec)."
    (let* ((fnames (append (getf model :file-names) (list :spill)))
           (nf (length fnames))
           (nr (length roles))
           (npr (length pair-roles))
           (fvec (coerce fnames 'vector))
           (rvec (coerce roles 'vector))
           (prvec (coerce pair-roles 'vector)))
      (when (> nf +rp-max-files+) (error "rp-compile-model: ~D files exceeds +rp-max-files+" nf))
      (when (> nr +rp-max-roles+) (error "rp-compile-model: ~D roles exceeds +rp-max-roles+" nr))
      (when (> npr +rp-max-proles+) (error "rp-compile-model: ~D pair-roles exceeds +rp-max-proles+" npr))
      (setq *rp-nfiles* nf *rp-nroles* nr *rp-nproles* npr *rp-ntiers* 0 *rp-share-units* 0)
      (dotimes (f +rp-max-files+)
        (setf (aref *rp-fcap* f) 0 (aref *rp-is-l0* f) 0))
      (dotimes (f nf)
        (let ((fn (svref fvec f)))
          (setf (aref *rp-fcap* f) (if (eq fn :spill) 255 (min 254 (host-file-capacity model fn))))
          (dotimes (r nr)
            (multiple-value-bind (c mv) (host-role-cost model fn (svref rvec r))
              (declare (ignore mv))
              (setf (aref *rp-role-cost* (+ (* f 8) r)) (min c +rp-inf+))))))
      (dotimes (pr npr)
        (let ((prole (svref prvec pr)))
          (dotimes (fa nf)
            (dotimes (fb nf)
              (setf (aref *rp-pair-cost* (+ (* pr 64) (* fa 8) fb))
                    (min (host-pair-cost model prole (svref fvec fa) (svref fvec fb)) +rp-inf+))))))
      (let ((pool (first (getf model :unit-shares))))
        (when pool
          (let* ((l0s (getf pool :lane0))
                 (tiers (getf pool :tiers))
                 (nt (length tiers)))
            (when (> nt +rp-max-tiers+) (error "rp-compile-model: ~D tiers exceeds +rp-max-tiers+" nt))
            (setq *rp-ntiers* nt *rp-share-units* (getf pool :units))
            (dotimes (f nf)
              (when (member (svref fvec f) l0s :test #'eq)
                (setf (aref *rp-is-l0* f) 1)))
            (dotimes (ti nt)
              (let* ((tr (nth ti tiers))
                     (fu-idx (position (first tr) fvec :test #'eq)))
                (setf (aref *rp-tier-fu* ti) (or fu-idx 255)
                      (aref *rp-tier-lpu* ti) (second tr))
                (dotimes (f nf)
                  (setf (aref *rp-tier-cost* (+ (* f 4) ti))
                        (unit-share-tier-cost tiers (svref fvec f) ti))))))))
      (values fvec rvec prvec)))

  (defun rp-run-rt-chooser (model profiles &key pair-ops reserve-temps)
    "Run the lowered-C table-driven chooser RP-RT-CHOOSE on MODEL and PROFILES (single live-block
     scope) and package its assignments via BUILD-PLACEMENT-RESULT for direct differential checks
     against SOLVE-REGISTER-PLACEMENT."
    (let* ((pair-ops (active-pair-ops model pair-ops))
           (roles nil)
           (proles nil))
      (dolist (p profiles)
        (dolist (u (getf p :uses)) (pushnew (car u) roles :test #'eq)))
      (dolist (po pair-ops) (pushnew (first po) proles :test #'eq))
      (setq roles (nreverse roles) proles (nreverse proles))
      (multiple-value-bind (fvec rvec prvec) (rp-compile-model model roles proles)
        (let* ((n (length profiles))
               (nf (length fvec))
               (pvec (coerce profiles 'vector))
               (name-to-idx (make-hash-table :test 'eq)))
          (when (> n +rp-max-regs+) (error "rp-run-rt-chooser: ~D regs exceeds +rp-max-regs+" n))
          (setq *rp-nregs* n)
          (dotimes (f nf)
            (let ((fn (svref fvec f)))
              (setf (aref *rp-cap* f)
                    (if (eq fn :spill) 255 (min 254 (effective-file-capacity model fn reserve-temps))))))
          (dotimes (i n)
            (let ((p (svref pvec i)))
              (setf (gethash (getf p :name) name-to-idx) i
                    (aref *rp-writes* i) (profile-write-weight p))
              (dotimes (r (length rvec))
                (setf (aref *rp-uses* (+ (* i 8) r))
                      (or (cdr (assoc (svref rvec r) (getf p :uses) :test #'eq)) 0)))))
          (let ((np 0))
            (dolist (po pair-ops)
              (let ((i1 (gethash (second po) name-to-idx))
                    (i2 (gethash (third po) name-to-idx))
                    (pri (position (first po) prvec :test #'eq)))
                (when (and i1 i2 (/= i1 i2) pri (< np +rp-max-pairs+))
                  (setf (aref *rp-pair-role* np) pri
                        (aref *rp-pair-a* np) i1
                        (aref *rp-pair-b* np) i2
                        (aref *rp-pair-w* np) (fourth po))
                  (incf np))))
            (setq *rp-npairs* np))
          (rp-rt-choose)
          (let ((assign (make-array n)))
            (dotimes (i n) (setf (svref assign i) (svref fvec (aref *rp-assign* i))))
            (build-placement-result model profiles assign pair-ops reserve-temps :rt-table 1))))))

  (defun rp-wt-to-profiles (read-role write-role call-role uclob-role pair-role-names &key (width 128))
    "Convert the current *RP-WT-* weight accumulators into (VALUES profiles pair-ops) for
     differential checking against SOLVE-REGISTER-PLACEMENT :backend :sat."
    (let* ((n *rp-wt-nregs*)
           (np *rp-wt-npairs*)
           (prvec (coerce pair-role-names 'vector))
           (names (loop for i below n collect (intern (format nil "G~D" i) :keyword)))
           (nvec (coerce names 'vector))
           (profiles nil)
           (pair-ops nil))
      (dotimes (i n)
        (let ((u nil)
              (rd (aref *rp-wt-reads* i))
              (wr (aref *rp-wt-writes* i))
              (cl (aref *rp-wt-calls* i))
              (uc (aref *rp-wt-uclobs* i)))
          (when (and read-role (> rd 0)) (push (cons read-role rd) u))
          (when (and write-role (> wr 0)) (push (cons write-role wr) u))
          (when (and call-role (> cl 0)) (push (cons call-role cl) u))
          (when (and uclob-role (> uc 0)) (push (cons uclob-role uc) u))
          (push (make-guest-reg-profile :name (svref nvec i) :width width :uses (nreverse u)) profiles)))
      (dotimes (k np)
        (let ((pri (aref *rp-wt-pair-role* k))
              (a (aref *rp-wt-pair-a* k))
              (b (aref *rp-wt-pair-b* k))
              (w (aref *rp-wt-pair-w* k)))
          (when (and (< pri (length prvec)) (> w 0))
            (push (list (svref prvec pri) (svref nvec a) (svref nvec b) w) pair-ops))))
      (values (nreverse profiles) (nreverse pair-ops)))))

(defmacro define-regplace-rt-table (fn-name model-form roles pair-roles)
  "Compile declarative HOST-FILE-MODEL (evaluated at macroexpand time) into a zero-allocation
   static-subset initializer function FN-NAME that populates *RP-* tables in lowered C99."
  (let* ((model (eval model-form))
         (fnames (append (getf model :file-names) (list :spill)))
         (nf (length fnames))
         (nr (length roles))
         (npr (length pair-roles))
         (pool (first (getf model :unit-shares)))
         (l0s (and pool (getf pool :lane0)))
         (tiers (and pool (getf pool :tiers)))
         (nt (length tiers))
         (units (if pool (getf pool :units) 0))
         (forms nil))
    (when (> nf +rp-max-files+) (error "define-regplace-rt-table: ~D files exceeds +rp-max-files+" nf))
    (when (> nr +rp-max-roles+) (error "define-regplace-rt-table: ~D roles exceeds +rp-max-roles+" nr))
    (when (> npr +rp-max-proles+) (error "define-regplace-rt-table: ~D pair-roles exceeds +rp-max-proles+" npr))
    (when (> nt +rp-max-tiers+) (error "define-regplace-rt-table: ~D tiers exceeds +rp-max-tiers+" nt))
    (push `(setq *rp-nfiles* ,nf *rp-nroles* ,nr *rp-nproles* ,npr *rp-ntiers* ,nt *rp-share-units* ,units) forms)
    (dotimes (f +rp-max-files+)
      (push `(setf (aref *rp-fcap* ,f) 0 (aref *rp-cap* ,f) 0 (aref *rp-is-l0* ,f) 0) forms))
    (loop for fn in fnames for f from 0
          for cap = (if (eq fn :spill) 255 (min 254 (host-file-capacity model fn)))
          do (push `(setf (aref *rp-fcap* ,f) ,cap (aref *rp-cap* ,f) ,cap) forms)
             (when (member fn l0s :test #'eq)
               (push `(setf (aref *rp-is-l0* ,f) 1) forms))
             (loop for rl in roles for r from 0
                   for c = (min (nth-value 0 (host-role-cost model fn rl)) +rp-inf+)
                   do (push `(setf (aref *rp-role-cost* ,(+ (* f 8) r)) ,c) forms)))
    (loop for prole in pair-roles for pr from 0
          do (loop for fa in fnames for ia from 0
                   do (loop for fb in fnames for ib from 0
                            for c = (min (host-pair-cost model prole fa fb) +rp-inf+)
                            do (push `(setf (aref *rp-pair-cost* ,(+ (* pr 64) (* ia 8) ib)) ,c) forms))))
    (loop for tr in tiers for ti from 0
          for fu-idx = (or (position (first tr) fnames :test #'eq) 255)
          do (push `(setf (aref *rp-tier-fu* ,ti) ,fu-idx (aref *rp-tier-lpu* ,ti) ,(second tr)) forms)
             (loop for fn in fnames for f from 0
                   for tc = (unit-share-tier-cost tiers fn ti)
                   do (push `(setf (aref *rp-tier-cost* ,(+ (* f 4) ti)) ,tc) forms)))
    `(defun ,fn-name ()
       ,@(nreverse forms)
       nil)))
