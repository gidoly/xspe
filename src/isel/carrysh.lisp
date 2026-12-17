;;;; carrysh.lisp - universal carry-chain and double-width shift tile derivation from DEFINSN/DEFX86, SAT-proved.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Host-neutral derivation of carry-in/carry-out arithmetic tiles (ADC/SBB on IA-32 and x86-64,
;;;; ADDS/ADCS/SUBS/SBCS on A64, addc/adde/subfc/subfe on PowerPC/PPU) and double-width shift tiles
;;;; (SHLD/SHRD on IA-32 and x86-64, EXTR on A64) directly from each ISA's declarative DEFINSN or
;;;; DEFX86 semantics via GUEST-WRITES / SYMEXEC, with bit-exact SAT verification (PROVE-SAME).
;;;;
;;;; Also provides FUSE-WIDE-LIMB-CHAIN to fuse split wide-guest expressions (64-bit PPU/MIPS/A64 or
;;;; 128-bit SPU/VU from split.lisp) onto any host's derived carry-chain or double-shift tiles
;;;; (falling back cleanly to software carry on flagless hosts such as RV64 and CDC 6600).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(dshift-unify-hook unroll-bit-loops
            x86-dshift-tiles definsn-dshift-tiles host-dshift-tiles prove-dshift-tile
            x86-mode-carry-tiles x86-mode-carry-chains definsn-carry-chains
            host-carry-chains host-carry-tiles
            fuse-wide-limb-chain)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; ---- universal carry/borrow-chain algebraic rewrites (all hosts, SAT-proved) ---------
  ;; Bridge split.lisp's unsigned-compare carry/borrow spellings ((b2i (< s0 a0)) and
  ;; (b2i (< a0 b0))) to host carry-chain and (:cf ...) tile bodies ((carry-out ...),
  ;; (borrow-out ...), and x86/IA-32 SBB's (- dest (+ src cf))).

  (defrewrite add-lt-is-borrow (w a b c d)
    (wrap w (+ a b (b2i (< c d))))
    (wrap w (+ a b (borrow-out w c d)))
    :widths ((c w) (d w)))

  (defrewrite add-carry-lt-is-carry-out (w a b c d)
    (wrap w (+ a b (b2i (< (wrap w (+ c d)) c))))
    (wrap w (+ a b (carry-out w c d)))
    :widths ((c w)))

  (defrewrite sub-lt-is-borrow-flat (w a b c d)
    (wrap w (- a b (b2i (< c d))))
    (wrap w (- a b (borrow-out w c d)))
    :widths ((c w) (d w)))

  (defrewrite sub-lt-is-borrow-group (w a b c d)
    (wrap w (- a b (b2i (< c d))))
    (wrap w (- a (+ b (borrow-out w c d))))
    :widths ((c w) (d w)))

  ;; ---- host-neutral unification helper for double-shift count expressions ---------------
  ;; Double-width shifts repeat their shift count variable under a view and an arithmetic
  ;; offset, e.g. (wrap 5 k) alongside (- (wrap 5 k) 32) or (- 32 (wrap 5 k)). For a constant
  ;; shift amount (say k = 13), SIMP folds (- 13 32) to -19 and (- 32 13) to 19; this helper
  ;; unifies both repeated viewed variables and constant-offset count terms consistently.

  (defun dshift-count-wrap-p (x vars)
    "is X a double-shift count wrapper (wrap cw var) with cw in (5 6) and var in VARS?"
    (and (consp x) (eq (car x) 'wrap) (= (length x) 3)
         (member (second x) '(5 6))
         (member (third x) vars)))

  (defun dshift-unify-hook (pattern subject vars bindings)
    "unify double-shift count patterns (wrap cw k), (- (wrap cw k)), (- (wrap cw k) 2^cw),
     and (- 2^cw (wrap cw k)) (cw in 5, 6) against integer or static count subjects, checking
     consistency when k is already bound. Never matches bare arithmetic tiles like DEC (- x 1)."
    (flet ((bind-count (w var val)
             (let ((b (assoc var bindings)))
               (cond
                 ((integerp val)
                  (if (and (>= val 0) (< val (ash 1 w)))
                      (cond ((null b) (acons var val bindings))
                            ((eql (cdr b) val) bindings)
                            (t :none))
                      :none))
                 ((static-p val)
                  (multiple-value-bind (lo hi) (const-range val)
                    (if (and lo hi (>= lo 0) (< hi (ash 1 w)))
                        (cond ((null b) (acons var val bindings))
                              ((equal (cdr b) val) bindings)
                              (t :none))
                        :none)))
                 ((or (and (uwidth val) (<= (uwidth val) w))
                      (modular-wrap-fit-p val w))
                  (cond ((null b) (acons var val bindings))
                        ((equal (cdr b) val) bindings)
                        (t :none)))
                 (t :none)))))
      (cond
        ((and (consp pattern) (eq (car pattern) '-) (= (length pattern) 3) (integerp subject))
         (cond ((and (dshift-count-wrap-p (second pattern) vars)
                     (eql (third pattern) (ash 1 (second (second pattern)))))
                (bind-count (second (second pattern)) (third (second pattern))
                            (+ subject (third pattern))))
               ((and (dshift-count-wrap-p (third pattern) vars)
                     (eql (second pattern) (ash 1 (second (third pattern)))))
                (bind-count (second (third pattern)) (third (third pattern))
                            (- (second pattern) subject)))
               (t :none)))
        ((and (consp pattern) (eq (car pattern) '-) (= (length pattern) 2) (integerp subject)
              (dshift-count-wrap-p (second pattern) vars))
         (bind-count (second (second pattern)) (third (second pattern)) (- subject)))
        ((and (consp pattern) (eq (car pattern) 'wrap) (= (length pattern) 3)
              (integerp (second pattern)) (member (third pattern) vars))
         (bind-count (second pattern) (third pattern) subject))
        (t :none))))

  (defun dshift-unify-hook-opens (pattern vars)
    "may DSHIFT-UNIFY-HOOK bind PATTERN: a difference or a negation, or (wrap w v)"
    (and (consp pattern)
         (or (and (eq (car pattern) '-) (member (length pattern) '(2 3)))
             (and (eq (car pattern) 'wrap) (= (length pattern) 3) (integerp (second pattern))
                  (member (third pattern) vars) t))))

  (define-unify-hook-opens dshift-unify-hook dshift-unify-hook-opens)

  ;; ---- bit-loop symbolic unroller for DEFX86 double-shift forms (SHLD / SHRD) -----------
  ;; Intel SDM describes SHLD and SHRD with bit-by-bit (loop for i from A to/downto B do
  ;; (setq tempdest (dpb ...))) over COUNT = (wrap cw src2). For any concrete shift count k
  ;; in 0 .. W-1, UNROLL-BIT-LOOPS resolves COUNT = k, unfolds the constant-bound bit loops
  ;; into straight-line DPBs, and passes the result to SYMEXEC so PROVE-SAME can verify the
  ;; closed-form double-shift body bit-for-bit against the DEFX86 specification.

  (defun fold-const-int (x env)
    "evaluate integer arithmetic/comparison expression X under scalar constant alist ENV,
     or return (values nil nil) if X is not statically determined"
    (cond
      ((integerp x) (values x t))
      ((member x '(t nil)) (values x t))
      ((symbolp x)
       (let ((hit (assoc x env)))
         (if hit (values (cdr hit) t) (values nil nil))))
      ((and (consp x) (member (car x) '(+ - * wrap logand logior logxor ash = /= < <= > >=)))
       (let ((vals nil) (ok t))
         (dolist (a (cdr x))
           (multiple-value-bind (v k) (fold-const-int a env)
             (if k (push v vals) (setq ok nil))))
         (if ok
             (values (apply (case (car x)
                              (wrap (lambda (w v) (ldb (byte w 0) v)))
                              (t (car x)))
                            (nreverse vals))
                     t)
             (values nil nil))))
      (t (values nil nil))))

  (defun subst-sym-val (x sym val)
    "substitute integer VAL for symbol SYM inside expression X (respecting quote)"
    (cond ((eq x sym) val)
          ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (cons (subst-sym-val (car x) sym val) (subst-sym-val (cdr x) sym val)))))

  (defun unroll-bit-loops (forms const-env)
    "unroll constant-bound (loop for VAR from A to/downto B do BODY...) forms and fold
     constant IF/WHEN/UNLESS guards in FORMS under initial scalar constant alist CONST-ENV"
    (let ((env (mapcar (lambda (p) (cons (car p) (cdr p))) const-env)))
      (labels ((walk (x)
                 (cond
                   ((atom x) x)
                   ((eq (car x) 'quote) x)
                   ((eq (car x) 'progn)
                    (cons 'progn (mapcar #'walk (cdr x))))
                   ((and (eq (car x) 'let) (listp (second x)))
                    (let ((saved (mapcar (lambda (p) (cons (car p) (cdr p))) env)))
                      (dolist (b (second x))
                        (when (and (consp b) (= (length b) 2))
                          (multiple-value-bind (v ok) (fold-const-int (second b) env)
                            (when ok (push (cons (first b) v) env)))))
                      (let ((res (list* 'let (second x) (mapcar #'walk (cddr x)))))
                        (setq env saved)
                        res)))
                   ((and (eq (car x) 'setq) (= (length x) 3) (symbolp (second x)))
                    (multiple-value-bind (v ok) (fold-const-int (third x) env)
                      (if ok
                          (progn
                            (let ((hit (assoc (second x) env)))
                              (if hit (setf (cdr hit) v) (push (cons (second x) v) env)))
                            (list 'setq (second x) v))
                          (progn
                            (setq env (remove (second x) env :key #'car))
                            (list 'setq (second x) (walk (third x)))))))
                   ((and (eq (car x) 'if) (>= (length x) 3))
                    (multiple-value-bind (c ok) (fold-const-int (second x) env)
                      (if ok
                          (if c (walk (third x)) (walk (fourth x)))
                          (cons 'if (mapcar #'walk (cdr x))))))
                   ((and (eq (car x) 'when) (>= (length x) 2))
                    (multiple-value-bind (c ok) (fold-const-int (second x) env)
                      (if ok
                          (if c (cons 'progn (mapcar #'walk (cddr x))) nil)
                          (cons 'when (mapcar #'walk (cdr x))))))
                   ((and (eq (car x) 'unless) (>= (length x) 2))
                    (multiple-value-bind (c ok) (fold-const-int (second x) env)
                      (if ok
                          (if c nil (cons 'progn (mapcar #'walk (cddr x))))
                          (cons 'unless (mapcar #'walk (cdr x))))))
                   ((and (eq (car x) 'loop) (>= (length x) 8)
                         (symbolp (second x)) (string= (symbol-name (second x)) "FOR")
                         (symbolp (third x))
                         (symbolp (fourth x)) (string= (symbol-name (fourth x)) "FROM")
                         (symbolp (sixth x))
                         (member (symbol-name (sixth x)) '("TO" "DOWNTO") :test #'string=)
                         (symbolp (eighth x)) (string= (symbol-name (eighth x)) "DO"))
                    (let ((var (third x))
                          (dir (symbol-name (sixth x)))
                          (body (nthcdr 8 x)))
                      (multiple-value-bind (a oka) (fold-const-int (fifth x) env)
                        (multiple-value-bind (b okb) (fold-const-int (seventh x) env)
                          (if (and oka okb (integerp a) (integerp b) (<= (abs (- a b)) 128))
                              (let ((steps nil))
                                (if (string= dir "TO")
                                    (loop for k from a to b do
                                      (dolist (bf body)
                                        (push (walk (subst-sym-val bf var k)) steps)))
                                    (loop for k from a downto b do
                                      (dolist (bf body)
                                        (push (walk (subst-sym-val bf var k)) steps))))
                                (if steps (cons 'progn (nreverse steps)) nil))
                              x)))))
                   (t (cons (car x) (mapcar #'walk (cdr x)))))))
        (mapcar #'walk forms))))

  (defun csh-sym (pkg name)
    "look up symbol NAME in package PKG if loaded, else nil (zero read-time ISA dependencies)"
    (let ((p (find-package pkg)))
      (and p (find-symbol name p))))

  (defun csh-call (pkg name &rest args)
    (let ((s (csh-sym pkg name)))
      (when (and s (fboundp s))
        (apply s args))))

  (defun csh-loaded-isa (pkg name)
    (let ((s (csh-sym pkg name)))
      (and s (core::find-regs s nil) (isa-insn-list s) s)))

  (defun x86-bit-loop-form-p (f)
    "does DEFX86 form F have 3 scalar operands (dest, src1, count) and a bit-loop body?"
    (let ((ops (csh-call "ISA.X86" "X86F-OPERANDS" f))
          (body (csh-call "ISA.X86" "X86F-BODY" f))
          (gpr (csh-sym "ISA.X86" "GPR"))
          (imm (csh-sym "ISA.X86" "IMM")))
      (and (null (csh-call "ISA.X86" "X86F-UNREAD" f))
           (not (csh-call "ISA.X86" "X86F-FLOAT" f))
           body
           (= (length ops) 3)
           (eq (third (first ops)) gpr)
           (member (fourth (first ops)) '(32 64))
           (eq (third (second ops)) gpr)
           (eql (fourth (second ops)) (fourth (first ops)))
           (or (eq (third (third ops)) imm)
               (and (eq (third (third ops)) gpr) (eq (second (third ops)) :fixed)))
           (tree-has 'loop body)
           (tree-has 'dpb body))))

  (defun x86-eval-dshift-at-count (f k)
    "symbolically evaluate bit-loop DEFX86 form F at concrete shift count K (0 <= K < W)
     by unrolling its constant-bound loops and tracking bit slots in O(W) nodes (avoiding
     exponential DAG unfolding on chained 1-bit DPBs), returning the exact W-bit destination
     expression over (dest src1), or nil"
    (let* ((ops (csh-call "ISA.X86" "X86F-OPERANDS" f))
           (dest (first (first ops)))
           (src1 (first (second ops)))
           (src2 (first (third ops)))
           (w (fourth (first ops)))
           (unrolled (unroll-bit-loops (csh-call "ISA.X86" "X86F-BODY" f) (list (cons src2 k))))
           (bit-vecs (make-hash-table :test 'eq))
           (scalars (list (cons src2 k)))
           (ok t))
      (flet ((init-bits (sym)
               (let ((v (make-array w)))
                 (dotimes (i w v)
                   (setf (aref v i) `(bit-at (wrap ,w ,sym) ,i))))))
        (setf (gethash dest bit-vecs) (init-bits dest)
              (gethash src1 bit-vecs) (init-bits src1))
        (labels ((eval-bit (e)
                   (cond
                     ((and (consp e) (eq (car e) 'bit-at) (= (length e) 3) (symbolp (second e)))
                      (multiple-value-bind (pos pok) (fold-const-int (third e) scalars)
                        (let ((bv (gethash (second e) bit-vecs)))
                          (if (and pok bv (integerp pos) (>= pos 0) (< pos w))
                              (aref bv pos)
                              (progn (setq ok nil) nil)))))
                     (t (progn (setq ok nil) nil))))
                 (exec (form)
                   (cond
                     ((null form) nil)
                     ((atom form) nil)
                     ((eq (car form) 'progn) (dolist (s (cdr form)) (exec s)))
                     ((and (eq (car form) 'let) (listp (second form)))
                      (dolist (b (second form))
                        (when (and (consp b) (= (length b) 2) (integerp (second b)))
                          (push (cons (first b) (second b)) scalars)))
                      (dolist (s (cddr form)) (exec s)))
                     ((and (eq (car form) 'setq) (= (length form) 3) (symbolp (second form)))
                      (let ((lhs (second form)) (rhs (third form)))
                        (cond
                          ;; Skip flag / undefined writes; track dest and temporaries holding bit vectors
                          ((member (symbol-name lhs) '("CF" "OF" "PF" "AF" "ZF" "SF") :test #'string=)
                           nil)
                          ((integerp rhs)
                           (push (cons lhs rhs) scalars))
                          ((and (symbolp rhs) (gethash rhs bit-vecs))
                           (let ((src (gethash rhs bit-vecs))
                                 (dst (make-array w)))
                             (dotimes (i w) (setf (aref dst i) (aref src i)))
                             (setf (gethash lhs bit-vecs) dst)))
                          ((and (consp rhs) (eq (car rhs) 'dpb) (= (length rhs) 4)
                                (consp (third rhs)) (eq (car (third rhs)) 'byte)
                                (eql (second (third rhs)) 1)
                                (symbolp (fourth rhs)) (gethash (fourth rhs) bit-vecs))
                           (multiple-value-bind (pos pok) (fold-const-int (third (third rhs)) scalars)
                             (let ((bval (eval-bit (second rhs)))
                                   (bv (gethash (fourth rhs) bit-vecs)))
                               (if (and pok (integerp pos) (>= pos 0) (< pos w) bval)
                                   (progn
                                     (unless (eq lhs (fourth rhs))
                                       (let ((cp (make-array w)))
                                         (dotimes (i w) (setf (aref cp i) (aref bv i)))
                                         (setf (gethash lhs bit-vecs) cp)
                                         (setq bv cp)))
                                     (setf (aref bv pos) bval))
                                   (setq ok nil)))))
                          (t (setq ok nil)))))
                     ((member (car form) '(if when unless))
                      ;; Any remaining non-folded branch on flags (e.g. unless (= count 0) flag updates)
                      nil)
                     (t nil))))
          (dolist (s unrolled) (exec s))
          (let ((out-bv (and ok (gethash dest bit-vecs))))
            (when out-bv
              `(wrap ,w (logior ,@(loop for i below w
                                        collect (if (= i 0)
                                                    (aref out-bv 0)
                                                    `(ash ,(aref out-bv i) ,i)))))))))))

  (defun dshift-closed-body (dir w dest src1 count-expr)
    "canonical closed-form W-bit double-width shift expression:
       :left  -> (wrap W (logior (ash dest count) (ash (wrap W src1) (- count W))))
       :right -> (wrap W (logior (ash (wrap W dest) (- count)) (ash src1 (- W count))))"
    (ecase dir
      (:left  `(wrap ,w (logior (ash ,dest ,count-expr) (ash (wrap ,w ,src1) (- ,count-expr ,w)))))
      (:right `(wrap ,w (logior (ash (wrap ,w ,dest) (- ,count-expr)) (ash ,src1 (- ,w ,count-expr)))))))

  (defun x86-dshift-verify-counts (f dir w counts)
    "SAT-prove DEFX86 bit-loop form F equals DSHIFT-CLOSED-BODY(DIR, W) for every count k in COUNTS.
     Returns (values proved-count total-count)."
    (let* ((ops (csh-call "ISA.X86" "X86F-OPERANDS" f))
           (dest (first (first ops)))
           (src1 (first (second ops)))
           (proved 0)
           (total (length counts)))
      (dolist (k counts (values proved total))
        (let* ((raw (x86-eval-dshift-at-count f k))
               (closed (simp (dshift-closed-body dir w dest src1 k)))
               (res (and raw
                         (prove-same raw closed
                                     :fields (list (cons dest w) (cons src1 w))
                                     :reg-width w))))
          (when (and res (eq (car res) :proved))
            (incf proved))))))

  (defun x86-mode-form-helpers (mode)
    "-> (values form-list usable-fn op-kind-fn gpr-width) for x86 MODE (:i386 or :x86), or nil if unloaded"
    (let ((gpr (csh-sym "ISA.X86" "GPR"))
          (imm (csh-sym "ISA.X86" "IMM")))
      (when (and gpr imm)
        (ecase mode
          (:i386
           (when (csh-sym "ISA.I386" "I386-FORM-LIST")
             (values (csh-call "ISA.I386" "I386-FORM-LIST")
                     (lambda (f) (and (csh-call "ISA.I386" "I386-FORM-IN-MODEL-P" f)
                                      (csh-call "ISA.I386" "I386-FORM-CLASS" f) t))
                     (lambda (o)
                       (destructuring-bind (name role class width access &rest opts) o
                         (declare (ignore name access))
                         (cond ((and (eq class gpr) (member width '(8 16 32))
                                     (member role '(:reg :rm :opreg :fixed))) :i64)
                               ((and (eq class imm) (<= width 32))
                                (list :imm width (if (member :sext opts) :sext :zext)))
                               (t nil))))
                     32)))
          (:x86
           (when (csh-sym "ISA.X86" "X86-FORM-LIST")
             (let* ((fl (csh-call "ISA.X86" "X86-FORM-LIST"))
                    (fl (or fl (let ((v (csh-sym "ISA.X86" "*X86-FORM-LIST*")))
                                 (and v (boundp v) (reverse (symbol-value v)))))))
               (values fl
                     (lambda (f)
                       (let ((cm (and (boundp '*cost-cpu*) (find-cost-model *cost-cpu*))))
                         (and (or (not (csh-sym "ISA.X86" "X86-FORM-HOST-P"))
                                  (csh-call "ISA.X86" "X86-FORM-HOST-P" f))
                              (or (null cm) (not (eq (costm-isa cm) :x86))
                                  (csh-call "ISA.X86" "X86-FORM-COST-UNITS"
                                            (csh-call "ISA.X86" "X86F-NAME" f)))
                              t)))
                     (lambda (o)
                       (destructuring-bind (name role class width access &rest opts) o
                         (declare (ignore name access))
                         (cond ((and (eq class gpr) (member width '(8 16 32 64))
                                     (member role '(:reg :rm :vvvv :opreg :fixed))) :i64)
                               ((and (eq class imm) (<= width 32))
                                (list :imm width (if (member :sext opts) :sext :zext)))
                               (t nil))))
                     64))))))))

  (defvar *x86-dshift-cache* (make-hash-table :test 'equal)
    "cache of (mode . form-list-head) -> derived double-width shift tiles")

  (defun x86-dshift-tiles (mode &key (prove-counts nil))
    "derive SAT-proved double-width shift tiles (SHLD / SHRD, both imm8 and CL) for x86 MODE
     (:i386 or :x86) directly from the mode's DEFX86 bit-loop descriptions"
    (multiple-value-bind (forms usable-fn okind-fn gpr-w) (x86-mode-form-helpers mode)
      (declare (ignore gpr-w))
      (when forms
        (let* ((cache-key (list mode (length forms) (csh-call "ISA.X86" "X86F-NAME" (first forms))))
               (hit (and (null prove-counts) (gethash cache-key *x86-dshift-cache*))))
          (if hit
              hit
              (let ((out nil))
                (dolist (f forms)
                  (when (and (x86-bit-loop-form-p f) (funcall usable-fn f))
                    (let* ((ops (csh-call "ISA.X86" "X86F-OPERANDS" f))
                           (dest (first (first ops)))
                           (src1 (first (second ops)))
                           (src2 (first (third ops)))
                           (w (fourth (first ops)))
                           (cw (if (= w 64) 6 5))
                           (okinds (mapcar okind-fn ops)))
                      (when (every #'identity okinds)
                        ;; Probe direction (:left vs :right) by SAT at count = 1, then prove
                        ;; edge counts (0, 1, 7, W/2, W-1) directly against the DEFX86 bit loops
                        (let ((dir (dolist (d '(:left :right) nil)
                                     (multiple-value-bind (p tot) (x86-dshift-verify-counts f d w '(1))
                                       (when (= p tot) (return d))))))
                          (when dir
                            (let ((check-ks (or prove-counts
                                                (if (= w 64) '(0 1 7 31 32 63) '(0 1 7 15 16 31)))))
                              (multiple-value-bind (p tot) (x86-dshift-verify-counts f dir w check-ks)
                                (when (= p tot)
                                  (let* ((cnt `(wrap ,cw ,src2))
                                         (body (dshift-closed-body dir w dest src1 cnt))
                                         (fixed (loop for o in ops
                                                      when (eq (second o) :fixed)
                                                        collect (cons (first o) (getf (nthcdr 5 o) :fixed)))))
                                    (push (list :op (csh-call "ISA.X86" "X86F-NAME" f)
                                                :rkind :i64
                                                :dshift dir
                                                :dshift-width w
                                                :cover-only t
                                                :search-only t
                                                :params (list dest src1 src2)
                                                :okinds okinds
                                                :fixed fixed
                                                :body body
                                                :proved-counts check-ks)
                                          out)))))))))))
                (let ((res (nreverse out)))
                  (unless prove-counts
                    (setf (gethash cache-key *x86-dshift-cache*) res))
                  res)))))))

  ;; ---- universal DEFINSN double-width shift tile derivation (A64 EXTR, etc.) ------------
  ;; Scans any DEFINSN ISA for 3-operand (hi, lo, imm) extract instructions whose GUEST-WRITES
  ;; combines two distinct GPR operands shifted by an immediate count (A64 EXTR-32 / EXTR-64).
  ;; Proves both :right (0 <= k < W) and :left (1 <= k < W, via imms = W - k) by SAT directly
  ;; against GUEST-WRITES.

  (defun definsn-dshift-tiles (isa)
    "derive SAT-proved double-width shift tiles (:right and :left) from any DEFINSN ISA's
     extract instructions (e.g. A64 EXTR-32 and EXTR-64 with distinct Rn and Rm)"
    (let ((out nil))
      (dolist (insn (isa-insn-list isa) (nreverse out))
        (when (insn-body insn)
          (let* ((fields (insn-fields insn))
                 (fnames (mapcar #'first fields))
                 (base0 (guest-assumptions insn)))
            ;; Look for instructions whose body mentions bit-field + ash + logior over two GPRs
            (when (and (tree-has 'logior (insn-canon insn))
                       (tree-has 'ash (insn-canon insn))
                       (>= (length fnames) 4)
                       (<= (length fnames) 6))
              ;; Try each 1-bit mode field (e.g. A64 N = 0 or 1) if present
              (let* ((mode-fields (remove-if-not (lambda (f) (= (third f) 1)) fields))
                     (mode-assigns (if (= (length mode-fields) 1)
                                       (list (list (cons (first (first mode-fields)) 0))
                                             (list (cons (first (first mode-fields)) 1)))
                                       (list nil))))
                (dolist (mfix mode-assigns)
                  (let* ((base (remove-if (lambda (a) (assoc (car a) mfix)) base0))
                         (assume (append mfix base)))
                    (multiple-value-bind (w0 traps) (tile-writes insn assume)
                      (let* ((writes (latest-writes w0))
                             (w1 (and (= (length writes) 1) (first writes)))
                             (key (and w1 (result-key w1 isa)))
                             (rhs (and w1 (cdr w1))))
                        (when (and (consp key) (eq (car key) :reg) (not (eq rhs :unknown))
                                   (not (reads-other-state-p rhs isa)))
                          ;; Collect distinct GPR source fields and single immediate field
                          (let* ((rsrcs (loop for f in fields
                                              when (and (not (eq (first f) (second key)))
                                                        (not (assoc (first f) mfix))
                                                        (tree-has (list :reg (first f)) rhs))
                                                collect (first f)))
                                 (imms (loop for f in fields
                                             when (and (not (eq (first f) (second key)))
                                                       (not (member (first f) rsrcs))
                                                       (not (assoc (first f) mfix))
                                                       (tree-has (first f) rhs))
                                               collect f)))
                            (when (and (= (length rsrcs) 2) (= (length imms) 1))
                              (let* ((r0 (first rsrcs))
                                     (r1 (second rsrcs))
                                     (imf (first imms))
                                     (imname (first imf))
                                     (imw (third imf))
                                     ;; Determine effective width W (32 vs 64) from live traps or imms width
                                     (w-cands (remove-duplicates (list (if (and mfix (= (cdar mfix) 0)) 32 64) 64 32))))
                                (dolist (w w-cands)
                                  (let* ((wb (if (= w 64) 6 5))
                                         (raw-sub (append (list (cons (list :reg r0) 's0)
                                                                (cons (list :reg r1) 's1)
                                                                (cons imname 'k))
                                                          mfix))
                                         (raw-expr (simp (let-inline (sublis raw-sub rhs :test #'equal))))
                                         ;; Check no trap fires for 0 <= k < W
                                         (trap-ok (every (lambda (tr)
                                                           (let ((te (simp (let-inline (sublis raw-sub tr :test #'equal)))))
                                                             (eq (car (prove-same `(b2i ,te) 0
                                                                                  :fields `((k . ,wb))
                                                                                  :reg-width w
                                                                                  :isa isa))
                                                                 :proved)))
                                                         traps)))
                                    (when (and trap-ok (<= wb imw))
                                      ;; Try both (hi=s0, lo=s1) and (hi=s1, lo=s0) for double-shift right
                                      (dolist (ord '((s0 s1) (s1 s0)))
                                        (let* ((hi (first ord))
                                               (lo (second ord))
                                               (rbody (dshift-closed-body :right w lo hi `(wrap ,wb k)))
                                               (pr (prove-same `(wrap ,w ,raw-expr) rbody
                                                               :fields `((s0 . ,w) (s1 . ,w) (k . ,wb))
                                                               :reg-width w :isa isa)))
                                          (when (eq (car pr) :proved)
                                            ;; Proved :right tile!
                                            (let* ((hi-f (if (eq hi 's0) r0 r1))
                                                   (lo-f (if (eq lo 's0) r0 r1))
                                                   (op-r (list :dshift :right (insn-name insn) w))
                                                   (op-l (list :dshift :left (insn-name insn) w)))
                                              (unless (find op-r out :key (lambda (tl) (getf tl :op)) :test #'equal)
                                                (push (list :op op-r
                                                            :rkind :i64
                                                            :dshift :right
                                                            :dshift-width w
                                                            :cover-only t
                                                            :search-only t
                                                            :params (list lo hi 'k)
                                                            :okinds (list :i64 :i64 (list :imm wb :zext))
                                                            :body rbody
                                                            :raw raw-expr
                                                            :insn (insn-name insn)
                                                            :fixed mfix
                                                            :fields (list lo-f hi-f imname))
                                                      out))
                                              ;; Also derive & SAT-prove :left via imms = (- W k) for 1 <= k < W!
                                              (let* ((raw-l (subst `(- ,w k) 'k raw-expr))
                                                     (lbody (dshift-closed-body :left w hi lo `(wrap ,wb k)))
                                                     (pl (prove-same `(wrap ,w ,raw-l) lbody
                                                                     :fields `((s0 . ,w) (s1 . ,w) (k . ,wb))
                                                                     :assume `(and (>= k 1) (< k ,w))
                                                                     :reg-width w :isa isa)))
                                                (when (and (eq (car pl) :proved)
                                                           (not (find op-l out :key (lambda (tl) (getf tl :op)) :test #'equal)))
                                                  (push (list :op op-l
                                                              :rkind :i64
                                                              :dshift :left
                                                              :dshift-width w
                                                              :count-min 1
                                                              :cover-only t
                                                              :search-only t
                                                              :params (list hi lo 'k)
                                                              :okinds (list :i64 :i64 (list :imm wb :zext))
                                                              :body lbody
                                                              :raw raw-l
                                                              :insn (insn-name insn)
                                                              :fixed mfix
                                                              :fields (list hi-f lo-f 'k)
                                                              :exprs (list (cons imname `(- ,w k))))
                                                        out))))
                                            (return))))))))))))))))))))))

  (defun prove-dshift-tile (tile &key host-isa full-counts)
    "exhaustively SAT-prove double-shift TILE against its underlying DEFX86 or DEFINSN semantics.
     For DEFX86 forms, proves every count 0..W-1 when FULL-COUNTS is true (else edge counts).
     Returns (:proved count) or (:refuted ...)."
    (let ((w (getf tile :dshift-width))
          (dir (getf tile :dshift))
          (insn-name (getf tile :insn)))
      (cond
        ;; DEFINSN tile (e.g. A64 EXTR)
        (insn-name
         (let* ((wb (if (= w 64) 6 5))
                (raw (getf tile :raw))
                (body (getf tile :body))
                (cmin (or (getf tile :count-min) 0))
                (res (prove-same `(wrap ,w ,raw) body
                                 :fields `((s0 . ,w) (s1 . ,w) (k . ,wb))
                                 :assume (when (> cmin 0) `(and (>= k ,cmin) (< k ,w)))
                                 :reg-width w :isa host-isa)))
           (if (eq (car res) :proved) (list :proved 1) res)))
        ;; DEFX86 tile (IA-32 or x86-64 SHLD/SHRD)
        (t
         (let* ((op (getf tile :op))
                (f (or (and (find-package "ISA.X86") (eq (symbol-package op) (find-package "ISA.X86"))
                            (csh-call "ISA.X86" "FIND-X86-FORM" op))
                       (and (find-package "ISA.I386")
                            (csh-call "ISA.I386" "I386-FORM" op))))
                (ks (if full-counts
                        (loop for k below w collect k)
                        (or (getf tile :proved-counts) '(0 1 7 15 16 31)))))
           (unless f (return-from prove-dshift-tile (list :unsupported op)))
           (multiple-value-bind (p tot) (x86-dshift-verify-counts f dir w ks)
             (if (= p tot)
                 (list :proved p)
                 (list :refuted p tot))))))))

  (defun host-dshift-tiles (host-key)
    "unified entry point returning SAT-proved double-width shift tiles for HOST-KEY
     (:i386, :x86, :a64, :ppc, :rv64, :cdc6600)"
    (case host-key
      (:i386 (x86-dshift-tiles :i386))
      ((:x86 :x86-64) (x86-dshift-tiles :x86))
      (:a64  (let ((isa (csh-loaded-isa "ISA.A64" "A64")))
               (when isa (definsn-dshift-tiles isa))))
      (t nil)))

  ;; ---- universal carry-in / carry-out tile & chain derivation (DEFX86) -----------------
  ;; Generalises x86.lisp's (:cf producer consumer) / (:cfout ...) / (:ofout ...) /
  ;; (:cfout1 ...) / (:ofout1 ...) derivation to any DEFX86 mode (both IA-32 and x86-64)
  ;; AND derives SAT-proved multi-limb arithmetic carry chains (ADD+ADC, SUB+SBB, ADC+ADC,
  ;; SBB+SBB) directly from the DEFX86 bodies.

  (defun x86-mode-cf-sym-p (x) (and (symbolp x) (string= (symbol-name x) "CF")))
  (defun x86-mode-of-sym-p (x) (and (symbolp x) (string= (symbol-name x) "OF")))

  (defun x86-mode-implicit-gpr-p (mode x)
    (and (symbolp x)
         (member (symbol-name x)
                 (if (eq mode :i386)
                     '("EAX" "ECX" "EDX" "EBX" "ESP" "EBP" "ESI" "EDI")
                     '("RAX" "RCX" "RDX" "RBX" "RSI" "RDI"))
                 :test #'string=)))

  (defun x86-mode-mentions-name-p (x name)
    (cond ((symbolp x) (string= (symbol-name x) name))
          ((consp x) (and (not (eq (car x) 'quote))
                          (some (lambda (y) (x86-mode-mentions-name-p y name)) x)))
          (t nil)))

  (defun x86-mode-shape (x)
    "normalise nested sums ((+ (+ a b) c) -> (+ a b c)) and strip redundant w-bit wraps/sexts
     on the direct operands of carry-out/borrow-out/add-overflow/sub-overflow (which read only
     the low w bits of each operand)"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (let ((x (cons (car x) (mapcar #'x86-mode-shape (cdr x)))))
               (cond
                 ((eq (car x) '+)
                  (cons '+ (flatten-args '+ (cdr x))))
                 ((and (member (car x) '(carry-out borrow-out add-overflow sub-overflow))
                       (>= (length x) 4) (integerp (second x)))
                  (let ((w (second x)))
                    (list* (car x) w
                           (mapcar (lambda (a)
                                     (if (and (consp a) (member (car a) '(sext wrap))
                                              (= (length a) 3) (eql (second a) w))
                                         (third a)
                                         a))
                                   (cddr x)))))
                 (t x))))))

  (defun x86-mode-results (f mode gpr-w)
    "-> ((name expr width) ...) of scalar register DEFX86 form F in MODE at width GPR-W"
    (let ((ops (csh-call "ISA.X86" "X86F-OPERANDS" f))
          (gpr (csh-sym "ISA.X86" "GPR")))
      (multiple-value-bind (w env)
          (symexec (csh-call "ISA.X86" "X86F-BODY" f) (mapcar (lambda (o) (cons (first o) (first o))) ops))
        (unless (some (lambda (p) (or (eq (car p) :unsupported)
                                      (and (consp (car p)) (eq (car (car p)) :effect))))
                      w)
          (let ((narrow (loop for o in ops
                              when (and (eq (third o) gpr) (< (fourth o) gpr-w)
                                        (not (member (fifth o) '(:w :rw))))
                                collect (cons (first o) `(wrap ,(fourth o) ,(first o)))))
                (*uwidth-leaf* (lambda (x)
                                 (and (symbolp x)
                                      (or (find x ops :key #'first) (x86-mode-implicit-gpr-p mode x))
                                      gpr-w)))
                (out nil))
            (flet ((tidy (e width)
                     (simp (x86-mode-shape
                            (strip-operand-wraps (simp (if (= width 1) e `(wrap ,gpr-w ,e)))
                                                 (mapcar #'first ops)))))
                   (usable (e) (and e (not (eq e :unknown)) (not (mentions-p e '(:unknown)))
                                    (not (x86-mode-mentions-name-p e "UNDEFINED")))))
              (dolist (o ops)
                (when (and (member (fifth o) '(:w :rw)) (eq (third o) gpr)
                           (or (eql (fourth o) gpr-w) (and (= gpr-w 64) (eql (fourth o) 32))))
                  (let ((e (second (assoc (first o) env))))
                    (when (and (usable e) (not (eq e (first o))))
                      (let ((e (sublis narrow e)))
                        (when (< (fourth o) gpr-w)
                          (setq e `(wrap ,(fourth o) ,(sublis (list (cons (first o) `(wrap ,(fourth o) ,(first o)))) e))))
                        (push (list (first o) (tidy e gpr-w) (fourth o)) out))))))
              (loop for (k . v) in w
                    do (cond ((and (x86-mode-implicit-gpr-p mode k) (usable v))
                              (push (list k (tidy (sublis narrow v) gpr-w) gpr-w) out))
                             ((and (or (x86-mode-cf-sym-p k) (x86-mode-of-sym-p k)) (usable v))
                              (push (list k (tidy (sublis narrow v) 1) 1) out))))
              (nreverse out)))))))

  (defun x86-mode-reg-form-p (f usable-fn okind-fn)
    (let ((ops (csh-call "ISA.X86" "X86F-OPERANDS" f))
          (mem (csh-sym "ISA.X86" "MEM")))
      (and (null (csh-call "ISA.X86" "X86F-UNREAD" f)) (not (csh-call "ISA.X86" "X86F-FLOAT" f))
           (csh-call "ISA.X86" "X86F-BODY" f)
           (not (and (fboundp 'x86-weakly-ordered-p) (x86-weakly-ordered-p f)))
           (every (lambda (o) (and (funcall okind-fn o) (not (eq (second o) :fixed)))) ops)
           (notany (lambda (o) (eq (third o) mem)) ops)
           (funcall usable-fn f))))

  (defun x86-mode-only-flags-p (f usable-fn okind-fn)
    (let ((ops (csh-call "ISA.X86" "X86F-OPERANDS" f)))
      (and (x86-mode-reg-form-p f usable-fn okind-fn)
           (notany (lambda (o) (member (fifth o) '(:w :rw))) ops)
           (= (length ops) 2))))

  (defun x86-mode-carry-tiles (mode)
    "derive (:cf prod cons), (:cfout prod cons), (:ofout prod cons), (:cfout1 form), and
     (:ofout1 form) tiles generically for any DEFX86 MODE (:i386 or :x86)"
    (multiple-value-bind (forms usable-fn okind-fn gpr-w) (x86-mode-form-helpers mode)
      (when forms
        (let ((producers nil) (consumers nil) (out nil))
          (dolist (p forms)
            (when (x86-mode-only-flags-p p usable-fn okind-fn)
              (let ((cf (cdr (find-if #'x86-mode-cf-sym-p (x86-flag-values p) :key #'car))))
                (when (and cf (not (x86-mode-mentions-name-p cf "UNDEFINED")) (not (free-flags-p cf)))
                  (push (cons p cf) producers)))))
          (dolist (c forms)
            (when (x86-mode-reg-form-p c usable-fn okind-fn)
              (let* ((rs (x86-mode-results c mode gpr-w))
                     (v (find-if (lambda (r) (and (eql (third r) gpr-w)
                                                  (not (x86-mode-implicit-gpr-p mode (first r)))))
                                 rs))
                     (cfo (find-if #'x86-mode-cf-sym-p rs :key #'first))
                     (ofo (find-if #'x86-mode-of-sym-p rs :key #'first))
                     (ops (csh-call "ISA.X86" "X86F-OPERANDS" c)))
                ;; Single-form carry/overflow out tiles (:cfout1 / :ofout1)
                (when (<= (length ops) 2)
                  (dolist (pair (list (cons :cfout1 cfo) (cons :ofout1 ofo)))
                    (let* ((kind (car pair)) (r (cdr pair)) (e (and r (second r))))
                      (when (and e (not (free-flags-p e))
                                 (consp e) (member (car e) '(carry-out borrow-out add-overflow sub-overflow)))
                        (let* ((params (remove-if-not (lambda (o) (mentions-p e (list (first o)))) ops))
                               (okinds (mapcar okind-fn params)))
                          (unless (find-if (lambda (tl) (and (eq (car (getf tl :op)) kind)
                                                             (equal (getf tl :body) e)
                                                             (equal (getf tl :okinds) okinds)))
                                           out)
                            (push (list :op (list kind (csh-call "ISA.X86" "X86F-NAME" c))
                                        :rkind :i64 :cover-only t :search-only t
                                        :params (mapcar #'first params)
                                        :okinds okinds
                                        :body e)
                                  out)))))))
                ;; Carry-in consumer forms (ADC, SBB, ...)
                (when (and v (= (count-if (lambda (r) (> (third r) 1)) rs) 1)
                           (x86-mode-mentions-name-p (second v) "CF")
                           (let ((cfs (find-if #'x86-mode-cf-sym-p (flatten-symbols (second v)))))
                             (and cfs (not (free-flags-p (subst 0 cfs (second v)))))))
                  (push (list c (second v) (and cfo (second cfo)) (and ofo (second ofo))) consumers)))))
          (dolist (p (reverse producers) (nreverse out))
            (let* ((pops (csh-call "ISA.X86" "X86F-OPERANDS" (car p)))
                   (rename (list (cons (first (first pops)) 'pa) (cons (first (second pops)) 'pb)))
                   (cfv (sublis rename (cdr p)))
                   (pkinds (mapcar okind-fn pops)))
              (dolist (c (reverse consumers))
                (destructuring-bind (cf ve co oo) c
                  (let* ((cops (csh-call "ISA.X86" "X86F-OPERANDS" cf))
                         (put (lambda (e)
                                (let ((cfs (find-if #'x86-mode-cf-sym-p (flatten-symbols e))))
                                  (x86-mode-shape (simp (sublis (list (cons cfs cfv)) e)))))))
                    (flet ((add (kind e)
                             (let* ((cparams (remove-if-not (lambda (o) (mentions-p e (list (first o)))) cops))
                                    (okinds (append pkinds (mapcar okind-fn cparams))))
                               (unless (or (free-flags-p e)
                                           (find-if (lambda (tl) (and (eq (car (getf tl :op)) kind)
                                                                      (equal (getf tl :body) e)
                                                                      (equal (getf tl :okinds) okinds)))
                                                    out))
                                 (push (list :op (list kind (csh-call "ISA.X86" "X86F-NAME" (car p))
                                                       (csh-call "ISA.X86" "X86F-NAME" cf))
                                             :rkind :i64 :cover-only t :search-only t
                                             :params (append '(pa pb) (mapcar #'first cparams))
                                             :okinds okinds
                                             :body e)
                                       out)))))
                      (add :cf (funcall put ve))
                      (when co (add :cfout (funcall put co)))
                      (when oo (add :ofout (funcall put oo)))))))))))))

  ;; ---- universal SAT-proved carry-chain pair derivation (DEFX86 & DEFINSN) --------------
  ;; A carry-chain entry describes a SAT-proved two-limb (or chained middle-limb) pair
  ;;   (:kind :add/:sub :width W :chained-in NIL/T :chained-out NIL/T
  ;;    :lo-op OP1 :hi-op OP2 :lo-order (a b) :hi-order (a b)
  ;;    :lo-body E1 :hi-body E2 :cout-body EC :proved T)
  ;; derived strictly by substituting the producer's carry-flag expression into the
  ;; consumer's GPR write and proving bit-exact equivalence against the canonical multi-limb
  ;; add/sub semantics via PROVE-SAME.

  (defun canonical-carry-chain-spec (kind w chained-in)
    "-> (values lo-want hi-want cout-want) for KIND (:add or :sub) at limb width W,
     with optional input carry CIN (1-bit) when CHAINED-IN is true"
    (let ((cin (if chained-in 'cin 0)))
      (ecase kind
        (:add
         (values `(wrap ,w (+ lo-a lo-b ,cin))
                 `(wrap ,w (+ hi-a hi-b (carry-out ,w lo-a lo-b ,cin)))
                 `(carry-out ,w hi-a hi-b (carry-out ,w lo-a lo-b ,cin))))
        (:sub
         (values `(wrap ,w (- lo-a lo-b ,cin))
                 `(wrap ,w (- hi-a hi-b (borrow-out ,w lo-a lo-b ,cin)))
                 `(borrow-out ,w hi-a hi-b (borrow-out ,w lo-a lo-b ,cin)))))))

  (defun prove-carry-chain-pair (kind w lo-raw lo-cf hi-raw hi-cf &key isa chained-in)
    "SAT-prove that (LO-RAW, LO-CF) composed with (HI-RAW, HI-CF) equals the canonical
     multi-limb KIND (:add or :sub) at width W. Handles both carry/borrow (x86) and
     carry/not-borrow (A64, PPU) conventions automatically without ISA-specific rules."
    (multiple-value-bind (lo-want hi-want cout-want) (canonical-carry-chain-spec kind w chained-in)
      (let* ((fields (append `((lo-a . ,w) (lo-b . ,w) (hi-a . ,w) (hi-b . ,w))
                             (when chained-in '((cin . 1)))))
             ;; For chained-in subtraction on inverted-borrow ISAs (A64/PPU), hw carry-in = 1 - borrow-in
             (cin-choices (if chained-in
                              (if (eq kind :sub) '(cin (- 1 cin)) '(cin))
                              '(0))))
        (dolist (cin-val cin-choices nil)
          (let* ((lo-e (if chained-in (subst cin-val 'hw-cin lo-raw) lo-raw))
                 (lo-c (if chained-in (subst cin-val 'hw-cin lo-cf) lo-cf))
                 (hi-e (subst lo-c 'hw-cin hi-raw))
                 (hi-c (and hi-cf (subst lo-c 'hw-cin hi-cf)))
                 (p-lo (prove-same `(wrap ,w ,lo-e) lo-want :fields fields :reg-width w :isa isa)))
            (when (eq (car p-lo) :proved)
              (let ((p-hi (prove-same `(wrap ,w ,hi-e) hi-want :fields fields :reg-width w :isa isa)))
                (when (eq (car p-hi) :proved)
                  (let ((cout-ok (and hi-c
                                      (or (eq (car (prove-same `(wrap 1 ,hi-c) cout-want
                                                               :fields fields :reg-width w :isa isa))
                                              :proved)
                                          (and (eq kind :sub)
                                               (eq (car (prove-same `(wrap 1 (- 1 (wrap 1 ,hi-c))) cout-want
                                                                    :fields fields :reg-width w :isa isa))
                                                   :proved))))))
                    (return (list :proved t :lo-body lo-want :hi-body hi-want
                                  :cout-body (when cout-ok cout-want)
                                  :chained-out (and cout-ok t)
                                  :invert-cin (and chained-in (not (eq cin-val 'cin))))))))))))))

  (defvar *x86-carry-chain-cache* (make-hash-table :test 'equal)
    "cache of (mode . form-list-head) -> derived SAT-proved carry chains")

  (defun x86-mode-carry-chains (mode)
    "derive SAT-proved arithmetic carry chains (ADD+ADC, SUB+SBB, ADC+ADC, SBB+SBB) from
     DEFX86 register-register forms of MODE (:i386 at 32-bit; :x86 at 32-bit and 64-bit)"
    (multiple-value-bind (forms usable-fn okind-fn gpr-w) (x86-mode-form-helpers mode)
      (when forms
        (let* ((cache-key (list mode (length forms) (csh-call "ISA.X86" "X86F-NAME" (first forms))))
               (hit (gethash cache-key *x86-carry-chain-cache*))
               (gpr (csh-sym "ISA.X86" "GPR")))
          (if hit
              hit
              (let ((widths (if (= gpr-w 64) '(32 64) '(32)))
                    (producers nil)
                    (consumers nil)
                    (out nil))
                (dolist (f forms)
                  (when (x86-mode-reg-form-p f usable-fn okind-fn)
                    (let ((ops (csh-call "ISA.X86" "X86F-OPERANDS" f)))
                      (when (and (= (length ops) 2)
                                 (eq (third (first ops)) gpr)
                                 (eq (third (second ops)) gpr)
                                 (member (fourth (first ops)) widths)
                                 (eql (fourth (first ops)) (fourth (second ops)))
                                 (member (fifth (first ops)) '(:w :rw)))
                        (let* ((w (fourth (first ops)))
                               (rs (x86-mode-results f mode gpr-w))
                               (vr (find (first (first ops)) rs :key #'first))
                               (cfr (find-if #'x86-mode-cf-sym-p rs :key #'first)))
                          (when (and vr cfr)
                            (let* ((ve (second vr))
                                   (ce (second cfr))
                                   (cf-in-v (find-if #'x86-mode-cf-sym-p (flatten-symbols ve)))
                                   (cf-in-c (find-if #'x86-mode-cf-sym-p (flatten-symbols ce)))
                                   (reads-cf (or cf-in-v cf-in-c))
                                   (clean-v (if cf-in-v (subst 'hw-cin cf-in-v ve) ve))
                                   (clean-c (if cf-in-c (subst 'hw-cin cf-in-c ce) ce)))
                              (when (and (not (free-flags-p clean-v)) (not (free-flags-p clean-c)))
                                (let ((entry (list f w (first (first ops)) (first (second ops))
                                                   clean-v clean-c (and reads-cf t))))
                                  (if reads-cf
                                      (progn (push entry consumers) (push entry producers))
                                      (push entry producers)))))))))))
                (dolist (w widths)
                  (dolist (kind '(:add :sub))
                    (dolist (chained '(nil t))
                      (block found-chain
                        (dolist (p (reverse producers))
                          (when (and (= (second p) w) (eq (seventh p) chained))
                            (dolist (c (reverse consumers))
                              (when (= (second c) w)
                                (let* ((lo-sub (list (cons (third p) 'lo-a) (cons (fourth p) 'lo-b)))
                                       (hi-sub (list (cons (third c) 'hi-a) (cons (fourth c) 'hi-b)))
                                       (pr (prove-carry-chain-pair kind w
                                                                   (sublis lo-sub (fifth p))
                                                                   (sublis lo-sub (sixth p))
                                                                   (sublis hi-sub (fifth c))
                                                                   (sublis hi-sub (sixth c))
                                                                   :chained-in chained)))
                                  (when pr
                                    (push (list :host mode :kind kind :width w
                                                :chained-in chained
                                                :chained-out (getf pr :chained-out)
                                                :lo-op (csh-call "ISA.X86" "X86F-NAME" (first p))
                                                :hi-op (csh-call "ISA.X86" "X86F-NAME" (first c))
                                                :lo-body (getf pr :lo-body)
                                                :hi-body (getf pr :hi-body)
                                                :cout-body (getf pr :cout-body)
                                                :proved t)
                                          out)
                                    (return-from found-chain)))))))))))
                (setf (gethash cache-key *x86-carry-chain-cache*) (nreverse out))))))))

  ;; ---- universal DEFINSN carry-chain derivation (A64 ADDS/ADCS/SUBS/SBCS, PPU addc/adde/subfc/subfe)
  ;; Discovers the ISA's carry flag place, carry producers (writing GPR + carry flag) and carry
  ;; consumers (reading carry flag into a GPR sum/diff) strictly from GUEST-WRITES, tests both
  ;; operand orderings (covering PowerPC's subf rb - ra automatically!), and SAT-proves every chain.

  (defun find-flag-reads (x)
    "collect unique (:flag R F) places read inside expression X"
    (let ((out nil))
      (labels ((walk (e)
                 (cond ((atom e) nil)
                       ((eq (car e) 'quote) nil)
                       ((eq (car e) :flag) (pushnew e out :test #'equal))
                       (t (mapc #'walk (cdr e))))))
        (walk x))
      (nreverse out)))

  (defun definsn-carry-fixed (insn)
    "fixed control/mode fields (zero-shift, oe=0, rc=0) for scanning DEFINSN carry instructions"
    (let ((fnames (mapcar #'first (insn-fields insn)))
          (fix nil))
      (dolist (f fnames (nreverse fix))
        (let ((n (symbol-name f)))
          (when (member n '("SHIFT" "IMM6" "OE" "RC") :test #'string=)
            (push (cons f 0) fix))))))

  (defun definsn-carry-candidates (isa)
    "scan ISA's DEFINSN list via GUEST-WRITES to discover all 2-GPR carry producers and
     carry consumers, returning (values producers consumers)"
    (let* ((*pure-fns* (guest-readers isa))
           (producers nil)
           (consumers nil))
      (dolist (insn (isa-insn-list isa) (values (nreverse producers) (nreverse consumers)))
        (when (insn-body insn)
          (let* ((fields (insn-fields insn))
                 (fix (definsn-carry-fixed insn))
                 (free (remove-if (lambda (f) (assoc (first f) fix)) fields)))
            ;; 3 free fields = 1 dest GPR + 2 source GPRs
            (when (= (length free) 3)
              (let* ((base (remove-if (lambda (a) (assoc (car a) fix)) (guest-assumptions insn)))
                     (assume (append fix base)))
                (multiple-value-bind (w0 traps) (tile-writes insn assume)
                  (let* ((ws (latest-writes w0))
                         (gpr-ws (remove-if-not (lambda (p) (and (consp (car p)) (eq (caar p) :reg))) ws))
                         (flag-ws (remove-if-not (lambda (p)
                                                   (and (consp (car p)) (eq (caar p) :place)
                                                        (consp (second (car p)))
                                                        (eq (car (second (car p))) :flag)))
                                                 ws)))
                    (when (and (= (length gpr-ws) 1) (not (member :unknown traps)))
                      (let* ((dst-key (car (first gpr-ws)))
                             (raw-v (cdr (first gpr-ws)))
                             (sub-fix (mapcar (lambda (kv) (cons (car kv) (cdr kv))) fix))
                             (ve (simp (let-inline (sublis sub-fix raw-v :test #'equal))))
                             (rsrcs (loop for f in free
                                          when (and (not (eq (first f) (second dst-key)))
                                                    (tree-has (list :reg (first f)) ve))
                                            collect (first f)))
                             (freads (find-flag-reads ve)))
                        (when (and (= (length rsrcs) 2) (not (eq ve :unknown)) (not (mentions-p ve '(:unknown))))
                          ;; Infer operation width from top-level (wrap W ...) or GPR slot width
                          (let* ((w (if (and (consp ve) (eq (car ve) 'wrap) (integerp (second ve)))
                                        (second ve)
                                        (or (gpr-slot-width insn) 64)))
                                 ;; Identify carry flag write: one whose expression uses carry-out / borrow-out
                                 (cf-w (find-if (lambda (fw)
                                                  (let ((fe (simp (let-inline (sublis sub-fix (cdr fw) :test #'equal)))))
                                                    (or (mentions-p fe '(carry-out borrow-out))
                                                        (member (symbol-name (third (second (car fw))))
                                                                '("C" "CA" "CF") :test #'string=))))
                                                flag-ws))
                                 (cf-place (and cf-w (second (car cf-w))))
                                 (cf-expr (and cf-w (simp (let-inline (sublis sub-fix (cdr cf-w) :test #'equal))))))
                            (cond
                              ;; Consumer: reads exactly 1 flag in GPR write (ADC/ADCS/SBC/SBCS/adde/subfe)
                              ((= (length freads) 1)
                               (let* ((in-flag (first freads))
                                      (clean-v (subst 'hw-cin in-flag ve :test #'equal))
                                      (clean-c (and cf-expr (equal cf-place in-flag)
                                                    (subst 'hw-cin in-flag cf-expr :test #'equal))))
                                 (when (and (not (reads-other-state-p clean-v isa))
                                            (or (null clean-c) (not (reads-other-state-p clean-c isa))))
                                   (let ((entry (list insn w (first rsrcs) (second rsrcs)
                                                      clean-v clean-c in-flag t fix)))
                                     (push entry consumers)
                                     (when clean-c (push entry producers))))))
                              ;; Producer (no carry-in): writes GPR + carry flag (ADDS/SUBS/addc/subfc)
                              ((and (null freads) cf-expr
                                    (not (reads-other-state-p ve isa))
                                    (not (reads-other-state-p cf-expr isa)))
                               (push (list insn w (first rsrcs) (second rsrcs)
                                           ve cf-expr cf-place nil fix)
                                     producers))))))))))))))))

  (defvar *definsn-carry-cache* (make-hash-table :test 'eq)
    "cache of ISA -> derived SAT-proved carry chains")

  (defun definsn-carry-chains (isa)
    "derive SAT-proved multi-limb carry chains (e.g. A64 ADDS+ADC/ADCS, SUBS+SBC/SBCS at 32/64-bit;
     PPU addc+adde, subfc+subfe at 64-bit) strictly from ISA's DEFINSN GUEST-WRITES semantics"
    (or (gethash isa *definsn-carry-cache*)
        (setf (gethash isa *definsn-carry-cache*)
              (multiple-value-bind (producers consumers) (definsn-carry-candidates isa)
                (let* ((widths (sort (remove-duplicates (mapcar #'second producers)) #'<))
                       (out nil))
                  (dolist (w widths (nreverse out))
                    (dolist (kind '(:add :sub))
                      (dolist (chained '(nil t))
                        (block found
                          ;; Prefer flag-setting consumer (ADCS/SBCS/adde/subfe) when chained-out is useful,
                          ;; or any SAT-proved consumer; test both operand orders (a,b) and (b,a) so
                          ;; reversed-operand ISAs (PowerPC subfc/subfe: rb - ra) work automatically!
                          (let ((ordered-cons (stable-sort (copy-list consumers)
                                                           (lambda (a b) (and (sixth a) (not (sixth b)))))))
                            (dolist (p producers)
                              (when (and (= (second p) w) (eq (eighth p) chained))
                                (dolist (c ordered-cons)
                                  (when (and (= (second c) w) (equal (seventh p) (seventh c)))
                                    (dolist (lo-ord '((0 1) (1 0)))
                                      (dolist (hi-ord '((0 1) (1 0)))
                                        (let* ((p0 (if (= (first lo-ord) 0) (third p) (fourth p)))
                                               (p1 (if (= (second lo-ord) 0) (third p) (fourth p)))
                                               (c0 (if (= (first hi-ord) 0) (third c) (fourth c)))
                                               (c1 (if (= (second hi-ord) 0) (third c) (fourth c)))
                                               (lo-sub (list (cons (list :reg p0) 'lo-a) (cons (list :reg p1) 'lo-b)))
                                               (hi-sub (list (cons (list :reg c0) 'hi-a) (cons (list :reg c1) 'hi-b)))
                                               (pr (prove-carry-chain-pair kind w
                                                                           (sublis lo-sub (fifth p) :test #'equal)
                                                                           (sublis lo-sub (sixth p) :test #'equal)
                                                                           (sublis hi-sub (fifth c) :test #'equal)
                                                                           (and (sixth c) (sublis hi-sub (sixth c) :test #'equal))
                                                                           :isa isa :chained-in chained)))
                                          (when pr
                                            (push (list :host isa :kind kind :width w
                                                        :carry-flag (seventh p)
                                                        :chained-in chained
                                                        :chained-out (getf pr :chained-out)
                                                        :lo-op (insn-name (first p))
                                                        :hi-op (insn-name (first c))
                                                        :lo-fields (list p0 p1)
                                                        :hi-fields (list c0 c1)
                                                        :lo-fixed (ninth p)
                                                        :hi-fixed (ninth c)
                                                        :lo-body (getf pr :lo-body)
                                                        :hi-body (getf pr :hi-body)
                                                        :cout-body (getf pr :cout-body)
                                                        :proved t)
                                                  out)
                                            (return-from found)))))))))))))))))))

  (defun definsn-carry-tiles (isa)
    "turn ISA's derived SAT-proved DEFINSN carry chains into matcher tiles (:cf-chain lo hi w kind)
     for high-limb carry-add and borrow-sub expressions"
    (loop for ch in (definsn-carry-chains isa)
          unless (getf ch :chained-in)
            collect (list :op (list :cf-chain (getf ch :lo-op) (getf ch :hi-op) (getf ch :width) (getf ch :kind))
                          :rkind :i64
                          :cover-only t
                          :search-only t
                          :params '(lo-a lo-b hi-a hi-b)
                          :okinds '(:i64 :i64 :i64 :i64)
                          :body (getf ch :hi-body)
                          :lo-body (getf ch :lo-body)
                          :insn (getf ch :lo-op)
                          :consumer (getf ch :hi-op)
                          :carry-width (getf ch :width)
                          :carry-kind (getf ch :kind))))

  (defun host-carry-chains (host-key)
    "unified entry point returning SAT-proved carry-chain descriptors for HOST-KEY
     (:i386, :x86, :a64, :ppc; flagless hosts :rv64 / :cdc6600 return nil)"
    (case host-key
      (:i386 (x86-mode-carry-chains :i386))
      ((:x86 :x86-64) (x86-mode-carry-chains :x86))
      (:a64  (let ((isa (csh-loaded-isa "ISA.A64" "A64")))
               (when isa (definsn-carry-chains isa))))
      ((:ppc :ppu)
       (let ((isa (csh-loaded-isa "ISA.PPC" "PPU")))
         (when isa (definsn-carry-chains isa))))
      (t nil)))

  (defun host-carry-tiles (host-key)
    "unified entry point returning single-result carry tiles for HOST-KEY"
    (case host-key
      (:i386 (x86-mode-carry-tiles :i386))
      ((:x86 :x86-64) (x86-mode-carry-tiles :x86))
      (:a64  (let ((isa (csh-loaded-isa "ISA.A64" "A64")))
               (when isa (definsn-carry-tiles isa))))
      ((:ppc :ppu)
       (let ((isa (csh-loaded-isa "ISA.PPC" "PPU")))
         (when isa (definsn-carry-tiles isa))))
      (t nil)))

  ;; ---- universal wide-guest multi-limb fusion (carry chains & double-width shifts) ------
  ;; Given any wide guest expression (e.g. 64-bit PPU/MIPS/A64/R5900 or 128-bit SPU/VU
  ;; add, sub, or shift across limb boundaries) and any target host (:i386, :x86, :a64,
  ;; :ppu, :rv64, :cdc6600), splits the expression via split.lisp's WIDE-SPLIT at the
  ;; host's limb width L, selects the host's SAT-proved carry-chain or double-shift tiles
  ;; (or software carry fallback on flagless hosts), and SAT-proves the reassembled N-limb
  ;; host chain against the full wide guest expression!

  (defun host-limb-width (host-key &optional guest-width)
    "limb width L for HOST-KEY (derived from DEFREGS where available): 32 on IA-32, 64 on
     x86-64/A64/PPU/RV64, 32 on 60-bit CDC 6600 for power-of-two wide guests"
    (let ((hw (case host-key
                (:i386 32)
                (:cdc6600 60)
                (t 64))))
      (if guest-width
          (wide-limb-spec guest-width hw)
          hw)))

  (defun find-host-carry-chain (chains kind width chained-in)
    (find-if (lambda (ch)
               (and (eq (getf ch :kind) kind)
                    (= (getf ch :width) width)
                    (eq (not (null (getf ch :chained-in))) (not (null chained-in)))))
             chains))

  (defun find-host-dshift (dshifts dir width &optional imm-p)
    (or (find-if (lambda (tl)
                   (and (eq (getf tl :dshift) dir)
                        (= (getf tl :dshift-width) width)
                        (if imm-p
                            (some #'consp (getf tl :okinds))
                            (notany #'consp (getf tl :okinds)))))
                 dshifts)
        (find-if (lambda (tl)
                   (and (eq (getf tl :dshift) dir)
                        (= (getf tl :dshift-width) width)))
                 dshifts)))

  (defun fuse-wide-limb-chain (expr guest-width host-key &key (verify t) (reg-stride 32)
                                                           limb-width (reg-fields '(a b)))
    "Fuse a wide guest expression EXPR of width GUEST-WIDTH (e.g. 64 or 128 bits) onto
     HOST-KEY (:i386, :x86, :a64, :ppu, :rv64, :cdc6600) using its SAT-proved derived
     carry-chain or double-width shift tiles (or software carry fallback on flagless hosts).
     Returns a plist describing the fused limb sequence, instruction count vs naive split,
     host ops, and SAT proof of the reassembled wide result."
    (multiple-value-bind (auto-l auto-n) (wide-limb-spec guest-width (host-limb-width host-key))
      (let* ((l (or limb-width auto-l))
             (n (if limb-width (ceiling guest-width l) auto-n))
             (parts (wide-split expr :limb-width l :limbs n :reg-stride reg-stride)))
        (when (and parts (>= n 2) (not (wide-split-none-p parts)))
          (let* ((head (if (and (consp expr) (eq (car expr) 'wrap)) (third expr) expr))
                 (op (and (consp head) (car head)))
                 (chains (host-carry-chains host-key))
                 (dshifts (host-dshift-tiles host-key))
                 (view (loop for f in reg-fields
                             collect (cons (list :reg f)
                                           (wide-reassemble
                                            (loop for k below n collect (wide-reg-limb f k reg-stride))
                                            l))))
                 (want `(wrap ,guest-width ,(sublis view expr :test #'equal))))
            (cond
              ;; Case 1: Multi-limb wide addition or subtraction -> HW carry chain or SW carry fallback
              ((and (member op '(+ -)) (= (length head) 3))
               (let* ((kind (if (eq op '+) :add :sub))
                      (lo-ch (find-host-carry-chain chains kind l nil))
                      (mid-ch (and (> n 2) (find-host-carry-chain chains kind l t)))
                      (hw-ok (and lo-ch (or (= n 2) mid-ch)))
                      (a-limbs (wide-split (second head) :limb-width l :limbs n :reg-stride reg-stride))
                      (b-limbs (wide-split (third head) :limb-width l :limbs n :reg-stride reg-stride)))
                 (when (and a-limbs b-limbs)
                   ;; Build the exact reassembled N-limb host expression from the derived carry ops
                   (let* ((c-op (if (eq kind :add) 'carry-out 'borrow-out))
                          (a-op (if (eq kind :add) '+ '-))
                          (cin 0)
                          (host-limbs nil)
                          (host-ops nil))
                     (dotimes (k n)
                       (let* ((ak `(wrap ,l ,(nth k a-limbs)))
                              (bk `(wrap ,l ,(nth k b-limbs)))
                              (rk (if (= k 0)
                                      `(wrap ,l (,a-op ,ak ,bk))
                                      `(wrap ,l (,a-op ,ak ,bk ,cin))))
                              (ck (if (= k 0)
                                      `(,c-op ,l ,ak ,bk)
                                      `(,c-op ,l ,ak ,bk ,cin))))
                         (push rk host-limbs)
                         (setq cin ck)
                         (cond
                           (hw-ok
                            (push (cond ((= k 0) (getf lo-ch :lo-op))
                                        ((= k 1) (getf lo-ch :hi-op))
                                        (t (getf mid-ch :hi-op)))
                                  host-ops))
                           (t
                            (push (if (eq kind :add) :sw-add :sw-sub) host-ops)
                            (when (< k (1- n))
                              (push :sw-carry-extract host-ops)
                              (push (if (eq kind :add) :sw-add-carry :sw-sub-borrow) host-ops))))))
                     (setq host-limbs (nreverse host-limbs)
                           host-ops (nreverse host-ops))
                     (let* ((got (wide-reassemble host-limbs l))
                            (proof (if verify
                                       (prove-same want got :reg-width l)
                                       '(:proved)))
                            ;; Naive split cost without hardware carry: 1 insn for limb 0 + 4 per upper limb
                            (naive-insns (+ 1 (* 4 (1- n))))
                            (fused-insns (length host-ops)))
                       (when (eq (car proof) :proved)
                         (list :fusion-kind (if hw-ok :wide-hw-carry-chain :wide-sw-carry-chain)
                               :host host-key
                               :op kind
                               :guest-width guest-width
                               :limb-width l
                               :limbs n
                               :host-ops host-ops
                               :naive-insns naive-insns
                               :fused-insns fused-insns
                               :proved t
                               :proof proof)))))))

              ;; Case 2: Cross-limb wide constant shift -> SHLD / SHRD / EXTR + final limb shift
              ((and (eq op 'ash) (= (length head) 3) (integerp (third head))
                    (/= (third head) 0) (< (abs (third head)) l))
               (let* ((amt (third head))
                      (dir (if (> amt 0) :left :right))
                      (s (abs amt))
                      (signed (and (consp (second head)) (eq (car (second head)) 'sext)))
                      (dtl (find-host-dshift dshifts dir l t))
                      (a-limbs (wide-split (second head) :limb-width l :limbs n :reg-stride reg-stride)))
                 (when (and dtl a-limbs)
                   (let ((host-limbs nil)
                         (host-ops nil))
                     (if (eq dir :left)
                         (dotimes (k n)
                           (if (= k 0)
                               (progn
                                 (push `(wrap ,l (ash ,(nth 0 a-limbs) ,s)) host-limbs)
                                 (push :shl-limb host-ops))
                               (progn
                                 (push (dshift-closed-body :left l (nth k a-limbs) (nth (1- k) a-limbs) s)
                                       host-limbs)
                                 (push (getf dtl :op) host-ops))))
                         (dotimes (k n)
                           (if (= k (1- n))
                               (progn
                                 (let ((top `(wrap ,l ,(nth k a-limbs))))
                                   (push `(wrap ,l (ash ,(if signed `(sext ,l ,top) top) ,(- s))) host-limbs))
                                 (push (if signed :sar-limb :shr-limb) host-ops))
                               (progn
                                 (push (dshift-closed-body :right l (nth k a-limbs) (nth (1+ k) a-limbs) s)
                                       host-limbs)
                                 (push (getf dtl :op) host-ops)))))
                     (setq host-limbs (nreverse host-limbs)
                           host-ops (nreverse host-ops))
                     (let* ((got (wide-reassemble host-limbs l))
                            (proof (if verify
                                       (prove-same want got :reg-width l)
                                       '(:proved)))
                            ;; Naive cross-limb shift: 3 insns (shl + shr + or) per cross-limb + 1 edge shift
                            (naive-insns (+ 1 (* 3 (1- n))))
                            (fused-insns (length host-ops)))
                       (when (eq (car proof) :proved)
                         (list :fusion-kind :wide-dshift
                               :host host-key
                               :dir dir
                               :shift-amount s
                               :guest-width guest-width
                               :limb-width l
                               :limbs n
                               :host-ops host-ops
                               :naive-insns naive-insns
                               :fused-insns fused-insns
                               :proved t
                               :proof proof)))))))

              (t nil))))))))
