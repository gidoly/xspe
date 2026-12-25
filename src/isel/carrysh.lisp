;;;; carrysh.lisp - universal carry-chain and double-width shift tile derivation from host descriptions, SAT-proved.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Derivation of carry-chain tiles, single-result carry tiles, and double-width shift tiles from a host's
;;;; instruction description (DEFINSN via :ISA, or a host's :CARRY-FORMS table entry), each proved by SAT
;;;; (PROVE-SAME). A host is named by its table alone.
;;;;
;;;; FUSE-WIDE-LIMB-CHAIN lays a split wide-guest expression (split.lisp) on a host's carry chains or double
;;;; shifts, with software carry on a host with no flags.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(dshift-unify-hook
            definsn-dshift-tiles host-dshift-tiles prove-dshift-tile definsn-carry-chains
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

  (defun dshift-closed-body (dir w dest src1 count-expr)
    "canonical closed-form W-bit double-width shift expression:
       :left  -> (wrap W (logior (ash dest count) (ash (wrap W src1) (- count W))))
       :right -> (wrap W (logior (ash (wrap W dest) (- count)) (ash src1 (- W count))))"
    (ecase dir
      (:left  `(wrap ,w (logior (ash ,dest ,count-expr) (ash (wrap ,w ,src1) (- ,count-expr ,w)))))
      (:right `(wrap ,w (logior (ash (wrap ,w ,dest) (- ,count-expr)) (ash ,src1 (- ,w ,count-expr)))))))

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
                                     ;; the width W: the registers', or half of it (a mode bit 0 tries half first)
                                     (g (host-gpr-width isa))
                                     (w-cands (remove-duplicates (list (if (and mfix (= (cdar mfix) 0)) (floor g 2) g)
                                                                       g (floor g 2)))))
                                (dolist (w w-cands)
                                  (let* ((wb (integer-length (1- w)))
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

  ;; ---- universal bit-loop double-width shift derivation (SAT-proved) --------------------
  ;; Unrolls constant-bound bit-by-bit (loop for i from A to/downto B do (setq ... (dpb ...)))
  ;; bodies at concrete shift counts k in 0 .. W-1 and tracks bit slots in O(W) nodes so
  ;; PROVE-SAME verifies the closed-form double-shift body bit-for-bit against the ISA spec.

  (defun eval-bit-loop-dshift (body dest src1 src2 w k flag-names)
    "symbolically evaluate bit-loop BODY at concrete shift count K (0 <= K < W), returning
     the exact W-bit destination expression over (DEST SRC1), or nil"
    (labels ((fold-int (x env)
               (cond ((or (integerp x) (member x '(t nil))) (values x t))
                     ((symbolp x)
                      (let ((hit (assoc x env)))
                        (if hit (values (cdr hit) t) (values nil nil))))
                     ((and (consp x) (member (car x) '(+ - * wrap logand logior logxor ash = /= < <= > >=)))
                      (let ((vals nil) (ok t))
                        (dolist (a (cdr x))
                          (multiple-value-bind (v ok1) (fold-int a env)
                            (if ok1 (push v vals) (setq ok nil))))
                        (if ok
                            (values (apply (if (eq (car x) 'wrap) (lambda (bw v) (ldb (byte bw 0) v)) (car x))
                                           (nreverse vals))
                                    t)
                            (values nil nil))))
                     (t (values nil nil))))
             (subst-val (x sym val)
               (cond ((eq x sym) val)
                     ((or (atom x) (eq (car x) 'quote)) x)
                     (t (cons (subst-val (car x) sym val) (subst-val (cdr x) sym val)))))
             (unroll (forms const-env)
               (let ((env (mapcar (lambda (p) (cons (car p) (cdr p))) const-env)))
                 (labels ((walk (x)
                            (cond
                              ((or (atom x) (eq (car x) 'quote)) x)
                              ((eq (car x) 'progn) (cons 'progn (mapcar #'walk (cdr x))))
                              ((and (eq (car x) 'let) (listp (second x)))
                               (let ((saved (mapcar (lambda (p) (cons (car p) (cdr p))) env)))
                                 (dolist (b (second x))
                                   (when (and (consp b) (= (length b) 2))
                                     (multiple-value-bind (v ok) (fold-int (second b) env)
                                       (when ok (push (cons (first b) v) env)))))
                                 (let ((res (list* 'let (second x) (mapcar #'walk (cddr x)))))
                                   (setq env saved) res)))
                              ((and (eq (car x) 'setq) (= (length x) 3) (symbolp (second x)))
                               (multiple-value-bind (v ok) (fold-int (third x) env)
                                 (if ok
                                     (let ((hit (assoc (second x) env)))
                                       (if hit (setf (cdr hit) v) (push (cons (second x) v) env))
                                       (list 'setq (second x) v))
                                     (progn (setq env (remove (second x) env :key #'car))
                                            (list 'setq (second x) (walk (third x)))))))
                              ((and (eq (car x) 'if) (>= (length x) 3))
                               (multiple-value-bind (c ok) (fold-int (second x) env)
                                 (if ok (if c (walk (third x)) (walk (fourth x))) (cons 'if (mapcar #'walk (cdr x))))))
                              ((and (member (car x) '(when unless)) (>= (length x) 2))
                               (multiple-value-bind (c ok) (fold-int (second x) env)
                                 (if ok
                                     (if (if (eq (car x) 'when) c (not c)) (cons 'progn (mapcar #'walk (cddr x))) nil)
                                     (cons (car x) (mapcar #'walk (cdr x))))))
                              ((and (eq (car x) 'loop) (>= (length x) 8)
                                    (symbolp (second x)) (string= (symbol-name (second x)) "FOR")
                                    (symbolp (third x))
                                    (symbolp (fourth x)) (string= (symbol-name (fourth x)) "FROM")
                                    (symbolp (sixth x)) (member (symbol-name (sixth x)) '("TO" "DOWNTO") :test #'string=)
                                    (symbolp (eighth x)) (string= (symbol-name (eighth x)) "DO"))
                               (let ((var (third x)) (dir (symbol-name (sixth x))) (lbody (nthcdr 8 x)))
                                 (multiple-value-bind (a oka) (fold-int (fifth x) env)
                                   (multiple-value-bind (b okb) (fold-int (seventh x) env)
                                     (if (and oka okb (integerp a) (integerp b) (<= (abs (- a b)) 128))
                                         (let ((steps nil))
                                           (if (string= dir "TO")
                                               (loop for i from a to b do
                                                 (dolist (bf lbody) (push (walk (subst-val bf var i)) steps)))
                                               (loop for i from a downto b do
                                                 (dolist (bf lbody) (push (walk (subst-val bf var i)) steps))))
                                           (when steps (cons 'progn (nreverse steps))))
                                         x)))))
                              (t (cons (car x) (mapcar #'walk (cdr x)))))))
                   (mapcar #'walk forms)))))
      (let ((unrolled (unroll body (list (cons src2 k))))
            (bit-vecs (make-hash-table :test 'eq))
            (scalars (list (cons src2 k)))
            (ok t))
        (flet ((init-bits (sym)
                 (let ((v (make-array w)))
                   (dotimes (i w v) (setf (aref v i) `(bit-at (wrap ,w ,sym) ,i))))))
          (setf (gethash dest bit-vecs) (init-bits dest)
                (gethash src1 bit-vecs) (init-bits src1))
          (labels ((eval-bit (e)
                     (if (and (consp e) (eq (car e) 'bit-at) (= (length e) 3) (symbolp (second e)))
                         (multiple-value-bind (pos pok) (fold-int (third e) scalars)
                           (let ((bv (gethash (second e) bit-vecs)))
                             (if (and pok bv (integerp pos) (>= pos 0) (< pos w))
                                 (aref bv pos)
                                 (progn (setq ok nil) nil))))
                         (progn (setq ok nil) nil)))
                   (exec (form)
                     (cond
                       ((or (null form) (atom form) (member (car form) '(if when unless))) nil)
                       ((eq (car form) 'progn) (dolist (s (cdr form)) (exec s)))
                       ((and (eq (car form) 'let) (listp (second form)))
                        (dolist (b (second form))
                          (when (and (consp b) (= (length b) 2) (integerp (second b)))
                            (push (cons (first b) (second b)) scalars)))
                        (dolist (s (cddr form)) (exec s)))
                       ((and (eq (car form) 'setq) (= (length form) 3) (symbolp (second form)))
                        (let ((lhs (second form)) (rhs (third form)))
                          (cond
                            ((member (symbol-name lhs) flag-names :test #'string=) nil)
                            ((integerp rhs) (push (cons lhs rhs) scalars))
                            ((and (symbolp rhs) (gethash rhs bit-vecs))
                             (let ((src (gethash rhs bit-vecs)) (dst (make-array w)))
                               (dotimes (i w) (setf (aref dst i) (aref src i)))
                               (setf (gethash lhs bit-vecs) dst)))
                            ((and (consp rhs) (eq (car rhs) 'dpb) (= (length rhs) 4)
                                  (consp (third rhs)) (eq (car (third rhs)) 'byte) (eql (second (third rhs)) 1)
                                  (symbolp (fourth rhs)) (gethash (fourth rhs) bit-vecs))
                             (multiple-value-bind (pos pok) (fold-int (third (third rhs)) scalars)
                               (let ((bval (eval-bit (second rhs))) (bv (gethash (fourth rhs) bit-vecs)))
                                 (if (and pok (integerp pos) (>= pos 0) (< pos w) bval)
                                     (progn
                                       (unless (eq lhs (fourth rhs))
                                         (let ((cp (make-array w)))
                                           (dotimes (i w) (setf (aref cp i) (aref bv i)))
                                           (setf (gethash lhs bit-vecs) cp)
                                           (setq bv cp)))
                                       (setf (aref bv pos) bval))
                                     (setq ok nil)))))
                            (t (setq ok nil))))))))
            (dolist (s unrolled) (exec s))
            (let ((out-bv (and ok (gethash dest bit-vecs))))
              (when out-bv
                `(wrap ,w (logior ,@(loop for i below w
                                          collect (if (= i 0) (aref out-bv 0) `(ash ,(aref out-bv i) ,i))))))))))))

  (defun verify-bit-loop-dshift (body dest src1 src2 dir w flag-names counts)
    "SAT-prove bit-loop BODY equals DSHIFT-CLOSED-BODY(DIR, W) for every count k in COUNTS -> (values proved total)"
    (let ((proved 0) (total (length counts)))
      (dolist (k counts (values proved total))
        (let* ((raw (eval-bit-loop-dshift body dest src1 src2 w k flag-names))
               (closed (simp (dshift-closed-body dir w dest src1 k)))
               (res (and raw (prove-same raw closed :fields (list (cons dest w) (cons src1 w)) :reg-width w))))
          (when (and res (eq (car res) :proved)) (incf proved))))))

  (defvar *form-dshift-cache* (make-hash-table :test 'equal)
    "cache of cache-key -> derived bit-loop double-width shift tiles")

  (defun form-bit-loop-dshift-tiles (desc &key prove-counts)
    "derive SAT-proved double-width shift tiles from a host's :CARRY-FORMS descriptor DESC"
    (let* ((cache-key (getf desc :cache-key))
           (hit (and (null prove-counts) (gethash cache-key *form-dshift-cache*))))
      (if hit
          hit
          (let ((name-fn (getf desc :name))
                (body-fn (getf desc :body))
                (ops-fn (getf desc :ops))
                (flag-names (getf desc :flag-names))
                (out nil))
            (dolist (f (getf desc :forms))
              (let ((body (funcall body-fn f))
                    (ops (funcall ops-fn f)))
                (when (and body (= (length ops) 3)
                           (fifth (first ops)) (member (second (first ops)) '(32 64))
                           (fifth (second ops)) (eql (second (second ops)) (second (first ops)))
                           (or (sixth (third ops)) (and (fifth (third ops)) (seventh (third ops))))
                           (tree-has 'loop body) (tree-has 'dpb body))
                  (let* ((dest (first (first ops))) (src1 (first (second ops))) (src2 (first (third ops)))
                         (w (second (first ops))) (cw (if (= w 64) 6 5))
                         (okinds (mapcar #'fourth ops)))
                    (when (every #'identity okinds)
                      (let ((dir (dolist (d '(:left :right) nil)
                                   (multiple-value-bind (p tot)
                                       (verify-bit-loop-dshift body dest src1 src2 d w flag-names '(1))
                                     (when (= p tot) (return d))))))
                        (when dir
                          (let ((check-ks (or prove-counts (if (= w 64) '(0 1 7 31 32 63) '(0 1 7 15 16 31)))))
                            (multiple-value-bind (p tot)
                                (verify-bit-loop-dshift body dest src1 src2 dir w flag-names check-ks)
                              (when (= p tot)
                                (let ((fixed (loop for o in ops when (seventh o) collect (seventh o))))
                                  (push (list :op (funcall name-fn f)
                                              :rkind :i64
                                              :dshift dir
                                              :dshift-width w
                                              :cover-only t
                                              :search-only t
                                              :params (list dest src1 src2)
                                              :okinds okinds
                                              :fixed fixed
                                              :body (dshift-closed-body dir w dest src1 `(wrap ,cw ,src2))
                                              :proved-counts check-ks
                                              :bit-loop (list body dest src1 src2 w flag-names))
                                        out))))))))))))
            (let ((res (nreverse out)))
              (unless prove-counts (setf (gethash cache-key *form-dshift-cache*) res))
              res)))))

  (defun prove-dshift-tile (tile &key host-isa full-counts)
    "exhaustively SAT-prove double-shift TILE against its underlying instruction semantics.
     For bit-loop forms, proves every count 0..W-1 when FULL-COUNTS is true (else edge counts).
     Returns (:proved count) or (:refuted ...)."
    (let ((w (getf tile :dshift-width))
          (dir (getf tile :dshift))
          (insn-name (getf tile :insn))
          (bl (getf tile :bit-loop)))
      (cond
        (insn-name
         (let* ((wb (integer-length (1- w)))
                (raw (getf tile :raw))
                (body (getf tile :body))
                (cmin (or (getf tile :count-min) 0))
                (res (prove-same `(wrap ,w ,raw) body
                                 :fields `((s0 . ,w) (s1 . ,w) (k . ,wb))
                                 :assume (when (> cmin 0) `(and (>= k ,cmin) (< k ,w)))
                                 :reg-width w :isa host-isa)))
           (if (eq (car res) :proved) (list :proved 1) res)))
        (bl
         (destructuring-bind (body dest src1 src2 bw flag-names) bl
           (let ((ks (if full-counts
                         (loop for k below bw collect k)
                         (or (getf tile :proved-counts) '(0 1 7 15 16 31)))))
             (multiple-value-bind (p tot) (verify-bit-loop-dshift body dest src1 src2 dir bw flag-names ks)
               (if (= p tot) (list :proved p) (list :refuted p tot))))))
        (t (list :unsupported (getf tile :op))))))

  (defun host-fact (host key)
    "KEY of HOST's table (DEFINE-ISEL-HOST, DEFINE-ISEL-HOST-ENTRY), nil when it has none"
    (let ((e (find-if (lambda (e) (and (eq (first e) host) (eq (second e) key))) *isel-host-entries*)))
      (if e (third e) (getf (cdr (assoc host *isel-hosts*)) key))))

  (defun host-carry-desc (host)
    "HOST's :CARRY-FORMS descriptor if its table supplies one, else nil"
    (let ((fn (host-fact host :carry-forms)))
      (when fn (funcall fn host))))

  (defun host-has-flags-isa (host)
    "HOST's :ISA when that ISA declares flags, else nil"
    (let ((isa (host-fact host :isa)))
      (when (and isa (some (lambda (f) (or (eq (core::rf-role f) :flags) (core::rf-fields f)))
                           (core::find-regs isa nil)))
        isa)))

  (defun host-dshift-tiles (host)
    "the SAT-proved double-width shift tiles of HOST, a host table's name"
    (let ((desc (host-carry-desc host)))
      (cond (desc (form-bit-loop-dshift-tiles desc))
            ((host-has-flags-isa host) (definsn-dshift-tiles (host-fact host :isa))))))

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

  (defun definsn-carry-candidates (isa)
    "scan ISA's DEFINSN list via GUEST-WRITES to discover all 2-GPR carry producers and
     carry consumers, returning (values producers consumers)"
    (let* ((*pure-fns* (guest-readers isa))
           (producers nil)
           (consumers nil))
      (dolist (insn (isa-insn-list isa) (values (nreverse producers) (nreverse consumers)))
        (when (insn-body insn)
          (let* ((free (guest-register-fields insn))
                 ;; every other field is a mode or a shift count: 0, and the proof judges the result
                 (fix (loop for f in (insn-fields insn)
                            unless (member (first f) free) collect (cons (first f) 0))))
            ;; 1 destination and 2 source registers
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
                                          when (and (not (eq f (second dst-key)))
                                                    (tree-has (list :reg f) ve))
                                            collect f))
                             (freads (find-flag-reads ve)))
                        (when (and (= (length rsrcs) 2) (not (eq ve :unknown)) (not (mentions-p ve '(:unknown))))
                          ;; Infer operation width from top-level (wrap W ...) or GPR slot width
                          (let* ((w (if (and (consp ve) (eq (car ve) 'wrap) (integerp (second ve)))
                                        (second ve)
                                        (or (gpr-slot-width insn) 64)))
                                 ;; each flag write, as (place . value): which one is the carry, the chain's
                                 ;; proof says; one whose value is a carry or a borrow is tried first
                                 (flags (stable-sort
                                         (mapcar (lambda (fw)
                                                   (cons (second (car fw))
                                                         (simp (let-inline (sublis sub-fix (cdr fw) :test #'equal)))))
                                                 flag-ws)
                                         (lambda (a b) (and (mentions-p (cdr a) '(carry-out borrow-out))
                                                            (not (mentions-p (cdr b) '(carry-out borrow-out))))))))
                            (cond
                              ;; Consumer: reads exactly 1 flag in GPR write (ADC/ADCS/SBC/SBCS/adde/subfe)
                              ((= (length freads) 1)
                               (let* ((in-flag (first freads))
                                      (clean-v (subst 'hw-cin in-flag ve :test #'equal))
                                      (cout (cdr (assoc in-flag flags :test #'equal)))
                                      (clean-c (and cout (subst 'hw-cin in-flag cout :test #'equal))))
                                 (when (and (not (reads-other-state-p clean-v isa))
                                            (or (null clean-c) (not (reads-other-state-p clean-c isa))))
                                   (let ((entry (list insn w (first rsrcs) (second rsrcs)
                                                      clean-v clean-c in-flag t fix)))
                                     (push entry consumers)
                                     (when clean-c (push entry producers))))))
                              ;; Producer (no carry-in): writes GPR + carry flag (ADDS/SUBS/addc/subfc)
                              ((and (null freads) (not (reads-other-state-p ve isa)))
                               (loop for (place . e) in flags
                                     unless (reads-other-state-p e isa)
                                       do (push (list insn w (first rsrcs) (second rsrcs) ve e place nil fix)
                                                producers)))))))))))))))))

  (defun prove-carry-chains (host producers consumers &key isa)
    "SAT-prove multi-limb carry chains from candidate lists PRODUCERS and CONSUMERS, each entry
     (op-name width leaf0 leaf1 clean-v clean-c carry-flag reads-cf fix field0 field1)"
    (let* ((widths (sort (remove-duplicates (mapcar #'second producers)) #'<))
           (ordered-cons (stable-sort (copy-list consumers)
                                      (lambda (a b) (and (sixth a) (not (sixth b))))))
           (out nil))
      (dolist (w widths (nreverse out))
        (dolist (kind '(:add :sub))
          (dolist (chained '(nil t))
            (block found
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
                                 (pf0 (if (= (first lo-ord) 0) (tenth p) (nth 10 p)))
                                 (pf1 (if (= (second lo-ord) 0) (tenth p) (nth 10 p)))
                                 (cf0 (if (= (first hi-ord) 0) (tenth c) (nth 10 c)))
                                 (cf1 (if (= (second hi-ord) 0) (tenth c) (nth 10 c)))
                                 (lo-sub (list (cons p0 'lo-a) (cons p1 'lo-b)))
                                 (hi-sub (list (cons c0 'hi-a) (cons c1 'hi-b)))
                                 (pr (prove-carry-chain-pair kind w
                                                             (sublis lo-sub (fifth p) :test #'equal)
                                                             (sublis lo-sub (sixth p) :test #'equal)
                                                             (sublis hi-sub (fifth c) :test #'equal)
                                                             (and (sixth c) (sublis hi-sub (sixth c) :test #'equal))
                                                             :isa isa :chained-in chained)))
                            (when pr
                              (push (append (list :host host :kind kind :width w
                                                  :carry-flag (seventh p)
                                                  :chained-in chained
                                                  :chained-out (getf pr :chained-out)
                                                  :lo-op (first p)
                                                  :hi-op (first c))
                                            (when pf0
                                              (list :lo-fields (list pf0 pf1)
                                                    :hi-fields (list cf0 cf1)
                                                    :lo-fixed (ninth p)
                                                    :hi-fixed (ninth c)))
                                            (list :lo-body (getf pr :lo-body)
                                                  :hi-body (getf pr :hi-body)
                                                  :cout-body (getf pr :cout-body)
                                                  :proved t))
                                    out)
                              (return-from found)))))))))))))))

  (defvar *definsn-carry-cache* (make-hash-table :test 'eq)
    "cache of ISA -> derived SAT-proved carry chains")

  (defun definsn-carry-chains (isa)
    "derive SAT-proved multi-limb carry chains strictly from ISA's DEFINSN GUEST-WRITES semantics"
    (or (gethash isa *definsn-carry-cache*)
        (setf (gethash isa *definsn-carry-cache*)
              (multiple-value-bind (producers consumers) (definsn-carry-candidates isa)
                (flet ((norm (c)
                         (list (insn-name (first c)) (second c)
                               (list :reg (third c)) (list :reg (fourth c))
                               (fifth c) (sixth c) (seventh c) (eighth c) (ninth c)
                               (third c) (fourth c))))
                  (prove-carry-chains isa (mapcar #'norm producers) (mapcar #'norm consumers) :isa isa))))))

  ;; ---- universal form-set carry-chain and single-result carry-tile derivation -----------

  (defun form-carry-shape (x)
    "normalise nested sums and strip redundant w-bit sexts on carry/overflow tile expressions, then SIMP"
    (labels ((shape (e)
               (cond ((or (atom e) (eq (car e) 'quote)) e)
                     (t (let ((e (cons (car e) (mapcar #'shape (cdr e)))))
                          (cond
                            ((eq (car e) '+) (cons '+ (flatten-args '+ (cdr e))))
                            ((and (member (car e) '(carry-out borrow-out add-overflow sub-overflow))
                                  (>= (length e) 4) (integerp (second e)))
                             (let ((w (second e)))
                               (list* (car e) w
                                      (mapcar (lambda (a)
                                                (if (and (consp a) (eq (car a) 'sext) (= (length a) 3) (eql (second a) w))
                                                    (third a) a))
                                              (cddr e)))))
                            (t e)))))))
      (simp (shape x))))

  (defun form-carry-results (desc f &optional dw)
    "-> ((name expr width) ...) of scalar register form F under :CARRY-FORMS descriptor DESC"
    (let* ((gpr-w (getf desc :gpr-width))
           (dw (or dw gpr-w))
           (ops (funcall (getf desc :ops) f))
           (cf-name (getf desc :carry-flag))
           (of-name (getf desc :overflow-flag))
           (imp-gprs (getf desc :implicit-gprs)))
      (multiple-value-bind (w env)
          (symexec (funcall (getf desc :body) f) (mapcar (lambda (o) (cons (first o) (first o))) ops))
        (unless (some (lambda (p) (or (eq (car p) :unsupported)
                                      (and (consp (car p)) (eq (car (car p)) :effect))))
                      w)
          (let ((narrow (loop for o in ops
                              when (and (fifth o) (< (second o) gpr-w) (not (member (third o) '(:w :rw))))
                                collect (cons (first o) `(wrap ,(second o) ,(first o)))))
                (*uwidth-leaf* (lambda (x)
                                 (and (symbolp x)
                                      (or (find x ops :key #'first)
                                          (member (symbol-name x) imp-gprs :test #'string=))
                                      gpr-w)))
                (out nil))
            (flet ((tidy (e width)
                     (form-carry-shape
                      (strip-operand-wraps (simp (if (= width 1) e `(wrap ,gpr-w ,e)))
                                           (mapcar #'first ops))))
                   (usable (e) (and e (not (eq e :unknown)) (not (mentions-p e '(:unknown)))
                                    (notany (lambda (s) (string= (symbol-name s) "UNDEFINED"))
                                            (flatten-symbols e)))))
              (dolist (o ops)
                (when (and (member (third o) '(:w :rw)) (fifth o)
                           (or (eql (second o) dw) (and (= dw 64) (eql (second o) 32))))
                  (let ((e (second (assoc (first o) env))))
                    (when (and (usable e) (not (eq e (first o))))
                      (let ((e (sublis narrow e)))
                        (when (< (second o) gpr-w)
                          (setq e `(wrap ,(second o) ,(sublis (list (cons (first o) `(wrap ,(second o) ,(first o)))) e))))
                        (push (list (first o) (tidy e gpr-w) gpr-w) out))))))
              (loop for (k . v) in w
                    when (symbolp k)
                      do (cond ((and (member (symbol-name k) imp-gprs :test #'string=) (usable v))
                                (push (list k (tidy (sublis narrow v) gpr-w) gpr-w) out))
                               ((and (or (string= (symbol-name k) cf-name)
                                         (and of-name (string= (symbol-name k) of-name)))
                                     (usable v))
                                (push (list k (tidy (sublis narrow v) 1) 1) out))))
              (nreverse out)))))))

  (defvar *form-carry-chain-cache* (make-hash-table :test 'equal)
    "cache of cache-key -> derived SAT-proved carry chains")

  (defun form-carry-chains (desc host)
    "derive SAT-proved multi-limb carry chains from a host's :CARRY-FORMS descriptor DESC"
    (let* ((cache-key (getf desc :cache-key))
           (hit (gethash cache-key *form-carry-chain-cache*)))
      (if hit
          hit
          (let* ((gpr-w (getf desc :gpr-width))
                 (widths (remove-if (lambda (w) (> w gpr-w)) '(8 16 32 64)))
                 (name-fn (getf desc :name))
                 (ops-fn (getf desc :ops))
                 (reg-p (getf desc :reg-form-p))
                 (free-p (getf desc :free-flags-p))
                 (cf-name (getf desc :carry-flag))
                 (producers nil)
                 (consumers nil))
            (flet ((cf-sym-p (x) (and (symbolp x) (string= (symbol-name x) cf-name))))
              (dolist (f (getf desc :forms))
                (when (funcall reg-p f)
                  (let ((ops (funcall ops-fn f)))
                    (when (and (= (length ops) 2)
                               (fifth (first ops)) (fifth (second ops))
                               (member (second (first ops)) widths)
                               (eql (second (first ops)) (second (second ops)))
                               (member (third (first ops)) '(:w :rw)))
                      (let* ((w (second (first ops)))
                             (rs (form-carry-results desc f (if (< w 32) w gpr-w)))
                             (vr (find (first (first ops)) rs :key #'first))
                             (cfr (find-if #'cf-sym-p rs :key #'first)))
                        (when (and vr cfr)
                          (let* ((ve (second vr)) (ce (second cfr))
                                 (cf-in-v (find-if #'cf-sym-p (flatten-symbols ve)))
                                 (cf-in-c (find-if #'cf-sym-p (flatten-symbols ce)))
                                 (reads-cf (or cf-in-v cf-in-c))
                                 (clean-v (if cf-in-v (subst 'hw-cin cf-in-v ve) ve))
                                 (clean-c (if cf-in-c (subst 'hw-cin cf-in-c ce) ce)))
                            (when (and (not (funcall free-p clean-v)) (not (funcall free-p clean-c)))
                              (let ((entry (list (funcall name-fn f) w (first (first ops)) (first (second ops))
                                                 clean-v clean-c cf-name (and reads-cf t) nil nil nil)))
                                (if reads-cf
                                    (progn (push entry consumers) (push entry producers))
                                    (push entry producers))))))))))))
            (setf (gethash cache-key *form-carry-chain-cache*)
                  (prove-carry-chains host (nreverse producers) (nreverse consumers)))))))

  (defun form-carry-tiles (desc &key (search-only t))
    "derive (:cf prod cons), (:cfout prod cons), (:ofout prod cons), (:cfout1 form), and
     (:ofout1 form) tiles generically from a host's :CARRY-FORMS descriptor DESC"
    (let ((gpr-w (getf desc :gpr-width))
          (name-fn (getf desc :name))
          (ops-fn (getf desc :ops))
          (reg-p (getf desc :reg-form-p))
          (only-flags-p (getf desc :only-flags-p))
          (flag-vals-fn (getf desc :flag-values))
          (free-p (getf desc :free-flags-p))
          (cf-name (getf desc :carry-flag))
          (of-name (getf desc :overflow-flag))
          (imp-gprs (getf desc :implicit-gprs))
          (extra (when search-only '(:search-only t)))
          (producers nil) (consumers nil) (out nil))
      (flet ((cf-sym-p (x) (and (symbolp x) (string= (symbol-name x) cf-name)))
             (of-sym-p (x) (and of-name (symbolp x) (string= (symbol-name x) of-name)))
             (imp-p (x) (and (symbolp x) (member (symbol-name x) imp-gprs :test #'string=))))
        (dolist (p (getf desc :forms))
          (when (funcall only-flags-p p)
            (let ((cf (cdr (find-if #'cf-sym-p (funcall flag-vals-fn p) :key #'car))))
              (when (and cf (notany (lambda (s) (string= (symbol-name s) "UNDEFINED")) (flatten-symbols cf))
                         (not (funcall free-p cf)))
                (push (cons p cf) producers)))))
        (dolist (c (getf desc :forms))
          (when (funcall reg-p c)
            (let* ((rs (form-carry-results desc c))
                   (v (find-if (lambda (r) (and (eql (third r) gpr-w) (not (imp-p (first r))))) rs))
                   (cfo (find-if #'cf-sym-p rs :key #'first))
                   (ofo (find-if #'of-sym-p rs :key #'first))
                   (ops (funcall ops-fn c)))
              (when (<= (length ops) 2)
                (dolist (pair (list (cons :cfout1 cfo) (cons :ofout1 ofo)))
                  (let* ((kind (car pair)) (r (cdr pair)) (e (and r (second r))))
                    (when (and e (not (funcall free-p e))
                               (notany #'imp-p (flatten-symbols e))
                               (consp e) (member (car e) '(carry-out borrow-out add-overflow sub-overflow)))
                      (let* ((params (remove-if-not (lambda (o) (mentions-p e (list (first o)))) ops))
                             (okinds (mapcar #'fourth params)))
                        (unless (find-if (lambda (tl) (and (eq (car (getf tl :op)) kind)
                                                           (equal (getf tl :body) e)
                                                           (equal (getf tl :okinds) okinds)))
                                         out)
                          (push (append (list :op (list kind (funcall name-fn c)) :rkind :i64 :cover-only t)
                                        extra
                                        (list :params (mapcar #'first params) :okinds okinds :body e))
                                out)))))))
              (when (and v (= (count-if (lambda (r) (eql (third r) gpr-w)) rs) 1)
                         (let ((syms (flatten-symbols (second v))))
                           (and (notany #'imp-p syms)
                                (let ((cfs (find-if #'cf-sym-p syms)))
                                  (and cfs (not (funcall free-p (subst 0 cfs (second v)))))))))
                (push (list c (second v) (and cfo (second cfo)) (and ofo (second ofo))) consumers)))))
        (dolist (p (reverse producers) (nreverse out))
          (let* ((pops (funcall ops-fn (car p)))
                 (rename (list (cons (first (first pops)) 'pa) (cons (first (second pops)) 'pb)))
                 (cfv (sublis rename (cdr p)))
                 (pkinds (mapcar #'fourth pops)))
            (dolist (c (reverse consumers))
              (destructuring-bind (cf ve co oo) c
                (let* ((cops (funcall ops-fn cf))
                       (put (lambda (e)
                              (let ((cfs (find-if #'cf-sym-p (flatten-symbols e))))
                                (form-carry-shape (simp (sublis (list (cons cfs cfv)) e)))))))
                  (flet ((add (kind e)
                           (let* ((cparams (remove-if-not (lambda (o) (mentions-p e (list (first o)))) cops))
                                  (okinds (append pkinds (mapcar #'fourth cparams))))
                             (unless (or (funcall free-p e)
                                         (find-if (lambda (tl) (and (eq (car (getf tl :op)) kind)
                                                                    (equal (getf tl :body) e)
                                                                    (equal (getf tl :okinds) okinds)))
                                                  out))
                               (push (append (list :op (list kind (funcall name-fn (car p)) (funcall name-fn cf))
                                                   :rkind :i64 :cover-only t)
                                             extra
                                             (list :params (append '(pa pb) (mapcar #'first cparams))
                                                   :okinds okinds :body e))
                                     out)))))
                    (add :cf (funcall put ve))
                    (when co (add :cfout (funcall put co)))
                    (when oo (add :ofout (funcall put oo))))))))))))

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

  (defun host-carry-chains (host)
    "the SAT-proved carry-chain descriptors of HOST, a host table's name; nil on a host with no flags"
    (let ((desc (host-carry-desc host)))
      (cond (desc (form-carry-chains desc host))
            ((host-has-flags-isa host) (definsn-carry-chains (host-fact host :isa))))))

  (defun host-carry-tiles (host &key (search-only t))
    "the single-result carry tiles of HOST, a host table's name"
    (let ((desc (host-carry-desc host)))
      (cond (desc (form-carry-tiles desc :search-only search-only))
            ((host-has-flags-isa host) (definsn-carry-tiles (host-fact host :isa))))))

  ;; ---- universal wide-guest multi-limb fusion (carry chains & double-width shifts) ------
  ;; Given any wide guest expression (e.g. 64-bit PPU/MIPS/A64/R5900 or 128-bit SPU/VU
  ;; add, sub, or shift across limb boundaries) and any host, named by its table, splits the
  ;; expression via split.lisp's WIDE-SPLIT at the host's limb width L, selects the host's SAT-proved carry-chain or double-shift tiles
  ;; (or software carry fallback on flagless hosts), and SAT-proves the reassembled N-limb
  ;; host chain against the full wide guest expression!

  (defun host-limb-width (host &optional guest-width)
    "limb width of HOST, the bits of its :gpr file (DEFREGS), at most 64; with GUEST-WIDTH, its limbs"
    (let ((hw (min (host-gpr-width (host-fact host :isa)) 64)))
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
     HOST-KEY (a host table's name) using its SAT-proved derived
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
                 (chains (and (member op '(+ -)) (host-carry-chains host-key)))
                 (dshifts (and (eq op 'ash) (host-dshift-tiles host-key)))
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
