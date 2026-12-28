;;;; idiom.lisp - declarative DEFINSN-driven loop-idiom recognition and JIT wide-vector lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architecture (zero guest ISA names, zero hardcoded guest opcodes, zero per-game hooks):
;;;;   1. At compile time (and in eval tests), walks (ISA-INSN-LIST isa) and inspects each
;;;;      instruction's normalized semantics via ISEL:GUEST-WRITES, DEFCONTROL (:pc, :npc,
;;;;      :insn-bytes, :delay), and DEFREGS (:gpr width, zero register, flag places).
;;;;   2. Translates any tight single-block self-loop into arch-neutral micro-ops and delegates
;;;;      pattern matching, formal soundness verification, and strategy selection to
;;;;      CORE:IDIOM-RECOGNIZE-SELF-LOOP, CORE:IDIOM-VERIFY-SOUNDNESS, and
;;;;      CORE:IDIOM-SELECT-STRATEGY (src/core/idiom.lisp).
;;;;   3. In a JIT translator (DEFINE-REC-IDIOM + DEFINE-REC-GUEST-IDIOM), emits a guarded
;;;;      host-native vector/bulk fast-path prefix ahead of the normal scalar block:
;;;;        - Pure DEFINSN host lowering: x86-64 (AVX-512 / AVX2 / SSE2 via *rec-host-features*),
;;;;          AArch64 (NEON 32B/16B), RV64 (word-64 16B unrolled + Mycroft SWAR).
;;;;        - Flat-RAM bounds + no-wraparound guard against *rec-idiom-ram-limit*.
;;;;        - Alias guard (u64)(dst - src) >= width for :copy.
;;;;        - Exact guest cycle/instruction-budget accounting: runs k = min(cnt, floor(left / L))
;;;;          iterations, debits exact k * L from chain->left, credits chain->native += k * L,
;;;;          and sets pc = npc = (finished ? exit_pc : loop_pc).
;;;;        - Exact exit register state (pointers, counter, last loaded byte) and flags.
;;;;        - Any failed guard falls straight through to the unmodified scalar JIT block.

(in-package :rec)

;;; =========================================================================================
;;; Part 1: Compile-time / eval-time declarative DEFINSN semantic loop extractor
;;; =========================================================================================

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *rec-idiom-insn-cache* (make-hash-table :test 'eq)
    "isa -> vector/hash of insn-index -> insn")
  (defparameter *rec-idiom-writes-cache* (make-hash-table :test 'eq)
    "insn -> cached (isel::guest-writes insn (isel::guest-assumptions insn))")

  (defun rjid-isa-insn-table (isa)
    (or (gethash isa *rec-idiom-insn-cache*)
        (let ((ht (make-hash-table :test 'eql)))
          (dolist (i (isa-insn-list isa))
            (setf (gethash (insn-index i) ht) i))
          (setf (gethash isa *rec-idiom-insn-cache*) ht))))

  (defun rjid-insn-writes (insn)
    (multiple-value-bind (v ok) (gethash insn *rec-idiom-writes-cache*)
      (if ok v
          (setf (gethash insn *rec-idiom-writes-cache*)
                (let* ((isa (insn-isa insn))
                       (isel::*pure-fns* (isel::guest-readers isa))
                       (isel::*field-widths* (isel::guest-field-widths isa insn))
                       (isel::*static-split-depth* 16))
                  (or (ignore-errors (isel::guest-writes insn nil))
                      (ignore-errors (isel::guest-writes insn (isel::guest-assumptions insn)))))))))

  (defun rjid-ordered-p (insn)
    "does INSN's access keep an order of its own (core's INSN-ORDERING), which the host's copy or fill of a loop would
     lose?"
    (multiple-value-bind (before after) (insn-ordering insn) (/= 0 (logior before after))))

  (defun rjid-gpr-file (isa)
    (find-if (lambda (f) (eq (core::rf-role f) :gpr)) (find-regs isa)))

  (defun rjid-gpr-width (isa)
    (let* ((f (rjid-gpr-file isa))
           (w (and f (core::rf-width f))))
      (if (integerp w) w 64)))

  (defun rjid-zero-reg (isa)
    (let ((f (rjid-gpr-file isa)))
      (and f (or (core::rf-zero f) (core::rf-zero-reads f)))))

  (defun rjid-mem-read-op-p (sym)
    (and (symbolp sym)
         (member (symbol-name sym) '("MEM-READ" "WMEM-READ") :test #'string=)))

  (defun rjid-mem-write-op-p (sym)
    (and (symbolp sym)
         (member (symbol-name sym) '("MEM-WRITE" "WMEM-WRITE") :test #'string=)))

  (defun rjid-sext (w v)
    (let* ((m (1- (ash 1 w)))
           (x (logand v m))
           (s (ash 1 (1- w))))
      (if (/= (logand x s) 0) (- x (ash 1 w)) x)))

  (defun rjid-wrap (w v)
    (logand v (1- (ash 1 w))))

  (defun rjid-rotr (w v r)
    (let* ((m (1- (ash 1 w)))
           (x (logand v m))
           (k (mod r w)))
      (if (= k 0) x
          (logior (ash x (- k)) (logand (ash x (- w k)) m)))))

  (defun rjid-eval-static (expr env pc-form pc-val zero-reg)
    "Substitute concrete instruction field values ENV, PC-FORM -> PC-VAL, and ZERO-REG -> 0,
     and fold all static arithmetic/bitwise/comparison/conditional subforms."
    (cond
      ((null expr) nil)
      ((eq expr t) t)
      ((integerp expr) expr)
      ((symbolp expr)
       (let ((hit (assoc expr env :test #'eq)))
         (if hit (cdr hit) expr)))
      ((atom expr) expr)
      ((equal expr pc-form) pc-val)
      ((eq (car expr) 'quote) (second expr))
      ((eq (car expr) :reg)
       (let ((r (rjid-eval-static (second expr) env pc-form pc-val zero-reg)))
         (if (and zero-reg (eql r zero-reg)) 0 (list :reg r))))
      ((eq (car expr) :rf)
       (cons :rf (mapcar (lambda (x) (rjid-eval-static x env pc-form pc-val zero-reg)) (cdr expr))))
      ((eq (car expr) :flag)
       (cons :flag (mapcar (lambda (x) (rjid-eval-static x env pc-form pc-val zero-reg)) (cdr expr))))
      ((eq (car expr) 'if)
       (let ((c (rjid-eval-static (second expr) env pc-form pc-val zero-reg)))
         (cond
           ((null c) (rjid-eval-static (fourth expr) env pc-form pc-val zero-reg))
           ((or (eq c t) (integerp c)) (rjid-eval-static (third expr) env pc-form pc-val zero-reg))
           (t (let ((t1 (rjid-eval-static (third expr) env pc-form pc-val zero-reg))
                    (t2 (rjid-eval-static (fourth expr) env pc-form pc-val zero-reg)))
                (cond
                  ((equal t1 t2) t1)
                  ((and (eq t1 t) (null t2)) c)
                  (t (list 'if c t1 t2))))))))
      (t
       (let* ((op (car expr))
              (args (mapcar (lambda (a) (rjid-eval-static a env pc-form pc-val zero-reg)) (cdr expr)))
              (all-int (every #'integerp args))
              (oname (if (symbolp op) (symbol-name op) "")))
         (cond
           ((and (string= oname "WRAP") (= (length args) 2))
            (let ((w (first args)) (x (second args)))
              (cond
                ((and (integerp w) (integerp x)) (rjid-wrap w x))
                ((and (consp x) (symbolp (car x)) (string= (symbol-name (car x)) "WRAP")
                      (eql (second x) w))
                 x)
                (t (list op w x)))))
           ((and (string= oname "SEXT") (= (length args) 2) all-int)
            (rjid-sext (first args) (second args)))
           ((and (string= oname "ASH") (= (length args) 2) all-int)
            (ash (first args) (second args)))
           ((and (string= oname "BIT-AT") (= (length args) 2) all-int)
            (if (logbitp (second args) (first args)) 1 0))
           ((and (string= oname "BIT-FIELD") (= (length args) 3) all-int)
            (ldb (byte (third args) (second args)) (first args)))
           ((and (string= oname "ROTR") (= (length args) 3) all-int)
            (rjid-rotr (first args) (second args) (third args)))
           ((and (string= oname "LDB") (= (length args) 2) (consp (first args))
                 (symbolp (caar args)) (string= (symbol-name (caar args)) "BYTE")
                 (integerp (second (first args))) (integerp (third (first args)))
                 (integerp (second args)))
            (ldb (byte (second (first args)) (third (first args))) (second args)))
           ((and (string= oname "LOGAND") all-int) (apply #'logand args))
           ((and (string= oname "LOGIOR") all-int) (apply #'logior args))
           ((and (string= oname "LOGXOR") all-int) (apply #'logxor args))
           ((and (string= oname "LOGNOT") (= (length args) 1) all-int) (lognot (first args)))
           ((and (string= oname "+") all-int) (apply #'+ args))
           ((and (string= oname "-") all-int) (apply #'- args))
           ((and (string= oname "*") all-int) (apply #'* args))
           ((and (string= oname "=") (= (length args) 2) (every #'integerp args))
            (= (first args) (second args)))
           ((and (string= oname "/=") (= (length args) 2) (every #'integerp args))
            (/= (first args) (second args)))
           ((and (string= oname "EQL") (= (length args) 2) (every #'integerp args))
            (eql (first args) (second args)))
           ((and (string= oname "<") (= (length args) 2) all-int) (< (first args) (second args)))
           ((and (string= oname ">") (= (length args) 2) all-int) (> (first args) (second args)))
           ((and (string= oname "<=") (= (length args) 2) all-int) (<= (first args) (second args)))
           ((and (string= oname ">=") (= (length args) 2) all-int) (>= (first args) (second args)))
           ((and (string= oname "NOT") (= (length args) 1)
                 (or (null (first args)) (eq (first args) t) (integerp (first args))))
            (not (first args)))
           ((and (string= oname "B2I") (= (length args) 1))
            (cond ((null (first args)) 0)
                  ((eq (first args) t) 1)
                  (t (list op (first args)))))
           ;; Algebraic simplifications on partially folded sums: (+ x 0) -> x, (+ x k1 k2) -> (+ x (+ k1 k2))
           ((string= oname "+")
            (let ((k 0) (non-k nil))
              (dolist (a args)
                (if (integerp a) (incf k a) (push a non-k)))
              (setq non-k (nreverse non-k))
              (cond
                ((null non-k) k)
                ((and (= k 0) (= (length non-k) 1)) (first non-k))
                ((= k 0) (cons '+ non-k))
                (t (cons '+ (append non-k (list k)))))))
           ((and (string= oname "-") (= (length args) 2) (eql (second args) 0))
            (first args))
           ((and (string= oname "-") (= (length args) 2) (integerp (second args)))
            (list '+ (first args) (- (second args))))
           (t (cons op args)))))))

  (defun rjid-strip-wrap (expr)
    "Unwrap outer (WRAP w x), (ZEXT w x), or (LDB (BYTE w 0) x) forms, returning (values inner min-width)."
    (let ((w nil) (e expr))
      (loop while (consp e)
            do (cond
                 ((and (symbolp (car e))
                       (member (symbol-name (car e)) '("WRAP" "ZEXT") :test #'string=)
                       (= (length e) 3) (integerp (second e)))
                  (let ((nw (second e)))
                    (setq w (if w (min w nw) nw)
                          e (third e))))
                 ((and (symbolp (car e)) (string= (symbol-name (car e)) "LDB")
                       (= (length e) 3) (consp (second e)) (symbolp (caadr e))
                       (string= (symbol-name (caadr e)) "BYTE")
                       (integerp (second (second e))) (eql (third (second e)) 0))
                  (let ((nw (second (second e))))
                    (setq w (if w (min w nw) nw)
                          e (third e))))
                 (t (return))))
      (values e w)))

  (defun rjid-norm-signed (k width)
    "Normalize integer K modulo WIDTH (default 64) to signed range [-2^(W-1), 2^(W-1)-1]."
    (let ((w (or width 64)))
      (rjid-sext w (rjid-wrap w k))))

  (defun rjid-match-affine (expr &optional (default-w 64))
    "Match EXPR to:
       (:const k)
       (:reg r off)
       (:add r1 r2)
       (:sub r1 r2)
       (:rf rf-name off)
     or NIL if not affine."
    (multiple-value-bind (e w0) (rjid-strip-wrap expr)
      (let ((w (or w0 default-w)))
        (cond
          ((integerp e) (list :const (rjid-norm-signed e w)))
          ((and (consp e) (eq (car e) :reg) (integerp (second e)))
           (list :reg (second e) 0))
          ((and (consp e) (eq (car e) :rf) (= (length e) 2))
           (list :rf (second e) 0))
          ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "+") (= (length e) 3))
           (let ((a (rjid-strip-wrap (second e)))
                 (b (rjid-strip-wrap (third e))))
             (cond
               ((and (consp a) (eq (car a) :reg) (integerp (second a)) (integerp b))
                (list :reg (second a) (rjid-norm-signed b w)))
               ((and (integerp a) (consp b) (eq (car b) :reg) (integerp (second b)))
                (list :reg (second b) (rjid-norm-signed a w)))
               ((and (consp a) (eq (car a) :rf) (= (length a) 2) (integerp b))
                (list :rf (second a) (rjid-norm-signed b w)))
               ((and (consp a) (eq (car a) :reg) (integerp (second a))
                     (consp b) (eq (car b) :reg) (integerp (second b)))
                (list :add (second a) (second b)))
               (t nil))))
          ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "-") (= (length e) 3))
           (let ((a (rjid-strip-wrap (second e)))
                 (b (rjid-strip-wrap (third e))))
             (cond
               ((and (consp a) (eq (car a) :reg) (integerp (second a)) (integerp b))
                (list :reg (second a) (rjid-norm-signed (- b) w)))
               ((and (consp a) (eq (car a) :rf) (= (length a) 2) (integerp b))
                (list :rf (second a) (rjid-norm-signed (- b) w)))
               ((and (consp a) (eq (car a) :reg) (integerp (second a))
                     (consp b) (eq (car b) :reg) (integerp (second b)))
                (list :sub (second a) (second b)))
               (t nil))))
          (t nil)))))

  (defun rjid-match-mem-read (expr default-w)
    "Match a memory read expression -> (values bytes addr-affine) or NIL."
    (multiple-value-bind (e _w) (rjid-strip-wrap expr)
      (declare (ignore _w))
      (when (and (consp e) (rjid-mem-read-op-p (car e)) (= (length e) 3) (integerp (second e)))
        (let ((bits (second e))
              (addr (rjid-match-affine (third e) default-w)))
          (when (and addr (zerop (mod bits 8)))
            (values (floor bits 8) addr))))))

  (defun rjid-match-zero-flag-expr (expr default-w)
    "Recognize a Z-flag formula (B2I (= X 0)) or CR0-style equality bit -> affine X, or NIL."
    (cond
      ((and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) "B2I") (= (length expr) 2))
       (let ((c (second expr)))
         (when (and (consp c) (symbolp (car c)) (string= (symbol-name (car c)) "=") (= (length c) 3))
           (cond ((eql (third c) 0) (rjid-match-affine (second c) default-w))
                 ((eql (second c) 0) (rjid-match-affine (third c) default-w))
                 (t nil)))))
      (t nil)))

  (defun rjid-match-branch-cond (cond-expr default-w)
    "Classify a folded branch condition into:
       (:nz reg) | (:z reg) | (:ne r1 r2) | (:eq r1 r2)
       (:flag-nz flag-form) | (:flag-z flag-form)
       (:rf-nz rf-sym) | (:rf-z rf-sym)
     or NIL if unrecognized."
    (labels ((unwrap-b2i-eq1 (e)
               ;; (= (b2i X) 1) -> X; (= (- 1 F) 1) -> (= F 0); (= F 1) -> (:eq1 F)
               (cond
                 ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "=") (= (length e) 3)
                       (eql (third e) 1) (consp (second e)) (symbolp (caadr e))
                       (string= (symbol-name (caadr e)) "B2I"))
                  (unwrap-b2i-eq1 (second (second e))))
                 ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "=") (= (length e) 3)
                       (eql (third e) 1) (consp (second e)) (symbolp (caadr e))
                       (string= (symbol-name (caadr e)) "-") (= (length (second e)) 3)
                       (eql (second (second e)) 1))
                  (list '= (third (second e)) 0))
                 ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "/=") (= (length e) 3)
                       (eql (third e) 0) (consp (second e)) (symbolp (caadr e))
                       (string= (symbol-name (caadr e)) "B2I"))
                  (unwrap-b2i-eq1 (second (second e))))
                 ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "/=") (= (length e) 3)
                       (eql (third e) 1) (consp (second e)) (symbolp (caadr e))
                       (string= (symbol-name (caadr e)) "B2I"))
                  (list 'not (second (second e))))
                 (t e))))
      (let ((e (unwrap-b2i-eq1 cond-expr)))
        (cond
          ;; (= (:flag ...) 0) -> :flag-nz ; (= (:flag ...) 1) -> :flag-z
          ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "=") (= (length e) 3)
                (consp (second e)) (eq (caadr e) :flag) (member (third e) '(0 1)))
           (if (= (third e) 0) (list :flag-nz (second e)) (list :flag-z (second e))))
          ;; (/= (:flag ...) 0) -> :flag-z ; (/= (:flag ...) 1) -> :flag-nz
          ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "/=") (= (length e) 3)
                (consp (second e)) (eq (caadr e) :flag) (member (third e) '(0 1)))
           (if (= (third e) 1) (list :flag-nz (second e)) (list :flag-z (second e))))
          ;; (/= X 0) or (= X 0)
          ((and (consp e) (symbolp (car e)) (member (symbol-name (car e)) '("/=" "=") :test #'string=)
                (= (length e) 3))
           (let* ((is-ne (string= (symbol-name (car e)) "/="))
                  (lhs (rjid-match-affine (second e) default-w))
                  (rhs (rjid-match-affine (third e) default-w)))
             (cond
               ((and lhs rhs (eq (car lhs) :reg) (= (third lhs) 0) (eq (car rhs) :const) (= (second rhs) 0))
                (list (if is-ne :nz :z) (second lhs)))
               ((and lhs rhs (eq (car rhs) :reg) (= (third rhs) 0) (eq (car lhs) :const) (= (second lhs) 0))
                (list (if is-ne :nz :z) (second rhs)))
               ((and lhs rhs (eq (car lhs) :reg) (= (third lhs) 0) (eq (car rhs) :reg) (= (third rhs) 0))
                (list (if is-ne :ne :eq) (second lhs) (second rhs)))
               ;; PowerPC BDNZ: (/= (- (:rf CTR) 1) 0)
               ((and lhs rhs (eq (car lhs) :rf) (eq (car rhs) :const) (= (second rhs) 0))
                (list (if is-ne :rf-nz :rf-z) (second lhs) (third lhs)))
               (t nil))))
          (t nil)))))

  (defun rjid-trivial-pc-effect-p (entry pc-form)
    "Ignore harmless (:EFFECT <pc-accessor>) entries emitted by symexec."
    (and (consp (car entry)) (eq (caar entry) :effect)
         (symbolp (second (car entry)))
         (consp pc-form) (symbolp (car pc-form))
         (string= (symbol-name (second (car entry))) (symbol-name (car pc-form)))))

  (defun rjid-classify-word (isa decode word pc)
    "Declaratively classify one concrete guest instruction WORD at PC purely from its
     DEFINSN semantics (ISEL:GUEST-WRITES). Returns a plist describing its micro-ops,
     or (:unknown t) if it has any unmodeled side effect / exception / unsupported op."
    (let* ((idx (funcall decode word))
           (insn (gethash idx (rjid-isa-insn-table isa))))
      (when (or (null insn) (rjid-ordered-p insn)) (return-from rjid-classify-word '(:unknown t)))
      (let* ((ctrl (find-control isa nil))
             (pc-form (getf ctrl :pc))
             (npc-form (getf ctrl :npc))
             (nnpc-form (getf ctrl :nnpc))
             (zero-reg (rjid-zero-reg isa))
             (gw (rjid-gpr-width isa))
             (env (loop for (fname pos width) in (insn-fields insn)
                        collect (cons fname (ldb (byte width pos) word))))
             (raw-writes (rjid-insn-writes insn)))
        ;; If generic symexec left an effect :unknown (e.g. predicated store), re-run symexec with
        ;; this word's concrete non-register field values (still 100% arch-neutral!).
        (when (or (null raw-writes)
                  (some (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                         (rjid-mem-write-op-p (second (car x)))
                                         (eq (cdr x) :unknown)))
                        raw-writes))
          (let* ((isel::*pure-fns* (isel::guest-readers isa))
                 (isel::*field-widths* (isel::guest-field-widths isa insn))
                 (isel::*static-split-depth* 16))
            (setq raw-writes (or (ignore-errors (isel::guest-writes insn env)) raw-writes))))
        (unless raw-writes (return-from rjid-classify-word '(:unknown t)))
        (let ((reg-writes nil)
              (rf-writes nil)
              (flag-writes nil)
              (mem-writes nil)
              (npc-write nil)
              (maybe-raise nil)
              (unknown nil))
          (dolist (entry raw-writes)
            (let* ((k (car entry))
                   (v (rjid-eval-static (cdr entry) env pc-form pc zero-reg)))
              (cond
                ((eq k :unsupported) (setq unknown t))
                ((rjid-trivial-pc-effect-p entry pc-form) nil)
                ;; Memory store
                ((and (consp k) (eq (car k) :effect) (rjid-mem-write-op-p (second k)))
                 (if (and (consp v) (rjid-mem-write-op-p (car v)) (= (length v) 4) (integerp (second v)))
                     (let* ((bits (second v))
                            (ve (fourth v))
                            ;; Unwrap byte-width masking (LOGAND x 255) on 8-bit store value
                            (ve (if (and (= bits 8) (consp ve) (symbolp (car ve))
                                         (string= (symbol-name (car ve)) "LOGAND")
                                         (= (length ve) 3) (eql (third ve) 255))
                                    (second ve)
                                    ve)))
                       (push (list (floor bits 8)
                                   (rjid-match-affine (third v) gw)
                                   (rjid-match-affine ve gw))
                             mem-writes))
                     (setq unknown t)))
                ;; Any other :effect -> reject (call, trap, atomic, fence, etc.)
                ((and (consp k) (eq (car k) :effect))
                 (if (and (symbolp (second k)) (string= (symbol-name (second k)) "RAISE")
                          (eq v :unknown))
                     ;; Defer checking whether the instruction folded to an unconditional non-raising op
                     (setq maybe-raise t)
                     (setq unknown t)))
                ;; GPR write
                ((and (consp k) (eq (car k) :reg))
                 (let ((r (rjid-eval-static (second k) env pc-form pc zero-reg)))
                   (cond
                     ((not (integerp r)) (setq unknown t))
                     ((and zero-reg (= r zero-reg)) nil) ; writes to hardwired zero register dropped
                     ((equal v (list :reg r)) nil)       ; no-op write (e.g. untaken predicate)
                     ((eq v :unknown) (setq unknown t))
                     (t (push (cons r v) reg-writes)))))
                ;; Control / flag / special-register place
                ((and (consp k) (eq (car k) :place))
                 (let ((p (second k)))
                   (cond
                     ((or (equal p npc-form) (and nnpc-form (equal p nnpc-form)))
                      (unless (equal v p) (setq npc-write v)))
                     ((and (consp p) (eq (car p) :flag))
                      (let ((fp (cons :flag (mapcar (lambda (x) (rjid-eval-static x env pc-form pc zero-reg)) (cdr p)))))
                        (unless (equal v fp) (push (cons fp v) flag-writes))))
                     ((and (consp p) (eq (car p) :rf) (= (length p) 2))
                      (unless (equal v p) (push (cons (second p) v) rf-writes)))
                     (t (setq unknown t)))))
                (t (setq unknown t)))))
          ;; If only :maybe-raise was seen, accept iff no remaining IF/UNKNOWN exists in actual writes
          (when (and maybe-raise (not unknown))
            (dolist (rw reg-writes)
              (when (and (consp (cdr rw)) (eq (car (cdr rw)) 'if)) (setq unknown t))))
          (when unknown (return-from rjid-classify-word '(:unknown t)))
          ;; Now turn the folded writes into canonical micro-ops!
          (let ((ops nil)
                (branch nil)
                (z-flag nil))
            ;; Check flag writes for Z-flag expression (e.g. A64/A32 SUBS/ADDS/CMP or PPU CR0)
            (dolist (fw flag-writes)
              (let ((za (rjid-match-zero-flag-expr (cdr fw) gw)))
                (when za (setq z-flag (cons (car fw) za)))))
            ;; 1. Conditional branch (NPC written)
            (when npc-write
              (when (or mem-writes reg-writes)
                (return-from rjid-classify-word '(:unknown t)))
              ;; Handle optional counter RF write (e.g. PowerPC BDNZ writing CTR = CTR - 1)
              (dolist (rfw rf-writes)
                (let ((aff (rjid-match-affine (cdr rfw) gw)))
                  (if (and aff (eq (car aff) :rf) (eq (second aff) (car rfw)))
                      (push (list :addi (list :rf (car rfw)) (list :rf (car rfw)) (third aff)) ops)
                      (return-from rjid-classify-word '(:unknown t)))))
              (if (and (consp npc-write) (eq (car npc-write) 'if) (= (length npc-write) 4))
                  (let* ((cond-m (rjid-match-branch-cond (second npc-write) gw))
                         (t-tgt (third npc-write))
                         (f-tgt (fourth npc-write)))
                    (if (and cond-m (integerp t-tgt) (or (equal f-tgt npc-form) (equal f-tgt nnpc-form) (integerp f-tgt)))
                        (setq branch (list :cond cond-m :target (rjid-wrap gw t-tgt)))
                        (return-from rjid-classify-word '(:unknown t))))
                  (return-from rjid-classify-word '(:unknown t)))
              (return-from rjid-classify-word (list :ops (nreverse ops) :branch branch :z-flag z-flag)))
            ;; 2. Byte store (with optional pre/post-inc base writeback)
            (when mem-writes
              (when (or (> (length mem-writes) 1) (> (length reg-writes) 1) rf-writes flag-writes)
                (return-from rjid-classify-word '(:unknown t)))
              (destructuring-bind (bytes addr val) (first mem-writes)
                (unless (and (= bytes 1) addr val (eq (car val) :reg) (= (third val) 0))
                  (return-from rjid-classify-word '(:unknown t)))
                (let ((wb (first reg-writes)))
                  (cond
                    ((and wb (eq (car addr) :reg))
                     (let ((wba (rjid-match-affine (cdr wb) gw)))
                       (unless (and wba (eq (car wba) :reg) (= (car wb) (second addr))
                                    (= (second wba) (second addr)) (/= (third wba) 0))
                         (return-from rjid-classify-word '(:unknown t)))
                       (let ((base (second addr)) (off (third addr)) (step (third wba)))
                         (cond
                           ((= off 0)
                            ;; post-increment: store [base], then base += step
                            (push (list :store base (second val) 1 0) ops)
                            (push (list :addi base base step) ops))
                           ((= off step)
                            ;; pre-increment: base += step, then store [base]
                            (push (list :addi base base step) ops)
                            (push (list :store base (second val) 1 0) ops))
                           (t (return-from rjid-classify-word '(:unknown t)))))))
                    ((and (null wb) (eq (car addr) :reg))
                     (push (list :store (second addr) (second val) 1 (third addr)) ops))
                    ((and (null wb) (eq (car addr) :add))
                     (push (list :add :tmp-addr (second addr) (third addr)) ops)
                     (push (list :store :tmp-addr (second val) 1 0) ops))
                    (t (return-from rjid-classify-word '(:unknown t))))))
              (return-from rjid-classify-word (list :ops (nreverse ops))))
            ;; 3. Byte load (with optional pre/post-inc base writeback)
            (let ((load-entry (find-if (lambda (rw) (nth-value 0 (rjid-match-mem-read (cdr rw) gw))) reg-writes)))
              (when load-entry
                (when (or (> (length reg-writes) 2) rf-writes flag-writes)
                  (return-from rjid-classify-word '(:unknown t)))
                (multiple-value-bind (bytes addr) (rjid-match-mem-read (cdr load-entry) gw)
                  (unless (and (= bytes 1) addr)
                    (return-from rjid-classify-word '(:unknown t)))
                  (let* ((dst (car load-entry))
                         (wb (find-if (lambda (rw) (not (eq rw load-entry))) reg-writes)))
                    (cond
                      ((and wb (eq (car addr) :reg))
                       (let ((wba (rjid-match-affine (cdr wb) gw)))
                         (unless (and wba (eq (car wba) :reg) (= (car wb) (second addr))
                                      (= (second wba) (second addr)) (/= (third wba) 0))
                           (return-from rjid-classify-word '(:unknown t)))
                         (let ((base (second addr)) (off (third addr)) (step (third wba)))
                           (cond
                             ((= off 0)
                              (push (list :load dst base 1 0) ops)
                              (push (list :addi base base step) ops))
                             ((= off step)
                              (push (list :addi base base step) ops)
                              (push (list :load dst base 1 0) ops))
                             (t (return-from rjid-classify-word '(:unknown t)))))))
                      ((and (null wb) (eq (car addr) :reg))
                       (push (list :load dst (second addr) 1 (third addr)) ops))
                      ((and (null wb) (eq (car addr) :add))
                       (push (list :add :tmp-addr (second addr) (third addr)) ops)
                       (push (list :load dst :tmp-addr 1 0) ops))
                      (t (return-from rjid-classify-word '(:unknown t))))))
                (return-from rjid-classify-word (list :ops (nreverse ops)))))
            ;; 4. Pure GPR arithmetic / copy / const (optionally setting Z flag)
            (when (and (<= (length reg-writes) 1) (null rf-writes))
              (cond
                ((= (length reg-writes) 1)
                 (let* ((rw (first reg-writes))
                        (rd (car rw))
                        (aff (rjid-match-affine (cdr rw) gw)))
                   (unless aff (return-from rjid-classify-word '(:unknown t)))
                   (ecase (car aff)
                     (:const (push (list :const rd (second aff)) ops))
                     (:reg (if (= (third aff) 0)
                               (push (list :copy rd (second aff)) ops)
                               (push (list :addi rd (second aff) (third aff)) ops)))
                     (:add (push (list :add rd (second aff) (third aff)) ops))
                     (:sub (push (list :sub rd (second aff) (third aff)) ops)))
                   ;; If it wrote Z-flag on the same result, tag (:z-reg rd)
                   (when (and z-flag (equal (cdr z-flag) aff))
                     (setq z-flag (cons (car z-flag) (list :reg rd 0))))
                   (return-from rjid-classify-word
                     (list :ops (nreverse ops) :z-flag z-flag :flags-written (and flag-writes t)))))
                ;; Compare-only instruction (no GPR written, Z-flag written)
                (z-flag
                 (return-from rjid-classify-word
                   (list :ops nil :z-flag z-flag :flags-written t)))
                (t (return-from rjid-classify-word '(:unknown t)))))
            '(:unknown t))))))

  (defun rec-idiom-analyze-block (isa decode words pc)
    "Declaratively recognize a single-block self-loop in WORDS (starting at PC) for ANY guest ISA
     purely from its DEFINSN semantics (ISEL:GUEST-WRITES) + CORE:IDIOM-RECOGNIZE-SELF-LOOP.
     Handles both normal ISAs (delay = 0) and branch-delay-slot ISAs (DEFCONTROL :delay 1).
     Returns a formally verified CORE:IDIOM plan plist, or NIL."
    (let* ((ctrl (find-control isa nil))
           (ib (or (and (integerp (getf ctrl :insn-bytes)) (getf ctrl :insn-bytes))
                   (isel::guest-insn-bytes isa) 4))
           (delay (or (getf ctrl :delay) 0))
           (n (length words)))
      (when (or (< n 2) (> n 10)) (return-from rec-idiom-analyze-block nil))
      (let* ((br-idx (- n 1 delay))
             (all-ops nil)
             (branch-info nil)
             (last-z nil)
             (flags-written nil))
        (when (< br-idx 1) (return-from rec-idiom-analyze-block nil))
        (dotimes (i n)
          (let* ((w (elt words i))
                 (ipc (+ pc (* i ib)))
                 (cl (rjid-classify-word isa decode w ipc)))
            (when (getf cl :unknown) (return-from rec-idiom-analyze-block nil))
            (when (getf cl :flags-written) (setq flags-written t))
            (when (getf cl :z-flag) (setq last-z (getf cl :z-flag)))
            (cond
              ((= i br-idx)
               (unless (getf cl :branch) (return-from rec-idiom-analyze-block nil))
               (setq branch-info (getf cl :branch))
               (dolist (op (getf cl :ops)) (push op all-ops)))
              ((> i br-idx)
               ;; Delay-slot instruction: must NOT be a branch, and must not modify branch condition reg
               (when (getf cl :branch) (return-from rec-idiom-analyze-block nil))
               (let* ((bcond (getf branch-info :cond))
                      (bregs (remove-if-not #'integerp (cdr bcond))))
                 (dolist (op (getf cl :ops))
                   (when (and (member (car op) '(:addi :add :sub :copy :const :load))
                              (member (second op) bregs))
                     (return-from rec-idiom-analyze-block nil))
                   (push op all-ops))))
              (t
               (when (getf cl :branch) (return-from rec-idiom-analyze-block nil))
               (dolist (op (getf cl :ops)) (push op all-ops))))))
        (unless (and branch-info (= (getf branch-info :target) pc))
          (return-from rec-idiom-analyze-block nil))
        ;; Resolve branch condition to (:bnz reg) or (:bz reg)
        (let* ((bcond (getf branch-info :cond))
               (br-form
                 (case (car bcond)
                   (:nz `(:bnz ,(second bcond)))
                   (:z  `(:bz  ,(second bcond)))
                   (:rf-nz `(:bnz (:rf ,(second bcond))))
                   (:rf-z  `(:bz  (:rf ,(second bcond))))
                   (:flag-nz
                    (when (and last-z (equal (car last-z) (second bcond))
                               (consp (cdr last-z)) (eq (cadr last-z) :reg) (= (caddr (cdr last-z)) 0))
                      `(:bnz ,(caddr last-z))))
                   (:flag-z
                    (when (and last-z (equal (car last-z) (second bcond))
                               (consp (cdr last-z)) (eq (cadr last-z) :reg) (= (caddr (cdr last-z)) 0))
                      `(:bz ,(caddr last-z))))
                   (t nil))))
          (unless br-form (return-from rec-idiom-analyze-block nil))
          ;; Delegate recognition + formal soundness verification to src/core/idiom.lisp!
          (let* ((desc (list :insns (nreverse all-ops)
                             :branch br-form
                             :loop-insns n
                             :flags-written (and flags-written '(:nzcv))))
                 (rec (core:idiom-recognize-self-loop desc)))
            (when rec
              (append rec (list :loop-pc pc :exit-pc (+ pc (* n ib)) :insn-bytes ib)))))))))

;;; =========================================================================================
;;; Part 2: Zero-allocation static-Lisp JIT loop-idiom descriptor & host DEFINSN emitter
;;; =========================================================================================
;;; Runtime static descriptor populated by DEFINE-REC-IDIOM's compiled DEFINSN classifier.
;;; Every scalar variable is u8/u32/u64: zero heap allocation, 100% ctil --emit safe.

(declaim (type u8 *jid-op* *jid-pre-dst* *jid-pre-src* *jid-has-tmp* *jid-has-val* *jid-flags-written*)
         (type u32 *jid-dst* *jid-src* *jid-val* *jid-cnt* *jid-tmp* *jid-insns*)
         (type u64 *jid-loop-pc* *jid-exit-pc* *rec-idiom-ram-limit* *rec-idiom-blocks*))

(defconstant +jid-none+ 0)
(defconstant +jid-copy+ 1)
(defconstant +jid-fill+ 2)
(defconstant +jid-scan-zero+ 3)

(define-tls *jid-op* *jid-dst* *jid-src* *jid-val* *jid-cnt* *jid-tmp*
            *jid-has-tmp* *jid-has-val* *jid-pre-dst* *jid-pre-src*
            *jid-flags-written* *jid-insns* *jid-loop-pc* *jid-exit-pc*)

(defparameter *jid-op* 0)
(defparameter *jid-dst* 0)
(defparameter *jid-src* 0)
(defparameter *jid-val* 0)
(defparameter *jid-cnt* 0)
(defparameter *jid-tmp* 0)
(defparameter *jid-has-tmp* 0)
(defparameter *jid-has-val* 0)
(defparameter *jid-pre-dst* 0)
(defparameter *jid-pre-src* 0)
(defparameter *jid-flags-written* 0)
(defparameter *jid-insns* 0)
(defparameter *jid-loop-pc* 0)
(defparameter *jid-exit-pc* 0)

(defparameter *rec-idiom-ram-limit* #x100000000
  "Contiguous flat guest RAM byte window [0, *rec-idiom-ram-limit*) safe for JIT direct vector access.
   Any pointer or range reaching >= *rec-idiom-ram-limit* falls back cleanly to the scalar JIT loop.
   Set to 0 to disable JIT loop-idiom fast paths at runtime.")

(defparameter *rec-idiom-blocks* 0
  "Count of JIT blocks emitted with a guarded declarative loop-idiom vector fast path.")

;;; ---- Exact u32 division by small constant L via 64-bit high multiply (100% exact for all u32) ----
;;; floor(left / L) == floor(left * ceil(2^64 / L) / 2^64) for all 0 <= left < 2^32, L >= 2.

(defun jid-recip64 (l)
  (declare (type u32 l))
  (let ((q (truncate #x10000000000000000 l))
        (r (rem #x10000000000000000 l)))
    (if (= r 0) q (+ q 1))))

;;; ---- Shared pure-DEFINSN host JIT vector fast-path emitters (x86-64 / AArch64 / RV64) ----
;;; Contract when REC-JIT-EMIT-IDIOM-FASTPATH is called right after REC-EMIT-PROLOGUE:
;;;   - Must ONLY execute when (= *rec-chain* 1) and (= *rec-aot* 0).
;;;   - Uses ONLY caller-saved scratch registers (NEVER touches :context, :membase, rsp/sp, callee-saved).
;;;   - Checks ALL safety invariants before touching memory:
;;;       1. budget_iters = floor(chain->left / *jid-insns*) >= 16
;;;       2. k = min(cnt, budget_iters) >= 16
;;;       3. dst_eff <= ram_limit - k (and src_eff <= ram_limit - k for :copy) [unsigned, no wraparound!]
;;;       4. (u64)(dst_eff - src_eff) >= width (for :copy)
;;;   - On ANY guard failure: jumps to FALLBACK, which runs (rec-load-hot) and falls through
;;;     into the exact unmodified scalar JIT block!
;;;   - On success:
;;;       - Performs exact k-byte wide vector copy / fill / scan-zero
;;;       - Updates guest GPRs in [context + gpr] (dst, src, cnt, and last byte in tmp if *jid-has-tmp*=1)
;;;       - Updates guest pc = npc = (finished ? *jid-exit-pc* : *jid-loop-pc*)
;;;       - Updates chain->left -= ran, chain->native += ran, chain->last_cell = 0
;;;       - Loads return reg = ran and jumps to *rec-exit* (epilogue adds chain->total, pops, returns!).

;;; Host-neutral fast-path orchestration lives in src/rec/emitidiom.lisp, calling thin
;;; host encoding hooks in src/rec/emit<family>idiom.lisp (emitx86idiom.lisp, emita64idiom.lisp).

;;; =========================================================================================
;;; Part 3: Compile-time declarative macro DEFINE-REC-IDIOM & DEFINE-REC-GUEST-IDIOM
;;; =========================================================================================
;;; Generates a zero-allocation runtime classifier (PREFIX-TRY-EMIT pc n fetch-word) for ANY
;;; guest ISA purely by inspecting ISEL:GUEST-WRITES over (ISA-INSN-LIST isa) at compile time!

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-guest-idiom* nil "((guest . prefix) ...): DEFINE-REC-GUEST-IDIOM registrations")

  (defun rjid-sym (prefix suffix)
    (intern (concatenate 'string (symbol-name prefix) "-" suffix) :rec))

  (defun rjid-expr-uses-field-p (expr field)
    (cond ((eq expr field) t)
          ((atom expr) nil)
          (t (or (rjid-expr-uses-field-p (car expr) field)
                 (rjid-expr-uses-field-p (cdr expr) field)))))

  (defun rjid-immediate-p (expr fields)
    "T when EXPR is worked out from the instruction's word alone: integers, the names in FIELDS and arithmetic on them.
     Any other form reads something, and what it reads is not known when the block is compiled"
    (cond ((integerp expr) t)
          ((symbolp expr) (and (member expr fields) t))
          ((atom expr) nil)
          (t (and (symbolp (car expr))
                  (member (symbol-name (car expr))
                          '("WRAP" "ZEXT" "SEXT" "ASH" "LDB" "BYTE" "BIT-AT" "BIT-FIELD" "ROTR"
                            "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "+" "-" "*")
                          :test #'string=)
                  (every (lambda (x) (rjid-immediate-p x fields)) (cdr expr))))))

  (defun rjid-compile-field-extract (insn)
    (loop for (f pos w) in (insn-fields insn)
          collect `(,f (ldb (byte ,w ,pos) insn))))

  (defun rjid-strip-addr (expr)
    "Strip WRAP/ZEXT/LDB wrappers around an address expression, rejecting any narrow (< 32-bit) mask."
    (multiple-value-bind (e w) (rjid-strip-wrap expr)
      (when (and w (< w 32)) (return-from rjid-strip-addr nil))
      e))

  (defun rjid-unwrap-zreg-read (expr &optional gw)
    "If EXPR (stripped of WRAP) is (:REG r) or (IF (= r z) 0 (:REG r)), return (values r z).
     When GW is given, reject any narrow wrap width (< GW) on EXPR or its inner register."
    (multiple-value-bind (e w) (rjid-strip-wrap expr)
      (when (and gw w (/= w gw))
        (return-from rjid-unwrap-zreg-read (values nil nil)))
      (cond
        ((and (consp e) (eq (car e) :reg) (symbolp (second e)))
         (values (second e) nil))
        ((and (consp e) (eq (car e) 'if) (= (length e) 4)
              (eql (third e) 0)
              (consp (second e)) (symbolp (car (second e)))
              (member (symbol-name (car (second e))) '("=" "EQL") :test #'string=)
              (= (length (second e)) 3)
              (symbolp (second (second e))) (integerp (third (second e))))
         (multiple-value-bind (rhs wr) (rjid-strip-wrap (fourth e))
           (let ((r (second (second e)))
                 (z (third (second e))))
             (if (and (or (null gw) (null wr) (= wr gw))
                      (consp rhs) (eq (car rhs) :reg) (eq (second rhs) r))
                 (values r z)
                 (values nil nil)))))
        (t (values nil nil)))))

  (defun rjid-unwrap-zreg-write (rd expr)
    "If EXPR is (IF (= rd z) (:REG rd) val), return (values val z); else (values expr nil)."
    (if (and (symbolp rd) (consp expr) (eq (car expr) 'if) (= (length expr) 4)
             (consp (second expr)) (symbolp (car (second expr)))
             (member (symbol-name (car (second expr))) '("=" "EQL") :test #'string=)
             (= (length (second expr)) 3)
             (eq (second (second expr)) rd) (integerp (third (second expr)))
             (equal (rjid-strip-wrap (third expr)) (list :reg rd)))
        (values (fourth expr) (third (second expr)))
        (values expr nil)))

  (defun rjid-expr-reads-flags-p (expr)
    "True when EXPR reads any guest flag (:FLAG or :FLAGS); body ops reading flags must be rejected."
    (cond
      ((atom expr) nil)
      ((member (car expr) '(:flag :flags)) t)
      (t (some #'rjid-expr-reads-flags-p (cdr expr)))))

  (defun rjid-strip-byte-val (expr)
    "Unwrap byte-masking (LOGAND x 255) on 8-bit store values."
    (let ((e (rjid-strip-wrap expr)))
      (if (and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "LOGAND")
               (= (length e) 3) (eql (third e) 255))
          (second e)
          expr)))

  (defun rjid-fold-carried-canon (insn pred)
    "Fold DEFPREDICATE :carried field reads in INSN's canonical body to 0 without folding :field."
    (let* ((carried (and pred (getf pred :carried)))
           (cfields (and carried (getf carried :fields)))
           (body (isel::insn-canon insn)))
      (if (null cfields)
          body
          (labels ((walk (x)
                     (cond ((atom x) x)
                           ((eq (car x) 'quote) x)
                           ((isel::guest-predicate-carried-field-p x cfields) 0)
                           ((eq (car x) 'setf)
                            (cons 'setf (loop for (p v) on (cdr x) by #'cddr append (list p (walk v)))))
                           ((symbolp (car x)) (cons (car x) (mapcar #'walk (cdr x))))
                           (t (mapcar #'walk x)))))
            (walk body)))))

  (defun rjid-flag-z-write-p (flagw res-raw zflag)
    "True when FLAGW writes ZFLAG ((:FLAG slot field)) with (B2I (= RES-RAW 0)) matching the ALU result."
    (and zflag
         (let ((res-s (rjid-strip-wrap res-raw)))
           (some (lambda (fw)
                   (and (equal (second (car fw)) zflag)
                        (let ((rhs (cdr fw)))
                          (and (consp rhs) (symbolp (car rhs)) (string= (symbol-name (car rhs)) "B2I")
                               (= (length rhs) 2)
                               (let ((eqe (second rhs)))
                                 (and (consp eqe) (symbolp (car eqe))
                                      (member (symbol-name (car eqe)) '("=" "EQL") :test #'string=)
                                      (= (length eqe) 3) (eql (third eqe) 0)
                                      (equal (rjid-strip-wrap (second eqe)) res-s)))))))
                 flagw))))

  (defun rjid-branch-zflag-ne-p (cond-expr zflag)
    "True when COND-EXPR tests that ZFLAG ((:FLAG slot field)) is 0 (branch when nonzero)."
    (and zflag (consp cond-expr) (symbolp (car cond-expr)) (= (length cond-expr) 3)
         (or (and (string= (symbol-name (car cond-expr)) "=") (eql (third cond-expr) 1)
                  (let ((lhs (second cond-expr)))
                    (and (consp lhs) (symbolp (car lhs)) (string= (symbol-name (car lhs)) "-")
                         (= (length lhs) 3) (eql (second lhs) 1) (equal (third lhs) zflag))))
             (and (string= (symbol-name (car cond-expr)) "=") (eql (third cond-expr) 0)
                  (equal (second cond-expr) zflag))
             (and (string= (symbol-name (car cond-expr)) "/=") (eql (third cond-expr) 1)
                  (equal (second cond-expr) zflag)))))

  (defun rjid-branch-rel-target (tgt-raw pc-form gw fnames)
    "Extract a PC-relative target runtime expression from TGT-RAW -> Lisp expr of IPC, or nil."
    (let* ((t1 (rjid-strip-wrap tgt-raw))
           (mask nil)
           (sum (if (and (consp t1) (symbolp (car t1)) (string= (symbol-name (car t1)) "LOGAND")
                         (= (length t1) 3) (integerp (third t1)))
                    (progn (setq mask (third t1)) (rjid-strip-wrap (second t1)))
                    t1)))
      (when (and (consp sum) (symbolp (car sum)) (string= (symbol-name (car sum)) "+")
                 (= (length sum) 3))
        (let ((a (rjid-strip-wrap (second sum)))
              (b (rjid-strip-wrap (third sum)))
              (bias 0)
              (rel nil))
          (cond
            ((equal a pc-form) (setq rel (third sum)))
            ((equal b pc-form) (setq rel (second sum)))
            ((and (consp a) (symbolp (car a)) (string= (symbol-name (car a)) "+") (= (length a) 3)
                  (equal (rjid-strip-wrap (second a)) pc-form) (integerp (third a)))
             (setq bias (third a) rel (third sum)))
            ((and (consp b) (symbolp (car b)) (string= (symbol-name (car b)) "+") (= (length b) 3)
                  (equal (rjid-strip-wrap (second b)) pc-form) (integerp (third b)))
             (setq bias (third b) rel (second sum))))
          (when (and rel (rjid-immediate-p rel fnames))
            (let ((base `(wrap ,gw (+ ipc ,bias ,rel))))
              (if mask `(logand ,base ,mask) base)))))))

  (defun rjid-classify-writes (raw pc-form npc-form gw fnames fbinds zflag)
    "Classify one specialized write-list RAW into a runtime step form -> form or nil."
    (when raw
      (let* ((regw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :reg))) raw))
             (mw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                                 (rjid-mem-write-op-p (second (car x)))))
                                raw))
             (npc (find (list :place npc-form) raw :key #'car :test #'equal))
             (other-eff (remove-if-not (lambda (x)
                                         (and (consp (car x)) (eq (caar x) :effect)
                                              (not (rjid-mem-write-op-p (second (car x))))
                                              (not (rjid-trivial-pc-effect-p x pc-form))))
                                       raw))
             (flagw (remove-if-not (lambda (x)
                                     (and (consp (car x)) (eq (caar x) :place)
                                          (consp (second (car x))) (eq (car (second (car x))) :flag)))
                                   raw))
             (other-place (remove-if-not (lambda (x)
                                           (and (consp (car x)) (eq (caar x) :place)
                                                (not (equal (second (car x)) npc-form))
                                                (not (and (consp (second (car x)))
                                                          (eq (car (second (car x))) :flag)))))
                                         raw))
             (body-reads-flags (or (some (lambda (x) (rjid-expr-reads-flags-p (cdr x))) regw)
                                   (some (lambda (x) (rjid-expr-reads-flags-p (cdr x))) mw)
                                   (some (lambda (x) (rjid-expr-reads-flags-p (cdr x))) flagw)))
             (form nil)
             (eq-pair nil))
        (when (and (null other-eff) (null other-place)
                   (notany (lambda (x) (or (eq (car x) :unsupported) (eq (cdr x) :unknown))) raw))
          (cond
            ;; 1. Simple byte store: (MEM-WRITE 8 (:REG rb) (:REG rv)) or (+ (:REG rb) imm) with optional writeback
            ((and (= (length mw) 1) (<= (length regw) 1) (null npc) (null flagw) (not body-reads-flags))
             (let* ((e (cdr (first mw)))
                    (bits (and (consp e) (second e)))
                    (addr (and (consp e) (rjid-strip-addr (third e))))
                    (val-raw (and (consp e) (rjid-strip-byte-val (fourth e)))))
               (multiple-value-bind (rv rv-z) (rjid-unwrap-zreg-read val-raw)
                 (when (and (eql bits 8) rv)
                   (let ((base nil) (base-z nil) (off-expr 0))
                     (cond
                       ((and (consp addr) (symbolp (car addr)) (string= (symbol-name (car addr)) "+")
                             (= (length addr) 3))
                        (multiple-value-bind (br bz) (rjid-unwrap-zreg-read (second addr) gw)
                          (when (and br (symbolp br))
                            (setq base br base-z bz off-expr (third addr)))))
                       (t
                        (multiple-value-bind (br bz) (rjid-unwrap-zreg-read addr gw)
                          (when (and br (symbolp br))
                            (setq base br base-z bz off-expr 0)))))
                     (when (and base (symbolp base) (rjid-immediate-p off-expr fnames))
                       (let ((zguards (remove nil (list (when rv-z `(/= ,rv ,rv-z))
                                                        (when base-z `(/= ,base ,base-z))))))
                         (if (null regw)
                             (setq form
                                   `(let ,fbinds
                                      (let ((off (sext ,gw ,off-expr)))
                                        (declare (type (signed-byte 64) off))
                                        (if (and ,@zguards (= off 0))
                                            (rjid-rt-add-store ,base ,rv 0)
                                            nil))))
                             (let* ((wb (first regw))
                                    (wreg (second (car wb))))
                               (multiple-value-bind (wb-unw wb-z) (rjid-unwrap-zreg-write wreg (cdr wb))
                                 (multiple-value-bind (wval ww) (rjid-strip-wrap wb-unw)
                                   (when (and (eq wreg base) (or (null ww) (= ww gw))
                                              (consp wval) (symbolp (car wval))
                                              (string= (symbol-name (car wval)) "+") (= (length wval) 3)
                                              (multiple-value-bind (ws wsz) (rjid-unwrap-zreg-read (second wval) gw)
                                                (and (eq ws base) (or (null wsz) (eql wsz base-z))))
                                              (rjid-immediate-p (third wval) fnames))
                                     (let ((wb-zguards (remove nil (append zguards (when wb-z (list `(/= ,base ,wb-z)))))))
                                       (setq form
                                             `(let ,fbinds
                                                (let ((off (sext ,gw ,off-expr))
                                                      (step (sext ,gw ,(third wval))))
                                                  (declare (type (signed-byte 64) off step))
                                                  (if (and ,@wb-zguards t)
                                                      (cond
                                                        ((and (= off 0) (= step 1))
                                                         (and (rjid-rt-add-store ,base ,rv 0)
                                                              (rjid-rt-add-addi ,base ,base 1)))
                                                        ((and (= off 1) (= step 1))
                                                         (and (rjid-rt-add-addi ,base ,base 1)
                                                              (rjid-rt-add-store ,base ,rv 1)))
                                                        (t nil))
                                                      nil)))))))))))))))))
            ;; 2. Simple byte load: (:REG rd) <- (MEM-READ 8 addr) with optional writeback
            ((and (null mw) (null npc) (null flagw) (not body-reads-flags) (<= (length regw) 2)
                  (some (lambda (x)
                          (let* ((rd (second (car x)))
                                 (u (rjid-unwrap-zreg-write rd (cdr x)))
                                 (e (rjid-strip-wrap u)))
                            (and (consp e) (rjid-mem-read-op-p (car e)) (eql (second e) 8))))
                        regw))
             (let* ((ld (find-if (lambda (x)
                                   (let* ((rd (second (car x)))
                                          (u (rjid-unwrap-zreg-write rd (cdr x)))
                                          (e (rjid-strip-wrap u)))
                                     (and (consp e) (rjid-mem-read-op-p (car e)) (eql (second e) 8))))
                                 regw))
                    (wb (find-if (lambda (x) (not (eq x ld))) regw))
                    (rd (second (car ld))))
               (multiple-value-bind (ld-val rd-z) (rjid-unwrap-zreg-write rd (cdr ld))
                 (let* ((le (rjid-strip-wrap ld-val))
                        (addr (rjid-strip-addr (third le)))
                        (base nil) (base-z nil) (off-expr 0))
                   (cond
                     ((and (consp addr) (symbolp (car addr)) (string= (symbol-name (car addr)) "+")
                           (= (length addr) 3))
                      (multiple-value-bind (br bz) (rjid-unwrap-zreg-read (second addr) gw)
                        (when (and br (symbolp br))
                          (setq base br base-z bz off-expr (third addr)))))
                     (t
                      (multiple-value-bind (br bz) (rjid-unwrap-zreg-read addr gw)
                        (when (and br (symbolp br))
                          (setq base br base-z bz off-expr 0)))))
                   (when (and (symbolp rd) base (symbolp base) (rjid-immediate-p off-expr fnames))
                     (let ((zguards (remove nil (list (when rd-z `(/= ,rd ,rd-z))
                                                      (when base-z `(/= ,base ,base-z))))))
                       (if (null wb)
                           (setq form
                                 `(let ,fbinds
                                    (let ((off (sext ,gw ,off-expr)))
                                      (declare (type (signed-byte 64) off))
                                      (if (and ,@zguards (= off 0))
                                          (rjid-rt-add-load ,rd ,base 0)
                                          nil))))
                           (let ((wreg (second (car wb))))
                             (multiple-value-bind (wb-unw wb-z) (rjid-unwrap-zreg-write wreg (cdr wb))
                               (multiple-value-bind (wval ww) (rjid-strip-wrap wb-unw)
                                 (when (and (eq wreg base) (or (null ww) (= ww gw))
                                            (consp wval) (symbolp (car wval))
                                            (string= (symbol-name (car wval)) "+") (= (length wval) 3)
                                            (multiple-value-bind (ws wsz) (rjid-unwrap-zreg-read (second wval) gw)
                                              (and (eq ws base) (or (null wsz) (eql wsz base-z))))
                                            (rjid-immediate-p (third wval) fnames))
                                   (let ((wb-zguards (remove nil (append zguards (when wb-z (list `(/= ,base ,wb-z)))))))
                                     (setq form
                                           `(let ,fbinds
                                              (let ((off (sext ,gw ,off-expr))
                                                    (step (sext ,gw ,(third wval))))
                                                (declare (type (signed-byte 64) off step))
                                                (if (and ,@wb-zguards t)
                                                    (cond
                                                      ((and (= off 0) (= step 1))
                                                       (and (rjid-rt-add-load ,rd ,base 0)
                                                            (rjid-rt-add-addi ,base ,base 1)))
                                                      ((and (= off 1) (= step 1))
                                                       (and (rjid-rt-add-addi ,base ,base 1)
                                                            (rjid-rt-add-load ,rd ,base 1)))
                                                      (t nil))
                                                    nil))))))))))))))))
            ;; 3 & 3b. Simple full-width affine ADDI / SUBI (flag-free or zero-flag-setting)
            ((and (= (length regw) 1) (null mw) (null npc) (not body-reads-flags))
             (let* ((rw (first regw))
                    (rd (second (car rw)))
                    (add-fn (if flagw 'rjid-rt-add-addi-z 'rjid-rt-add-addi)))
               (multiple-value-bind (rw-val rd-z) (rjid-unwrap-zreg-write rd (cdr rw))
                 (when (or (null flagw) (rjid-flag-z-write-p flagw rw-val zflag))
                   (multiple-value-bind (e w) (rjid-strip-wrap rw-val)
                     (when (and (symbolp rd) (or (null w) (= w gw))
                                (consp e) (symbolp (car e))
                                (string= (symbol-name (car e)) "+")
                                (or (= (length e) 3) (= (length e) 4)))
                       (multiple-value-bind (ra ra-z) (rjid-unwrap-zreg-read (second e) gw)
                         (let ((b (third e))
                               (c (and (= (length e) 4) (fourth e)))
                               (zguards (append (when rd-z `((/= ,rd ,rd-z)))
                                                (when ra-z `((/= ,ra ,ra-z))))))
                           (when ra
                             (cond
                               ((and (or (= (length e) 3) (eql c 0)) (rjid-immediate-p b fnames))
                                (setq eq-pair (and (symbolp ra) (not (eq rd ra)) (cons rd ra))
                                      form
                                      `(let ,fbinds
                                         (let ((imm (sext ,gw ,b)))
                                           (declare (type (signed-byte 64) imm))
                                           (if (and ,@zguards (= ,rd ,ra) (or (= imm 1) (= imm -1)))
                                               (,add-fn ,rd ,ra imm)
                                               nil)))))
                               ((and (eql c 1)
                                     (multiple-value-bind (bi wb) (rjid-strip-wrap b)
                                       (and (or (null wb) (= wb gw))
                                            (consp bi) (symbolp (car bi))
                                            (string= (symbol-name (car bi)) "LOGNOT")
                                            (= (length bi) 2)
                                            (rjid-immediate-p (second bi) fnames))))
                                (let ((k-expr (second (rjid-strip-wrap b))))
                                  (setq eq-pair (and (symbolp ra) (not (eq rd ra)) (cons rd ra))
                                        form
                                        `(let ,fbinds
                                           (let ((imm (- (sext ,gw ,k-expr))))
                                             (declare (type (signed-byte 64) imm))
                                             (if (and ,@zguards (= ,rd ,ra) (or (= imm 1) (= imm -1)))
                                                 (,add-fn ,rd ,ra imm)
                                                 nil))))))))))))))))
            ;; 4 & 4b. Direct register-tested or Z-flag-tested conditional self-branch
            ((and npc (null mw) (null regw) (null flagw))
             (let ((e (cdr npc)))
               (when (and (consp e) (eq (car e) 'if) (= (length e) 4)
                          (equal (fourth e) npc-form))
                 (let* ((c (second e))
                        (tgt-expr (rjid-branch-rel-target (third e) pc-form gw fnames))
                        (creg nil) (creg-z nil) (is-ne nil))
                   (when tgt-expr
                     (cond
                       ((and (consp c) (symbolp (car c))
                             (member (symbol-name (car c)) '("/=" "=") :test #'string=)
                             (= (length c) 3) (eql (third c) 0))
                        (multiple-value-bind (r z) (rjid-unwrap-zreg-read (second c) gw)
                          (when r
                            (setq creg r creg-z z
                                  is-ne (string= (symbol-name (car c)) "/="))))
                        (when (and creg is-ne)
                          (setq form
                                `(let ,fbinds
                                   (let ((target ,tgt-expr))
                                     (declare (type u64 target))
                                     ,(if creg-z
                                          `(if (/= ,creg ,creg-z) (rjid-rt-set-branch ,creg target) nil)
                                          `(rjid-rt-set-branch ,creg target)))))))
                       ((rjid-branch-zflag-ne-p c zflag)
                        (setq form
                              `(let ,fbinds
                                 (let ((target ,tgt-expr))
                                   (declare (type u64 target))
                                   (rjid-rt-set-branch-z target)))))))))))))
        (values form eq-pair))))

  (defun rjid-skip-guard-p (g skip-fields)
    "True when G is a simple single-field constant guard (= f k) or (/= f k) on a field in SKIP-FIELDS."
    (and skip-fields (consp g) (member (car g) '(= /=)) (= (length g) 3)
         (symbolp (second g)) (member (second g) skip-fields :test #'eq)
         (integerp (third g))))

  (defun rjid-tree-contains-p (tree needle)
    (or (equal tree needle)
        (and (consp tree)
             (or (rjid-tree-contains-p (car tree) needle)
                 (rjid-tree-contains-p (cdr tree) needle)))))

  (defun rjid-env-guards (insn env canon fnames &optional skip-fields eq-pair raw)
    "Derive runtime guards for INSN under ENV via isel::guest-guards (covering register specials,
     pairwise register aliasing, register thresholds, and non-register field assumptions),
     filtering out simple single-field constant guards on SKIP-FIELDS already checked by the caller.
     When EQ-PAIR is (RD . RA) (Case 3 in-place increment/decrement where RD = RA), validate
     alpha-equivalence of guest-writes under RD = RA before running guest-guards -> (values guards ok)."
    (let ((eff-env env))
      (when (and eq-pair (assoc (car eq-pair) env :test #'eq)
                 (assoc (cdr eq-pair) env :test #'eq))
        (setq eff-env (cons (cons (car eq-pair) (cdr (assoc (cdr eq-pair) env :test #'eq)))
                            (remove (car eq-pair) env :key #'car :test #'eq)))
        (when raw
          (let ((eq-raw (ignore-errors (isel::guest-writes insn eff-env :canon canon))))
            (unless (and eq-raw (isel::alpha-equal eq-raw raw))
              (return-from rjid-env-guards (values nil nil))))))
      (let* ((gg (ignore-errors
                   (isel::guest-guards insn
                                       (lambda (i e) (ignore-errors (isel::guest-writes i e :canon canon)))
                                       eff-env)))
             (guards nil))
        (dolist (g gg)
          (unless (rjid-skip-guard-p g skip-fields)
            (push g guards)))
        ;; Also ensure every register special in fnames is guarded (defense-in-depth)
        (dolist (sp (isel::guest-register-specials insn))
          (when (and (member (car sp) fnames :test #'eq)
                     (not (member (car sp) skip-fields :test #'eq)))
            (dolist (k (cdr sp))
              (let ((g `(/= ,(car sp) ,k)))
                (unless (member g guards :test #'equal)
                  (push g guards))))))
        (values (nreverse guards) t))))

  (defun rjid-wrap-guards (form guards fbinds &optional (ok t))
    (cond ((not ok) nil)
          ((and form guards) `(let ,fbinds (if (and ,@guards) ,form nil)))
          (t form)))

  (defun rjid-try-1bit-splits (insn base-env assump canon pc-form npc-form gw fnames fbinds zflag)
    "When unsplit writes don't classify, split up to 3 1-bit mode fields (e.g. P/U/W or S) generically."
    (let* ((bit1 (loop for (f pos w) in (insn-fields insn)
                       when (and (= w 1) (not (assoc f base-env)))
                         collect f))
           (n (length bit1)))
      (when (and (>= n 1) (<= n 3))
        (let ((clauses nil)
              (clean-assump (remove-if (lambda (p) (and (consp p) (member (car p) bit1))) assump))
              (isel::*pure-fns* (isel::guest-readers (insn-isa insn)))
              (isel::*field-widths* (isel::guest-field-widths (insn-isa insn) insn))
              (isel::*static-split-depth* 16))
          (dotimes (mask (ash 1 n))
            (let* ((binds (loop for f in bit1 for i from 0
                                collect (cons f (if (logbitp i mask) 1 0))))
                   (env (append binds base-env clean-assump))
                   (raw (ignore-errors (isel::guest-writes insn env :canon canon))))
              (multiple-value-bind (sub eq-pair)
                  (rjid-classify-writes raw pc-form npc-form gw fnames fbinds zflag)
                (when sub
                  (multiple-value-bind (eg ok) (rjid-env-guards insn env canon fnames bit1 eq-pair raw)
                    (when ok
                      (push `((and ,@(loop for (f . v) in binds collect `(= ,f ,v)) ,@eg) ,sub) clauses)))))))
          (when clauses
            `(let ,fbinds
               (cond ,@(nreverse clauses) (t nil))))))))

  (defun rjid-find-pred-zbranch (insn pred-field pred-uncond pred-width assump b-canon
                                 pc-form npc-form gw fnames fbinds zflag)
    "Probe all predicate field values (0 .. 2^width - 1, excluding PRED-UNCOND) to find any
     Z-flag-tested conditional self-branch clauses without ISA-specific predicate encodings."
    (when (and pred-field pred-width (> pred-width 0) (<= pred-width 6) zflag
               (rjid-tree-contains-p b-canon npc-form))
      (let ((out nil))
        (dotimes (v (ash 1 pred-width) (nreverse out))
          (unless (eql v pred-uncond)
            (let* ((b-env (cons (cons pred-field v)
                                (remove pred-field assump :key #'car :test #'eq)))
                   (b-raw (ignore-errors (isel::guest-writes insn b-env :canon b-canon))))
              (when (and b-raw (find (list :place npc-form) b-raw :key #'car :test #'equal))
                (multiple-value-bind (b-sub b-eq)
                    (rjid-classify-writes b-raw pc-form npc-form gw fnames fbinds zflag)
                  (when b-sub
                    (multiple-value-bind (eg ok)
                        (rjid-env-guards insn b-env b-canon fnames (list pred-field) b-eq b-raw)
                      (let ((bf (rjid-wrap-guards b-sub eg fbinds ok)))
                        (when bf (push (cons v bf) out)))))))))))))

  (defun rjid-find-zflag (isa pred)
    "Derive the ISA's canonical integer zero flag (:FLAG slot field) from DEFPREDICATE :pass-slots
     or, on non-predicated ISAs, from a :role :flags register file's Z/ZF field."
    (let ((pass-slot (and pred (first (getf pred :pass-slots)))))
      (if pass-slot
          (list :flag (first pass-slot) (second pass-slot))
          (let ((regs (find-regs isa))
                (fallback nil))
            (dolist (rf regs fallback)
              (when (eq (core::rf-role rf) :flags)
                (let ((zf (find-if (lambda (fl)
                                     (member (symbol-name (car fl)) '("Z" "ZF") :test #'string=))
                                   (core::rf-fields rf))))
                  (when zf
                    (let ((spec (list :flag (core::rf-name rf) (car zf))))
                      (if (eq (core::rf-codes rf) t)
                          (return spec)
                          (unless fallback (setq fallback spec))))))))))))

  (defun rjid-compile-isa-cases (isa)
    "Walk (ISA-INSN-LIST isa) at compile time and classify every instruction's DEFINSN semantics
     into a compiled static-Lisp step over the block's word sequence. Zero hardcoded opcodes!"
    (let* ((ctrl (find-control isa nil))
           (pc-form (getf ctrl :pc))
           (npc-form (getf ctrl :npc))
           (gw (rjid-gpr-width isa))
           (pred (core:find-predicate isa))
           (pred-field (and pred (getf pred :field)))
           (pred-uncond (and pred (getf pred :uncond)))
           (pred-width (and pred (getf pred :width)))
           (zflag (rjid-find-zflag isa pred))
           (cases nil))
      (dolist (insn (isa-insn-list isa))
        (unless (rjid-ordered-p insn)
          (let* ((fnames (mapcar #'first (insn-fields insn)))
                 (fbinds (rjid-compile-field-extract insn))
                 (pf-entry (and pred-field (assoc pred-field (insn-fields insn) :test #'eq)))
                 (has-pred (and pf-entry t))
                 (pw (or pred-width (and pf-entry (third pf-entry))))
                 (own-cond (and has-pred (getf (insn-props insn) :own-cond)))
                 (isel::*pure-fns* (isel::guest-readers isa))
                 (isel::*field-widths* (isel::guest-field-widths isa insn))
                 (isel::*static-split-depth* 16)
                 (assump (isel::guest-assumptions insn))
                 (canon0 (if pred (isel::guest-predicate-canon isa insn 0) (isel::insn-canon insn)))
                 (b-canon (if pred (rjid-fold-carried-canon insn pred) (isel::insn-canon insn)))
                 (bit1 (loop for (f pos w) in (insn-fields insn) when (= w 1) collect f))
                 (clean-assump (remove-if (lambda (p) (and (consp p) (member (car p) bit1))) assump))
                 (form nil))
            (if has-pred
                (let* ((u-form (unless own-cond
                                 (let* ((u-raw (ignore-errors (isel::guest-writes insn clean-assump :canon canon0))))
                                   (multiple-value-bind (u-sub u-eq)
                                       (rjid-classify-writes u-raw pc-form npc-form gw fnames fbinds zflag)
                                     (multiple-value-bind (eg ok)
                                         (if u-sub
                                             (rjid-env-guards insn clean-assump canon0 fnames (list pred-field) u-eq u-raw)
                                             (values nil nil))
                                       (or (rjid-wrap-guards u-sub eg fbinds ok)
                                           (rjid-try-1bit-splits insn nil assump canon0
                                                                 pc-form npc-form gw fnames fbinds zflag)))))))
                       (b-clauses (rjid-find-pred-zbranch insn pred-field pred-uncond pw assump b-canon
                                                          pc-form npc-form gw fnames fbinds zflag)))
                  (let ((cond-clauses
                          (append (when u-form `(((= ,pred-field ,pred-uncond) ,u-form)))
                                  (loop for (v . bf) in b-clauses collect `((= ,pred-field ,v) ,bf)))))
                    (when cond-clauses
                      (setq form `(let ,fbinds (cond ,@cond-clauses (t nil)))))))
                (let* ((raw-c (ignore-errors (isel::guest-writes insn clean-assump :canon canon0)))
                       (raw (or raw-c (rjid-insn-writes insn)))
                       (used-env (if raw-c clean-assump assump)))
                  (multiple-value-bind (sub eq-pair)
                      (rjid-classify-writes raw pc-form npc-form gw fnames fbinds zflag)
                    (multiple-value-bind (eg ok)
                        (if sub
                            (rjid-env-guards insn used-env canon0 fnames nil eq-pair raw)
                            (values nil nil))
                      (setq form (or (rjid-wrap-guards sub eg fbinds ok)
                                     (rjid-try-1bit-splits insn nil assump canon0
                                                           pc-form npc-form gw fnames fbinds zflag)))
                      (when (and (null form) zflag (rjid-tree-contains-p canon0 npc-form))
                        (dolist (fld (insn-fields insn))
                          (let ((fn (first fld)) (fw (third fld)))
                            (when (and (>= fw 1) (<= fw 5) (rjid-tree-contains-p canon0 fn))
                              (let ((b-clauses (rjid-find-pred-zbranch insn fn nil fw assump canon0
                                                                      pc-form npc-form gw fnames fbinds zflag)))
                                (when b-clauses
                                  (setq form `(let ,fbinds
                                                (cond ,@(loop for (v . bf) in b-clauses
                                                              collect `((= ,fn ,v) ,bf))
                                                      (t nil))))
                                  (return)))))))))))
            (when form
              (push `(,(insn-index insn) ,form) cases)))))
      (sort cases #'< :key #'car))))

;;; ---- Zero-allocation runtime self-loop matcher state (populated by generated classifier) ----

(declaim (type u8 *rjid-nloads* *rjid-nstores* *rjid-naddis* *rjid-has-br*
                  *rjid-cur-idx* *rjid-ld-idx* *rjid-st-idx* *rjid-br-idx* *rjid-has-zflag*)
         (type u32 *rjid-ld-dst* *rjid-ld-base* *rjid-st-base* *rjid-st-val* *rjid-br-reg* *rjid-zflag-reg*)
         (type u8 *rjid-ld-pre* *rjid-st-pre*)
         (type u64 *rjid-br-target*)
         (type (simple-array u8 (8)) *rjid-addi-idx*))

(define-tls *rjid-nloads* *rjid-nstores* *rjid-naddis* *rjid-has-br*
            *rjid-cur-idx* *rjid-ld-idx* *rjid-st-idx* *rjid-br-idx* *rjid-has-zflag*
            *rjid-ld-dst* *rjid-ld-base* *rjid-ld-pre*
            *rjid-st-base* *rjid-st-val* *rjid-st-pre*
            *rjid-br-reg* *rjid-br-target* *rjid-zflag-reg*
            *rjid-addi-reg* *rjid-addi-step* *rjid-addi-idx* *rjid-words*)

(defparameter *rjid-nloads* 0)
(defparameter *rjid-nstores* 0)
(defparameter *rjid-naddis* 0)
(defparameter *rjid-has-br* 0)
(defparameter *rjid-cur-idx* 0)
(defparameter *rjid-ld-idx* 0)
(defparameter *rjid-st-idx* 0)
(defparameter *rjid-br-idx* 0)
(defparameter *rjid-has-zflag* 0)
(defparameter *rjid-ld-dst* 0)
(defparameter *rjid-ld-base* 0)
(defparameter *rjid-ld-pre* 0)
(defparameter *rjid-st-base* 0)
(defparameter *rjid-st-val* 0)
(defparameter *rjid-st-pre* 0)
(defparameter *rjid-br-reg* 0)
(defparameter *rjid-br-target* 0)
(defparameter *rjid-zflag-reg* 0)
(defparameter *rjid-addi-reg* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rjid-addi-step* (make-array 8 :element-type '(signed-byte 8) :initial-element 0))
(defparameter *rjid-addi-idx* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rjid-words* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))

(defun rjid-rt-reset ()
  (setq *rjid-nloads* 0 *rjid-nstores* 0 *rjid-naddis* 0 *rjid-has-br* 0
        *rjid-cur-idx* 0 *rjid-ld-idx* 0 *rjid-st-idx* 0 *rjid-br-idx* 0 *rjid-has-zflag* 0
        *rjid-ld-dst* 0 *rjid-ld-base* 0 *rjid-ld-pre* 0
        *rjid-st-base* 0 *rjid-st-val* 0 *rjid-st-pre* 0
        *rjid-br-reg* 0 *rjid-br-target* 0 *rjid-zflag-reg* 0
        *jid-op* +jid-none+ *jid-flags-written* 0)
  nil)

(defun rjid-rt-add-load (rd base pre)
  (declare (type u32 rd base) (type u8 pre))
  (if (or (> *rjid-nloads* 0) (= rd base))
      nil
      (progn
        (setq *rjid-nloads* 1 *rjid-ld-dst* rd *rjid-ld-base* base *rjid-ld-pre* pre
              *rjid-ld-idx* *rjid-cur-idx*)
        t)))

(defun rjid-rt-add-store (base rv pre)
  (declare (type u32 base rv) (type u8 pre))
  (if (> *rjid-nstores* 0)
      nil
      (progn
        (setq *rjid-nstores* 1 *rjid-st-base* base *rjid-st-val* rv *rjid-st-pre* pre
              *rjid-st-idx* *rjid-cur-idx*)
        t)))

(defun rjid-rt-add-addi (rd ra step)
  (declare (type u32 rd ra) (type (signed-byte 64) step))
  (if (or (/= rd ra) (>= *rjid-naddis* 8) (and (/= step 1) (/= step -1)))
      nil
      (progn
        (setf (aref *rjid-addi-reg* *rjid-naddis*) rd
              (aref *rjid-addi-step* *rjid-naddis*) (if (= step 1) 1 -1)
              (aref *rjid-addi-idx* *rjid-naddis*) *rjid-cur-idx*)
        (setq *rjid-naddis* (+ *rjid-naddis* 1))
        t)))

(defun rjid-rt-add-addi-z (rd ra step)
  (declare (type u32 rd ra) (type (signed-byte 64) step))
  (when (rjid-rt-add-addi rd ra step)
    (setq *rjid-has-zflag* 1 *rjid-zflag-reg* rd *jid-flags-written* 1)
    t))

(defun rjid-rt-set-branch (reg target)
  (declare (type u32 reg) (type u64 target))
  (if (> *rjid-has-br* 0)
      nil
      (progn
        (setq *rjid-has-br* 1 *rjid-br-reg* reg *rjid-br-target* target
              *rjid-br-idx* *rjid-cur-idx*)
        t)))

(defun rjid-rt-set-branch-z (target)
  (declare (type u64 target))
  (if (= *rjid-has-zflag* 0)
      nil
      (rjid-rt-set-branch *rjid-zflag-reg* target)))

(defun rjid-rt-finalize (pc n ib delay)
  "Validate the collected micro-ops and intra-block ordering against exact soundness invariants
   (mirroring CORE:IDIOM-RECOGNIZE-SELF-LOOP) and populate *JID-* descriptor -> T if verified."
  (declare (type u64 pc) (type u32 n ib delay))
  (when (or (= *rjid-has-br* 0) (/= *rjid-br-target* pc) (/= *rjid-nstores* 1)
            (< n (+ 2 delay))
            (/= *rjid-br-idx* (- n 1 delay)))
    (return-from rjid-rt-finalize nil))
  ;; Must have counter decrement (br-reg += -1) and dst increment (st-base += +1)
  (let ((cnt *rjid-br-reg*)
        (dst *rjid-st-base*)
        (val *rjid-st-val*)
        (cnt-ok 0) (dst-ok 0) (src-ok 0) (extra 0)
        (cnt-idx 0) (dst-idx 0) (src-idx 0))
    (declare (type u32 cnt dst val)
             (type u8 cnt-ok dst-ok src-ok extra cnt-idx dst-idx src-idx))
    (when (= dst cnt) (return-from rjid-rt-finalize nil))
    (dotimes (k *rjid-naddis*)
      (let ((r (aref *rjid-addi-reg* k))
            (s (aref *rjid-addi-step* k))
            (ix (aref *rjid-addi-idx* k)))
        (declare (type u32 r) (type (signed-byte 8) s) (type u8 ix))
        (cond
          ((and (= r cnt) (= s -1)) (setq cnt-ok (+ cnt-ok 1) cnt-idx ix))
          ((and (= r dst) (= s 1))  (setq dst-ok (+ dst-ok 1) dst-idx ix))
          ((and (= *rjid-nloads* 1) (= r *rjid-ld-base*) (= s 1)) (setq src-ok (+ src-ok 1) src-idx ix))
          (t (setq extra 1)))))
    (when (or (/= extra 0) (/= cnt-ok 1) (/= dst-ok 1) (>= cnt-idx *rjid-br-idx*))
      (return-from rjid-rt-finalize nil))
    ;; Determine pre-increment vs post-increment for dst from instruction ordering
    (let ((pre-dst *rjid-st-pre*))
      (declare (type u8 pre-dst))
      (unless (= dst-idx *rjid-st-idx*)
        (when (/= *rjid-st-pre* 0) (return-from rjid-rt-finalize nil))
        (setq pre-dst (if (< dst-idx *rjid-st-idx*) 1 0)))
      (cond
        ;; Copy: 1 load strictly before 1 store, val == ld-dst, distinct regs
        ((= *rjid-nloads* 1)
         (let ((src *rjid-ld-base*) (tmp *rjid-ld-dst*) (pre-src *rjid-ld-pre*))
           (declare (type u32 src tmp) (type u8 pre-src))
           (when (or (/= src-ok 1) (>= *rjid-ld-idx* *rjid-st-idx*))
             (return-from rjid-rt-finalize nil))
           (unless (= src-idx *rjid-ld-idx*)
             (when (/= *rjid-ld-pre* 0) (return-from rjid-rt-finalize nil))
             (setq pre-src (if (< src-idx *rjid-ld-idx*) 1 0)))
           (when (and (= val tmp)
                      (/= src dst) (/= src cnt) (/= tmp cnt) (/= tmp dst) (/= tmp src))
             (setq *jid-op* +jid-copy+
                   *jid-dst* dst *jid-src* src *jid-cnt* cnt
                   *jid-tmp* tmp *jid-has-tmp* 1 *jid-has-val* 0
                   *jid-pre-dst* pre-dst *jid-pre-src* pre-src
                   *jid-insns* n *jid-loop-pc* pc *jid-exit-pc* (wrap 64 (+ pc (* n ib))))
             t)))
        ;; Fill: 0 loads, 1 store (dst, val), val != dst, val != cnt (invariant!)
        ((and (= *rjid-nloads* 0) (= src-ok 0) (/= val dst) (/= val cnt))
         (setq *jid-op* +jid-fill+
               *jid-dst* dst *jid-val* val *jid-cnt* cnt
               *jid-has-tmp* 0 *jid-has-val* 1
               *jid-pre-dst* pre-dst *jid-pre-src* 0
               *jid-insns* n *jid-loop-pc* pc *jid-exit-pc* (wrap 64 (+ pc (* n ib))))
         t)
        (t nil)))))

(declaim (type u64 *rec-idiom-probes*))
(define-tls *rec-idiom-probes*)
(defparameter *rec-idiom-probes* 0
  "count of blocks that passed the O(1) Pass-1 feature-bitmask gate and entered idiom matching")

(defmacro define-rec-idiom (prefix &key isa decode)
  "Generate a zero-allocation compile-time DEFINSN-derived JIT loop-idiom matcher
   (PREFIX-MATCH-WORDS pc n words) and translator hook (PREFIX-TRY-EMIT pc n) for ISA."
  (let* ((ctrl (find-control isa nil))
         (ib (or (and (integerp (getf ctrl :insn-bytes)) (getf ctrl :insn-bytes))
                 (isel::guest-insn-bytes isa) 4))
         (delay (or (and (integerp (getf ctrl :delay)) (getf ctrl :delay)) 0))
         (wt (rec-word-type isa ib))
         (step-fn (rjid-sym prefix "STEP"))
         (match-fn (rjid-sym prefix "MATCH-WORDS"))
         (emit-fn (rjid-sym prefix "TRY-EMIT"))
         (cases (rjid-compile-isa-cases isa)))
    `(progn
       (defun ,step-fn (insn ipc)
         (declare (type ,wt insn) (type u64 ipc) (ignorable ipc))
         (case (,decode insn)
           ,@cases
           (t nil)))
       (defun ,match-fn (pc n words)
         "Classify N words starting at PC via DEFINSN-derived step -> T if verified self-loop idiom."
         (declare (type u64 pc) (type u32 n)
                  (type (simple-array u64 (8)) words))
         (when (or (< n 2) (> n 8)) (return-from ,match-fn nil))
         (setq *rec-idiom-probes* (+ *rec-idiom-probes* 1))
         (rjid-rt-reset)
         (dotimes (i n)
           (setq *rjid-cur-idx* i)
           (unless (,step-fn ,(if (= ib 8) '(aref words i) '(ldb (byte 32 0) (aref words i)))
                             (wrap 64 (+ pc (* i ,ib))))
             (return-from ,match-fn nil)))
         (rjid-rt-finalize pc n ,ib ,delay))
       (defun ,emit-fn (pc n)
         "Translator hook: O(1) Pass-1 feature gate before self-loop idiom matching and vector fast-path."
         (declare (type u64 pc) (type u32 n))
         (when (and (= *rec-aot* 0) (= *rec-chain* 1) (>= n 2) (<= n 8)
                    (or (/= (logand *rec-blk-feats* +rec-feat-fallback+) 0)
                        (= (logand *rec-blk-feats* +rec-idiom-req-feats+) +rec-idiom-req-feats+))
                    (,match-fn pc n *rjid-words*))
           ,(if (fboundp 'rec-jit-emit-idiom-fastpath) '(rec-jit-emit-idiom-fastpath) nil))))))

(defmacro define-rec-guest-idiom (guest prefix)
  "Register DEFINE-REC-IDIOM PREFIX for GUEST's JIT translator before DEFINE-REC-GUEST."
  (setq *rec-guest-idiom* (cons (cons guest prefix) (remove guest *rec-guest-idiom* :key #'car)))
  '(progn))

;;; =========================================================================================
;;; Part 4: Compile-time DEFINSN symbolic-step & branch classifier for multi-block AOT idioms
;;; =========================================================================================
;;; Walks (ISA-INSN-LIST isa) via RJID-INSN-WRITES and RJID-ORDERED-P to generate zero-allocation
;;; runtime step/branch classifiers for AOT symbolic loop-idiom recognition (shared by tools/cbcaot).
;;; Zero hardcoded guest opcodes, zero hardcoded bitfield positions, zero guest ISA names.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rjid-strip-bswap (expr)
    (if (and (consp expr) (symbolp (car expr))
             (string= (symbol-name (car expr)) "BSWAP")
             (= (length expr) 3))
        (rjid-strip-bswap (third expr))
        expr))

  (defun rjid-reg-field (expr)
    (when (and (consp expr) (eq (car expr) :reg) (symbolp (second expr)))
      (second expr)))

  (defun rjid-wrap-reg (expr default-w)
    "If EXPR is (:REG r) or (WRAP W (:REG r)), return (values r W)."
    (cond
      ((rjid-reg-field expr) (values (second expr) default-w))
      ((and (consp expr) (symbolp (car expr))
            (string= (symbol-name (car expr)) "WRAP")
            (= (length expr) 3) (integerp (second expr))
            (rjid-reg-field (third expr)))
       (values (second (third expr)) (second expr)))
      (t (values nil nil))))

  (defun rjid-sext-reg (expr)
    "If EXPR is (SEXT W (:REG r)), return (values r W)."
    (if (and (consp expr) (symbolp (car expr))
             (string= (symbol-name (car expr)) "SEXT")
             (= (length expr) 3) (integerp (second expr))
             (rjid-reg-field (third expr)))
        (values (second (third expr)) (second expr))
        (values nil nil)))

  (defun rjid-addr-base-off (addr-raw)
    "If ADDR-RAW (stripped of WRAP) is (:REG base) or (+ (:REG base) off-expr), return (values base off-expr)."
    (let ((addr (rjid-strip-wrap addr-raw)))
      (cond
        ((rjid-reg-field addr) (values (second addr) 0))
        ((and (consp addr) (symbolp (car addr))
              (string= (symbol-name (car addr)) "+") (= (length addr) 3))
         (let ((a (rjid-strip-wrap (second addr)))
               (b (third addr)))
           (cond
             ((and (rjid-reg-field a) (not (rjid-expr-uses-field-p b :reg)))
              (values (second a) b))
             ((and (rjid-reg-field (rjid-strip-wrap b)) (not (rjid-expr-uses-field-p (second addr) :reg)))
              (values (second (rjid-strip-wrap b)) (second addr)))
             (t (values nil nil)))))
        (t (values nil nil)))))

  (defun rjid-compile-sym-cases (isa)
    "Walk (ISA-INSN-LIST isa) at compile time and derive the symbolic-step CASE clauses from DEFINSN."
    (let* ((ctrl (find-control isa nil))
           (pc-form (getf ctrl :pc))
           (npc-form (getf ctrl :npc))
           (gw (rjid-gpr-width isa))
           (cases nil))
      (dolist (insn (isa-insn-list isa))
        (let ((raw (and (not (rjid-ordered-p insn))
                        (not (getf (insn-props insn) :order))
                        (rjid-insn-writes insn))))
          (when raw
            (let* ((regw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :reg))) raw))
                   (mw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                                       (rjid-mem-write-op-p (second (car x)))))
                                      raw))
                   (npc (find (list :place npc-form) raw :key #'car :test #'equal))
                   (other-eff (remove-if-not (lambda (x)
                                               (and (consp (car x)) (eq (caar x) :effect)
                                                    (not (rjid-mem-write-op-p (second (car x))))
                                                    (not (rjid-trivial-pc-effect-p x pc-form))))
                                             raw))
                   (flagw (remove-if-not (lambda (x)
                                           (and (consp (car x)) (eq (caar x) :place)
                                                (consp (second (car x))) (eq (car (second (car x))) :flag)))
                                         raw))
                   (other-place (remove-if-not (lambda (x)
                                                 (and (consp (car x)) (eq (caar x) :place)
                                                      (not (equal (second (car x)) npc-form))
                                                      (not (and (consp (second (car x)))
                                                                (eq (car (second (car x))) :flag)))))
                                               raw))
                   (fbinds (rjid-compile-field-extract insn))
                   (fnames (mapcar #'car fbinds))
                   (form nil))
              (when (and (null other-eff) (null other-place) (null flagw) (null npc)
                         (notany (lambda (x) (or (eq (car x) :unsupported) (eq (cdr x) :unknown))) raw))
                (cond
                  ;; 1. Store 8/32 bits: (MEM-WRITE bits addr val)
                  ((and (= (length mw) 1) (null regw))
                   (let* ((e (cdr (first mw)))
                          (bits (and (consp e) (second e)))
                          (val (and (consp e) (rjid-strip-wrap (rjid-strip-bswap (fourth e))))))
                     (when (and (member bits '(8 32)) (rjid-reg-field val))
                       (multiple-value-bind (base off-expr) (rjid-addr-base-off (third e))
                         (when base
                           (setq form
                                 `(let ,fbinds
                                    (declare (ignorable ,@fnames))
                                    (idiom-sym-st ,base ,(second val) ,(if (= bits 8) 0 2) ,off-expr))))))))
                  ;; 2. Single GPR write (load or ALU/conversion/compare/imm)
                  ((and (null mw) (= (length regw) 1) (rjid-reg-field (caar regw)))
                   (let* ((rd (second (caar regw)))
                          (rhs (cdr (first regw)))
                          (unbs (rjid-strip-bswap rhs))
                          (outer-w (if (and (consp rhs) (symbolp (car rhs))
                                            (string= (symbol-name (car rhs)) "WRAP")
                                            (= (length rhs) 3) (integerp (second rhs)))
                                       (second rhs) gw))
                          (inner (rjid-strip-wrap rhs)))
                     (cond
                       ;; 2a. Load 8/32 bits: (MEM-READ bits addr) or (BSWAP bits (MEM-READ bits addr))
                       ((and (consp unbs) (rjid-mem-read-op-p (car unbs)) (member (second unbs) '(8 32)))
                        (multiple-value-bind (base off-expr) (rjid-addr-base-off (third unbs))
                          (when base
                            (setq form
                                  `(let ,fbinds
                                     (declare (ignorable ,@fnames))
                                     (idiom-sym-ld ,rd ,base ,(if (= (second unbs) 8) 0 2) ,off-expr))))))
                       ;; 2b. Zext / copy: (WRAP W (:REG ra)) for W in 8, 32, 64
                       ((and (rjid-reg-field inner) (member outer-w '(8 32 64)))
                        (setq form
                              `(let ,fbinds
                                 (declare (ignorable ,@fnames))
                                 (idiom-sym-copy ,rd ,(second inner) ,(if (= outer-w 64) 3 (if (= outer-w 32) 2 0)) 0))))
                       ;; 2c. Sext 8 / 32: (WRAP 64 (SEXT W (:REG ra)))
                       ((multiple-value-bind (ra sw) (rjid-sext-reg inner)
                          (when (and ra (member sw '(8 32)) (= outer-w gw))
                            (setq form
                                  (if (= sw 8)
                                      `(let ,fbinds
                                         (declare (ignorable ,@fnames))
                                         (idiom-sym-copy ,rd ,ra 0 1))
                                      `(let ,fbinds
                                         (declare (ignorable ,@fnames))
                                         (idiom-sym-sext32 ,rd ,ra))))
                            t)))
                       ;; 2d. Load immediate, e.g. (WRAP 64 (SEXT 32 imm)). A load from a fixed address has no register either
                       ((and (= outer-w gw) (rjid-immediate-p inner fnames))
                        (setq form
                              `(let ,fbinds
                                 (declare (ignorable ,@fnames))
                                 (idiom-sym-li ,rd ,inner))))
                       ;; 2e. Shift left 64: (WRAP 64 (ASH (WRAP 64 (:REG ra)) (LOGAND (:REG rb) ...)))
                       ((and (= outer-w 64) (consp inner) (symbolp (car inner))
                             (string= (symbol-name (car inner)) "ASH") (= (length inner) 3))
                        (multiple-value-bind (ra wa) (rjid-wrap-reg (second inner) gw)
                          (let* ((amt (third inner))
                                 (rb (or (rjid-reg-field (rjid-strip-wrap amt))
                                         (and (consp amt) (symbolp (car amt))
                                              (string= (symbol-name (car amt)) "LOGAND") (= (length amt) 3)
                                              (or (rjid-reg-field (rjid-strip-wrap (second amt)))
                                                  (rjid-reg-field (rjid-strip-wrap (third amt))))))))
                            (when (and ra (= wa 64) rb)
                              (setq form
                                    `(let ,fbinds
                                       (declare (ignorable ,@fnames))
                                       (idiom-sym-shl64 ,rd ,ra ,rb)))))))
                       ;; 2f. Add reg+reg (32 or 64) or add reg+imm (64)
                       ((and (consp inner) (symbolp (car inner))
                             (string= (symbol-name (car inner)) "+") (= (length inner) 3))
                        (multiple-value-bind (ra wa) (rjid-wrap-reg (second inner) gw)
                          (multiple-value-bind (rb wb) (rjid-wrap-reg (third inner) gw)
                            (cond
                              ((and ra rb (= wa outer-w) (= wb outer-w) (member outer-w '(32 64)))
                               (setq form
                                     `(let ,fbinds
                                        (declare (ignorable ,@fnames))
                                        (idiom-sym-add ,rd ,ra ,rb ,(if (= outer-w 32) 2 3)))))
                              ((and (= outer-w 64) ra (not (rjid-expr-uses-field-p (third inner) :reg)))
                               (setq form
                                     `(let ,fbinds
                                        (declare (ignorable ,@fnames))
                                        (idiom-sym-addi ,rd ,ra ,(third inner)))))
                              ((and (= outer-w 64) rb (not (rjid-expr-uses-field-p (second inner) :reg)))
                               (setq form
                                     `(let ,fbinds
                                        (declare (ignorable ,@fnames))
                                        (idiom-sym-addi ,rd ,rb ,(second inner)))))))))
                       ;; 2g. Sub reg-reg (64)
                       ((and (= outer-w 64) (consp inner) (symbolp (car inner))
                             (string= (symbol-name (car inner)) "-") (= (length inner) 3))
                        (multiple-value-bind (ra wa) (rjid-wrap-reg (second inner) gw)
                          (multiple-value-bind (rb wb) (rjid-wrap-reg (third inner) gw)
                            (when (and ra rb (= wa 64) (= wb 64))
                              (setq form
                                    `(let ,fbinds
                                       (declare (ignorable ,@fnames))
                                       (idiom-sym-sub64 ,rd ,ra ,rb)))))))
                       ;; 2h. Comparisons producing 1/0: (IF (op lhs rhs2) 1 0)
                       ((and (consp rhs) (eq (car rhs) 'if) (= (length rhs) 4)
                             (eql (third rhs) 1) (eql (fourth rhs) 0)
                             (consp (second rhs)) (symbolp (car (second rhs))) (= (length (second rhs)) 3))
                        (let* ((cmp (second rhs))
                               (op (symbol-name (car cmp)))
                               (lhs (second cmp))
                               (rhs2 (third cmp)))
                          (cond
                            ((and (string= op "=")
                                  (multiple-value-bind (ra wa) (rjid-wrap-reg lhs gw)
                                    (multiple-value-bind (rb wb) (rjid-wrap-reg rhs2 gw)
                                      (when (and ra rb (= wa wb) (member wa '(32 64)))
                                        (setq form `(let ,fbinds (declare (ignorable ,@fnames)) (idiom-sym-eq ,rd ,ra ,rb)))
                                        t)))))
                            ((and (string= op "/=")
                                  (multiple-value-bind (ra wa) (rjid-wrap-reg lhs gw)
                                    (multiple-value-bind (rb wb) (rjid-wrap-reg rhs2 gw)
                                      (when (and ra rb (= wa wb) (member wa '(32 64)))
                                        (setq form `(let ,fbinds (declare (ignorable ,@fnames)) (idiom-sym-ne ,rd ,ra ,rb)))
                                        t)))))
                            ((and (string= op "<")
                                  (multiple-value-bind (ra wa) (rjid-wrap-reg lhs gw)
                                    (multiple-value-bind (rb wb) (rjid-wrap-reg rhs2 gw)
                                      (when (and ra rb (= wa 64) (= wb 64))
                                        (setq form `(let ,fbinds (declare (ignorable ,@fnames)) (idiom-sym-ltu64 ,rd ,ra ,rb)))
                                        t)))))
                            ((and (string= op "<")
                                  (multiple-value-bind (ra wa) (rjid-sext-reg lhs)
                                    (multiple-value-bind (rb wb) (rjid-sext-reg rhs2)
                                      (when (and ra rb (= wa 32) (= wb 32))
                                        (setq form `(let ,fbinds (declare (ignorable ,@fnames)) (idiom-sym-lts32 ,rd ,ra ,rb)))
                                        t)))))))))))))
              (when form
                (push `(,(insn-index insn) ,form) cases))))))
      (sort cases #'< :key #'car)))

  (defun rjid-compile-br-cases (isa)
    "Walk (ISA-INSN-LIST isa) at compile time and derive control-flow classifier clauses from DEFINSN.
     Returns 1 (bnz), 2 (bz) with *ID-BR-REG* and *ID-BR-TARGET* populated, 3 (other flow/halt), or 0."
    (let* ((ctrl (find-control isa nil))
           (pc-form (getf ctrl :pc))
           (npc-form (getf ctrl :npc))
           (gw (rjid-gpr-width isa))
           (cases nil))
      (dolist (insn (isa-insn-list isa))
        (let ((raw (rjid-insn-writes insn)))
          (when raw
            (let* ((regw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :reg))) raw))
                   (mw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                                       (rjid-mem-write-op-p (second (car x)))))
                                      raw))
                   (npc (find (list :place npc-form) raw :key #'car :test #'equal))
                   (has-raise (some (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                                     (symbolp (second (car x)))
                                                     (string= (symbol-name (second (car x))) "RAISE")))
                                    raw))
                   (fbinds (rjid-compile-field-extract insn))
                   (fnames (mapcar #'car fbinds))
                   (form nil))
              (cond
                (npc
                 (let ((e (cdr npc)))
                   (when (and (null mw) (null regw) (consp e) (eq (car e) 'if) (= (length e) 4)
                              (equal (fourth e) npc-form))
                     (let* ((c (second e))
                            (tgt (rjid-strip-wrap (third e))))
                       (when (and (consp c) (symbolp (car c))
                                  (member (symbol-name (car c)) '("/=" "=") :test #'string=)
                                  (= (length c) 3) (eql (third c) 0))
                         (let ((creg (rjid-reg-field (rjid-strip-wrap (second c)))))
                           (when (and creg (consp tgt) (symbolp (car tgt))
                                      (string= (symbol-name (car tgt)) "+") (= (length tgt) 3)
                                      (or (equal (second tgt) pc-form) (equal (third tgt) pc-form)))
                             (let ((rel (if (equal (second tgt) pc-form) (third tgt) (second tgt)))
                                   (code (if (string= (symbol-name (car c)) "/=") 1 2)))
                               (setq form
                                     `(let ,fbinds
                                        (declare (ignorable ,@fnames))
                                        (setq *id-br-reg* ,creg
                                              *id-br-target* (wrap ,gw (+ ipc ,rel)))
                                        ,code))))))))
                   (unless form (setq form 3))))
                ((and has-raise (null regw) (null mw))
                 (setq form 3)))
              (when form
                (push `(,(insn-index insn) ,form) cases))))))
      (sort cases #'< :key #'car))))

(defmacro define-rec-sym-idiom (prefix &key isa decode)
  "Generate DEFINSN-derived symbolic step (PREFIX-STEP-WORD insn) and branch classifier
   (PREFIX-CLASSIFY-BRANCH insn ipc) for ISA with zero hardcoded opcodes."
  (let* ((ctrl (find-control isa nil))
         (ib (or (and (integerp (getf ctrl :insn-bytes)) (getf ctrl :insn-bytes))
                 (isel::guest-insn-bytes isa) 4))
         (wt (if (fboundp 'rec-word-type) (rec-word-type isa ib) (if (= ib 8) 'u64 'u32)))
         (step-fn (rjid-sym prefix "STEP-WORD"))
         (br-fn (rjid-sym prefix "CLASSIFY-BRANCH"))
         (sym-cases (rjid-compile-sym-cases isa))
         (br-cases (rjid-compile-br-cases isa)))
    `(progn
       (defun ,step-fn (insn)
         (declare (type ,wt insn))
         (case (,decode insn)
           ,@sym-cases
           (t 0)))
       (defun ,br-fn (insn ipc)
         (declare (type ,wt insn) (type u64 ipc) (ignorable ipc))
         (case (,decode insn)
           ,@br-cases
           (t 0))))))
