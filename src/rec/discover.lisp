;;;; discover.lisp - Declarative CFG, DEFABI prologue, and RTTI function discovery for AOT/pre-translation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Host-neutral, ISA-agnostic AOT function and CFG entrypoint discovery driven purely
;;;; by DEFINSN semantics, DEFABI specs (src/core/abi.lisp), and RTTI vtable methods
;;;; (src/core/rtti.lisp) with zero hardcoded opcode tables, zero guest ISA names, and
;;;; zero dynamic allocation (all work arrays are fixed-size static buffers).
;;;;
;;;; Usage:
;;;;   (define-rec-discover PREFIX :isa ISA :abi ABI :decode DECODE :fetch FETCH
;;;;     [:max-funcs 4096] [:max-blocks 16384])
;;;;
;;;; Generates pure scalar CTIL C99-safe entrypoints:
;;;;   (PREFIX-BEGIN)
;;;;   (PREFIX-SEED addr text-lo text-hi)
;;;;   (PREFIX-RTTI-SEED addr text-lo text-hi)
;;;;   (PREFIX-RUN text-lo text-hi) -> count of discovered functions
;;;;   (PREFIX-HAS-FUNC-P addr) / (PREFIX-VISITED-P addr) / (PREFIX-SATURATED-P)
;;;;   (PREFIX-CLASSIFY word pc) -> +disc-kind-*+

(in-package :rec)

(defconstant +disc-kind-other+     0 "non-control-flow instruction")
(defconstant +disc-kind-call+      1 "unconditional static direct call (writes link + static NPC)")
(defconstant +disc-kind-branch+    2 "unconditional static branch / tail-call (writes static NPC)")
(defconstant +disc-kind-cond-br+   3 "conditional static branch (static target + fall-through)")
(defconstant +disc-kind-ret+       4 "unconditional indirect return / jump (terminates CFG)")
(defconstant +disc-kind-icall+     5 "indirect call (writes link + dynamic NPC, falls through)")
(defconstant +disc-kind-prologue+  6 "strong DEFABI prologue (adjusts SP in :grows direction + saves callee-saved/FP/LR)")
(defconstant +disc-kind-sp-sub+    7 "weak SP adjustment in :grows direction (boundary-gated only)")
(defconstant +disc-kind-invalid+   8 "undecoded word or unconditional illegal/trap (stops CFG, marks boundary)")
(defconstant +disc-kind-cond-call+ 9 "conditional static call (writes link + static target + fall-through)")

(defconstant +disc-src-seed+     0 "explicit seed / symbol entrypoint")
(defconstant +disc-src-call+     1 "discovered via static direct call")
(defconstant +disc-src-rtti+     2 "discovered via RTTI vtable slot")
(defconstant +disc-src-prologue+ 3 "discovered via unvisited DEFABI prologue scan")
(defconstant +disc-src-jtbl+     4 "discovered via static jump-table or constant-pool code pointer")

(defconstant +disc-jtbl-max+     512 "hard safety cap on entries scanned per static jump table")
(defconstant +disc-ro-max+       8   "maximum declared read-only data segments for table/pool reads")

(defconstant +disc-val-unk+      0 "abstract GPR state: unknown")
(defconstant +disc-val-const+    1 "abstract GPR state: known constant address/value")
(defconstant +disc-val-load+     2 "abstract GPR state: indexed table load")
(defconstant +disc-val-rel+      3 "abstract GPR state: constant base + shifted/extended table load")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun disc-sym (prefix suffix)
    (intern (format nil "~A-~A" (symbol-name prefix) suffix) (symbol-package prefix)))

  (defun disc-abi-reg-opt (abi-name reg)
    (when (and reg (not (keywordp reg)))
      (ignore-errors (core::abi-reg-number abi-name reg))))

  (defun disc-strip-wrap (expr min-w)
    "Strip (WRAP n x) only when n >= MIN-W so narrow inner wraps are never discarded."
    (if (and (consp expr) (symbolp (car expr))
             (string= (symbol-name (car expr)) "WRAP")
             (= (length expr) 3)
             (integerp (second expr)) (>= (second expr) min-w))
        (disc-strip-wrap (third expr) min-w)
        expr))

  (defun disc-unswap (expr)
    "Unwrap byte-swap wrappers (BSWAP n x) around a stored register value."
    (if (and (consp expr) (symbolp (car expr))
             (string= (symbol-name (car expr)) "BSWAP")
             (= (length expr) 3))
        (disc-unswap (third expr))
        expr))

  (defun disc-mem-write-op-p (op)
    (and (symbolp op)
         (member (symbol-name op)
                 '("MEM-WRITE" "MEM-WRITE-BE" "MEM-WRITE-LE" "WMEM-WRITE" "SMEM-WRITE")
                 :test #'string=)))

  (defun disc-mem-read-op-p (op little-p)
    (and (symbolp op)
         (let ((n (symbol-name op)))
           (or (member n '("MEM-READ" "WMEM-READ" "SMEM-READ") :test #'string=)
               (and little-p (string= n "MEM-READ-LE"))
               (and (not little-p) (string= n "MEM-READ-BE"))))))

  (defun disc-dequote-ints (expr)
    "Replace (QUOTE n) for integer n with n so emitted expressions stay CTIL C99-safe."
    (cond
      ((and (consp expr) (eq (car expr) 'quote) (= (length expr) 2) (integerp (second expr)))
       (second expr))
      ((consp expr)
       (cons (disc-dequote-ints (car expr)) (disc-dequote-ints (cdr expr))))
      (t expr)))

  (defun disc-pure-target-p (expr field-names pc-form)
    "T when EXPR depends only on integer/boolean literals, FIELD-NAMES, PC-FORM, and pure arithmetic."
    (cond
      ((or (integerp expr) (null expr) (eq expr t)) t)
      ((and (consp expr) (eq (car expr) 'quote) (= (length expr) 2) (integerp (second expr))) t)
      ((and pc-form (equal expr pc-form)) t)
      ((symbolp expr) (and (member expr field-names :test #'eq) t))
      ((consp expr)
       (and (symbolp (car expr))
            (member (symbol-name (car expr))
                    '("+" "-" "*" "ASH" "LOGAND" "LOGANDC2" "LOGIOR" "LOGXOR" "LOGNOT" "LOGBITP"
                      "SEXT" "ZEXT" "WRAP" "LDB" "DPB" "BYTE" "BIT-FIELD" "BIT-AT" "ROTR" "B2I"
                      "IF" "=" "/=" "EQL" "<" ">" "<=" ">=" "AND" "OR" "NOT")
                    :test #'string=)
            (every (lambda (a) (disc-pure-target-p a field-names pc-form)) (cdr expr))))
      (t nil)))

  (defun disc-pure-expr-p (expr field-names pc-form)
    "T when EXPR depends only on integer/boolean literals, FIELD-NAMES, PC-FORM, (:REG r), and pure ops."
    (cond
      ((or (integerp expr) (null expr) (eq expr t)) t)
      ((and (consp expr) (eq (car expr) 'quote) (= (length expr) 2) (integerp (second expr))) t)
      ((and pc-form (equal expr pc-form)) t)
      ((and (consp expr) (eq (car expr) :reg) (= (length expr) 2)) t)
      ((symbolp expr) (and (member expr field-names :test #'eq) t))
      ((consp expr)
       (and (symbolp (car expr))
            (member (symbol-name (car expr))
                    '("+" "-" "*" "ASH" "LOGAND" "LOGANDC2" "LOGIOR" "LOGXOR" "LOGNOT" "LOGBITP"
                      "SEXT" "ZEXT" "WRAP" "LDB" "DPB" "BYTE" "BIT-FIELD" "BIT-AT" "ROTR" "B2I"
                      "IF" "=" "/=" "EQL" "<" ">" "<=" ">=" "AND" "OR" "NOT")
                    :test #'string=)
            (every (lambda (a) (disc-pure-expr-p a field-names pc-form)) (cdr expr))))
      (t nil)))

  (defun disc-collect-regs (expr)
    "Return unique list of GPR designators r appearing as (:REG r) in EXPR."
    (let ((out nil))
      (labels ((walk (e)
                 (cond
                   ((and (consp e) (eq (car e) :reg) (= (length e) 2))
                    (pushnew (second e) out :test #'equal))
                   ((consp e)
                    (walk (car e))
                    (walk (cdr e))))))
        (walk expr))
      (nreverse out)))

  (defun disc-subst-reg-expr (expr reg-alist pc-form)
    "Substitute PC-FORM -> IPC, (:REG r) -> (cdr (assoc r REG-ALIST)), and dequote integer literals."
    (cond
      ((and pc-form (equal expr pc-form)) 'ipc)
      ((and (consp expr) (eq (car expr) 'quote) (= (length expr) 2) (integerp (second expr)))
       (second expr))
      ((and (consp expr) (eq (car expr) :reg) (= (length expr) 2))
       (let ((hit (assoc (second expr) reg-alist :test #'equal)))
         (if hit (cdr hit) 0)))
      ((consp expr)
       (cons (disc-subst-reg-expr (car expr) reg-alist pc-form)
             (disc-subst-reg-expr (cdr expr) reg-alist pc-form)))
      (t expr)))

  (defun disc-strip-dest-guards (expr rd fnames)
    "Unwrap outer (IF pure-cond (:REG rd) inner) / (IF pure-cond inner (:REG rd)) write guards.
     Returns (values inner guard-conds) where all GUARD-CONDS must hold for the write to occur."
    (let ((guards nil)
          (e expr))
      (loop
        (cond
          ((and (consp e) (eq (car e) 'if) (= (length e) 4)
                (disc-pure-target-p (second e) fnames nil)
                (equal (third e) (list :reg rd)))
           (push `(not ,(disc-dequote-ints (second e))) guards)
           (setq e (fourth e)))
          ((and (consp e) (eq (car e) 'if) (= (length e) 4)
                (disc-pure-target-p (second e) fnames nil)
                (equal (fourth e) (list :reg rd)))
           (push (disc-dequote-ints (second e)) guards)
           (setq e (third e)))
          (t (return (values e (nreverse guards))))))))

  (defun disc-strip-addr-ldb (expr)
    "Strip outer (LDB (BYTE n 0) inner) address-space mask when n >= 32."
    (if (and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) "LDB")
             (= (length expr) 3)
             (consp (second expr)) (symbolp (car (second expr)))
             (string= (symbol-name (car (second expr))) "BYTE")
             (= (length (second expr)) 3)
             (integerp (second (second expr))) (>= (second (second expr)) 32)
             (eql (third (second expr)) 0))
        (disc-strip-addr-ldb (third expr))
        expr))

  (defun disc-extract-mem-read (expr aw little-p)
    "If EXPR is a native-endian memory load (without BSWAP or narrow-wrapped SEXT), return
     (values mem-bits signed-p addr-expr); else nil."
    (let ((e expr)
          (signed-p nil)
          (min-wrap aw))
      (loop
        (cond
          ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "WRAP")
                (= (length e) 3) (integerp (second e)))
           (setq min-wrap (min min-wrap (second e))
                 e (third e)))
          ((and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "SEXT")
                (= (length e) 3) (integerp (second e)))
           (when (< min-wrap aw) (return nil))
           (setq signed-p t e (third e)))
          ((and (consp e) (symbolp (car e)) (disc-mem-read-op-p (car e) little-p)
                (= (length e) 3) (integerp (second e))
                (member (second e) '(8 16 32 64)))
           (let ((mbits (second e)))
             (when (and (not signed-p) (< min-wrap mbits)) (return nil))
             (return (values mbits signed-p (disc-strip-addr-ldb (third e))))))
          (t (return nil))))))

  (defun disc-analyze-scaled-reg (expr fnames aw)
    "Analyze a shifted/extended single-GPR offset expression EXPR (e.g. extend-reg / shift-reg).
     Returns (values rm zreg shift-expr ext-bits-expr ext-sgn-expr cond-expr) or nil."
    (multiple-value-bind (r z) (disc-unwrap-reg expr aw)
      (when r
        (return-from disc-analyze-scaled-reg (values r z 0 aw nil t))))
    (cond
      ((and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) "WRAP")
            (= (length expr) 3) (integerp (second expr)))
       (let ((w (second expr)))
         (multiple-value-bind (r z sh eb es cnd) (disc-analyze-scaled-reg (third expr) fnames aw)
           (when r
             (cond
               ((>= w aw) (values r z sh eb es cnd))
               ((member w '(8 16 32))
                (values r z sh (if (and (integerp eb) (< eb w)) eb w) nil cnd))
               (t nil))))))
      ((and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) "SEXT")
            (= (length expr) 3) (integerp (second expr))
            (member (second expr) '(8 16 32 64)))
       (let ((w (second expr)))
         (multiple-value-bind (r z sh eb es cnd) (disc-analyze-scaled-reg (third expr) fnames aw)
           (declare (ignore eb es))
           (when r (values r z sh w t cnd)))))
      ((and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) "ASH") (= (length expr) 3)
            (not (and (consp (third expr)) (symbolp (car (third expr)))
                      (string= (symbol-name (car (third expr))) "-")))
            (disc-pure-target-p (third expr) fnames nil))
       (multiple-value-bind (r z sh eb es cnd) (disc-analyze-scaled-reg (second expr) fnames aw)
         (when r
           (let ((s (disc-dequote-ints (third expr))))
             (values r z (if (eql sh 0) s `(+ ,sh ,s)) eb es cnd)))))
      ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
            (disc-pure-target-p (second expr) fnames nil))
       (let ((c (disc-dequote-ints (second expr))))
         (multiple-value-bind (r1 z1 sh1 eb1 es1 c1) (disc-analyze-scaled-reg (third expr) fnames aw)
           (multiple-value-bind (r2 z2 sh2 eb2 es2 c2) (disc-analyze-scaled-reg (fourth expr) fnames aw)
             (cond
               ((and r1 r2 (equal r1 r2) (equal z1 z2) (equal sh1 sh2))
                (let ((comb-c (cond ((and (eq c1 t) (eq c2 t)) t)
                                    ((eq c1 t) `(or ,c ,c2))
                                    ((eq c2 t) `(or (not ,c) ,c1))
                                    (t `(or (and ,c ,c1) (and (not ,c) ,c2)))))
                      (comb-eb (if (equal eb1 eb2) eb1 `(if ,c ,eb1 ,eb2)))
                      (comb-es (if (equal es1 es2) es1 `(if ,c ,es1 ,es2))))
                  (values r1 z1 sh1 comb-eb comb-es comb-c)))
               (r1 (values r1 z1 sh1 eb1 es1 (if (eq c1 t) c `(and ,c ,c1))))
               (r2 (values r2 z2 sh2 eb2 es2 (if (eq c2 t) `(not ,c) `(and (not ,c) ,c2))))
               (t nil))))))
      (t nil)))

  (defun disc-analyze-sum2 (expr fnames aw)
    "If EXPR (modulo >= AW WRAP) is (+ base-reg scaled-idx-reg [0]), return
     (values r1 z1 r2 z2 shift-expr ext-bits-expr ext-sgn-expr cond-expr); else nil."
    (let ((e (disc-strip-wrap expr aw)))
      (when (and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "+")
                 (or (= (length e) 3) (and (= (length e) 4) (eql (fourth e) 0))))
        (let ((a (second e)) (b (third e)))
          (multiple-value-bind (r1 z1) (disc-unwrap-reg a aw)
            (when r1
              (multiple-value-bind (r2 z2 sh eb es cnd) (disc-analyze-scaled-reg b fnames aw)
                (when r2
                  (return-from disc-analyze-sum2 (values r1 z1 r2 z2 sh eb es cnd))))))
          (multiple-value-bind (r1 z1) (disc-unwrap-reg b aw)
            (when r1
              (multiple-value-bind (r2 z2 sh eb es cnd) (disc-analyze-scaled-reg a fnames aw)
                (when r2
                  (return-from disc-analyze-sum2 (values r1 z1 r2 z2 sh eb es cnd))))))))))

  (defun disc-analyze-copy2 (expr fnames aw)
    "Recognize full-width 2-reg bitwise-OR move idioms like (LOGIOR (IF (= rn z) 0 (:REG rn)) scaled-rm).
     Returns (values rn zn rm zm sh cond-expr) when RN=ZN yields a direct copy of RM."
    (let ((e (disc-strip-wrap expr aw)))
      (when (and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "LOGIOR") (= (length e) 3))
        (multiple-value-bind (r1 z1) (disc-unwrap-reg (second e) aw)
          (when (and r1 z1)
            (multiple-value-bind (r2 z2 sh eb es cnd) (disc-analyze-scaled-reg (third e) fnames aw)
              (when (and r2 (eql eb aw) (null es))
                (return-from disc-analyze-copy2 (values r1 z1 r2 z2 sh cnd)))))))))

  (defun disc-analyze-cmp-imm (raw fnames)
    "If RAW contains a subtract-immediate compare writing a carry flag via
     (CARRY-OUT w reg (WRAP w (LOGNOT imm)) 1), return (values rn imm-expr c-flag z-flag)."
    (let ((c-hit nil) (rn-hit nil) (imm-hit nil) (z-hit nil))
      (dolist (w raw)
        (let ((lhs (car w)) (rhs (cdr w)))
          (when (and (consp lhs) (eq (car lhs) :place) (consp (second lhs)) (eq (car (second lhs)) :flag))
            (cond
              ((and (consp rhs) (symbolp (car rhs)) (string= (symbol-name (car rhs)) "CARRY-OUT")
                    (= (length rhs) 5) (integerp (second rhs)) (eql (fifth rhs) 1))
               (multiple-value-bind (r z) (disc-unwrap-reg (third rhs) 32)
                 (declare (ignore z))
                 (let ((b (disc-strip-wrap (fourth rhs) (second rhs))))
                   (when (and r (consp b) (symbolp (car b))
                              (string= (symbol-name (car b)) "LOGNOT") (= (length b) 2)
                              (disc-pure-target-p (second b) fnames nil))
                     (setq c-hit (second lhs) rn-hit r imm-hit (disc-dequote-ints (second b)))))))
              ((and (consp rhs) (symbolp (car rhs)) (string= (symbol-name (car rhs)) "B2I")
                    (= (length rhs) 2) (consp (second rhs)) (symbolp (car (second rhs)))
                    (string= (symbol-name (car (second rhs))) "=") (eql (third (second rhs)) 0))
               (setq z-hit (second lhs)))))))
      (when (and c-hit rn-hit)
        (values rn-hit imm-hit c-hit z-hit))))

  (defun disc-find-cmp-flags (isa)
    "Discover ISA's carry-flag and zero-flag places from DEFINSN subtract-immediate compares."
    (dolist (insn (core:isa-insn-list isa) (values nil nil))
      (let* ((isel::*pure-fns* (isel::guest-readers isa))
             (isel::*field-widths* (isel::guest-field-widths isa insn))
             (isel::*static-split-depth* 8)
             (raw (ignore-errors (isel::guest-writes insn nil))))
        (when raw
          (let ((fnames (mapcar #'first (core:insn-fields insn))))
            (multiple-value-bind (rn imm c-flag z-flag) (disc-analyze-cmp-imm raw fnames)
              (declare (ignore rn imm))
              (when (and c-flag z-flag)
                (return (values c-flag z-flag)))))))))

  (defun disc-cond-bound-kind (test-expr c-flag z-flag)
    "Classify a conditional-branch taken predicate TEST-EXPR against C-FLAG and Z-FLAG:
     1 = unsigned >= (C=1, fall-through bound = imm),
     2 = unsigned >  (C=1 & Z=0, fall-through bound = imm + 1),
     0 = none."
    (when (and c-flag (consp test-expr) (symbolp (car test-expr))
               (member (symbol-name (car test-expr)) '("=" "EQL") :test #'string=)
               (= (length test-expr) 3) (eql (third test-expr) 1))
      (let ((e (second test-expr)))
        (cond
          ((equal e c-flag) 1)
          ((and z-flag (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "LOGAND")
                (= (length e) 3)
                (let ((a (second e)) (b (third e))
                      (not-z `(- 1 ,z-flag)))
                  (or (and (equal a c-flag) (equal b not-z))
                      (and (equal b c-flag) (equal a not-z)))))
           2)
          (t 0)))))

  (defun disc-subst-pc (expr pc-form)
    "Replace PC-FORM with IPC in static target expression EXPR."
    (cond
      ((equal expr pc-form) 'ipc)
      ((consp expr) (cons (disc-subst-pc (car expr) pc-form) (disc-subst-pc (cdr expr) pc-form)))
      (t expr)))

  (defun disc-unwrap-reg (expr min-w)
    "If EXPR (stripped of BSWAP and >= MIN-W WRAP) is (:REG r) or (IF (= r z) 0 (:REG r)),
     return (values r zreg); else (values nil nil)."
    (let ((e (disc-strip-wrap (disc-unswap expr) min-w)))
      (cond
        ((and (consp e) (eq (car e) :reg)) (values (second e) nil))
        ((and (consp e) (eq (car e) 'if) (= (length e) 4) (eql (third e) 0)
              (consp (second e)) (symbolp (car (second e)))
              (member (symbol-name (car (second e))) '("=" "EQL") :test #'string=)
              (= (length (second e)) 3)
              (symbolp (second (second e))) (integerp (third (second e))))
         (let ((rhs (disc-strip-wrap (disc-unswap (fourth e)) min-w)))
           (if (and (consp rhs) (eq (car rhs) :reg) (eq (second rhs) (second (second e))))
               (values (second (second e)) (third (second e)))
               (values nil nil))))
        (t (values nil nil)))))

  (defun disc-link-write-cond (raw link-reg link-name pc-form ib aw)
    "Inspect RAW writes for a write of (+ pc ib) to the ABI's link register (GPR, symbolic GPR,
     or special :RF). Returns :always, a pure runtime condition expression, or nil."
    (flet ((is-ret-addr-p (expr)
             (let ((e (disc-strip-wrap expr aw)))
               (and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "+")
                    (= (length e) 3)
                    (or (and (equal (second e) pc-form) (eql (third e) ib))
                        (and (equal (third e) pc-form) (eql (second e) ib))))))
           (combine (a b)
             (cond ((eq a :always) b)
                   ((eq b :always) a)
                   (t `(and ,a ,b)))))
      (dolist (w raw nil)
        (let* ((lhs (car w)) (rhs (cdr w))
               (dst-cond
                 (cond
                   ((and link-reg (consp lhs) (eq (car lhs) :reg) (eql (second lhs) link-reg))
                    :always)
                   ((and link-reg (consp lhs) (eq (car lhs) :reg) (symbolp (second lhs)))
                    `(= ,(second lhs) ,link-reg))
                   ((and link-name (consp lhs) (eq (car lhs) :place)
                         (consp (second lhs)) (eq (car (second lhs)) :rf)
                         (symbolp (second (second lhs)))
                         (string-equal (symbol-name (second (second lhs))) link-name))
                    :always)
                   (t nil))))
          (when dst-cond
            (cond
              ((is-ret-addr-p rhs) (return dst-cond))
              ((and (consp rhs) (eq (car rhs) 'if) (= (length rhs) 4) (is-ret-addr-p (third rhs)))
               (return (combine dst-cond (second rhs))))
              ((and (consp rhs) (eq (car rhs) 'if) (= (length rhs) 4) (is-ret-addr-p (fourth rhs)))
               (return (combine dst-cond `(not ,(second rhs)))))))))))

  (defun disc-sp-adjust (regw sp-num field-names gw)
    "If REGW contains a full-width GW adjustment of SP-NUM by a static signed step expression,
     return (values rd-expr ra-expr step-expr); else nil."
    (dolist (w regw nil)
      (let* ((rd (second (car w)))
             (raw-rhs (cdr w)))
        ;; Require full-width GW write (never a narrow 32-bit wrap on a 64-bit SP)
        (when (and (or (symbolp rd) (eql rd sp-num))
                   (not (and (consp raw-rhs) (symbolp (car raw-rhs))
                             (string= (symbol-name (car raw-rhs)) "WRAP")
                             (= (length raw-rhs) 3)
                             (integerp (second raw-rhs)) (< (second raw-rhs) gw))))
          (let ((e (disc-strip-wrap raw-rhs gw)))
            (when (and (consp e) (symbolp (car e))
                       (or (and (string= (symbol-name (car e)) "+")
                                (or (= (length e) 3) (= (length e) 4)))
                           (and (string= (symbol-name (car e)) "-")
                                (= (length e) 3))))
              (let ((op (symbol-name (car e)))
                    (b (third e))
                    (c (and (= (length e) 4) (fourth e))))
                (multiple-value-bind (ra ra-z) (disc-unwrap-reg (second e) gw)
                  (declare (ignore ra-z))
                  (when (and ra (or (symbolp ra) (eql ra sp-num)))
                    (cond
                      ((and (string= op "-") (disc-pure-target-p b field-names nil))
                       (return (values rd ra `(let ((sv (sext ,gw ,b)))
                                                (declare (type (signed-byte 64) sv))
                                                (if (= sv -9223372036854775808) 0 (- sv))))))
                      ((and (string= op "+") (or (= (length e) 3) (eql c 0))
                            (disc-pure-target-p b field-names nil))
                       (return (values rd ra `(sext ,gw ,b))))
                      ((and (string= op "+") (eql c 1)
                            (let ((bi (disc-strip-wrap b gw)))
                              (and (consp bi) (symbolp (car bi))
                                   (string= (symbol-name (car bi)) "LOGNOT") (= (length bi) 2)
                                   (disc-pure-target-p (second bi) field-names nil))))
                       (return (values rd ra `(let ((sv (sext ,gw ,(second (disc-strip-wrap b gw)))))
                                                (declare (type (signed-byte 64) sv))
                                                (if (= sv -9223372036854775808) 0 (- sv))))))))))))))))

  (defun disc-mw-saved-regs (mw gw)
    "Collect (reg . zreg) pairs stored by memory-write effects MW (unwrapping BSWAP and full-width WRAP)."
    (let ((out nil))
      (dolist (w mw (nreverse out))
        (let* ((e (cdr w))
               (val (and (consp e) (fourth e))))
          (when val
            (multiple-value-bind (r z) (disc-unwrap-reg val gw)
              (when r (push (cons r z) out))))))))

  (defun disc-always-illegal-p (raw)
    "T when RAW writes unconditionally raise :ILLEGAL (e.g. A64 UDF / permanent undefined)."
    (some (lambda (w)
            (and (consp (car w)) (eq (caar w) :effect)
                 (symbolp (second (car w)))
                 (string= (symbol-name (second (car w))) "RAISE")
                 (consp (cdr w))
                 (symbolp (cadr w))
                 (string= (symbol-name (cadr w)) "RAISE")
                 (eq (caddr w) :illegal)))
          raw))

  (defun disc-collect-rt-leaves (e)
    "Collect leaf expressions of nested runtime IFs in E."
    (if (and (consp e) (eq (car e) 'if) (= (length e) 4))
        (append (disc-collect-rt-leaves (third e))
                (disc-collect-rt-leaves (fourth e)))
        (list e)))

  (defun disc-classify-npc-leaf (e lcond fnames pc-form npc-form aw gw c-flag z-flag)
    "Classify one post-static-split NPC expression E into a runtime classification form."
    (flet ((call-or-branch (call-k br-k)
             (cond ((eq lcond :always) call-k)
                   ((and lcond (disc-pure-target-p lcond fnames nil))
                    `(if ,lcond ,call-k ,br-k))
                   (t br-k))))
      (cond
        ;; Pure fall-through (no branch taken under this static predicate)
        ((equal e npc-form) '+disc-kind-other+)
        ;; Unconditional static target (direct call or branch)
        ((disc-pure-target-p e fnames pc-form)
         (let ((texpr (disc-subst-pc (disc-strip-wrap e aw) pc-form)))
           `(progn
              (setq tgt (wrap ,aw ,texpr))
              ,(call-or-branch '+disc-kind-call+ '+disc-kind-branch+))))
        ;; Runtime conditional (possibly nested IFs, e.g. PPC bc bo=0 testing CTR and CR)
        ((and (consp e) (eq (car e) 'if) (= (length e) 4))
         (let* ((leaves (disc-collect-rt-leaves e))
                (has-fall (some (lambda (x) (equal x npc-form)) leaves))
                (non-fall (remove-duplicates
                           (remove-if (lambda (x) (equal x npc-form)) leaves)
                           :test #'equal)))
           (cond
             ((null non-fall) '+disc-kind-other+)
             ((and has-fall (= (length non-fall) 1)
                   (disc-pure-target-p (first non-fall) fnames pc-form))
              (let* ((texpr (disc-subst-pc (disc-strip-wrap (first non-fall) aw) pc-form))
                     (bk (if (equal (fourth e) npc-form)
                             (disc-cond-bound-kind (second e) c-flag z-flag)
                             0)))
                `(progn
                   (setq tgt (wrap ,aw ,texpr))
                   ,@(when (and bk (/= bk 0)) `((setq cbnd ,bk)))
                   ,(call-or-branch '+disc-kind-cond-call+ '+disc-kind-cond-br+))))
             ;; Conditional indirect transfer/return (or multi-arm conditional): falls through!
             (has-fall '+disc-kind-other+)
             ;; Runtime choice between non-fallthrough targets
             (t (call-or-branch '+disc-kind-icall+ '+disc-kind-ret+)))))
        ;; Unconditional indirect control transfer (RET / BR / BLR / BLR-uncond)
        (t
         (multiple-value-bind (br-r br-z) (disc-unwrap-reg e gw)
           (declare (ignore br-z))
           (if br-r
               `(progn
                  (setq brr ,br-r)
                  ,(call-or-branch '+disc-kind-icall+ '+disc-kind-ret+))
               (call-or-branch '+disc-kind-icall+ '+disc-kind-ret+)))))))

  (defun disc-classify-npc-tree (e lcond fnames pc-form npc-form aw gw c-flag z-flag)
    "Emit nested runtime IF tree over isel::static-split NPC expression E."
    (if (and (consp e) (eq (car e) 'if) (= (length e) 4)
             (isel::static-p (second e)))
        `(if ,(disc-dequote-ints (second e))
             ,(disc-classify-npc-tree (third e) lcond fnames pc-form npc-form aw gw c-flag z-flag)
             ,(disc-classify-npc-tree (fourth e) lcond fnames pc-form npc-form aw gw c-flag z-flag))
        (disc-classify-npc-leaf e lcond fnames pc-form npc-form aw gw c-flag z-flag)))

  (defun disc-isa-gpr-width (isa)
    (let* ((st (core:isa-state (core:find-isa isa)))
           (gpr (find :gpr (core:find-regs st nil) :key #'core::rf-role))
           (w (and gpr (or (and (fboundp 'core::rf-static-bits) (core::rf-static-bits isa gpr))
                           (and (fboundp 'core::static-value) (ignore-errors (core::static-value (core::rf-width gpr) nil)))
                           (core::rf-width gpr)))))
      (if (integerp w) w 64)))

  (defun disc-isa-gpr-count (isa)
    (let* ((st (core:isa-state (core:find-isa isa)))
           (gpr (find :gpr (core:find-regs st nil) :key #'core::rf-role))
           (c (and gpr (core::rf-count gpr))))
      (if (and (integerp c) (>= c 1) (<= c 128)) c 32)))

  (defun disc-compile-isa-cases (isa abi-name c-flag z-flag)
    "Derive compile-time CASE clauses classifying every instruction of ISA using DEFINSN + DEFABI."
    (let* ((ctrl (core:find-control isa nil))
           (pc-form (getf ctrl :pc))
           (npc-form (getf ctrl :npc))
           (ib (or (and (integerp (getf ctrl :insn-bytes)) (getf ctrl :insn-bytes))
                   (isel::guest-insn-bytes isa) 4))
           (gw (disc-isa-gpr-width isa))
           (aw (or (and (integerp (getf ctrl :addr-width)) (getf ctrl :addr-width)) gw))
           (sp-num (disc-abi-reg-opt abi-name (core:abi abi-name :sp)))
           (grows-down (eq (core:abi abi-name :grows) :down))
           (fp-num (disc-abi-reg-opt abi-name (core:abi abi-name :fp)))
           (link-name (core:abi abi-name :link))
           (link-num (disc-abi-reg-opt abi-name link-name))
           (csave (remove-duplicates
                   (remove nil (append (list sp-num fp-num link-num)
                                       (core::abi-callee-saved-numbers abi-name)))))
           (cases nil))
      (dolist (insn (core:isa-insn-list isa))
        (let* ((isel::*pure-fns* (isel::guest-readers isa))
               (isel::*field-widths* (isel::guest-field-widths isa insn))
               (isel::*static-split-depth* 16)
               (raw (ignore-errors (isel::guest-writes insn nil))))
          (when raw
            (let* ((fields (core:insn-fields insn))
                   (fnames (mapcar #'first fields))
                   (fbinds (loop for (f pos w) in fields
                                 collect `(,f (ldb (byte ,w ,pos) insn))))
                   (npc (find (list :place npc-form) raw :key #'car :test #'equal))
                   (regw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :reg))) raw))
                   (mw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                                       (disc-mem-write-op-p (second (car x)))))
                                      raw))
                   (form nil))
              (cond
                ;; 0. Unconditional illegal / trap instruction (e.g. A64 UDF)
                ((and (null npc) (null regw) (null mw) (disc-always-illegal-p raw))
                 (setq form '+disc-kind-invalid+))
                ;; 1. Control-flow instruction (writes NPC): split static field predicates via static-split
                (npc
                 (let* ((lcond (disc-link-write-cond raw link-num link-name pc-form ib aw))
                        (split (or (ignore-errors (isel::static-split (cdr npc))) (cdr npc)))
                        (body (disc-classify-npc-tree split lcond fnames pc-form npc-form aw gw c-flag z-flag)))
                   (setq form
                         (if (and (symbolp body) (eq body '+disc-kind-other+))
                             nil
                             `(let ,fbinds
                                (declare (ignorable ,@fnames))
                                ,body)))))
                ;; 2. DEFABI prologue / SP-adjust instruction (no NPC write)
                (sp-num
                 (multiple-value-bind (sp-rd sp-ra step-expr) (disc-sp-adjust regw sp-num fnames gw)
                   (when sp-rd
                     (let* ((saved (disc-mw-saved-regs mw gw))
                            (dir-test (if grows-down '(< step 0) '(> step 0)))
                            (rd-ok (if (integerp sp-rd) (= sp-rd sp-num) `(= ,sp-rd ,sp-num)))
                            (ra-ok (cond ((equal sp-ra sp-rd) t)
                                         ((integerp sp-ra) (= sp-ra sp-num))
                                         (t `(= ,sp-ra ,sp-num))))
                            (sp-test (cond ((or (null rd-ok) (null ra-ok)) nil)
                                           ((eq rd-ok t) ra-ok)
                                           ((eq ra-ok t) rd-ok)
                                           (t `(and ,rd-ok ,ra-ok))))
                            ;; Exclude guarded zero registers (e.g. A64 XZR=31 in STP XZR, XZR, [SP, #-32]!)
                            (save-clauses
                              (loop for (sr . sz) in saved
                                    for cands = (if sz (remove sz csave) csave)
                                    when cands
                                      collect (if (integerp sr)
                                                  (if (member sr cands) t nil)
                                                  `(or ,@(mapcar (lambda (c) `(= ,sr ,c)) cands)))))
                            (save-clauses (remove nil save-clauses))
                            (save-test (when save-clauses `(or ,@save-clauses))))
                       (unless (null sp-test)
                         (setq form
                               `(let ,fbinds
                                  (declare (ignorable ,@fnames))
                                  (let ((step ,step-expr))
                                    (declare (type (signed-byte 64) step))
                                    (if (and ,sp-test ,dir-test)
                                        ,(if save-test
                                             `(if ,save-test +disc-kind-prologue+ +disc-kind-sp-sub+)
                                             '+disc-kind-sp-sub+)
                                        +disc-kind-other+))))))))))
              (when form
                (push `(,(core:insn-index insn) ,form) cases))))))
      (sort cases #'< :key #'car)))

  (defun disc-compile-df-cases (isa c-flag aw little-p ngprs
                                fn-kill fn-set-const fn-set-load fn-set-rel fn-copy
                                fn-readable-p fn-read-mem s-vkind s-vval
                                s-cmp-valid s-cmp-reg s-cmp-imm)
    "Derive compile-time CASE clauses for intra-block abstract dataflow (PC-relative constants,
     constant-pool loads, indexed jump-table loads, base+offset adds, and compare bounds) from DEFINSN."
    (let* ((ctrl (core:find-control isa nil))
           (pc-form (getf ctrl :pc))
           (npc-form (getf ctrl :npc))
           (cases nil))
      (dolist (insn (core:isa-insn-list isa))
        (let* ((isel::*pure-fns* (isel::guest-readers isa))
               (isel::*field-widths* (isel::guest-field-widths isa insn))
               (isel::*static-split-depth* 16)
               (raw (ignore-errors (isel::guest-writes insn nil))))
          (when raw
            (let* ((npc (find (list :place npc-form) raw :key #'car :test #'equal)))
              (unless npc
                (let* ((fields (core:insn-fields insn))
                       (fnames (mapcar #'first fields))
                       (fbinds (loop for (f pos w) in fields
                                     collect `(,f (ldb (byte ,w ,pos) insn))))
                       (regw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :reg))) raw))
                       (writes-c (and c-flag
                                      (some (lambda (w) (and (consp (car w)) (eq (caar w) :place)
                                                             (equal (second (car w)) c-flag)))
                                            raw)))
                       (cmp-form nil)
                       (reg-form nil))
                  ;; 1. Compare-immediate flag tracking (or flag kill)
                  (when writes-c
                    (multiple-value-bind (crn cimm cf zf) (disc-analyze-cmp-imm raw fnames)
                      (declare (ignore cf zf))
                      (if crn
                          (setq cmp-form `(setq ,s-cmp-valid 1 ,s-cmp-reg ,crn ,s-cmp-imm (wrap 64 ,cimm)))
                          (setq cmp-form `(setq ,s-cmp-valid 0)))))
                  ;; 2. GPR dataflow transfer
                  (cond
                    ((null regw) nil)
                    ((= (length regw) 1)
                     (let* ((w (first regw))
                            (rd (second (car w)))
                            (rhs (cdr w)))
                       (multiple-value-bind (inner guards) (disc-strip-dest-guards rhs rd fnames)
                         (let ((body nil))
                           ;; 2a. Memory load (literal, base+imm, or indexed table load)
                           (multiple-value-bind (mbits msgn maddr) (disc-extract-mem-read inner aw little-p)
                             (when mbits
                               (let ((mbytes (floor mbits 8))
                                     (mregs (disc-collect-regs maddr)))
                                 (cond
                                   ((and (null mregs) (disc-pure-target-p maddr fnames pc-form))
                                    (let ((aexpr (disc-subst-reg-expr maddr nil pc-form)))
                                      (setq body
                                            `(let ((ma (wrap ,aw ,aexpr)))
                                               (declare (type u64 ma))
                                               (if (,fn-readable-p ma ,mbytes text-lo text-hi)
                                                   (let ((mv (,fn-read-mem ma ,mbytes)))
                                                     (declare (type u64 mv))
                                                     (,fn-set-const ,rd ,(if msgn `(wrap ,aw (sext ,mbits mv)) 'mv)))
                                                   (,fn-kill ,rd))))))
                                   ((and (= (length mregs) 1) (disc-pure-expr-p maddr fnames pc-form))
                                    (let* ((ra (first mregs))
                                           (aexpr (disc-subst-reg-expr maddr (list (cons ra 'rv)) pc-form)))
                                      (setq body
                                            `(if (and (< ,ra ,ngprs) (= (aref ,s-vkind ,ra) +disc-val-const+))
                                                 (let* ((rv (aref ,s-vval ,ra))
                                                        (ma (wrap ,aw ,aexpr)))
                                                   (declare (type u64 rv ma))
                                                   (if (,fn-readable-p ma ,mbytes text-lo text-hi)
                                                       (let ((mv (,fn-read-mem ma ,mbytes)))
                                                         (declare (type u64 mv))
                                                         (,fn-set-const ,rd ,(if msgn `(wrap ,aw (sext ,mbits mv)) 'mv)))
                                                       (,fn-kill ,rd)))
                                                 (,fn-kill ,rd)))))
                                   ((= (length mregs) 2)
                                    (multiple-value-bind (r1 z1 r2 z2 sh eb es cnd) (disc-analyze-sum2 maddr fnames aw)
                                      (declare (ignore eb es))
                                      (when (and r1 r2)
                                        (let ((r1-ok (if z1 `(and (< ,r1 ,ngprs) (/= ,r1 ,z1)) `(< ,r1 ,ngprs)))
                                              (r2-ok (if z2 `(and (< ,r2 ,ngprs) (/= ,r2 ,z2)) `(< ,r2 ,ngprs))))
                                          (setq body
                                                `(if (and ,(if (eq cnd t) t cnd) ,r1-ok ,r2-ok)
                                                     (let ((shv (wrap 64 ,sh)))
                                                       (declare (type u64 shv))
                                                       (if (<= shv 3)
                                                           (let ((strv (the u8 (ash 1 shv))))
                                                             (declare (type u8 strv))
                                                             (cond
                                                               ((and (= (aref ,s-vkind ,r1) +disc-val-const+)
                                                                     (>= strv ,mbytes)
                                                                     (= (logand strv ,(1- mbytes)) 0))
                                                                (,fn-set-load ,rd (aref ,s-vval ,r1)
                                                                              ,mbytes strv ,(if msgn 1 0) ,r2))
                                                               ((and (= shv 0)
                                                                     (= (aref ,s-vkind ,r2) +disc-val-const+)
                                                                     (>= strv ,mbytes)
                                                                     (= (logand strv ,(1- mbytes)) 0))
                                                                (,fn-set-load ,rd (aref ,s-vval ,r2)
                                                                              ,mbytes strv ,(if msgn 1 0) ,r1))
                                                               (t (,fn-kill ,rd))))
                                                           (,fn-kill ,rd)))
                                                     (,fn-kill ,rd)))))))))))
                           ;; 2b. Pure 0-reg constant producer (ADR, ADRP, MOVZ, ...)
                           (when (and (null body) (disc-pure-target-p inner fnames pc-form))
                             (let ((vexpr (disc-subst-reg-expr inner nil pc-form)))
                               (setq body `(,fn-set-const ,rd (wrap ,aw ,vexpr)))))
                           ;; 2c. Pure 1-reg constant folder (ADD imm, SUB imm, MOVK, ...)
                           (when (and (null body) (disc-pure-expr-p inner fnames pc-form))
                             (let ((iregs (disc-collect-regs inner)))
                               (when (= (length iregs) 1)
                                 (let* ((ra (first iregs))
                                        (vexpr (disc-subst-reg-expr inner (list (cons ra 'rv)) pc-form)))
                                   (setq body
                                         `(if (and (< ,ra ,ngprs) (= (aref ,s-vkind ,ra) +disc-val-const+))
                                              (let ((rv (aref ,s-vval ,ra)))
                                                (declare (type u64 rv))
                                                (,fn-set-const ,rd (wrap ,aw ,vexpr)))
                                              (,fn-kill ,rd)))))))
                           ;; 2d. Pure 2-reg base + shifted/extended table offset (ADD shift/ext)
                           (when (null body)
                             (multiple-value-bind (r1 z1 r2 z2 sh eb es cnd) (disc-analyze-sum2 inner fnames aw)
                               (when (and r1 r2)
                                 (let ((k1-e (if z1 `(if (= ,r1 ,z1) +disc-val-const+ (if (< ,r1 ,ngprs) (aref ,s-vkind ,r1) +disc-val-unk+))
                                                 `(if (< ,r1 ,ngprs) (aref ,s-vkind ,r1) +disc-val-unk+)))
                                       (v1-e (if z1 `(if (= ,r1 ,z1) 0 (if (< ,r1 ,ngprs) (aref ,s-vval ,r1) 0))
                                                 `(if (< ,r1 ,ngprs) (aref ,s-vval ,r1) 0)))
                                       (k2-e (if z2 `(if (= ,r2 ,z2) +disc-val-const+ (if (< ,r2 ,ngprs) (aref ,s-vkind ,r2) +disc-val-unk+))
                                                 `(if (< ,r2 ,ngprs) (aref ,s-vkind ,r2) +disc-val-unk+)))
                                       (v2-e (if z2 `(if (= ,r2 ,z2) 0 (if (< ,r2 ,ngprs) (aref ,s-vval ,r2) 0))
                                                 `(if (< ,r2 ,ngprs) (aref ,s-vval ,r2) 0)))
                                       (eb-e (if (integerp eb) eb `(the u8 ,eb)))
                                       (es-e (cond ((eq es t) 1) ((null es) 0) (t `(if ,es 1 0)))))
                                   (setq body
                                         `(if ,(if (eq cnd t) t cnd)
                                              (let ((k1 ,k1-e) (v1 ,v1-e) (k2 ,k2-e) (v2 ,v2-e)
                                                    (shv (wrap 64 ,sh)) (ebv ,eb-e) (esv ,es-e))
                                                (declare (type u8 k1 k2 ebv esv) (type u64 v1 v2 shv))
                                                (cond
                                                  ((and (= k1 +disc-val-const+) (= k2 +disc-val-load+) (<= shv 3))
                                                   (,fn-set-rel ,rd v1 ,r2 ebv esv (the u8 shv)))
                                                  ((and (= k2 +disc-val-const+) (= k1 +disc-val-load+) (= shv 0) (= esv 0) (= ebv ,aw))
                                                   (,fn-set-rel ,rd v2 ,r1 ,aw 0 0))
                                                  ((and (= k1 +disc-val-const+) (= k2 +disc-val-const+) (= esv 0) (= ebv ,aw) (<= shv 3))
                                                   (,fn-set-const ,rd (wrap ,aw (+ v1 (ash v2 shv)))))
                                                  (t (,fn-kill ,rd))))
                                              (,fn-kill ,rd)))))))
                           ;; 2e. Pure 2-reg bitwise-OR move (MOV rd, rm via ORR rd, XZR, rm)
                           (when (null body)
                             (multiple-value-bind (r1 z1 r2 z2 sh cnd) (disc-analyze-copy2 inner fnames aw)
                               (when (and r1 z1 r2)
                                 (setq body
                                       `(if (and ,(if (eq cnd t) t cnd) (= ,r1 ,z1) (= ,sh 0)
                                                 ,(if z2 `(and (< ,r2 ,ngprs) (/= ,r2 ,z2)) `(< ,r2 ,ngprs)))
                                            (,fn-copy ,rd ,r2)
                                            (,fn-kill ,rd))))))
                           ;; 2f. Unmodeled single-GPR write -> conservatively kill RD
                           (unless body
                             (setq body `(,fn-kill ,rd)))
                           (setq reg-form (if guards `(when (and ,@guards) ,body) body))))))
                    ;; 2g. Multi-GPR write (LDP, pre/post-indexed writeback, etc.) -> kill all written GPRs
                    (t
                     (let ((kills (loop for w in regw
                                        for rd = (second (car w))
                                        collect `(,fn-kill ,rd))))
                       (setq reg-form `(progn ,@kills)))))
                  (when (or reg-form cmp-form)
                    ;; Run cmp-form AFTER reg-form only if reg-form does not clobber cmp-reg;
                    ;; simpler: run reg-form first, then cmp-form (with guard if rd == crn).
                    (let ((full (cond
                                  ((and reg-form cmp-form)
                                   (multiple-value-bind (crn cimm cf zf) (disc-analyze-cmp-imm raw fnames)
                                     (declare (ignore cimm cf zf))
                                     (if (and crn (= (length regw) 1))
                                         (let ((rd (second (car (first regw)))))
                                           `(progn ,reg-form
                                                   ,(if (and (symbolp rd) (symbolp crn))
                                                        `(if (= ,rd ,crn) (setq ,s-cmp-valid 0) ,cmp-form)
                                                        cmp-form)))
                                         `(progn ,reg-form ,cmp-form))))
                                  (reg-form reg-form)
                                  (t cmp-form))))
                      (push `(,(core:insn-index insn)
                              (let ,fbinds
                                (declare (ignorable ,@fnames))
                                ,full
                                nil))
                            cases)))))))))
      (sort cases #'< :key #'car))))

(defmacro define-rec-discover (prefix &key isa abi decode fetch lookup (max-funcs 4096) (max-blocks 16384))
  "Generate a zero-allocation, bounded, ISA-agnostic AOT function & CFG discovery engine for ISA and ABI:
   PREFIX-BEGIN, PREFIX-SEED, PREFIX-RTTI-SEED, PREFIX-ADD-RODATA, PREFIX-RUN, PREFIX-HAS-FUNC-P,
   PREFIX-VISITED-P, PREFIX-SATURATED-P, PREFIX-NJTBL-TARGETS, and PREFIX-CLASSIFY (all pure scalar CTIL C99-safe).
   When LOOKUP is provided, also generate PREFIX-PRETRANSLATE with 50% code-cache headroom caps."
  (unless (and (integerp max-funcs) (>= max-funcs 1))
    (error "define-rec-discover: :max-funcs must be a positive integer (got ~S)" max-funcs))
  (unless (and (integerp max-blocks) (>= max-blocks 1))
    (error "define-rec-discover: :max-blocks must be a positive integer (got ~S)" max-blocks))
  (let* ((ctrl (or (core:find-control isa nil)
                   (error "define-rec-discover: ISA ~A has no DEFCONTROL" isa)))
         (delay (or (and (integerp (getf ctrl :delay)) (getf ctrl :delay)) 0))
         (ib-raw (or (getf ctrl :insn-bytes) (isel::guest-insn-bytes isa)))
         (gw (disc-isa-gpr-width isa))
         (ngprs (disc-isa-gpr-count isa))
         (aw (or (and (integerp (getf ctrl :addr-width)) (getf ctrl :addr-width)) gw))
         (ptr-bytes (floor aw 8))
         (little-p (not (eq (core:isa-endian (core:find-isa isa)) :big))))
    (when (/= delay 0)
      (error "define-rec-discover: ISA ~A has :delay ~D; delay-slot ISAs are not yet supported" isa delay))
    (when (or (not (integerp ib-raw)) (< ib-raw 1) (> ib-raw 8) (/= (logand ib-raw (1- ib-raw)) 0))
      (error "define-rec-discover: ISA ~A has unsupported :insn-bytes ~S (require power-of-two 1..8)" isa ib-raw))
    (when (> aw 64)
      (error "define-rec-discover: ISA ~A has :addr-width ~D > 64" isa aw))
    (multiple-value-bind (c-flag z-flag) (disc-find-cmp-flags isa)
      (let* ((ib ib-raw)
             (align-mask (- ib 1))
             (wt (if (= ib 8) 'u64 'u32))
             (fn-ht-sz (let ((p 16)) (loop while (< p (* 2 max-funcs)) do (setq p (* p 2))) p))
             (vis-ht-sz (let ((p 16)) (loop while (< p (* 2 max-blocks)) do (setq p (* p 2))) p))
             (cases (disc-compile-isa-cases isa abi c-flag z-flag))
             (s-funcs (disc-sym prefix "FUNCS"))
             (s-fsrc (disc-sym prefix "FUNC-SRC"))
             (s-nfuncs (disc-sym prefix "NFUNCS"))
             (s-counts (disc-sym prefix "COUNTS"))
             (s-fn-ht (disc-sym prefix "FN-HT"))
             (s-vis-ht (disc-sym prefix "VIS-HT"))
             (s-nvis (disc-sym prefix "NVIS"))
             (s-work (disc-sym prefix "WORK"))
             (s-work-done (disc-sym prefix "WORK-DONE"))
             (s-whead (disc-sym prefix "WHEAD"))
             (s-wtail (disc-sym prefix "WTAIL"))
             (s-tgt (disc-sym prefix "LAST-TGT"))
             (s-br-reg (disc-sym prefix "LAST-BR-REG"))
             (s-cond-bnd (disc-sym prefix "LAST-COND-BND"))
             (s-sat (disc-sym prefix "SATURATED"))
             (s-njtbl (disc-sym prefix "NJTBL"))
             (s-ro-lo (disc-sym prefix "RO-LO"))
             (s-ro-hi (disc-sym prefix "RO-HI"))
             (s-nro (disc-sym prefix "NRO"))
             (s-vkind (disc-sym prefix "VKIND"))
             (s-vval (disc-sym prefix "VVAL"))
             (s-vtbase (disc-sym prefix "VTBASE"))
             (s-vtelem (disc-sym prefix "VTELEM"))
             (s-vtstr (disc-sym prefix "VTSTR"))
             (s-vtsign (disc-sym prefix "VTSIGN"))
             (s-vtidx (disc-sym prefix "VTIDX"))
             (s-vtsh (disc-sym prefix "VTSH"))
             (s-vextb (disc-sym prefix "VEXTB"))
             (s-vexts (disc-sym prefix "VEXTS"))
             (s-cmp-valid (disc-sym prefix "CMP-VALID"))
             (s-cmp-reg (disc-sym prefix "CMP-REG"))
             (s-cmp-imm (disc-sym prefix "CMP-IMM"))
             (s-bnd-valid (disc-sym prefix "BND-VALID"))
             (s-bnd-reg (disc-sym prefix "BND-REG"))
             (s-bnd-max (disc-sym prefix "BND-MAX"))
             (s-cid0 (disc-sym prefix "CID0"))
             (s-cid1 (disc-sym prefix "CID1"))
             (s-cid2 (disc-sym prefix "CID2"))
             (s-cid3 (disc-sym prefix "CID3"))
             (s-cid-valid (disc-sym prefix "CID-VALID"))
             (fn-classify (disc-sym prefix "CLASSIFY"))
             (fn-begin (disc-sym prefix "BEGIN"))
             (fn-add-rodata (disc-sym prefix "ADD-RODATA"))
             (fn-readable-p (disc-sym prefix "READABLE-P"))
             (fn-read-byte (disc-sym prefix "READ-BYTE"))
             (fn-read-mem (disc-sym prefix "READ-MEM"))
             (fn-reset-df (disc-sym prefix "RESET-DF"))
             (fn-kill (disc-sym prefix "DF-KILL"))
             (fn-set-const (disc-sym prefix "DF-SET-CONST"))
             (fn-set-load (disc-sym prefix "DF-SET-LOAD"))
             (fn-set-rel (disc-sym prefix "DF-SET-REL"))
             (fn-copy (disc-sym prefix "DF-COPY"))
             (fn-step-df (disc-sym prefix "STEP-DF"))
             (fn-resolve-ind (disc-sym prefix "RESOLVE-INDIRECT"))
             (fn-njtbl (disc-sym prefix "NJTBL-TARGETS"))
             (fn-set-cid (disc-sym prefix "SET-CONTENT-ID"))
             (fn-valid-p (disc-sym prefix "VALID-P"))
             (fn-has-func (disc-sym prefix "HAS-FUNC-P"))
             (fn-add-func (disc-sym prefix "ADD-FUNC"))
             (fn-vis-p (disc-sym prefix "VISITED-P"))
             (fn-mark-vis (disc-sym prefix "MARK-VISITED"))
             (fn-push-work (disc-sym prefix "PUSH-WORK"))
             (fn-drain-cfg (disc-sym prefix "DRAIN-CFG"))
             (fn-seed (disc-sym prefix "SEED"))
             (fn-rtti-seed (disc-sym prefix "RTTI-SEED"))
             (fn-run (disc-sym prefix "RUN"))
             (fn-pretrans (disc-sym prefix "PRETRANSLATE"))
             (fn-nblocks (disc-sym prefix "NBLOCKS"))
             (fn-block (disc-sym prefix "BLOCK"))
             (fn-sat-p (disc-sym prefix "SATURATED-P"))
             (df-cases (disc-compile-df-cases isa c-flag aw little-p ngprs
                                              fn-kill fn-set-const fn-set-load fn-set-rel fn-copy
                                              fn-readable-p fn-read-mem s-vkind s-vval
                                              s-cmp-valid s-cmp-reg s-cmp-imm)))
        `(progn
           (declaim (type (simple-array u64 (,max-funcs)) ,s-funcs)
                    (type (simple-array u8 (,max-funcs)) ,s-fsrc)
                    (type (simple-array u64 (,fn-ht-sz)) ,s-fn-ht)
                    (type (simple-array u64 (,vis-ht-sz)) ,s-vis-ht)
                    (type (simple-array u64 (,max-blocks)) ,s-work)
                    (type (simple-array u8 (,max-blocks)) ,s-work-done)
                    (type (simple-array u32 (5)) ,s-counts)
                    (type (simple-array u64 (,+disc-ro-max+)) ,s-ro-lo ,s-ro-hi)
                    (type (simple-array u8 (,ngprs)) ,s-vkind ,s-vtelem ,s-vtstr ,s-vtsign ,s-vtidx ,s-vtsh ,s-vextb ,s-vexts)
                    (type (simple-array u64 (,ngprs)) ,s-vval ,s-vtbase)
                    (type u32 ,s-nfuncs ,s-nvis ,s-whead ,s-wtail ,s-njtbl)
                    (type u64 ,s-tgt ,s-cmp-imm ,s-bnd-max ,s-cid0 ,s-cid1 ,s-cid2 ,s-cid3)
                    (type u8 ,s-sat ,s-cid-valid ,s-br-reg ,s-cond-bnd ,s-nro
                          ,s-cmp-valid ,s-cmp-reg ,s-bnd-valid ,s-bnd-reg))
           (defparameter ,s-funcs (make-array ,max-funcs :element-type '(unsigned-byte 64) :initial-element 0))
           (defparameter ,s-fsrc (make-array ,max-funcs :element-type '(unsigned-byte 8) :initial-element 0))
           (defparameter ,s-fn-ht (make-array ,fn-ht-sz :element-type '(unsigned-byte 64) :initial-element 0))
           (defparameter ,s-vis-ht (make-array ,vis-ht-sz :element-type '(unsigned-byte 64) :initial-element 0))
           (defparameter ,s-work (make-array ,max-blocks :element-type '(unsigned-byte 64) :initial-element 0))
           (defparameter ,s-work-done (make-array ,max-blocks :element-type '(unsigned-byte 8) :initial-element 0))
           (defparameter ,s-counts (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0))
           (defparameter ,s-ro-lo (make-array ,+disc-ro-max+ :element-type '(unsigned-byte 64) :initial-element 0))
           (defparameter ,s-ro-hi (make-array ,+disc-ro-max+ :element-type '(unsigned-byte 64) :initial-element 0))
           (defparameter ,s-vkind (make-array ,ngprs :element-type '(unsigned-byte 8) :initial-element 0))
           (defparameter ,s-vval (make-array ,ngprs :element-type '(unsigned-byte 64) :initial-element 0))
           (defparameter ,s-vtbase (make-array ,ngprs :element-type '(unsigned-byte 64) :initial-element 0))
           (defparameter ,s-vtelem (make-array ,ngprs :element-type '(unsigned-byte 8) :initial-element 0))
           (defparameter ,s-vtstr (make-array ,ngprs :element-type '(unsigned-byte 8) :initial-element 0))
           (defparameter ,s-vtsign (make-array ,ngprs :element-type '(unsigned-byte 8) :initial-element 0))
           (defparameter ,s-vtidx (make-array ,ngprs :element-type '(unsigned-byte 8) :initial-element 0))
           (defparameter ,s-vtsh (make-array ,ngprs :element-type '(unsigned-byte 8) :initial-element 0))
           (defparameter ,s-vextb (make-array ,ngprs :element-type '(unsigned-byte 8) :initial-element ,aw))
           (defparameter ,s-vexts (make-array ,ngprs :element-type '(unsigned-byte 8) :initial-element 0))
           (defparameter ,s-nfuncs 0)
           (defparameter ,s-nvis 0)
           (defparameter ,s-whead 0)
           (defparameter ,s-wtail 0)
           (defparameter ,s-tgt 0)
           (defparameter ,s-br-reg 255)
           (defparameter ,s-cond-bnd 0)
           (defparameter ,s-sat 0)
           (defparameter ,s-njtbl 0)
           (defparameter ,s-nro 0)
           (defparameter ,s-cmp-valid 0)
           (defparameter ,s-cmp-reg 0)
           (defparameter ,s-cmp-imm 0)
           (defparameter ,s-bnd-valid 0)
           (defparameter ,s-bnd-reg 0)
           (defparameter ,s-bnd-max 0)
           (defparameter ,s-cid0 0)
           (defparameter ,s-cid1 0)
           (defparameter ,s-cid2 0)
           (defparameter ,s-cid3 0)
           (defparameter ,s-cid-valid 0)

           (defun ,fn-classify (insn ipc)
             "Declaratively classify one guest word INSN at IPC -> +disc-kind-*+ (sets LAST-TGT, LAST-BR-REG, LAST-COND-BND)."
             (declare (type ,wt insn) (type u64 ipc) (ignorable ipc))
             (let ((tgt 0)
                   (brr 255)
                   (cbnd 0)
                   (ix (,decode insn)))
               (declare (type u64 tgt) (type u8 brr cbnd) (type (signed-byte 32) ix))
               (when (< ix 0)
                 (setq ,s-tgt 0 ,s-br-reg 255 ,s-cond-bnd 0)
                 (return-from ,fn-classify +disc-kind-invalid+))
               (let ((kind (case ix
                             ,@cases
                             (t +disc-kind-other+))))
                 (declare (type u8 kind))
                 (setq ,s-tgt tgt ,s-br-reg brr ,s-cond-bnd cbnd)
                 kind)))

           (defun ,fn-begin ()
             "Reset all discovery tables, read-only ranges, and counters before feeding seeds."
             (setq ,s-nfuncs 0 ,s-nvis 0 ,s-whead 0 ,s-wtail 0 ,s-tgt 0 ,s-br-reg 255 ,s-cond-bnd 0
                   ,s-sat 0 ,s-njtbl 0 ,s-nro 0
                   ,s-cmp-valid 0 ,s-cmp-reg 0 ,s-cmp-imm 0
                   ,s-bnd-valid 0 ,s-bnd-reg 0 ,s-bnd-max 0
                   ,s-cid0 0 ,s-cid1 0 ,s-cid2 0 ,s-cid3 0 ,s-cid-valid 0)
             (dotimes (i 5) (setf (aref ,s-counts i) 0))
             (dotimes (i ,fn-ht-sz) (setf (aref ,s-fn-ht i) 0))
             (dotimes (i ,vis-ht-sz) (setf (aref ,s-vis-ht i) 0))
             nil)

           (defun ,fn-add-rodata (ro-lo ro-hi)
             "Declare an immutable read-only segment [RO-LO, RO-HI) for jump-table / constant-pool reads."
             (declare (type u64 ro-lo ro-hi))
             (when (and (< ro-lo ro-hi) (< ,s-nro ,+disc-ro-max+))
               (setf (aref ,s-ro-lo ,s-nro) ro-lo
                     (aref ,s-ro-hi ,s-nro) ro-hi)
               (setq ,s-nro (+ ,s-nro 1)))
             nil)

           (defun ,fn-njtbl ()
             "Number of static jump-table and constant-pool code targets discovered."
             ,s-njtbl)

           (defun ,fn-readable-p (addr nbytes text-lo text-hi)
             "True iff the aligned fetch word span [align_down(ADDR, IB), align_up(ADDR + NBYTES, IB))
              lies completely within [TEXT-LO, TEXT-HI) or a declared immutable RO segment."
             (declare (type u64 addr text-lo text-hi) (type u8 nbytes))
             (when (= nbytes 0) (return-from ,fn-readable-p nil))
             (let* ((nb (the u64 nbytes))
                    (end (wrap 64 (+ addr nb))))
               (declare (type u64 nb end))
               (when (<= end addr) (return-from ,fn-readable-p nil))
               (let* ((lo (logand addr (lognot ,align-mask)))
                      (hi-raw (wrap 64 (+ end ,align-mask)))
                      (hi (logand hi-raw (lognot ,align-mask))))
                 (declare (type u64 lo hi-raw hi))
                 (when (or (< hi-raw end) (< hi end) (<= hi lo))
                   (return-from ,fn-readable-p nil))
                 (when (and (< text-lo text-hi) (>= lo text-lo) (<= hi text-hi))
                   (return-from ,fn-readable-p t))
                 (dotimes (i ,s-nro nil)
                   (let ((rlo (aref ,s-ro-lo i))
                         (rhi (aref ,s-ro-hi i)))
                     (declare (type u64 rlo rhi))
                     (when (and (< rlo rhi) (>= lo rlo) (<= hi rhi))
                       (return t)))))))

           (defun ,fn-read-byte (addr)
             "Read one byte at ADDR via FETCH using the guest ISA's endianness."
             (declare (type u64 addr))
             ,(if (= ib 1)
                  `(ldb (byte 8 0) (,fetch addr))
                  `(let* ((a0 (logand addr (lognot ,align-mask)))
                          (boff (logand addr ,align-mask))
                          (w (the u64 (,fetch a0)))
                          (sh ,(if little-p `(ash boff 3) `(ash (- ,align-mask boff) 3))))
                     (declare (type u64 a0 boff w sh))
                     (ldb (byte 8 sh) w))))

           (defun ,fn-read-mem (addr nbytes)
             "Read NBYTES (1, 2, 4, or 8) at ADDR in the guest ISA's endianness."
             (declare (type u64 addr) (type u8 nbytes))
             ,(if (= ib 4)
                  `(cond
                     ((and (= nbytes 4) (= (logand addr 3) 0))
                      (the u64 (,fetch addr)))
                     ((and (= nbytes 8) (= (logand addr 3) 0))
                      (let ((w0 (the u64 (,fetch addr)))
                            (w1 (the u64 (,fetch (wrap 64 (+ addr 4))))))
                        (declare (type u64 w0 w1))
                        ,(if little-p
                             `(logior w0 (ash w1 32))
                             `(logior (ash w0 32) w1))))
                     (t
                      (let ((acc 0))
                        (declare (type u64 acc))
                        (dotimes (i nbytes acc)
                          (let ((b (,fn-read-byte (wrap 64 (+ addr (the u64 i))))))
                            (declare (type u64 b))
                            (setq acc ,(if little-p
                                           `(logior acc (ash b (ash (the u64 i) 3)))
                                           `(logior (ash acc 8) b))))))))
                  `(let ((acc 0))
                     (declare (type u64 acc))
                     (dotimes (i nbytes acc)
                       (let ((b (,fn-read-byte (wrap 64 (+ addr (the u64 i))))))
                         (declare (type u64 b))
                         (setq acc ,(if little-p
                                        `(logior acc (ash b (ash (the u64 i) 3)))
                                        `(logior (ash acc 8) b))))))))

           (defun ,fn-reset-df ()
             "Reset intra-block abstract GPR and compare-bound state."
             (dotimes (i ,ngprs) (setf (aref ,s-vkind i) +disc-val-unk+))
             (setq ,s-cmp-valid 0 ,s-bnd-valid 0)
             nil)

           (defun ,fn-kill (r)
             (declare (type u8 r))
             (when (< r ,ngprs)
               (setf (aref ,s-vkind r) +disc-val-unk+))
             (when (and (/= ,s-cmp-valid 0) (= ,s-cmp-reg r)) (setq ,s-cmp-valid 0))
             (when (and (/= ,s-bnd-valid 0) (= ,s-bnd-reg r)) (setq ,s-bnd-valid 0))
             nil)

           (defun ,fn-set-const (r val)
             (declare (type u8 r) (type u64 val))
             (when (< r ,ngprs)
               (setf (aref ,s-vkind r) +disc-val-const+
                     (aref ,s-vval r) val))
             (when (and (/= ,s-cmp-valid 0) (= ,s-cmp-reg r)) (setq ,s-cmp-valid 0))
             (when (and (/= ,s-bnd-valid 0) (= ,s-bnd-reg r)) (setq ,s-bnd-valid 0))
             nil)

           (defun ,fn-set-load (r tbase elem stride signed-p idx-reg)
             (declare (type u8 r elem stride signed-p idx-reg) (type u64 tbase))
             (when (< r ,ngprs)
               (setf (aref ,s-vkind r) +disc-val-load+
                     (aref ,s-vtbase r) tbase
                     (aref ,s-vtelem r) elem
                     (aref ,s-vtstr r) stride
                     (aref ,s-vtsign r) signed-p
                     (aref ,s-vtidx r) idx-reg
                     (aref ,s-vtsh r) 0
                     (aref ,s-vextb r) ,aw
                     (aref ,s-vexts r) 0))
             (when (and (/= ,s-cmp-valid 0) (= ,s-cmp-reg r)) (setq ,s-cmp-valid 0))
             (when (and (/= ,s-bnd-valid 0) (= ,s-bnd-reg r)) (setq ,s-bnd-valid 0))
             nil)

           (defun ,fn-set-rel (r rbase src ext-bits ext-sgn add-sh)
             (declare (type u8 r src ext-bits ext-sgn add-sh) (type u64 rbase))
             (when (and (< r ,ngprs) (< src ,ngprs))
               (let ((tb (aref ,s-vtbase src))
                     (te (aref ,s-vtelem src))
                     (ts (aref ,s-vtstr src))
                     (tsg (aref ,s-vtsign src))
                     (ti (aref ,s-vtidx src))
                     (tsh (+ (aref ,s-vtsh src) add-sh)))
                 (declare (type u64 tb) (type u8 te ts tsg ti tsh))
                 (setf (aref ,s-vkind r) +disc-val-rel+
                       (aref ,s-vval r) rbase
                       (aref ,s-vtbase r) tb
                       (aref ,s-vtelem r) te
                       (aref ,s-vtstr r) ts
                       (aref ,s-vtsign r) tsg
                       (aref ,s-vtidx r) ti
                       (aref ,s-vtsh r) tsh
                       (aref ,s-vextb r) ext-bits
                       (aref ,s-vexts r) ext-sgn)))
             (when (and (/= ,s-cmp-valid 0) (= ,s-cmp-reg r)) (setq ,s-cmp-valid 0))
             (when (and (/= ,s-bnd-valid 0) (= ,s-bnd-reg r)) (setq ,s-bnd-valid 0))
             nil)

           (defun ,fn-copy (dst src)
             (declare (type u8 dst src))
             (when (and (< dst ,ngprs) (< src ,ngprs) (/= dst src))
               (let ((k (aref ,s-vkind src))
                     (v (aref ,s-vval src))
                     (tb (aref ,s-vtbase src))
                     (te (aref ,s-vtelem src))
                     (ts (aref ,s-vtstr src))
                     (tsg (aref ,s-vtsign src))
                     (ti (aref ,s-vtidx src))
                     (tsh (aref ,s-vtsh src))
                     (teb (aref ,s-vextb src))
                     (tes (aref ,s-vexts src)))
                 (declare (type u8 k te ts tsg ti tsh teb tes) (type u64 v tb))
                 (setf (aref ,s-vkind dst) k
                       (aref ,s-vval dst) v
                       (aref ,s-vtbase dst) tb
                       (aref ,s-vtelem dst) te
                       (aref ,s-vtstr dst) ts
                       (aref ,s-vtsign dst) tsg
                       (aref ,s-vtidx dst) ti
                       (aref ,s-vtsh dst) tsh
                       (aref ,s-vextb dst) teb
                       (aref ,s-vexts dst) tes)))
             (when (and (/= ,s-cmp-valid 0) (= ,s-cmp-reg dst)) (setq ,s-cmp-valid 0))
             (when (and (/= ,s-bnd-valid 0) (= ,s-bnd-reg dst)) (setq ,s-bnd-valid 0))
             nil)

           (defun ,fn-step-df (insn ipc text-lo text-hi)
             "Step DEFINSN-derived intra-block abstract dataflow for one non-branch instruction."
             (declare (type ,wt insn) (type u64 ipc text-lo text-hi) (ignorable ipc text-lo text-hi))
             (let ((ix (,decode insn)))
               (declare (type (signed-byte 32) ix))
               (when (>= ix 0)
                 (case ix
                   ,@df-cases
                   (t nil))))
             nil)

         (defun ,fn-set-cid (id0 id1 id2 id3)
           "Supply a caller-verified 256-bit content digest for the next PRETRANSLATE call (cleared by BEGIN)."
           (declare (type u64 id0 id1 id2 id3))
           (setq ,s-cid0 id0 ,s-cid1 id1 ,s-cid2 id2 ,s-cid3 id3 ,s-cid-valid 1)
           nil)

         (defun ,fn-sat-p ()
           "True when any discovery capacity (max-funcs or max-blocks) was saturated."
           (/= ,s-sat 0))

         (defun ,fn-valid-p (addr text-lo text-hi)
           (declare (type u64 addr text-lo text-hi))
           (and (>= addr text-lo) (< addr text-hi) (>= (- text-hi addr) ,ib)
                (= (logand addr ,align-mask) 0)))

         (defun ,fn-has-func (addr)
           (declare (type u64 addr))
           (let ((key (wrap 64 (+ addr 1)))
                 (idx (logand (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) ,(- (integer-length (1- fn-ht-sz)) 64))
                              ,(1- fn-ht-sz))))
             (declare (type u64 key) (type u32 idx))
             (when (= key 0) (return-from ,fn-has-func nil))
             (dotimes (probe ,fn-ht-sz nil)
               (let ((cur (aref ,s-fn-ht idx)))
                 (declare (type u64 cur))
                 (when (= cur key) (return t))
                 (when (= cur 0) (return nil))
                 (setq idx (logand (+ idx 1) ,(1- fn-ht-sz)))))))

         (defun ,fn-add-func (addr src text-lo text-hi)
           (declare (type u64 addr text-lo text-hi) (type u8 src))
           (unless (,fn-valid-p addr text-lo text-hi) (return-from ,fn-add-func nil))
           (let ((key (wrap 64 (+ addr 1)))
                 (idx (logand (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) ,(- (integer-length (1- fn-ht-sz)) 64))
                              ,(1- fn-ht-sz))))
             (declare (type u64 key) (type u32 idx))
             (when (= key 0) (return-from ,fn-add-func nil))
             (dotimes (probe ,fn-ht-sz nil)
               (let ((cur (aref ,s-fn-ht idx)))
                 (declare (type u64 cur))
                 (when (= cur key) (return nil))
                 (when (= cur 0)
                   (when (>= ,s-nfuncs ,max-funcs)
                     (setq ,s-sat 1)
                     (return nil))
                   (setf (aref ,s-fn-ht idx) key
                         (aref ,s-funcs ,s-nfuncs) addr
                         (aref ,s-fsrc ,s-nfuncs) src
                         (aref ,s-counts src) (+ (aref ,s-counts src) 1))
                   (setq ,s-nfuncs (+ ,s-nfuncs 1))
                   (return t))
                 (setq idx (logand (+ idx 1) ,(1- fn-ht-sz)))))))

         (defun ,fn-vis-p (addr)
           (declare (type u64 addr))
           (let ((key (wrap 64 (+ addr 1)))
                 (idx (logand (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) ,(- (integer-length (1- vis-ht-sz)) 64))
                              ,(1- vis-ht-sz))))
             (declare (type u64 key) (type u32 idx))
             (when (= key 0) (return-from ,fn-vis-p nil))
             (dotimes (probe ,vis-ht-sz nil)
               (let ((cur (aref ,s-vis-ht idx)))
                 (declare (type u64 cur))
                 (when (= cur key) (return t))
                 (when (= cur 0) (return nil))
                 (setq idx (logand (+ idx 1) ,(1- vis-ht-sz)))))))

         (defun ,fn-mark-vis (addr)
           "Mark ADDR visited in fixed VIS-HT -> T if newly marked, NIL if already visited or saturated."
           (declare (type u64 addr))
           (let ((key (wrap 64 (+ addr 1)))
                 (idx (logand (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) ,(- (integer-length (1- vis-ht-sz)) 64))
                              ,(1- vis-ht-sz))))
             (declare (type u64 key) (type u32 idx))
             (when (= key 0) (return-from ,fn-mark-vis nil))
             (dotimes (probe ,vis-ht-sz nil)
               (let ((cur (aref ,s-vis-ht idx)))
                 (declare (type u64 cur))
                 (when (= cur key) (return nil))
                 (when (= cur 0)
                   (when (>= ,s-nvis ,max-blocks)
                     (setq ,s-sat 1)
                     (return nil))
                   (setf (aref ,s-vis-ht idx) key)
                   (setq ,s-nvis (+ ,s-nvis 1))
                   (return t))
                 (setq idx (logand (+ idx 1) ,(1- vis-ht-sz)))))))

           (defun ,fn-push-work (addr text-lo text-hi)
             "Deduplicated enqueue: mark ADDR visited before pushing so worklist never holds duplicates."
             (declare (type u64 addr text-lo text-hi))
             (when (and (,fn-valid-p addr text-lo text-hi) (,fn-mark-vis addr))
               (if (< ,s-wtail ,max-blocks)
                   (progn
                     (setf (aref ,s-work ,s-wtail) addr
                           (aref ,s-work-done ,s-wtail) 0)
                     (setq ,s-wtail (+ ,s-wtail 1)))
                   (setq ,s-sat 1)))
             nil)

           (defun ,fn-resolve-ind (is-call text-lo text-hi)
             "Resolve an indirect branch/call through LAST-BR-REG using intra-block constant-pool
              and jump-table dataflow, strictly constrained to [TEXT-LO, TEXT-HI) and ISA alignment."
             (declare (type u8 is-call) (type u64 text-lo text-hi))
             (let ((r ,s-br-reg))
               (declare (type u8 r))
               (when (>= r ,ngprs) (return-from ,fn-resolve-ind nil))
               (let ((k (aref ,s-vkind r)))
                 (declare (type u8 k))
                 (cond
                   ;; Constant-pool / PC-relative code pointer -> BR / BLR
                   ((= k +disc-val-const+)
                    (let ((taddr (aref ,s-vval r)))
                      (declare (type u64 taddr))
                      (when (,fn-valid-p taddr text-lo text-hi)
                        (when (/= is-call 0)
                          (,fn-add-func taddr +disc-src-jtbl+ text-lo text-hi))
                        (,fn-push-work taddr text-lo text-hi)
                        (setq ,s-njtbl (+ ,s-njtbl 1)))))
                   ;; Absolute pointer table (elem-bytes = ptr-bytes) or relative offset jump table
                   ((or (and (= k +disc-val-load+) (= (aref ,s-vtelem r) ,ptr-bytes))
                        (= k +disc-val-rel+))
                    (let* ((tbase (aref ,s-vtbase r))
                           (rbase (aref ,s-vval r))
                           (elem (aref ,s-vtelem r))
                           (stride (aref ,s-vtstr r))
                           (signed-p (aref ,s-vtsign r))
                           (idx-reg (aref ,s-vtidx r))
                           (tsh (aref ,s-vtsh r))
                           (ext-bits (aref ,s-vextb r))
                           (ext-sgn (aref ,s-vexts r))
                           (bounded-p (if (and (/= ,s-bnd-valid 0) (= ,s-bnd-reg idx-reg)) 1 0))
                           (max-n (the u32
                                       (if (/= bounded-p 0)
                                           (if (> ,s-bnd-max ,+disc-jtbl-max+) ,+disc-jtbl-max+ ,s-bnd-max)
                                           ,+disc-jtbl-max+))))
                      (declare (type u64 tbase rbase)
                               (type u32 max-n)
                               (type u8 elem stride signed-p idx-reg tsh ext-bits ext-sgn bounded-p))
                      (when (and (> elem 0) (>= stride elem) (= (logand stride (- elem 1)) 0) (<= tsh 3))
                        (dotimes (idx max-n)
                          (let* ((off (wrap 64 (* (the u64 idx) (the u64 stride))))
                                 (ea (wrap 64 (+ tbase off))))
                            (declare (type u64 off ea))
                            (when (< ea tbase) (return))
                            (unless (,fn-readable-p ea elem text-lo text-hi) (return))
                            (let* ((raw (,fn-read-mem ea elem))
                                   (lval (if (= signed-p 0)
                                             raw
                                             (case elem
                                               (1 (wrap 64 (sext 8 raw)))
                                               (2 (wrap 64 (sext 16 raw)))
                                               (4 (wrap 64 (sext 32 raw)))
                                               (t raw))))
                                   (sval (if (= ext-sgn 0)
                                             (case ext-bits
                                               (8 (ldb (byte 8 0) lval))
                                               (16 (ldb (byte 16 0) lval))
                                               (32 (ldb (byte 32 0) lval))
                                               (t lval))
                                             (case ext-bits
                                               (8 (wrap 64 (sext 8 lval)))
                                               (16 (wrap 64 (sext 16 lval)))
                                               (32 (wrap 64 (sext 32 lval)))
                                               (t lval))))
                                   (taddr (if (= k +disc-val-load+)
                                              (wrap ,aw raw)
                                              (wrap ,aw (+ rbase (wrap 64 (ash sval tsh)))))))
                              (declare (type u64 raw lval sval taddr))
                              (if (,fn-valid-p taddr text-lo text-hi)
                                  (progn
                                    (when (/= is-call 0)
                                      (,fn-add-func taddr +disc-src-jtbl+ text-lo text-hi))
                                    (,fn-push-work taddr text-lo text-hi)
                                    (setq ,s-njtbl (+ ,s-njtbl 1)))
                                  (when (= bounded-p 0)
                                    (return))))))))))
                 nil)))

           (defun ,fn-drain-cfg (text-lo text-hi)
             "Bounded BFS over static calls, branches, jump tables, constant pools, and fall-throughs within [TEXT-LO, TEXT-HI)."
             (declare (type u64 text-lo text-hi))
             (loop while (< ,s-whead ,s-wtail) do
               (let ((cur (aref ,s-work ,s-whead))
                     (done-p (aref ,s-work-done ,s-whead))
                     (first-p 1))
                 (declare (type u64 cur) (type u8 done-p first-p))
                 (setq ,s-whead (+ ,s-whead 1))
                 (when (= done-p 0)
                   (,fn-reset-df)
                   (loop while (,fn-valid-p cur text-lo text-hi) do
                     (when (and (= first-p 0) (not (,fn-mark-vis cur))) (return))
                     (setq first-p 0)
                     (let* ((w (,fetch cur))
                            (k (,fn-classify w cur))
                            (tgt ,s-tgt)
                            (cbnd ,s-cond-bnd)
                            (next (wrap 64 (+ cur ,ib))))
                       (declare (type ,wt w) (type u8 k cbnd) (type u64 tgt next))
                       (cond
                         ((= k +disc-kind-invalid+)
                          (return))
                         ((= k +disc-kind-call+)
                          (when (,fn-add-func tgt +disc-src-call+ text-lo text-hi)
                            (,fn-push-work tgt text-lo text-hi))
                          (when (and (> next cur) (,fn-valid-p next text-lo text-hi)
                                     (/= (,fn-classify (,fetch next) next) +disc-kind-invalid+))
                            (,fn-push-work next text-lo text-hi))
                          (return))
                         ((= k +disc-kind-cond-call+)
                          (when (,fn-add-func tgt +disc-src-call+ text-lo text-hi)
                            (,fn-push-work tgt text-lo text-hi))
                          (when (and (> next cur) (,fn-valid-p next text-lo text-hi)
                                     (/= (,fn-classify (,fetch next) next) +disc-kind-invalid+))
                            (,fn-push-work next text-lo text-hi))
                          (return))
                         ((= k +disc-kind-branch+)
                          (,fn-push-work tgt text-lo text-hi)
                          (return))
                         ((= k +disc-kind-cond-br+)
                          (,fn-push-work tgt text-lo text-hi)
                          (if (and (> next cur) (,fn-valid-p next text-lo text-hi)
                                   (/= (,fn-classify (,fetch next) next) +disc-kind-invalid+)
                                   (,fn-mark-vis next))
                              (progn
                                (if (< ,s-wtail ,max-blocks)
                                    (progn
                                      (setf (aref ,s-work ,s-wtail) next
                                            (aref ,s-work-done ,s-wtail) 1)
                                      (setq ,s-wtail (+ ,s-wtail 1)))
                                    (setq ,s-sat 1))
                                (when (and (/= ,s-cmp-valid 0) (/= cbnd 0))
                                  (setq ,s-bnd-valid 1
                                        ,s-bnd-reg ,s-cmp-reg
                                        ,s-bnd-max (if (= cbnd 1)
                                                       ,s-cmp-imm
                                                       (if (>= ,s-cmp-imm ,+disc-jtbl-max+)
                                                           ,+disc-jtbl-max+
                                                           (+ ,s-cmp-imm 1)))))
                                (setq cur next first-p 1))
                              (return)))
                         ((= k +disc-kind-icall+)
                          (,fn-resolve-ind 1 text-lo text-hi)
                          (when (and (> next cur) (,fn-valid-p next text-lo text-hi)
                                     (/= (,fn-classify (,fetch next) next) +disc-kind-invalid+))
                            (,fn-push-work next text-lo text-hi))
                          (return))
                         ((= k +disc-kind-ret+)
                          (,fn-resolve-ind 0 text-lo text-hi)
                          (return))
                         (t
                          (,fn-step-df w cur text-lo text-hi)
                          (when (<= next cur) (return))
                          (setq cur next))))))))
             nil)

         (defun ,fn-seed (addr text-lo text-hi)
           "Add one explicit seed entrypoint ADDR in [TEXT-LO, TEXT-HI)."
           (declare (type u64 addr text-lo text-hi))
           (when (,fn-add-func addr +disc-src-seed+ text-lo text-hi)
             (,fn-push-work addr text-lo text-hi))
           nil)

         (defun ,fn-rtti-seed (addr text-lo text-hi)
           "Add one RTTI vtable method entrypoint ADDR in [TEXT-LO, TEXT-HI)."
           (declare (type u64 addr text-lo text-hi))
           (when (,fn-add-func addr +disc-src-rtti+ text-lo text-hi)
             (,fn-push-work addr text-lo text-hi))
           nil)

         (defun ,fn-run (text-lo text-hi)
           "Drain static CFG BFS and run unvisited DEFABI prologue scan over [TEXT-LO, TEXT-HI) -> count."
           (declare (type u64 text-lo text-hi))
           (,fn-drain-cfg text-lo text-hi)
           (let* ((rem (logand text-lo ,align-mask))
                  (addr (if (= rem 0) text-lo (wrap 64 (+ text-lo (- ,ib rem)))))
                  (at-boundary 1))
             (declare (type u64 rem addr) (type u8 at-boundary))
             (when (or (= rem 0) (> addr text-lo))
               (loop while (and (< addr text-hi) (>= (- text-hi addr) ,ib)) do
                 (if (,fn-vis-p addr)
                     (let* ((w (,fetch addr))
                            (k (,fn-classify w addr)))
                       (declare (type ,wt w) (type u8 k))
                       (setq at-boundary (if (or (= k +disc-kind-ret+) (= k +disc-kind-branch+)
                                                 (= k +disc-kind-invalid+))
                                             1 0)))
                     (let* ((w (,fetch addr))
                            (k (,fn-classify w addr)))
                       (declare (type ,wt w) (type u8 k))
                       (cond
                         ((or (= k +disc-kind-prologue+)
                              (and (= k +disc-kind-sp-sub+) (= at-boundary 1) (= ,s-sat 0)))
                          (when (,fn-add-func addr +disc-src-prologue+ text-lo text-hi)
                            (,fn-push-work addr text-lo text-hi)
                            (,fn-drain-cfg text-lo text-hi))
                          (setq at-boundary 0))
                         ((or (= k +disc-kind-ret+) (= k +disc-kind-branch+) (= k +disc-kind-invalid+))
                          (setq at-boundary 1))
                         (t
                          (setq at-boundary 0)))))
                 (let ((next (wrap 64 (+ addr ,ib))))
                   (declare (type u64 next))
                   (when (<= next addr) (return))
                   (setq addr next)))))
           ,s-nfuncs)

         (defun ,fn-nblocks ()
           "Number of discovered basic-block entrypoints in the CFG work queue."
           ,s-wtail)

         (defun ,fn-block (idx)
           "Address of discovered basic block IDX (0 <= IDX < NBLOCKS)."
           (declare (type u32 idx))
           (if (< idx ,s-wtail) (aref ,s-work idx) 0))

         ,@(when lookup
             (let* ((bf (and (fboundp 'core::feature-on-p)
                             (loop for f in '(:hle :isel-superopt :direct-stack :pt-sparse)
                                   when (core::feature-on-p f) collect (symbol-name f))))
                    (ct-tag (format nil "XSAC-v~D:~A:~A:~A:~D:~D:~{~A~^,~}"
                                    +rec-aot-blob-ver+ (core::isa-key isa) abi
                                    (if (boundp '*rec-host*) *rec-host* :host)
                                    +rec-aot-code-max+ +rec-max-insns+ bf))
                    (seed-lo #xCBF29CE484222325)
                    (seed-hi #xAF63DC4C8601EC8C))
               (loop for ch across ct-tag
                     for b = (char-code ch)
                     do (setq seed-lo (logand #xFFFFFFFFFFFFFFFF (* (logxor seed-lo b) #x100000001B3))
                              seed-hi (logand #xFFFFFFFFFFFFFFFF (* (logxor seed-hi (logxor b #xA5)) #x100000001B3))))
               `((defun ,fn-pretrans (text-lo text-hi max-budget)
                   "Probe the persistent AOT code cache before CFG discovery (using a verified content digest
                    when supplied via SET-CONTENT-ID, else hashing [TEXT-LO, TEXT-HI)). On a warm hit, resolve
                    deferred direct-branch links and return the restored block count without running full
                    CFG/prologue discovery or recompiling omitted blocks. On a miss, drain CFG + DEFABI prologue
                    discovery, record & save eligible pure-native blocks, pre-translate discovered blocks via
                    LOOKUP, and eagerly resolve forward direct-branch links -> count."
                   (declare (type u64 text-lo text-hi) (type u32 max-budget))
                   (when (= max-budget 0) (return-from ,fn-pretrans 0))
                   (let ((init-seeds ,s-wtail)
                         (done 0)
                         (loaded 0)
                         (klo ,seed-lo)
                         (khi ,seed-hi)
                         (code-cap (ash (min *rec-region-limit* +code-size+) -1))
                         (held-cap (ash +rec-held-max+ -1))
                         (cell-cap (ash +code-links+ -1))
                         (kit (if (/= *rec-aot-cache-kit-override* 0)
                                  *rec-aot-cache-kit-override*
                                  (rec-aot-disk-kit))))
                     (declare (type u32 init-seeds done loaded code-cap held-cap cell-cap)
                              (type u64 klo khi kit))
                     (setq *rec-prelink-defer* 1 *rec-prelink-qn* 0 *rec-prelink-qgen* *rec-gen*)
                     ;; the file's blocks have no test of their mode (*REC-MODE-CHECK*): every block is made here then
                     (when (and (/= *rec-aot-cache-enabled* 0) (= *rec-mode-check* 0))
                       ;; 128-bit FNV-1a key over [text-lo, text-hi), max-budget, initial seeds, and content identity
                       (setq klo (wrap 64 (* (logxor klo text-lo) #x100000001B3))
                             khi (wrap 64 (* (logxor khi text-hi) #x100000001B3))
                             klo (wrap 64 (* (logxor klo (the u64 max-budget)) #x100000001B3))
                             khi (wrap 64 (* (logxor khi (the u64 init-seeds)) #x100000001B3)))
                       (dotimes (i init-seeds)
                         (let ((s (aref ,s-work i)))
                           (declare (type u64 s))
                           (setq klo (wrap 64 (* (logxor klo s) #x100000001B3))
                                 khi (wrap 64 (* (logxor khi (logxor s (the u64 i))) #x100000001B3)))))
                       (if (/= ,s-cid-valid 0)
                           (setq klo (wrap 64 (* (logxor klo 1) #x100000001B3))
                                 khi (wrap 64 (* (logxor khi 1) #x100000001B3))
                                 klo (wrap 64 (* (logxor klo ,s-cid0) #x100000001B3))
                                 khi (wrap 64 (* (logxor khi ,s-cid1) #x100000001B3))
                                 klo (wrap 64 (* (logxor klo ,s-cid2) #x100000001B3))
                                 khi (wrap 64 (* (logxor khi ,s-cid3) #x100000001B3)))
                           (progn
                             (setq klo (wrap 64 (* (logxor klo 0) #x100000001B3))
                                   khi (wrap 64 (* (logxor khi 0) #x100000001B3)))
                             (let ((addr text-lo))
                               (declare (type u64 addr))
                               (loop while (and (< addr text-hi) (>= (- text-hi addr) ,ib)) do
                                 (let ((w (the u64 (,fetch addr)))
                                       (next (wrap 64 (+ addr ,ib))))
                                   (declare (type u64 w next))
                                   (setq klo (wrap 64 (* (logxor klo w) #x100000001B3))
                                         khi (wrap 64 (* (logxor khi (logxor w addr)) #x100000001B3)))
                                   (when (<= next addr) (return))
                                   (setq addr next))))))
                       (setq loaded (rec-aot-cache-load kit klo khi ,ib max-budget 0)))
                     (if (> loaded 0)
                         (progn
                           (setq *rec-prelink-defer* 0)
                           (rec-prelink-resolve-all)
                           (setq done loaded))
                         (progn
                           (,fn-run text-lo text-hi)
                           (let ((nb ,s-wtail))
                             (declare (type u32 nb))
                             (when (and (/= *rec-aot-cache-enabled* 0)
                                        (= *rec-aot-cache-kit-override* 0)
                                        (= *rec-mode-check* 0))
                               (rec-aot-cache-begin-record kit klo khi))
                             (dotimes (i nb)
                               (when (or (>= done max-budget)
                                         (>= (host-code-used) code-cap)
                                         (>= *rec-held* held-cap)
                                         (>= *rec-cells* cell-cap))
                                 (return))
                               (let ((pc (aref ,s-work i)))
                                 (declare (type u64 pc))
                                 (when (= (rec-prelink-slot pc) +code-full+)
                                   (,lookup pc))
                                 (setq done (+ done 1))))
                             (setq *rec-prelink-defer* 0)
                             (when (= *rec-aot-cache-rec* 1)
                               (rec-aot-cache-save))
                              (rec-prelink-resolve-all))))
                      done))))))))))
