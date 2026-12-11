;;;; host-gpu.lisp - what the scalar GPU hosts share: the guest view of a DEFINSN guest whose invocation is one lane.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A GPU host (SPIR-V, spv.lisp; RDNA through ROCm, rdna.lisp) covers a
;;;; guest whose invocation is one 32-bit lane (SM53) through the generic
;;;; front (front.lisp). What such a guest's operations are made of is the
;;;; same whatever the host's tiles: each of the guest's registers, register
;;;; files' registers and state slots of 32 bits or less is a 32-bit value, a
;;;; leaf (:reg f), (:rf F n) or (:slot s); a predicate bit or a flag is a bit
;;;; of its slot, which the cover reads into a bool where a tile takes one;
;;;; what a guest instruction knows when it is translated (its fields, PC, a
;;;; constant) is a constant leaf, and so is a word of a guest's global word
;;;; array at such an index (a constant buffer's word,
;;;; GPU-SCALAR-ARRAY-WORD-P); a guard is the front's (static guards,
;;;; variants) or a select in the plan. Every write is a 32-bit lane (:u32)
;;;; and a store an effect. The identities the cover also tries
;;;; (GPU-SCALAR-ALTERNATIVES): a bit as a field of one bit, a value of one
;;;; bit as a bool (its test against 0), an array word wrapped to 32 bits or
;;;; more as the word. GPU-OPERAND-VALUE is how a tile sees an operand.
;;;;
;;;; Each host's table names these (src/isel/files.cmake loads this file
;;;; before the host layers of the family gpu: XSPE_ISEL_FAMILY_spirv,
;;;; XSPE_ISEL_FAMILY_rdna). Where a value lives is each host's translator's
;;;; choice (spvxl.lisp, rdnaxl.lisp).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(gpu-operand-value gpu-scalar-leaf-p gpu-scalar-array-word-p gpu-float-form-p gpu-scalar-alternatives
            gpu-scalar-write-kind gpu-scalar-index-alternatives gpu-scalar-width
            *float-relax-ffma* float-relax float-relaxations fnan-bits-p))

  (defun gpu-operand-value (kind x)
    "operand X as a tile sees it, for an operand of lane KIND (PLAN-EXPR's
     OPERAND): a 32-bit lane its 32 bits, a boolean lane its 0 or 1"
    (if (member kind '(:u32 :f32)) `(wrap 32 ,x) x))

  (defun gpu-scalar-leaf-p (expr kind leaves)
    "a free operand of the scalar view (header): for a uint, a register
     ((:reg f), (:rf F n)), a state slot ((:slot s)), an integer of 32 bits
     or what the instruction knows when it is translated (*STATIC-P*, a
     constant); for a bool, the constants 0 and 1"
    (declare (ignorable leaves))
    (case kind
      (:u32 (or (and (integerp expr) (<= 0 expr #xFFFFFFFF))
                (and (consp expr) (member (car expr) '(:reg :rf :slot)))
                (gpu-scalar-array-word-p expr)
                ;; a field (a symbol) or a form of fields and constants
                (and (or (symbolp expr) (consp expr)) *static-p* (funcall *static-p* expr)
                     (not (mentions-p expr '(if))))))
      (:bool (and (integerp expr) (<= 0 expr 1)))
      ;; a float: what a uint leaf is, read as a float (OpBitcast of the
      ;; register's uint; a constant's bits as a float constant)
      (:f32 (gpu-scalar-leaf-p expr :u32 leaves))
      ;; a texture's handle: a word of a register file (bound) or a GPR (bindless) at an index known
      ;; when the instruction is translated; which texture it is, is the translator's (spvxl.lisp)
      (:handle (or (and (consp expr) (eq (car expr) :rf) (= (length expr) 3)
                        (or (integerp (third expr)) (and *static-p* (funcall *static-p* (third expr)))))
                   (and (consp expr) (eq (car expr) :reg) (= (length expr) 2)
                        (or (integerp (second expr)) (and *static-p* (funcall *static-p* (second expr)))))))
      (t nil)))

  (defun gpu-scalar-array-word-p (expr)
    "is EXPR a word of a guest's global array of 32-bit words at an index
     known when the instruction is translated, (aref *array* index)? It is a
     uint leaf (header): SM53's constant buffer word c[bank][offset]. Where
     the array lives in the module is the translator's (spvxl.lisp, :arrays)"
    (and (consp expr) (eq (car expr) 'aref) (= (length expr) 3)
         (symbolp (second expr)) (boundp (second expr))
         (typep (symbol-value (second expr)) '(simple-array (unsigned-byte 32) (*)))
         *static-p* (funcall *static-p* (third expr))))

  (defun gpu-float-form-p (x)
    "does X read a float: its class, a comparison, or a float operation's value?"
    (cond ((atom x) nil)
          ((eq (car x) 'quote) nil)
          ((member (car x) '(fnan-p finf-p fzero-p fsign flt fle feq funord fadd fsub fmul fdiv ffma fsqrt
                             fneg fabs fdaz fftz fsat fmin fmax fexp2 flog2 fsin fcos fapprox fconst
                             int-to-f fcvt fcvt-to-int fround-int))
           t)
          (t (some #'gpu-float-form-p (cdr x)))))

  (defun gpu-scalar-alternatives (expr kind)
    "the forms the scalar view also covers EXPR as (the host's
     :alternatives): the vocabulary's, and a bit of a value, (bit-at x k), as
     a field of one bit, (bit-field x k 1), which OpBitFieldUExtract reads
     (a predicate of PR, a flag of CC); a word of a guest's array
     (GPU-SCALAR-ARRAY-WORD-P) wrapped to 32 bits or more, the word; a
     value of at most one bit where a bool is read (OpSelect's condition), its
     test against 0, (b2i (/= x 0)), which OpINotEqual makes (a predicate of
     PR read by SEL, or a masked false compare); 1 minus a 0/1 comparison,
     (- 1 (b2i test)), as (b2i (not test)) (ISET/ISETP cmp 5); a 32-bit
     arithmetic right shift by a constant count (-k, folded by simp when
     SHR's count clamps to 31) as (- k); a choice that reads a float, (if
     test a b), as (if (= (b2i test) 1) a b), OpSelect on the test as a bool;
     a float comparison (0 or 1) read as a word, (if (= cmp 1) 1 0), OpSelect
     on the comparison as a bool. Each an identity"
    (let ((out (append (float-alternatives expr) (vocabulary-alternatives expr kind))))
      (when (and (consp expr) (eq (car expr) '-) (= (length expr) 3)
                 (eql (second expr) 1) (eql (uwidth (third expr)) 1)
                 (gpu-float-form-p (third expr)))
        (push `(logxor ,(third expr) 1) out))
      (cond ((and (eq kind :bool) (not (integerp expr)) (not (and (consp expr) (eq (car expr) 'b2i)))
                  (let ((w (uwidth expr))) (and w (<= w 1))))
             (cons `(b2i (/= ,expr 0)) out))
            ;; a float comparison read as a word (FSETP's predicate): OpSelect of 1 or 0 on it as a bool
            ((and (eq kind :u32) (consp expr)
                  (or (member (car expr) '(feq flt fle funord))
                      (and (member (car expr) '(- logand logior logxor))
                           (eql (uwidth expr) 1) (gpu-float-form-p expr))))
             (cons `(if (= ,expr 1) 1 0) out))
            ((and (consp expr) (eq (car expr) 'bit-at) (= (length expr) 3))
             (cons `(bit-field ,(second expr) ,(third expr) 1) out))
            ((and (consp expr) (eq (car expr) 'wrap) (integerp (second expr)) (>= (second expr) 32)
                  (gpu-scalar-array-word-p (third expr)))
             (cons (third expr) out))
            ;; 1 minus a 0/1 comparison: (- 1 (b2i test)) as (b2i (not test))
            ((and (consp expr) (eq (car expr) '-) (= (length expr) 3) (eql (second expr) 1)
                  (consp (third expr)) (eq (car (third expr)) 'b2i) (= (length (third expr)) 2))
             (cons `(b2i (not ,(second (third expr)))) out))
            ;; 32-bit arithmetic right shift by a constant count -k -> (- k)
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
                  (consp (third expr)) (eq (car (third expr)) 'ash) (= (length (third expr)) 3)
                  (consp (second (third expr))) (eq (car (second (third expr))) 'sext)
                  (eql (second (second (third expr))) 32)
                  (integerp (third (third expr))) (< -32 (third (third expr)) 0))
             (cons `(wrap 32 (ash ,(second (third expr)) (- ,(- (third (third expr)))))) out))
            ;; OpSNegate reads (sext 32 x) after simp stripped the redundant sign extension under wrap 32
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
                  (consp (third expr)) (eq (car (third expr)) '-) (= (length (third expr)) 2)
                  (not (and (consp (second (third expr))) (eq (car (second (third expr))) 'sext))))
             (cons `(wrap 32 (- (sext 32 ,(second (third expr))))) out))
            ;; (sext k (- x)) mod 2^k = OpBitFieldSExtract of (wrap 32 (- x)) at bits 0..k-1
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
                  (consp (third expr)) (eq (car (third expr)) 'sext) (= (length (third expr)) 3)
                  (integerp (second (third expr))) (< 0 (second (third expr)) 32)
                  (consp (third (third expr))) (eq (car (third (third expr))) '-)
                  (= (length (third (third expr))) 2))
             (let ((k (second (third expr))) (x (second (third (third expr)))))
               (cons `(wrap 32 (sext ,k (bit-field (wrap 32 (- ,x)) 0 ,k))) out)))
            ;; narrow (sext k x) inside int-to-f -> OpConvertSToF of wrapped OpBitFieldSExtract,
            ;; or narrow (sext 64 x) when x is statically within signed 32-bit range
            ((and (consp expr) (eq (car expr) 'int-to-f) (= (length expr) 4)
                  (consp (fourth expr)) (eq (car (fourth expr)) 'sext) (= (length (fourth expr)) 3)
                  (integerp (second (fourth expr)))
                  (or (< 0 (second (fourth expr)) 32)
                      (and (> (second (fourth expr)) 32)
                           (multiple-value-bind (lo hi) (const-range (third (fourth expr)))
                             (and lo (>= lo (- (ash 1 31))) (< hi (ash 1 31)))))))
             (let ((k (second (fourth expr))) (x (third (fourth expr))))
               (cons `(int-to-f ,(second expr) ,(third expr)
                                ,(if (< k 32) `(sext 32 (wrap 32 (sext ,k ,x))) `(sext 32 (wrap 32 ,x))))
                     out)))
            ;; a choice on a test (a float's class, a comparison): OpSelect's condition is the test as a bool
            ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                  (not (and (consp (second expr)) (eq (car (second expr)) '=) (eql (third (second expr)) 1)))
                  (not (and *static-p* (funcall *static-p* (second expr))))
                  ;; only a choice that reads a float (its test or a branch): an integer one
                  ;; has its own plans (I2I's clamp, by OpUMin), which this spelling's cycles
                  ;; would hide from the cover
                  (some #'gpu-float-form-p (cdr expr)))
             (cons `(if (= (b2i ,(second expr)) 1) ,(third expr) ,(fourth expr)) out))
            (t out))))

  (defun gpu-scalar-index-alternatives (expr kind)
    "the forms a uint index read at run time (SM53's LDC: a bank's first word plus a word, wrapped to 14
     bits) is also covered as, each an identity of integers: the low W bits of a value, (wrap w x), as
     the value masked (OpBitwiseAnd); a shift down by a constant, (ash x -k), as the shift by the count
     (OpShiftRightLogical's form); a sum or a product of at most 32 bits (GPU-SCALAR-WIDTH) as itself
     modulo 2^32 (OpIAdd, OpIMul). A translator's host takes them with its arrays' tiles (gpuxl.lisp,
     GPUXL-ARRAY-HOST)"
    (cond ((not (and (eq kind :u32) (consp expr) (= (length expr) 3))) nil)
          ((and *static-p* (funcall *static-p* expr)) nil)
          ((and (eq (car expr) 'wrap) (integerp (second expr)) (< 0 (second expr) 32)
                (not (and *static-p* (funcall *static-p* (third expr))))
                (not (and (consp (third expr)) (eq (car (third expr)) 'logand))))
           (list `(logand ,(third expr) ,(1- (ash 1 (second expr))))))
          ((and (eq (car expr) 'ash) (integerp (third expr)) (< -32 (third expr) 0)
                (let ((w (gpu-scalar-width (second expr)))) (and w (<= w 32))))
           (list `(ash ,(second expr) (- ,(- (third expr))))))
          ((and (member (car expr) '(+ *)) (let ((w (gpu-scalar-width expr))) (and w (<= w 32))))
           (list `(wrap 32 ,expr)))
          (t nil)))

  (defun gpu-scalar-width (x)
    "n when X, an integer form, is provably in [0, 2^n) (UWIDTH, or CONST-RANGE's bound), a sum or a
     product of two such forms by their operands' widths; else nil"
    (or (uwidth x)
        (and (consp x) (member (car x) '(+ *)) (= (length x) 3)
             (let ((a (gpu-scalar-width (second x))) (b (gpu-scalar-width (third x))))
               (and a b (if (eq (car x) '+) (+ 1 (max a b)) (+ a b)))))
        (multiple-value-bind (lo hi) (const-range x)
          (and lo (>= lo 0) (integer-length hi)))))

  (defun gpu-scalar-write-kind (target)
    "the cover's kind of a write to TARGET in the scalar view (header): a
     store an effect, every register and slot a uint"
    (if (member (car target) '(:store :sstore)) :effect :u32))

  ;; ---- the :any-nan float relaxation policy (shared by SPIR-V and DXIL hosts) ----

  (defvar *float-relax-ffma* nil "does FLOAT-RELAX take an FFMA as the rounded product, then the rounded sum?")

  (defun fnan-bits-p (fmt bits)
    "is BITS a NaN of FMT?"
    (multiple-value-bind (e m) (ecase fmt (:f32 (values 8 23)) (:f64 (values 11 52)))
      (and (= (ldb (byte e m) bits) (1- (ash 1 e))) (/= (ldb (byte m 0) bits) 0))))

  (defun float-relax (expr)
    "EXPR with the :any-nan policy's identities, inner forms first: (fapprox
     fmt unit bound x) as X; with *FLOAT-RELAX-FFMA*, (ffma fmt rne a b c)
     as (fadd fmt rne (fmul fmt rne a b) c), the product flushed ((FDAZ fmt
     (FFTZ fmt p))) when the three operands are (FDAZ); (if (fnan-p fmt x)
     nan x), a NaN result made canonical, as X when NAN is a NaN; (if c x x)
     as X"
    (if (or (atom expr) (eq (car expr) 'quote))
        expr
        (let ((e (mapcar #'float-relax expr)))
          (cond ((and (eq (car e) 'fapprox) (= (length e) 5)) (fifth e))
                ((and *float-relax-ffma* (eq (car e) 'ffma) (= (length e) 6) (member (third e) '(0 :rne)))
                 (destructuring-bind (fmt rm a b c) (cdr e)
                   ;; operands flushed (FTZ): the device's product is flushed too
                   (let ((p `(fmul ,fmt ,rm ,a ,b)))
                     `(fadd ,fmt ,rm ,(if (every (lambda (x) (and (consp x) (eq (car x) 'fdaz))) (list a b c))
                                          `(fdaz ,fmt (fftz ,fmt ,p))
                                          p)
                            ,c))))
                ((and (eq (car e) 'if) (= (length e) 4) (equal (third e) (fourth e))) (third e))
                ((and (eq (car e) 'if) (= (length e) 4)
                      (consp (second e)) (eq (car (second e)) 'fnan-p)
                      (integerp (third e))
                      (member (second (second e)) '(:f32 :f64))
                      (equal (third (second e)) (fourth e))
                      (fnan-bits-p (second (second e)) (third e)))
                 (fourth e))
                (t e)))))

  (defun float-relaxations (expr)
    "the forms the :any-nan policy also takes for EXPR: FLOAT-RELAX's, where it changes EXPR"
    (let ((r (float-relax expr)))
      (if (equal r expr) nil (list r)))))
