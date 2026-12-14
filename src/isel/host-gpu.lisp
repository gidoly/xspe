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
            gpu-scalar-bind-target gpu-scalar-write-kind gpu-scalar-index-alternatives gpu-scalar-width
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
                        (or (integerp (second expr)) (and *static-p* (funcall *static-p* (second expr)))))
                   (gpu-scalar-array-word-p expr)))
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

  (defun gpu-scalar-unwrap-bswap (expr)
    "double byte-swap (bswap w (bswap w x)) as X (or (wrap w x) if wider)"
    (when (and (consp expr) (eq (car expr) 'bswap) (= (length expr) 3) (integerp (second expr))
               (consp (third expr)) (eq (car (third expr)) 'bswap) (= (length (third expr)) 3)
               (eql (second expr) (second (third expr))))
      (let* ((w (second expr)) (inner (third (third expr))) (uw (uwidth inner)))
        (if (and uw (<= uw w)) inner `(wrap ,w ,inner)))))

  (defun gpu-scalar-mask32-align4-p (x)
    "is X a bitmask clearing bits 0..1 across all 32 bits (-4 or (lognot 3))?"
    (or (and (integerp x) (= (ldb (byte 32 0) x) #xFFFFFFFC))
        (equal x '(lognot 3))))

  (defun gpu-scalar-hi32-zero-p (x)
    "is X provably 0 modulo 2^32 by simple shift/constant structure?"
    (cond ((eql x 0) t)
          ((and (consp x) (eq (car x) 'ash) (= (length x) 3) (integerp (third x)) (>= (third x) 32)) t)
          ((and (consp x) (eq (car x) 'if) (= (length x) 4))
           (and (gpu-scalar-hi32-zero-p (third x)) (gpu-scalar-hi32-zero-p (fourth x))))
          (t nil)))

  (defun gpu-scalar-wrap32 (x)
    "X modulo 2^32 with outer wraps >= 32 stripped and multi-term sums associated"
    (labels ((wrap-leaf (y)
               (let ((w (uwidth y)))
                 (if (and w (<= w 32)) y `(wrap 32 ,y))))
             (w32 (y)
               (cond ((and (consp y) (eq (car y) 'wrap) (= (length y) 3) (integerp (second y)) (>= (second y) 32))
                      (w32 (third y)))
                     ((and (consp y) (eq (car y) 'logior) (= (length y) 3))
                      (cond ((gpu-scalar-hi32-zero-p (second y)) (w32 (third y)))
                            ((gpu-scalar-hi32-zero-p (third y)) (w32 (second y)))
                            (t `(wrap 32 (logior ,(w32 (second y)) ,(w32 (third y)))))))
                     ((and (consp y) (eq (car y) 'logand) (= (length y) 3)
                           (gpu-scalar-mask32-align4-p (third y)))
                      `(wrap 32 (logand ,(w32 (second y)) #xFFFFFFFC)))
                     ((and (consp y) (eq (car y) '+) (>= (length y) 3))
                      (if (= (length y) 3)
                          `(wrap 32 (+ ,(w32 (second y)) ,(w32 (third y))))
                          `(wrap 32 (+ ,(w32 (second y)) ,(w32 (cons '+ (cddr y)))))))
                     ((and (consp y) (eq (car y) 'if) (= (length y) 4))
                      (let ((a (w32 (third y))) (b (w32 (fourth y))))
                        (if (equal a b) a `(if ,(second y) ,a ,b))))
                     (t (wrap-leaf y)))))
      (w32 x)))

  (defun gpu-scalar-aligned-word (addr)
    "32-bit-wrapped word-aligned address ADDR normalized for spv-window-tiles, or nil"
    (when (and (consp addr) (eq (car addr) 'wrap) (= (length addr) 3) (integerp (second addr)) (>= (second addr) 32))
      (let ((cur (third addr)))
        (loop while (and (consp cur) (eq (car cur) 'wrap) (= (length cur) 3) (integerp (second cur)) (>= (second cur) 32))
              do (setq cur (third cur)))
        (labels ((wrap-for-tile (b)
                   (if (and (consp b) (eq (car b) 'wrap)) `(wrap 32 ,b) b)))
          (cond ((and (consp cur) (eq (car cur) 'logand) (= (length cur) 3) (gpu-scalar-mask32-align4-p (third cur)))
                 `(logand (wrap 32 ,(wrap-for-tile (gpu-scalar-wrap32 (second cur)))) #xFFFFFFFC))
                ((and (consp cur) (eq (car cur) '+) (= (length cur) 3))
                 (let ((m (cond ((and (integerp (third cur)) (= (logand (third cur) 3) 0)
                                      (consp (second cur)) (eq (car (second cur)) 'logand)
                                      (= (length (second cur)) 3) (gpu-scalar-mask32-align4-p (third (second cur))))
                                 (cons (second (second cur)) (third cur)))
                                ((and (integerp (second cur)) (= (logand (second cur) 3) 0)
                                      (consp (third cur)) (eq (car (third cur)) 'logand)
                                      (= (length (third cur)) 3) (gpu-scalar-mask32-align4-p (third (third cur))))
                                 (cons (second (third cur)) (second cur))))))
                   (when m
                     (let ((b (gpu-scalar-wrap32 (car m))))
                       (if (= (cdr m) 0)
                           `(logand (wrap 32 ,(wrap-for-tile b)) #xFFFFFFFC)
                           `(logand (wrap 32 (wrap 32 (+ ,b ,(cdr m)))) #xFFFFFFFC))))))
                (t nil))))))

  (defun gpu-cmp-form-p (x)
    "Is X a comparison or boolean combination of comparisons (eligible for OpSelect)?"
    (and (consp x)
         (or (member (car x) '(< <= > >= = /=))
             (and (eq (car x) 'not) (= (length x) 2) (gpu-cmp-form-p (second x)))
             (and (eq (car x) 'if) (= (length x) 4)
                  (gpu-cmp-form-p (second x))
                  (or (null (fourth x)) (equal (third x) (second x)) (eq (third x) t))))))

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
                 (eql (second expr) 1) (eql (uwidth (third expr)) 1))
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
            ((gpu-scalar-unwrap-bswap expr)
             (cons (gpu-scalar-unwrap-bswap expr) out))
            ((and (consp expr) (eq (car expr) 'logior) (= (length expr) 3) (eql (third expr) 0))
             (cons (second expr) out))
            ((and (consp expr) (eq (car expr) 'logior) (= (length expr) 3) (eql (second expr) 0))
             (cons (third expr) out))
            ((and (consp expr) (eq (car expr) 'wrap) (= (length expr) 3) (integerp (second expr))
                  (consp (third expr)) (eq (car (third expr)) 'wrap) (= (length (third expr)) 3)
                  (integerp (second (third expr))) (<= (second expr) (second (third expr))))
             (cons `(wrap ,(second expr) ,(third (third expr))) out))
            ((and (consp expr) (eq (car expr) 'le-mem) (eql (second expr) 32) (= (length expr) 3)
                  (gpu-scalar-aligned-word (third expr)))
             (cons `(le-mem 32 ,(gpu-scalar-aligned-word (third expr))) out))
            ((and (consp expr) (eq (car expr) 'le-store) (eql (second expr) 32) (= (length expr) 4)
                  (let* ((uw (or (gpu-scalar-unwrap-bswap (fourth expr)) (fourth expr)))
                         (w (uwidth uw)))
                    (or (gpu-scalar-aligned-word (third expr))
                        (not (eq uw (fourth expr)))
                        (and w (<= w 32) (not (and (consp uw) (eq (car uw) 'wrap) (eql (second uw) 32)))))))
             (let* ((a (or (gpu-scalar-aligned-word (third expr)) (third expr)))
                    (uw (or (gpu-scalar-unwrap-bswap (fourth expr)) (fourth expr)))
                    (w (uwidth uw))
                    (v (if (and w (<= w 32) (not (and (consp uw) (eq (car uw) 'wrap) (eql (second uw) 32))))
                           `(wrap 32 ,uw)
                           uw)))
               (cons `(le-store 32 ,a ,v) out)))
            ((and (consp expr) (eq (car expr) 'bit-at) (= (length expr) 3))
             (cons `(bit-field ,(second expr) ,(third expr) 1) out))
            ((and (consp expr) (eq (car expr) 'wrap) (integerp (second expr)) (>= (second expr) 32)
                  (gpu-scalar-array-word-p (third expr)))
             (cons (third expr) out))
            ;; 1 minus a 0/1 comparison: (- 1 (b2i test)) as (b2i (not test))
            ((and (consp expr) (eq (car expr) '-) (= (length expr) 3) (eql (second expr) 1)
                  (consp (third expr)) (eq (car (third expr)) 'b2i) (= (length (third expr)) 2))
             (cons `(b2i (not ,(second (third expr)))) out))
            ;; (b2i (not p)) / (b2i (if p q nil)) / (b2i (if p p q)) for SPIR-V OpLogical* bool ops
            ((and (eq kind :bool) (consp expr) (eq (car expr) 'b2i) (= (length expr) 2) (consp (second expr)))
             (let ((p (second expr)))
               (cond ((and (eq (car p) 'not) (= (length p) 2))
                      (cons `(logxor (b2i ,(second p)) 1) out))
                     ((and (eq (car p) 'if) (= (length p) 4) (null (fourth p)))
                      (cons `(logand (b2i ,(second p)) (b2i ,(third p))) out))
                     ((and (eq (car p) 'if) (= (length p) 4)
                           (or (equal (third p) (second p)) (eq (third p) t)))
                      (cons `(logior (b2i ,(second p)) (b2i ,(fourth p))) out))
                     (t out))))
            ;; 32-bit arithmetic right shift by a constant count -k -> (- k)
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
                  (consp (third expr)) (eq (car (third expr)) 'ash) (= (length (third expr)) 3)
                  (consp (second (third expr))) (eq (car (second (third expr))) 'sext)
                  (eql (second (second (third expr))) 32)
                  (integerp (third (third expr))) (< -32 (third (third expr)) 0))
             (cons `(wrap 32 (ash ,(second (third expr)) (- ,(- (third (third expr)))))) out))
            ;; A narrow wrap (< 32 bits) of a dynamic value as a mask (OpBitwiseAnd) for SHL/SHR counts
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'wrap) (integerp (second expr)) (< 0 (second expr) 32)
                  (not (and *static-p* (funcall *static-p* (third expr))))
                  (not (and (consp (third expr)) (eq (car (third expr)) 'logand))))
             (cons `(logand ,(third expr) ,(1- (ash 1 (second expr)))) out))
            ;; Recover (wrap 32 ...) when simp stripped it on a modular arithmetic/shift form <= 32 bits.
            ;; Never wrap right-shifts (ash x neg), whose shift argument must stay distinct from OpShiftLeftLogical.
            ((and (eq kind :u32) (consp expr)
                  (member (car expr) '(+ - ash lognot))
                  (not (and (eq (car expr) 'ash) (= (length expr) 3)
                            (multiple-value-bind (lo hi) (const-range (third expr))
                              (declare (ignore hi))
                              (or (null lo) (< lo 0)))))
                  (let ((w (gpu-scalar-width expr))) (and w (<= w 32))))
             (cons `(wrap 32 ,expr) out))
            ;; Binary-associate n-ary bitwise ops and distribute (wrap 32 ...) through bitwise ops (egraph wrap-and/or)
            ((and (eq kind :u32) (consp expr) (member (car expr) '(logand logior logxor)) (>= (length expr) 4))
             (cons `(,(car expr) ,(second expr) (,(car expr) ,@(cddr expr))) out))
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
                  (consp (third expr)) (member (car (third expr)) '(logand logior logxor)) (= (length (third expr)) 3))
             (let* ((op (car (third expr))) (a (second (third expr))) (b (third (third expr)))
                    (wrap-arg (lambda (x)
                                (if (or (gpu-scalar-leaf-p x :u32 nil)
                                        (let ((w (uwidth x))) (and w (<= w 32)))
                                        (and (consp x) (eq (car x) 'ash) (= (length x) 3)
                                             (multiple-value-bind (lo hi) (const-range (third x))
                                               (declare (ignore lo))
                                               (and hi (<= hi 0)))))
                                    x
                                    `(wrap 32 ,x)))))
               (cons `(,op ,(funcall wrap-arg a) ,(funcall wrap-arg b)) out)))
            ;; (ash a (- x y)) -> (ash a (- (- y x))) when (- y x) is provably in [0, 31]
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'ash) (= (length expr) 3)
                  (let ((wa (uwidth (second expr)))) (and wa (<= wa 32)))
                  (consp (third expr)) (= (length (third expr)) 3)
                  (or (eq (car (third expr)) '-)
                      (and (eq (car (third expr)) '+)
                           (integerp (second (third expr))) (< (second (third expr)) 0)))
                  *static-p*)
             (let* ((y (if (eq (car (third expr)) '-) (third (third expr)) (- (second (third expr)))))
                    (x (if (eq (car (third expr)) '-) (second (third expr)) (third (third expr))))
                    (k `(- ,y ,x)))
               (if (and (funcall *static-p* k) (not (mentions-p k '(if))))
                   (multiple-value-bind (lo hi) (const-range k)
                     (if (and lo (>= lo 0) hi (< hi 32))
                         (cons `(ash ,(second expr) (- ,k)) out)
                         out))
                   out)))
            ;; Split out-of-range (>= 32) or signed (- x 32) / (- 32 x) static shift counts so 5-bit GPU shifts are exact
            ((and (eq kind :u32) (consp expr) *static-p*
                  (or (and (eq (car expr) 'ash) (= (length expr) 3)
                           (consp (third expr)) (eq (car (third expr)) '-) (= (length (third expr)) 2)
                           (let ((wa (uwidth (second expr)))) (and wa (<= wa 32))))
                      (and (eq (car expr) 'wrap) (eql (second expr) 32)
                           (consp (third expr)) (eq (car (third expr)) 'ash) (= (length (third expr)) 3))))
             (let* ((bare-rshr (eq (car expr) 'ash))
                    (ash-e (if bare-rshr expr (third expr)))
                    (a (second ash-e))
                    (cnt (third ash-e))
                    (sext-a (and (not bare-rshr) (consp a) (eq (car a) 'sext) (eql (second a) 32)
                                 (let ((wb (uwidth (third a)))) (and wb (<= wb 32)))))
                    (u32-a (let ((wa (uwidth a))) (and wa (<= wa 32)))))
               (flet ((sub-32-arg (c)
                        (cond ((and (consp c) (eq (car c) '-) (= (length c) 3) (eql (third c) 32))
                               (values :x-minus-32 (second c)))
                              ((and (consp c) (eq (car c) '+) (= (length c) 3) (eql (second c) -32))
                               (values :x-minus-32 (third c)))
                              ((and (consp c) (eq (car c) '-) (= (length c) 3) (eql (second c) 32))
                               (values :32-minus-x (third c)))
                              (t (values nil nil)))))
                 (cond
                   ;; Simple right shift (- k) or left shift k with k >= 0 possibly >= 32
                   ((let ((k (if bare-rshr (second cnt) cnt)))
                      (and (funcall *static-p* k) (not (mentions-p k '(if)))
                           (or bare-rshr u32-a)
                           (multiple-value-bind (lo hi) (const-range k)
                             (and lo (>= lo 0) hi (>= hi 32)))))
                    (let ((k (if bare-rshr (second cnt) cnt)))
                      (cons `(if (< ,k 32)
                                 ,(if bare-rshr
                                      `(ash ,a (- (logand ,k 31)))
                                      `(wrap 32 (ash ,a (logand ,k 31))))
                                 0)
                            out)))
                   ;; (wrap 32 (ash a (- x 32))) or (- 32 x) with x >= 0 across the 0 / 32 / 64 boundaries
                   ((and (not bare-rshr) (or u32-a sext-a))
                    (multiple-value-bind (kind32 x) (sub-32-arg cnt)
                      (if (and kind32 (funcall *static-p* x) (not (mentions-p x '(if)))
                               (multiple-value-bind (xlo xhi) (const-range x)
                                 (declare (ignore xhi))
                                 (and xlo (>= xlo 0))))
                          (let ((ua (if sext-a (third a) a)))
                            (if (eq kind32 :x-minus-32)
                                (if u32-a
                                    (cons `(if (< ,x 32)
                                               (if (= ,x 0) 0 (ash ,ua (- (logand (- 32 ,x) 31))))
                                               (if (< (- ,x 32) 32) (wrap 32 (ash ,ua (logand (- ,x 32) 31))) 0))
                                          out)
                                    out)
                                ;; :32-minus-x: right-hand side is >=0 arithmetic or logical shift when x >= 32
                                (cons `(if (< ,x 32)
                                           (if (= ,x 0) 0 (wrap 32 (ash ,ua (logand (- 32 ,x) 31))))
                                           (if (< (- ,x 32) 32)
                                               ,(if sext-a
                                                    `(wrap 32 (ash ,a (- (logand (- ,x 32) 31))))
                                                    `(ash ,ua (- (logand (- ,x 32) 31))))
                                               ,(if sext-a
                                                    `(wrap 32 (ash ,a (- 31)))
                                                    0)))
                                      out)))
                          out)))
                   (t out)))))
            ;; (logand x #xFFFFFFFF) == (wrap 32 x); and under a 32-bit masked logand, wrap wider operands to 32 bits
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'logand) (= (length expr) 3)
                  (or (eql (second expr) #xFFFFFFFF) (eql (third expr) #xFFFFFFFF)))
             (cons `(wrap 32 ,(if (eql (second expr) #xFFFFFFFF) (third expr) (second expr))) out))
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'logand) (= (length expr) 3)
                  (let ((wa (uwidth (second expr))) (wb (uwidth (third expr)))
                        (la (gpu-scalar-leaf-p (second expr) :u32 nil))
                        (lb (gpu-scalar-leaf-p (third expr) :u32 nil)))
                    (or (and wb (<= wb 32) (not la) (or (null wa) (> wa 32)))
                        (and wa (<= wa 32) (not lb) (or (null wb) (> wb 32))))))
             (let* ((wb (uwidth (third expr)))
                    (a (if (and wb (<= wb 32) (not (gpu-scalar-leaf-p (second expr) :u32 nil)))
                           `(wrap 32 ,(second expr))
                           (second expr)))
                    (b (if (and wb (<= wb 32)) (third expr) `(wrap 32 ,(third expr)))))
               (cons `(logand ,a ,b) out)))
            ;; Branchless bit-masked select: (if (= (bit-at tb k) 1) x 0) == (logand x (wrap 32 (- 0 (bit-field tb k 1))))
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                  (eql (fourth expr) 0)
                  (consp (second expr)) (eq (car (second expr)) '=) (= (length (second expr)) 3)
                  (eql (third (second expr)) 1)
                  (consp (second (second expr))) (eq (car (second (second expr))) 'bit-at)
                  (= (length (second (second expr))) 3))
             (let ((ba (second (second expr))))
               (cons `(logand ,(third expr) (wrap 32 (- 0 (bit-field ,(second ba) ,(third ba) 1)))) out)))
            ;; (wrap 32 (dpb ins (byte w off) base)) == (dpb ins (byte w off) base) when base <= 32b and off+w <= 32
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
                  (consp (third expr)) (eq (car (third expr)) 'dpb) (= (length (third expr)) 4)
                  (consp (third (third expr))) (eq (car (third (third expr))) 'byte)
                  (= (length (third (third expr))) 3)
                  (let ((ub (uwidth (fourth (third expr))))) (and ub (<= ub 32)))
                  (multiple-value-bind (lo hi)
                      (const-range `(+ ,(third (third (third expr))) ,(second (third (third expr)))))
                    (and lo (>= lo 0) (<= hi 32))))
             (cons (third expr) out))
            ;; FLO identity: (wrap 32 (- 31 (clz 32 v))) == (if (= v 0) (ones 32) (- 31 (clz 32 v)))
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32)
                  (consp (third expr)) (eq (car (third expr)) '-) (= (length (third expr)) 3)
                  (eql (second (third expr)) 31)
                  (consp (third (third expr))) (eq (car (third (third expr))) 'clz)
                  (eql (second (third (third expr))) 32) (= (length (third (third expr))) 3))
             (let ((v (third (third (third expr)))))
               (cons `(if (= ,v 0) (ones 32) (- 31 (clz 32 ,v))) out)))
            ;; SHL (w=0): (if (< n 32) (wrap 32 (ash a n)) 0) == (if (< n 32) (wrap 32 (ash a (wrap 5 n))) 0)
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                  (consp (second expr)) (eq (car (second expr)) '<) (= (length (second expr)) 3)
                  (eql (third (second expr)) 32) (eql (fourth expr) 0)
                  (consp (third expr)) (eq (car (third expr)) 'wrap) (eql (second (third expr)) 32)
                  (consp (third (third expr))) (eq (car (third (third expr))) 'ash)
                  (= (length (third (third expr))) 3)
                  (equal (third (third (third expr))) (second (second expr))))
             (let ((n (second (second expr))) (a (second (third (third expr)))))
               (cons `(if (< ,n 32) (wrap 32 (ash ,a (wrap 5 ,n))) 0) out)))
            ;; Rewrite > to < in integer choices so UMin/UMax/SMin/SMax match without >
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                  (consp (second expr)) (eq (car (second expr)) '>) (= (length (second expr)) 3))
             (cons `(if (< ,(third (second expr)) ,(second (second expr))) ,(third expr) ,(fourth expr)) out))
            ;; Collapse redundant (if (if p p nil) a b) -> (if p a b) (from (or p nil), e.g. BFE)
            ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                  (consp (second expr)) (eq (car (second expr)) 'if) (= (length (second expr)) 4)
                  (equal (second (second expr)) (third (second expr))) (null (fourth (second expr))))
             (cons `(if ,(second (second expr)) ,(third expr) ,(fourth expr)) out))
            ;; Widening F16 -> F32 is exact in all rounding modes; extract non-zero offset half via OpBitFieldUExtract.
            ;; Narrowing F32 -> F16 (:rne/:rtz): (fdaz :f32 x) flushes |x| < 2^-126 -> +-0 which already rounds to +-0 in F16.
            ((and (eq kind :f32) (consp expr) (eq (car expr) 'fcvt) (= (length expr) 5)
                  (eq (second expr) :f32) (eq (third expr) :f16)
                  (let* ((rm (fourth expr)) (src (fifth expr))
                         (rm-alt (if (member rm '(0 :rne)) rm :rne))
                         (src-alt (if (and (consp src) (eq (car src) 'bit-field) (= (length src) 4)
                                           (eql (fourth src) 16) (not (eql (third src) 0)))
                                      `(bit-field ,src 0 16)
                                      src)))
                    (when (or (not (equal rm-alt rm)) (not (equal src-alt src)))
                      (setq out (cons `(fcvt :f32 :f16 ,rm-alt ,src-alt) out))
                      t)))
             out)
            ((and (eq kind :u32) (consp expr) (eq (car expr) 'fcvt) (= (length expr) 5)
                  (eq (second expr) :f16) (eq (third expr) :f32) (member (fourth expr) '(0 :rne 2 :rtz))
                  (consp (fifth expr)) (eq (car (fifth expr)) 'fdaz) (= (length (fifth expr)) 3))
             (cons `(fcvt :f16 :f32 ,(fourth expr) ,(third (fifth expr))) out))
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
            ;; a choice on a test: OpSelect's condition is the test as a bool
            ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                  (not (and (consp (second expr)) (eq (car (second expr)) '=) (eql (third (second expr)) 1)))
                  (not (and *static-p* (funcall *static-p* (second expr))))
                  (or (some #'gpu-float-form-p (cdr expr))
                      (gpu-cmp-form-p (second expr))))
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

  (defun gpu-scalar-bind-target (tile p k target)
    "General host-GPU :bind-target hook: reject a :u32 <- :f32 identity bitcast
     tile over a float-to-int conversion (if/wrap mentioning fcvt-to-int), so static
     cover-1 cannot take the NaN=0 arm as a cost-0 bitcast with an uncovered branch."
    (declare (ignore p k))
    (let ((body (getf tile :body))
          (params (getf tile :params)))
      (if (and (eq (getf tile :rkind) :u32)
               (equal (getf tile :okinds) '(:f32))
               (= (length params) 1)
               (or (eq body (first params)) (equal body `(wrap 32 ,(first params))))
               (consp target) (member (car target) '(if wrap))
               (mentions-p target '(fcvt-to-int)))
          :reject
          target)))

  ;; ---- the :any-nan float relaxation policy (shared by SPIR-V and DXIL hosts) ----

  (defvar *float-relax-ffma* nil "does FLOAT-RELAX take an FFMA as the rounded product, then the rounded sum?")

  (defun fnan-bits-p (fmt bits)
    "is BITS a NaN of FMT?"
    (multiple-value-bind (e m) (ecase fmt (:f16 (values 5 10)) (:f32 (values 8 23)) (:f64 (values 11 52)))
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
                ((and (eq (car e) 'fftz) (= (length e) 3) (eq (second e) :f16)) (third e))
                ((and (eq (car e) 'if) (= (length e) 4) (equal (third e) (fourth e))) (third e))
                ((and (eq (car e) 'if) (= (length e) 4)
                      (consp (second e)) (integerp (third e))
                      (let* ((cond-e (second e))
                             (fmt (cond ((and (eq (car cond-e) 'fnan-p)
                                              (equal (third cond-e) (fourth e)))
                                         (second cond-e))
                                        ((and (eq (car cond-e) 'if) (null (fourth cond-e))
                                              (consp (second cond-e)) (eq (car (second cond-e)) 'fnan-p)
                                              (consp (third cond-e)) (eq (car (third cond-e)) 'fnan-p))
                                         (second (second cond-e))))))
                        (and (member fmt '(:f16 :f32 :f64))
                             (fnan-bits-p fmt (third e)))))
                 (fourth e))
                (t e)))))

  (defun float-relaxations (expr)
    "the forms the :any-nan policy also takes for EXPR: FLOAT-RELAX's, where it changes EXPR"
    (let ((r (float-relax expr)))
      (if (equal r expr) nil (list r)))))
