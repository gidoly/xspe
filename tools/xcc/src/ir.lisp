;;;; ir.lisp - xcc's shared typed IR: each operation declared once, with its typing and its lowering to cbc
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The front ends of xcc (C now; C++, Rust and ALGOL later) emit code only through this vocabulary (ir.md).
;;;; An operation is a macro that DEFIR makes: its parameters with their classes (the typing) and one template
;;;; (the lowering to the words of src/isa/cbc). No IR object exists when xcc runs and no language is chosen
;;;; then: a use of an operation is its template, with the operands put in. This file loads alone (ctil --eval,
;;;; tests/xcc/ir.lisp): it holds declarations only.
;;;;
;;;; A value is in a virtual register, an operand is its number. A type is the operation's class and a width
;;;; code: an integer is 0 to 3 (8 to 64 bits), a float 2 or 3 (binary32, binary64). Signedness belongs to
;;;; the operation, not to the type. A pointer is an integer of the target's pointer width. An aggregate is a
;;;; block of memory, a size and an alignment (irmem.lisp).

(in-package :xcc)

;;; ---- the target's instructions --------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cbc-insns*
    ;; lower.c's insn[]: the opcode, its name, its shape, 1 when its width is written after the name
    '((#x01 "add" :dab 1) (#x02 "sub" :dab 1) (#x03 "mul" :dab 1) (#x04 "divu" :dab 1) (#x05 "divs" :dab 1)
      (#x06 "remu" :dab 1) (#x07 "rems" :dab 1) (#x08 "and" :dab 1) (#x09 "or" :dab 1) (#x0A "xor" :dab 1)
      (#x0B "shl" :dab 1) (#x0C "shru" :dab 1) (#x0D "shrs" :dab 1)
      (#x10 "eq" :dab 1) (#x11 "ne" :dab 1) (#x12 "ltu" :dab 1) (#x13 "lts" :dab 1) (#x14 "leu" :dab 1)
      (#x15 "les" :dab 1)
      (#x18 "zext" :da 1) (#x19 "sext" :da 1) (#x1A "li" :di 0) (#x1B "lih" :di 0) (#x1C "addi" :dai 0)
      (#x20 "ld" :dai 1) (#x21 "st" :iab 1) (#x22 "lda" :da 1) (#x23 "stl" :ab 1) (#x24 "cas" :dab 1)
      (#x25 "amoadd" :dab 1) (#x26 "amoand" :dab 1) (#x27 "amoor" :dab 1) (#x28 "amoxor" :dab 1)
      (#x29 "amoxchg" :dab 1) (#x2A "fence" :none 0)
      (#x30 "br" :i 0) (#x31 "bnz" :ai 0) (#x32 "bz" :ai 0) (#x33 "call" :i 0) (#x34 "callr" :a 0)
      (#x35 "jr" :a 0) (#x36 "sys" :k 0) (#x37 "hcall" :k 0) (#x38 "tail" :i 0)
      (#x40 "fadd" :dab 1) (#x41 "fsub" :dab 1) (#x42 "fmul" :dab 1) (#x43 "fdiv" :dab 1) (#x44 "fsqrt" :da 1)
      (#x48 "feq" :dab 1) (#x49 "fne" :dab 1) (#x4A "flt" :dab 1) (#x4B "fle" :dab 1) (#x4C "fcvt" :da 1)
      (#x4D "itof" :da 1) (#x4E "utof" :da 1) (#x4F "ftoi" :da 1) (#x50 "ftou" :da 1))))

(macrolet ((ops ()
             `(progn ,@(loop for (op name) in *cbc-insns*
                             collect `(defconstant ,(intern (format nil "+O-~A+" (string-upcase name))) ,op)))))
  (ops))
(defconstant +o-halt+ #x3F)

;;; ---- the convention -------------------------------------------------------------------------------------
;;; lower.c's, which every front end shares, so that a function of one language calls one of another. The
;;; facts are the ABI's (src/core/abi.lisp, DEFABI XCC): what follows reads them and states none of its own.

(defconstant +r-lr+ (abi-number xcc :link) "the return address")
(defconstant +r-sp+ (abi-number xcc :sp) "the stack pointer")
(defconstant +r-res+ (abi-number xcc :struct-result) "where a struct or union result goes")
(defconstant +r-va+ (abi-number xcc :stack-args) "the area of the arguments that are not in registers")
(defconstant +r-t+ 16 "the first expression register")
(defconstant +maxd+ 60 "the deepest expression value")
(defmacro rr (d) "the register of the value at depth D" `(+ +r-t+ ,d))
;; the register file of cbc (src/isa/cbc/state.lisp's DEFREGS: tests/xcc/irseam.cmake compares them), one class
(defconstant +reg-count+ 256)
(defconstant +reg-width+ 64)
;; what the convention makes of it: the allocator (irreg.lisp) takes its facts from here
(defconstant +r-obj+ 80 "the first register of an object")
(defconstant +r-tp+ (abi-reserved-number xcc :tls) "the thread pointer: the host sets it per thread")
(defconstant +r-obj-end+ +r-tp+ "one past the last")
;; the registers the callee saves, without the stack pointer, which the frame gives back
(defconstant +r-cs+ #.(reduce #'min (remove (abi-reg-number 'xcc (abi 'xcc :sp)) (abi-callee-saved-numbers 'xcc)))
  "from here to +R-CS-END+ the callee saves what it uses")
(defconstant +r-cs-end+
  #.(1+ (reduce #'max (remove (abi-reg-number 'xcc (abi 'xcc :sp)) (abi-callee-saved-numbers 'xcc)))))
(defconstant +nobj+ (- +r-obj-end+ +r-obj+))
(defconstant +r-scr+ (abi-reserved-number xcc :assembler) "a big frame's offsets, past 16 bits")
;; IR-PASS-ARGS moves argument i to register i
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (loop for r in (abi-arg-numbers 'xcc) for i from 0 always (= r i))
    (error "ir: the argument registers of the ABI xcc are not r0 up")))
(defconstant +maxarg+ #.(length (abi-args 'xcc :int)))
(defconstant +host-maxarg+ 12 "hcall uses r0..r11 for scalars, with no aggregate result or va area")

;; a fence's kind, in the place of the width (src/isa/cbc/atomic.lisp)
(defconstant +fence-full+ 0) (defconstant +fence-acq-rel+ 1) (defconstant +fence-load+ 2) (defconstant +fence-signal+ 3)

;;; ---- the declarations -----------------------------------------------------------------------------------

;; A parameter is a name (a register, a label, a number: any form) or (name class):
;;   :w     an integer's width code, 0 to 3
;;   :fw    a float's width code, 2 or 3
;;   :flag  a truth value, t for the first of a (:pick name yes no) in the template, nil for the second
;;   :fence a fence's kind, 0 to 3
;; A constant operand outside its class is refused when the front end is built. An operand known only when xcc
;; runs is the front end's to check (no check is made then: the IR costs nothing).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ir-ops* nil "each operation: (name params insns doc), newest first")

  (defun ir-param-name (p) (if (consp p) (first p) p))
  (defun ir-param-class (p) (if (consp p) (second p) nil))

  (defun ir-register (name params insns doc)
    (setq *ir-ops* (cons (list name params insns doc)
                         (remove name *ir-ops* :key #'first)))
    name)

  (defun ir-constant-value (form)
    "the value of FORM where it is a constant, else :no"
    (cond ((or (integerp form) (eq form t) (eq form nil)) form)
          ((and (symbolp form) (boundp form) (constantp form)) (symbol-value form))
          (t :no)))

  (defun ir-class-ok (class v)
    (cond ((eq class :w) (and (integerp v) (<= 0 v 3)))
          ((eq class :fw) (and (integerp v) (<= 2 v 3)))
          ((eq class :fence) (and (integerp v) (<= 0 v 3)))
          ((eq class :flag) (or (eq v t) (eq v nil)))
          (t t)))

  (defun ir-check (name params args)
    "refuse a constant operand of NAME outside its class"
    (loop for p in params for a in args
          do (let ((class (ir-param-class p)) (v (ir-constant-value a)))
               (when (and class (not (eq v :no)) (not (ir-class-ok class v)))
                 (error "ir: ~(~A~): operand ~(~A~) is ~D, not of class ~(~A~)"
                        name (ir-param-name p) v class)))))

  (defun ir-subst (template env)
    "TEMPLATE with each name of ENV (an alist) replaced by its form, and each (:pick name yes no) decided: at
     once where the selector is a constant, else by a test that xcc makes when it runs"
    (cond ((symbolp template)
           (let ((cell (assoc template env)))
             (if cell (cdr cell) template)))
          ((not (consp template)) template)
          ((eq (first template) :pick)
           (let ((sel (cdr (assoc (second template) env)))
                 (yes (ir-subst (third template) env))
                 (no (ir-subst (fourth template) env)))
             (cond ((eq sel t) yes)
                   ((null sel) no)
                   (t `(if ,sel ,yes ,no)))))
          (t (cons (ir-subst (car template) env) (ir-subst (cdr template) env))))))

(defmacro defir (name params insns doc template)
  "declare the operation NAME: PARAMS with their classes, INSNS the cbc instructions its lowering can emit,
   TEMPLATE the lowering"
  (let ((names (mapcar #'ir-param-name params)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (ir-register ',name ',params ',insns ,doc))
       (defmacro ,name ,names
         (ir-check ',name ',params (list ,@names))
         (ir-subst ',template (list ,@(mapcar (lambda (n) `(cons ',n ,n)) names)))))))

;;; ---- constants and moves --------------------------------------------------------------------------------

(defir ir-const (d v) ("li" "lih") "D = the 64-bit value V"
  (konst d v))
(defir ir-const32 (d v) ("li") "D = V, the low 32 bits sign-extended"
  (imm32 +o-li+ d v))
(defir ir-const-high (d v) ("lih") "the high half of D = V"
  (imm32 +o-lih+ d v))
(defir ir-addr (d v) ("li") "D = the address V, of a length that both passes share"
  (address d v))
(defir ir-move (d a) ("zext") "D = A"
  (move d a))

;;; ---- integers -------------------------------------------------------------------------------------------

(defir ir-add ((w :w) d a b) ("add") "D = A + B, wrapping at the width" (word +o-add+ w d a b))
(defir ir-sub ((w :w) d a b) ("sub") "D = A - B, wrapping" (word +o-sub+ w d a b))
(defir ir-mul ((w :w) d a b) ("mul") "D = A * B, wrapping" (word +o-mul+ w d a b))
(defir ir-div ((signed :flag) (w :w) d a b) ("divs" "divu") "D = A / B, toward zero"
  (word (:pick signed +o-divs+ +o-divu+) w d a b))
(defir ir-rem ((signed :flag) (w :w) d a b) ("rems" "remu") "D = the remainder of A / B"
  (word (:pick signed +o-rems+ +o-remu+) w d a b))
(defir ir-and ((w :w) d a b) ("and") "D = A & B" (word +o-and+ w d a b))
(defir ir-or ((w :w) d a b) ("or") "D = A | B" (word +o-or+ w d a b))
(defir ir-xor ((w :w) d a b) ("xor") "D = A ^ B" (word +o-xor+ w d a b))
(defir ir-shl ((w :w) d a b) ("shl") "D = A shifted left by B" (word +o-shl+ w d a b))
(defir ir-shr ((signed :flag) (w :w) d a b) ("shrs" "shru") "D = A shifted right by B, the sign copied if SIGNED"
  (word (:pick signed +o-shrs+ +o-shru+) w d a b))
(defir ir-eq ((w :w) d a b) ("eq") "D = 1 if A = B, else 0" (word +o-eq+ w d a b))
(defir ir-ne ((w :w) d a b) ("ne") "D = 1 if A /= B, else 0" (word +o-ne+ w d a b))
(defir ir-lt ((signed :flag) (w :w) d a b) ("lts" "ltu") "D = 1 if A < B" (word (:pick signed +o-lts+ +o-ltu+) w d a b))
(defir ir-le ((signed :flag) (w :w) d a b) ("les" "leu") "D = 1 if A <= B" (word (:pick signed +o-les+ +o-leu+) w d a b))
(defir ir-zext ((w :w) d a) ("zext") "D = the low W bits of A, zero-extended" (word +o-zext+ w d a 0))
(defir ir-sext ((w :w) d a) ("sext") "D = A's W bits, sign-extended" (word +o-sext+ w d a 0))

;;; ---- floating point -------------------------------------------------------------------------------------

(defir ir-fadd ((w :fw) d a b) ("fadd") "D = A + B" (word +o-fadd+ w d a b))
(defir ir-fsub ((w :fw) d a b) ("fsub") "D = A - B" (word +o-fsub+ w d a b))
(defir ir-fmul ((w :fw) d a b) ("fmul") "D = A * B" (word +o-fmul+ w d a b))
(defir ir-fdiv ((w :fw) d a b) ("fdiv") "D = A / B" (word +o-fdiv+ w d a b))
(defir ir-fsqrt ((w :fw) d a) ("fsqrt") "D = the square root of A" (word +o-fsqrt+ w d a 0))
(defir ir-feq ((w :fw) d a b) ("feq") "D = 1 if A = B (no NaN is)" (word +o-feq+ w d a b))
(defir ir-fne ((w :fw) d a b) ("fne") "D = 1 if A /= B (a NaN is)" (word +o-fne+ w d a b))
(defir ir-flt ((w :fw) d a b) ("flt") "D = 1 if A < B" (word +o-flt+ w d a b))
(defir ir-fle ((w :fw) d a b) ("fle") "D = 1 if A <= B" (word +o-fle+ w d a b))
(defir ir-fcvt ((w :fw) d a) ("fcvt") "D = the other float width's A, to width W" (word +o-fcvt+ w d a 0))
(defir ir-itof ((signed :flag) (w :fw) d a) ("itof" "utof") "D = the 64-bit integer A as a float of width W"
  (word (:pick signed +o-itof+ +o-utof+) w d a 0))
(defir ir-ftoi ((signed :flag) (w :fw) d a) ("ftoi" "ftou") "D = the float A of width W toward zero, at 64 bits"
  (word (:pick signed +o-ftoi+ +o-ftou+) w d a 0))
(defir ir-cmp-eq ((float :flag) w d a b) ("feq" "eq") "IR-FEQ or IR-EQ by FLOAT"
  (word (:pick float +o-feq+ +o-eq+) w d a b))
(defir ir-step ((float :flag) (up :flag) w d a b) ("add" "sub" "fadd" "fsub") "D = A + B (UP) or A - B"
  (word (:pick float (:pick up +o-fadd+ +o-fsub+) (:pick up +o-add+ +o-sub+)) w d a b))

;;; ---- memory ---------------------------------------------------------------------------------------------
;;; An address is BASE + OFF; an offset past 16 bits from the stack pointer is reached by the emitter.

(defir ir-load ((w :w) d base off) ("ld") "D = the W bits at BASE + OFF, zero-extended" (lmem +o-ld+ w d base off))
(defir ir-store ((w :w) src base off) ("st") "the W bits of SRC to BASE + OFF" (lmem +o-st+ w src base off))
(defir ir-lea (d base off) ("addi") "D = BASE + OFF" (lmem +o-addi+ 0 d base off))
(defir ir-load-acquire ((w :w) d a) ("lda") "D = the W bits at A, acquired" (word +o-lda+ w d a 0))
(defir ir-store-release ((w :w) addr src) ("stl") "SRC to ADDR, released" (word +o-stl+ w 0 addr src))
(defir ir-store-ordered ((relaxed :flag) (w :w) addr src) ("st" "stl") "SRC to ADDR, plain if RELAXED else released"
  (word (:pick relaxed +o-st+ +o-stl+) w 0 addr src))

;;; ---- atomics --------------------------------------------------------------------------------------------
;;; Each is sequentially consistent.

(defir ir-cas ((w :w) d addr new) ("cas") "if the value at ADDR is D, NEW goes there; D = the value found"
  (word +o-cas+ w d addr new))
(defir ir-xchg ((w :w) d addr v) ("amoxchg") "D = the value at ADDR, V goes there" (word +o-amoxchg+ w d addr v))
(defir ir-fetch-add ((w :w) d addr v) ("amoadd") "D = the value at ADDR, V added there" (word +o-amoadd+ w d addr v))
(defir ir-fetch-and ((w :w) d addr v) ("amoand") "the same, and" (word +o-amoand+ w d addr v))
(defir ir-fetch-or ((w :w) d addr v) ("amoor") "the same, or" (word +o-amoor+ w d addr v))
(defir ir-fetch-xor ((w :w) d addr v) ("amoxor") "the same, xor" (word +o-amoxor+ w d addr v))
(defir ir-fence ((kind :fence)) ("fence") "a fence of KIND (+fence-full+ ...)" (word +o-fence+ kind 0 0 0))

;;; ---- control --------------------------------------------------------------------------------------------

(defir ir-new-label () () "a new label" (newlab))
(defir ir-label (l) () "the label L is here" (setlab l))
(defir ir-br (l) ("br") "go to L" (branch +o-br+ 0 l))
(defir ir-br-nz (r l) ("bnz") "to L if R is not zero" (branch +o-bnz+ r l))
(defir ir-br-z (r l) ("bz") "to L if R is zero" (branch +o-bz+ r l))
(defir ir-br-if ((sense :flag) r l) ("bnz" "bz") "to L if R's being not zero is SENSE"
  (branch (:pick sense +o-bnz+ +o-bz+) r l))
(defir ir-jump (r) ("jr") "go to the address in R" (word +o-jr+ 0 0 r 0))
(defir ir-call-label (l) ("call") "call the function at label L" (branch +o-call+ 0 l))
(defir ir-call-reg (r sig) ("callr") "call the function at the address in R (SIG: optional 1-based host signature)" (word +o-callr+ 0 0 r sig))
(defir ir-call-host (k) ("hcall") "call entry K of the host table" (imm32 +o-hcall+ 0 k))
(defir ir-sys (k) ("sys") "the system call K" (imm32 +o-sys+ 0 k))
(defir ir-halt () ("halt") "no way on" (word +o-halt+ 0 0 0 0))

;;; ---- what an operation says to the optimizer (opt.lisp) ------------------------------------------------

(defir ir-volatile () () "the last access is volatile: never forwarded or removed" (opt-mark-last +of-vol+))
(defir ir-result-extension (w) () "the last call's result is extended from width W"
  (opt-mark-last (* +of-result+ (+ w 1))))
(defir ir-saved-slot () () "the last access keeps a value across a call" (opt-mark-last +of-save+))

(defir ir-kept-slot () () "the last access keeps an object's register across a call"
  (opt-mark-last (logior +of-save+ +of-keep+)))
(defir ir-address-of (k) () "the last word's address stands for K (opt.lisp)" (opt-mark-addr k))
(defir ir-transfer (way (w :w) r base off) ("ld" "st") "R to BASE + OFF (+ir-save+) or back (+ir-restore+)"
  (lmem way w r base off))
(defir ir-lea-word (d base off) () "the word IR-LEA would write, to find one that was" (opt-pack +o-addi+ 0 d base off))
(defir ir-store-word ((w :w) src base off) () "the word IR-STORE would write" (opt-pack +o-st+ w off base src))

(defir ir-pin-label (l) () "L is reached by a way the words do not show" (opt-mark-pinned-lab l))
(defir ir-function-begin () () "a function's words start" (opt-fn-begin))
(defir ir-function-end (dbg) () "they end: the optimizer runs (DBG: its first line entry)" (opt-fn-end dbg))

;; keep's direction (lreg.lisp): the opcodes, so that a front end names none
(defconstant +ir-save+ +o-st+ "a value kept: a store")
(defconstant +ir-restore+ +o-ld+ "a value back: a load")
