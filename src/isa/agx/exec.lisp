;;;; exec.lisp - the AGX shader ISA as a guest: a SIMD group's 32 threads, their registers, and each instruction's meaning.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The state ([APPLEGPU] applegpu.py's corestate, [MESAAGX] AGX2.xml): each thread has 256 16-bit halves of
;;;; registers (r0 is halves 0 and 1; r0l, half 0, is the nesting counter of the control flow) and an
;;;; execution bit; the SIMD group shares 512 halves of uniform registers and the program counter. A thread
;;;; is live from its launch to the group's stop. An instruction runs in one of three ways (DEFAGXSEM):
;;;;   :lane  on each live thread whose execution bit is 1 (the ALU, memory)
;;;;   :live  on each live thread (the control flow: if, else, while, pop_exec set r0l, then the execution bit
;;;;          is r0l = 0, as applegpu's pseudocode says)
;;;;   :once  once for the group (jumps on the execution bits, wait, stop, barriers)
;;;; Its operands read and write through the tables (gen/isa.lisp): the case of the operand's encoding its bits
;;;; match, its size (16, 32 or 64 bits from the size32 and size64 modifiers or the case's size property), and
;;;; its extension (a set sx modifier, a clear zx modifier or a "signed" immediate sign-extends, else 0
;;;; extends). The bodies use (src N) (src-sext N) (src-bits N) (dst N V) (mod NAME) (imm NAME), and for an
;;;; operand of one case (opnd-val KEY N) (opnd-mod KEY N NAME), KEY :dests or :srcs.
;;;;
;;;; An alias (shl, shr, ...) is its base instruction with fixed parts: it runs the base's meaning on the base's
;;;; operands, unless it has its own (uniform_store, update_exec). An instruction with no meaning here, an
;;;; operand case or a modifier value the bodies do not give is refused: the group stops, and the first refusal
;;;; is kept (*AGX-REFUSAL*: its code, *AGX-REFUSAL-ARG*: the instruction's index or the value) and counted
;;;; (*AGX-REFUSALS*). (agx-insns-not-described) lists the instructions without a meaning.
;;;; UNVERIFIED: no run on Apple hardware; the meanings are applegpu's pseudocode where Mesa gives none.

(in-package :isa.agx)

(defisa agx :width 128 :endian :little :state agx
  :doc "Apple AGX (G13) shaders, from Mesa's AGX2.xml and applegpu's semantics")

(defconstant +agx-simd+ 32)

;;; one thread
(defstruct (agx (:conc-name agx-))
  (r (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (256)))
  (live 0 :type (unsigned-byte 1))
  (exec 0 :type (unsigned-byte 1))
  ;; the special registers mfsr reads, by number (the "sr" enumeration); *AGX-SR-KNOWN* says which are given
  (srs (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  ;; per-thread stack pointer (byte offset into *AGX-STACK*), fragment state (coverage, depth, stencil, coords)
  (sp 0 :type (unsigned-byte 32))
  (sample-mask #xFFFF :type (unsigned-byte 16))
  (depth 0 :type (unsigned-byte 32))
  (stencil 0 :type (unsigned-byte 16))
  (frag-x 0 :type (unsigned-byte 32))
  (frag-y 0 :type (unsigned-byte 32)))

(declaim (type (simple-array (unsigned-byte 16) (512)) *agx-uniforms*)
         (type (simple-array agx (32)) *agx-lanes*)
         (type (simple-array (unsigned-byte 8) (65536)) *agx-local-mem*)
         (type (simple-array (unsigned-byte 8) (131072)) *agx-stack*)
         (type (simple-array (unsigned-byte 32) (8192)) *agx-spill*)
         (type (simple-array (unsigned-byte 64) (32)) *agx-call-stack* *agx-scratch* *agx-scratch2*)
         (type (simple-array (unsigned-byte 64) (128)) *agx-ts* *agx-ss*)
         (type (simple-array (unsigned-byte 32) (1024)) *agx-tile-mem*)
         (type (simple-array (unsigned-byte 32) (2048)) *agx-varyings*)
         (type (simple-array (unsigned-byte 32) (768)) *agx-cf*)
         (type (unsigned-byte 32) *agx-refusal* *agx-refusals* *agx-steps*
               *agx-call-depth* *agx-trapped* *agx-doorbell* *agx-doorbell-count*
               *agx-skip-doorbell* *agx-no-varyings*)
         (type (unsigned-byte 64) *agx-refusal-arg* *agx-pc* *agx-next*))
(defvar *agx-uniforms* (make-array 512 :element-type '(unsigned-byte 16) :initial-element 0))
(defvar *agx-lanes* (let ((v (make-array 32))) (dotimes (i 32 v) (setf (aref v i) (make-agx)))))
(defvar *agx-local-mem* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *agx-stack* (make-array 131072 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *agx-spill* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *agx-call-stack* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *agx-scratch* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *agx-scratch2* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *agx-ts* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *agx-ss* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *agx-tile-mem* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *agx-varyings* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *agx-cf* (make-array 768 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *agx-refusal* 0)
(defvar *agx-refusal-arg* 0)
(defvar *agx-pc* 0)
(defvar *agx-next* 0)
(defvar *agx-refusals* 0)
(defvar *agx-steps* 0)
(defvar *agx-call-depth* 0)
(defvar *agx-trapped* 0)
(defvar *agx-doorbell* 0)
(defvar *agx-doorbell-count* 0)
(defvar *agx-skip-doorbell* 0)
(defvar *agx-no-varyings* 0)
(defmacro agx-u (cpu) (declare (ignore cpu)) '*agx-uniforms*)

;;; the register files (docs/norm.md, topic 1): halves, as the encodings count them
(defregs agx
  (gpr :count 256 :width 16 :role :gpr :slot agx-r)
  (uniform :count 512 :width 16 :slot agx-u :uniform t))

;;; what is refused, by code
(defconstant +agx-refuse-insn+ 1)        ; an instruction with no meaning here: the arg is its index
(defconstant +agx-refuse-illegal+ 2)     ; no instruction matches: the arg is the pc
(defconstant +agx-refuse-operand+ 3)     ; an operand's bits match no case the bodies give
(defconstant +agx-refuse-sr+ 4)          ; a special register the launch does not give: the arg is its number
(defconstant +agx-refuse-saturate+ 5)    ; iadd's or imadd's saturation
(defconstant +agx-refuse-format+ 6)      ; a load's or store's format other than i8, i16, i32 or f16's bits
(defconstant +agx-refuse-short+ 7)       ; a load or store in its short form (no mask)
(defconstant +agx-refuse-cond+ 8)        ; a compare's condition 3
(defconstant +agx-refuse-steps+ 9)       ; the group ran past its step limit
(defconstant +agx-refuse-barrier+ 10)    ; a threadgroup barrier with more than one SIMD group a group
(defconstant +agx-refuse-imm-sx+ 11)     ; sx on an immediate (Mesa never sets it, nothing says what it does)
(defconstant +agx-refuse-shift+ 12)      ; a shift modifier past lsl 4

(defun agx-refuse (code arg)
  (declare (type (unsigned-byte 32) code) (type (unsigned-byte 64) arg))
  (when (= *agx-refusal* 0) (setq *agx-refusal* code *agx-refusal-arg* arg))
  (setq *agx-refusals* (wrap 32 (1+ *agx-refusals*))))

;;; ---- registers by halves

(defun agx-gpr-read (cpu idx n)
  "N halves (1, 2 or 4) from half IDX, the first the lowest"
  (declare (type agx cpu) (type (unsigned-byte 32) idx n))
  (with-isa (agx)
    (let ((v 0))
      (declare (type (unsigned-byte 64) v))
      (dotimes (k n v) (setq v (logior v (ash (the (unsigned-byte 64) (reg gpr (logand (+ idx k) 255))) (* 16 k))))))))

(defun agx-gpr-write (cpu idx n v)
  (declare (type agx cpu) (type (unsigned-byte 32) idx n) (type (unsigned-byte 64) v))
  (with-isa (agx)
    (dotimes (k n) (set-reg gpr (logand (+ idx k) 255) (ldb (byte 16 (* 16 k)) v)))))

(defun agx-uni-read (cpu idx n)
  (declare (type agx cpu) (type (unsigned-byte 32) idx n) (ignorable cpu))
  (with-isa (agx)
    (let ((v 0))
      (declare (type (unsigned-byte 64) v))
      (dotimes (k n v) (setq v (logior v (ash (the (unsigned-byte 64) (reg uniform (logand (+ idx k) 511))) (* 16 k))))))))

(defun agx-uni-write (cpu idx n v)
  (declare (type agx cpu) (type (unsigned-byte 32) idx n) (type (unsigned-byte 64) v) (ignorable cpu))
  (with-isa (agx)
    (dotimes (k n) (set-reg uniform (logand (+ idx k) 511) (ldb (byte 16 (* 16 k)) v)))))

(defun agx-sext64 (v bits)
  "V's low BITS bits sign-extended to 64 bits"
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) bits))
  (if (>= bits 64) v (wrap 64 (sext bits (ldb (byte bits 0) v)))))

;;; ---- the special registers a launch gives (cdm.lisp fills them)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *agx-sr-given*
    '("threadgroup_in_grid_x" "threadgroup_in_grid_y" "threadgroup_in_grid_z"
      "threads_per_threadgroup_x" "threads_per_threadgroup_y" "threads_per_threadgroup_z"
      "dispatch_threads_per_threadgroup_x" "dispatch_threads_per_threadgroup_y" "dispatch_threads_per_threadgroup_z"
      "thread_in_threadgroup_x" "thread_in_threadgroup_y" "thread_in_threadgroup_z" "thread_index_in_threadgroup"
      "thread_index_in_simdgroup" "simdgroup_index_in_threadgroup" "thread_in_grid_x" "thread_in_grid_y"
      "thread_in_grid_z")
    "the special registers of a compute launch the guest gives each thread")
  (defun agx-sr-mask ()
    (reduce #'logior (mapcar (lambda (n) (ash 1 (agx-enum-value "sr" n))) *agx-sr-given*))))

(defmacro agx-sr-number (name) (agx-enum-value "sr" name))
(defmacro agx-sr-given-mask () (agx-sr-mask))

(defun agx-sr (cpu n)
  (declare (type agx cpu) (type (unsigned-byte 32) n))
  (if (logbitp (logand n 127) (agx-sr-given-mask))
      (aref (agx-srs cpu) (logand n 127))
      (progn (agx-refuse +agx-refuse-sr+ n) 0)))

;;; ---- a compare (the "icond" enumeration: bits 0-1 the test, bit 2 signed, bit 3 the inverse)

(defun agx-icmp (c a asz b bsz)
  "1 when A (ASZ bits) and B (BSZ bits) compare as condition C, else 0"
  (declare (type (unsigned-byte 32) c asz bsz) (type (unsigned-byte 64) a b))
  (let* ((signed (logbitp 2 c))
         (x (if signed (sext asz (ldb (byte asz 0) a)) (ldb (byte asz 0) a)))
         (y (if signed (sext bsz (ldb (byte bsz 0) b)) (ldb (byte bsz 0) b)))
         (op (logand c 3))
         (r (cond ((= op 0) (= x y)) ((= op 1) (< x y)) ((= op 2) (> x y))
                  (t (agx-refuse +agx-refuse-cond+ c) nil))))
    (if (logbitp 3 c) (if r 0 1) (if r 1 0))))

;;; ---- floating-point helpers (IEEE binary32 / binary16 bits, AGX 8-bit minifloat, fcond)

(defun agx-minifloat-f32 (imm)
  "Decode AGX 8-bit minifloat (sign:1, exp:3, mant:4; Mesa agx_minifloat.h) to IEEE binary32 bits"
  (declare (type (unsigned-byte 32) imm))
  (let ((sign (ldb (byte 1 7) imm))
        (exp (ldb (byte 3 4) imm))
        (mant (ldb (byte 4 0) imm)))
    (declare (type (unsigned-byte 32) sign exp mant))
    (cond ((/= exp 0)
           (logior (ash sign 31) (ash (+ exp 124) 23) (ash mant 19)))
          ((= mant 0)
           (ash sign 31))
          (t
           (let ((k (cond ((logbitp 3 mant) 3)
                          ((logbitp 2 mant) 2)
                          ((logbitp 1 mant) 1)
                          (t 0))))
             (declare (type (unsigned-byte 32) k))
             (logior (ash sign 31)
                     (ash (+ k 121) 23)
                     (ash (logand mant (1- (ash 1 k))) (- 23 k))))))))

(defun agx-f32-sat (v sat)
  "Clamp binary32 V to [0.0, 1.0] when SAT = 1 (NaN clamps to +0.0)"
  (declare (type (unsigned-byte 32) v sat))
  (if (= sat 0)
      v
      (cond ((fnan-p :f32 v) 0)
            ((= (flt :f32 v 0) 1) 0)
            ((= (flt :f32 #x3F800000 v) 1) #x3F800000)
            (t v))))

(defun agx-f16-sat (v sat)
  "Clamp binary16 V to [0.0, 1.0] when SAT = 1 (NaN clamps to +0.0)"
  (declare (type (unsigned-byte 32) v sat))
  (let ((h (logand v #xFFFF)))
    (declare (type (unsigned-byte 32) h))
    (if (= sat 0)
        h
        (cond ((fnan-p :f16 h) 0)
              ((= (flt :f16 h 0) 1) 0)
              ((= (flt :f16 #x3C00 h) 1) #x3C00)
              (t h)))))

(defun agx-f32-to-dst (v dst-bits)
  (declare (type (unsigned-byte 32) v dst-bits))
  (if (= dst-bits 16) (fcvt :f16 :f32 :rne v) v))

(defun agx-fcmp (c a b)
  "1 when binary32 A and B compare as AGX fcond C (bit 3 inverts), else 0"
  (declare (type (unsigned-byte 32) c a b))
  (let* ((op (logand c 7))
         (unord (= (funord :f32 a b) 1))
         (r (cond ((= op 0) (and (not unord) (= (feq :f32 a b) 1)))
                  ((= op 1) (and (not unord) (= (flt :f32 a b) 1)))
                  ((= op 2) (and (not unord) (= (flt :f32 b a) 1)))
                  ((= op 3) (or (= (flt :f32 a b) 1) (fnan-p :f32 b)))
                  ((= op 5) (and (not unord) (= (fle :f32 b a) 1)))
                  ((= op 6) (and (not unord) (= (fle :f32 a b) 1)))
                  ((= op 7) (or (= (flt :f32 b a) 1) (fnan-p :f32 b)))
                  (t (agx-refuse +agx-refuse-cond+ c) nil))))
    (if (logbitp 3 c) (if r 0 1) (if r 1 0))))

(defun agx-rsqrts (x)
  "Special reciprocal square root used for fsqrt(x) = x * rsqrts(x) (Mesa agx_compile.c)"
  (declare (type (unsigned-byte 32) x))
  (cond ((fnan-p :f32 x) (fdefault-nan :f32))
        ((fzero-p :f32 x) x)
        ((= (fsign :f32 x) 1) (fdefault-nan :f32))
        ((finf-p :f32 x) x)
        (t (fdiv :f32 :rne #x3F800000 (fsqrt :f32 :rne x)))))

(defun agx-sinr (x)
  "AGX sin_pt_1: fold quadrant angle X (in [0, 4) mod 4) into [-1, 1]"
  (declare (type (unsigned-byte 32) x))
  (if (or (fnan-p :f32 x) (finf-p :f32 x))
      (fdefault-nan :f32)
      (let* ((turns (fround-int :f32 :rdn (fmul :f32 :rne x #x3E800000)))
             (q (fsub :f32 :rne x (fmul :f32 :rne turns #x40800000))))
        (declare (type (unsigned-byte 32) turns q))
        (cond ((= (fle :f32 q #x3F800000) 1) q)
              ((= (fle :f32 q #x40400000) 1) (fsub :f32 :rne #x40000000 q))
              (t (fsub :f32 :rne q #x40800000))))))

(defun agx-sinc (x)
  "AGX sin_pt_2: sin(x * pi/2) / x, with sinc(0) = pi/2, so sinc(sinr(q)) * sinr(q) = sin(q * pi/2)"
  (declare (type (unsigned-byte 32) x))
  (cond ((or (fnan-p :f32 x) (finf-p :f32 x)) (fdefault-nan :f32))
        ((fzero-p :f32 x) #x3FC90FDB)
        (t (fdiv :f32 :rne (fsin :f32 (fmul :f32 :rne x #x3FC90FDB)) x))))

(defun agx-bitrev32 (x)
  (declare (type (unsigned-byte 32) x))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (dotimes (i 32 r)
      (when (logbitp i x) (setq r (logior r (ash 1 (- 31 i))))))))

(defun agx-ffs32 (x)
  "0-based index of most significant set bit of 32-bit X (Mesa nir_op_ufind_msb), or #xFFFFFFFF if 0"
  (declare (type (unsigned-byte 32) x))
  (let ((r #xFFFFFFFF))
    (declare (type (unsigned-byte 32) r))
    (dotimes (i 32 r)
      (when (logbitp i x) (setq r i)))))

(defun agx-intl (a b)
  "Morton interleave low 16 bits of A (even bits) and B (odd bits) into 32 bits"
  (declare (type (unsigned-byte 32) a b))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (dotimes (i 16 r)
      (when (logbitp i a) (setq r (logior r (ash 1 (* 2 i)))))
      (when (logbitp i b) (setq r (logior r (ash 1 (1+ (* 2 i)))))))))

(defun agx-int-to-f (signed-p in-bits val dst-bits rm)
  (declare (type (unsigned-byte 32) signed-p in-bits dst-bits rm)
           (type (unsigned-byte 64) val))
  (let* ((u (ldb (byte in-bits 0) val))
         (iv (if (= signed-p 1) (sext in-bits u) u)))
    (if (= dst-bits 16)
        (if (= rm 0) (int-to-f :f16 :rtz iv) (int-to-f :f16 :rne iv))
        (if (= rm 0) (int-to-f :f32 :rtz iv) (int-to-f :f32 :rne iv)))))

(defun agx-f-to-u16 (src-bits val rm)
  (declare (type (unsigned-byte 32) src-bits rm) (type (unsigned-byte 64) val))
  (let ((fv (if (= src-bits 16) (fcvt :f32 :f16 :rne (logand val #xFFFF)) (logand val #xFFFFFFFF))))
    (declare (type (unsigned-byte 32) fv))
    (wrap 16 (if (= rm 0) (fcvt-to-int :f32 :rtz fv 0 #xFFFF) (fcvt-to-int :f32 :rne fv 0 #xFFFF)))))

(defun agx-f-to-s16 (src-bits val rm)
  (declare (type (unsigned-byte 32) src-bits rm) (type (unsigned-byte 64) val))
  (let ((fv (if (= src-bits 16) (fcvt :f32 :f16 :rne (logand val #xFFFF)) (logand val #xFFFFFFFF))))
    (declare (type (unsigned-byte 32) fv))
    (wrap 16 (if (= rm 0) (fcvt-to-int :f32 :rtz fv -32768 32767) (fcvt-to-int :f32 :rne fv -32768 32767)))))

(defun agx-f-to-u32 (src-bits val rm)
  (declare (type (unsigned-byte 32) src-bits rm) (type (unsigned-byte 64) val))
  (let ((fv (if (= src-bits 16) (fcvt :f32 :f16 :rne (logand val #xFFFF)) (logand val #xFFFFFFFF))))
    (declare (type (unsigned-byte 32) fv))
    (wrap 32 (if (= rm 0) (fcvt-to-int :f32 :rtz fv 0 #xFFFFFFFF) (fcvt-to-int :f32 :rne fv 0 #xFFFFFFFF)))))

(defun agx-f-to-s32 (src-bits val rm)
  (declare (type (unsigned-byte 32) src-bits rm) (type (unsigned-byte 64) val))
  (let ((fv (if (= src-bits 16) (fcvt :f32 :f16 :rne (logand val #xFFFF)) (logand val #xFFFFFFFF))))
    (declare (type (unsigned-byte 32) fv))
    (wrap 32 (if (= rm 0)
                 (fcvt-to-int :f32 :rtz fv -2147483648 2147483647)
                 (fcvt-to-int :f32 :rne fv -2147483648 2147483647)))))

;;; ---- the meanings: a registry the executor's dispatch reads when the kit is built

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *agx-sems* nil "((name kind body) ...)")

  (defun agx-sem (name) (find name *agx-sems* :key #'first :test #'string=))
  (defun agx-sem-names () (sort (mapcar #'first *agx-sems*) #'string<))

  (defun agx-alias-base (spec)
    "the instruction an alias specialises: the most specific non-alias whose fixed bits the alias's include"
    (destructuring-bind (amask . aval) (agx-prop spec :exact)
      (let ((best nil))
        (dolist (s (agx-insn-list) best)
          (unless (or (agx-prop s :alias) (eq s spec))
            (destructuring-bind (m . v) (agx-prop s :exact)
              (when (and (= (logand amask m) m) (= (logand aval m) v)
                         (equal (agx-prop s :lengths) (agx-prop spec :lengths))
                         (or (null best) (> (logcount m) (logcount (car (agx-prop best :exact))))))
                (setq best s))))))))

  (defun agx-exec-spec (spec)
    "the spec whose meaning and operands SPEC runs with, or nil"
    (cond ((agx-sem (first spec)) spec)
          ((agx-prop spec :alias)
           (let ((b (agx-alias-base spec))) (and b (agx-sem (first b)) b)))
          (t nil)))

  (defun agx-insns-not-described ()
    (loop for s in (agx-insn-list) unless (agx-exec-spec s) collect (first s)))

  ;; ---- an operand's forms

  (defun agx-case-kind (c)
    (let ((imm (getf c :imm)))
      (if (null imm)
          :none
          (let ((n (first imm)))
            (cond ((string= n "reg") :reg)
                  ((string= n "uniform") :uniform)
                  ((string= n "imm") :imm)
                  ((string= n "fimm") :fimm)
                  ((string= n "ts") :ts)
                  ((string= n "ss") :ss)
                  ((string= n "cf") :cf)
                  (t (error "AGX operand case of immediate ~S: no kind" n)))))))

  (defun agx-case-mod (c name) (find name (getf c :mods) :key #'first :test #'string=))

  (defun agx-case-size-form (c o)
    (let ((k (agx-case-kind c)))
      (cond ((eq k :none) 0)
            ((eq k :fimm) 32)
            (t (let ((ps (agx-size-of-props (getf c :props)))
                     (m64 (agx-case-mod c "size64")) (m32 (agx-case-mod c "size32")))
                 (let ((base (or ps 16)))
                   (when m32 (setq base `(if (= ,(agx-extract-form o (third m32)) 1) 32 ,base)))
                   (when m64 (setq base `(if (= ,(agx-extract-form o (third m64)) 1) 64 ,base)))
                   base))))))

  (defun agx-case-index-form (c o)
    "the immediate of case C (the register's half, the uniform's half, the value), shifted"
    (let ((imm (getf c :imm)))
      (if (null imm)
          0
          (let ((f (agx-extract-form o (fourth imm))))
            (if (= (third imm) 0) f `(ash ,f ,(third imm)))))))

  (defun agx-case-value-form (c o)
    "the case's value read zero-extended (64 bits)"
    (let ((k (agx-case-kind c)))
      (if (eq k :none)
          0
          (let ((idx (agx-case-index-form c o)) (size (agx-case-size-form c o)))
            (ecase k
              (:reg `(agx-gpr-read cpu ,idx (floor ,size 16)))
              (:uniform `(agx-uni-read cpu ,idx (floor ,size 16)))
              (:fimm `(agx-minifloat-f32 ,idx))
              ((:imm :ts :ss :cf) idx))))))

  (defun agx-case-sext-p-form (c o)
    "a form true when the case's value sign-extends"
    (let ((sx (agx-case-mod c "sx")) (zx (agx-case-mod c "zx")) (imm (getf c :imm)))
      (cond ((null imm) nil)
            ((and sx (eq (agx-case-kind c) :imm))
             `(if (= ,(agx-extract-form o (third sx)) 1) (progn (agx-refuse +agx-refuse-imm-sx+ 0) nil) nil))
            (sx `(= ,(agx-extract-form o (third sx)) 1))
            (zx `(= ,(agx-extract-form o (third zx)) 0))
            ((string= (second imm) "signed") t)
            (t nil))))

  (defun agx-case-imm-bits (c)
    (let ((imm (getf c :imm)))
      (if (null imm) 1 (agx-bits-width (fourth imm)))))

  (defun agx-operand-of (spec key n)
    (let ((o (nth n (agx-prop spec key))))
      (unless o (error "~A has no ~(~A~) ~D" (first spec) key n))
      o))

  (defun agx-operand-cond (spec key n w per-case)
    "a COND over operand N of KEY of SPEC (from word W): for each case its fixed bits, then (PER-CASE case o)"
    (destructuring-bind (enc bits &rest r) (agx-operand-of spec key n)
      (declare (ignore r))
      (let ((o (gensym "O")))
        `(let ((,o ,(agx-extract-form w bits)))
           (declare (ignorable ,o))
           (cond ,@(mapcar (lambda (c)
                             (destructuring-bind (mask . val) (getf c :exact)
                               `(,(if (= mask 0) t `(= (logand ,o ,mask) ,val)) ,(funcall per-case c o))))
                           (agx-encoding enc))
                 (t (agx-refuse +agx-refuse-operand+ ,(logior (ash n 8) (if (eq key :dests) 0 128))) 0))))))

  (defun agx-operand-cond-idx (spec key n w per-case)
    "like AGX-OPERAND-COND, passing (case index o) to PER-CASE"
    (destructuring-bind (enc bits &rest r) (agx-operand-of spec key n)
      (declare (ignore r))
      (let ((o (gensym "O")))
        `(let ((,o ,(agx-extract-form w bits)))
           (declare (ignorable ,o))
           (cond ,@(loop for c in (agx-encoding enc) for idx from 0
                         collect (destructuring-bind (mask . val) (getf c :exact)
                                   `(,(if (= mask 0) t `(= (logand ,o ,mask) ,val)) ,(funcall per-case c idx o))))
                 (t (agx-refuse +agx-refuse-operand+ ,(logior (ash n 8) (if (eq key :dests) 0 128))) 0))))))

  (defun agx-src-form (spec n w mode)
    (agx-operand-cond spec :srcs n w
      (lambda (c o)
        (ecase mode
          (:bits (agx-case-size-form c o))
          (:raw (agx-case-value-form c o))
          (:reg (agx-case-index-form c o))
          (:sext (let ((size (if (eq (agx-case-kind c) :imm) (agx-case-imm-bits c) (agx-case-size-form c o))))
                   (if (= (if (numberp size) size 32) 0) 0 `(agx-sext64 ,(agx-case-value-form c o) ,size))))
          (:value (let ((p (agx-case-sext-p-form c o))
                        (size (if (eq (agx-case-kind c) :imm) (agx-case-imm-bits c) (agx-case-size-form c o))))
                    (cond ((null p) (agx-case-value-form c o))
                          ((eq p t) `(agx-sext64 ,(agx-case-value-form c o) ,size))
                          (t (let ((v (gensym "V")))
                               `(let ((,v ,(agx-case-value-form c o)))
                                  (if ,p (agx-sext64 ,v ,size) ,v)))))))))))

  (defun agx-fsrc-form (spec n w fmt)
    "Read float/half source N as :f32 (FMT=:f32) or :f16 (FMT=:f16) bits with abs then neg applied"
    (agx-operand-cond spec :srcs n w
      (lambda (c o)
        (let* ((k (agx-case-kind c))
               (mabs (agx-case-mod c "abs"))
               (mneg (agx-case-mod c "neg"))
               (m32 (agx-case-mod c "size32"))
               (v (gensym "FV"))
               (raw (cond ((eq k :fimm)
                           (let ((idx (agx-case-index-form c o)))
                             (if (eq fmt :f16)
                                 `(fcvt :f16 :f32 :rne (agx-minifloat-f32 ,idx))
                                 `(agx-minifloat-f32 ,idx))))
                          ((eq fmt :f16)
                           `(logand ,(agx-case-value-form c o) #xFFFF))
                          (m32
                           (let ((sz (gensym "SZ")) (rd (gensym "RD")))
                             `(let* ((,sz ,(agx-extract-form o (third m32)))
                                     (,rd ,(let ((idx (agx-case-index-form c o)))
                                             (ecase k
                                               (:reg `(agx-gpr-read cpu ,idx (if (= ,sz 1) 2 1)))
                                               (:uniform `(agx-uni-read cpu ,idx (if (= ,sz 1) 2 1)))))))
                                (if (= ,sz 1) (logand ,rd #xFFFFFFFF) (fcvt :f32 :f16 :rne (logand ,rd #xFFFF))))))
                          (t
                           `(logand ,(agx-case-value-form c o) #xFFFFFFFF)))))
          `(let ((,v ,raw))
             (declare (type (unsigned-byte 32) ,v))
             ,@(when mabs `((when (= ,(agx-extract-form o (third mabs)) 1) (setq ,v (fabs ,fmt ,v)))))
             ,@(when mneg `((when (= ,(agx-extract-form o (third mneg)) 1) (setq ,v (fneg ,fmt ,v)))))
             ,v)))))

  (defun agx-dst-bits-form (spec n w)
    (agx-operand-cond spec :dests n w (lambda (c o) (agx-case-size-form c o))))

  (defun agx-dst-form (spec n w value)
    (let ((v (gensym "V")))
      `(let ((,v ,value))
         (declare (type (unsigned-byte 64) ,v))
         ,(agx-operand-cond spec :dests n w
            (lambda (c o)
              (let ((k (agx-case-kind c)))
                (if (eq k :none)
                    nil
                    (let ((idx (agx-case-index-form c o)) (size (agx-case-size-form c o)))
                      (ecase k
                        (:reg `(agx-gpr-write cpu ,idx (floor ,size 16) ,v))
                        (:uniform `(agx-uni-write cpu ,idx (floor ,size 16) ,v))
                        (:ts `(setf (aref *agx-ts* (logand ,idx 127)) ,v))
                        (:ss `(setf (aref *agx-ss* (logand ,idx 127)) ,v)))))))))))

  (defun agx-named-form (spec key name w)
    (let ((p (find name (agx-prop spec key) :key #'first :test #'string=)))
      (unless p (error "~A has no ~(~A~) ~S" (first spec) key name))
      (if (eq key :imms)
          (let ((f (agx-extract-form w (fourth p))))
            (cond ((string= (second p) "signed") `(sext ,(agx-bits-width (fourth p)) ,f))
                  ((= (third p) 0) f)
                  (t `(ash ,f ,(third p)))))
          (agx-extract-form w (third p)))))

  (defun agx-one-case (spec key n)
    (let ((cs (agx-encoding (first (agx-operand-of spec key n)))))
      (unless (every (lambda (c) (equal (getf c :imm) (getf (first cs) :imm))) cs)
        (error "~A's ~(~A~) ~D has ~D cases of other immediates: OPND-VAL takes one" (first spec) key n (length cs)))
      (first cs)))

  (defun agx-sem-expand (form spec w)
    "FORM with the operand accessors of SPEC's word W put in"
    (cond ((atom form) form)
          ((eq (first form) 'quote) form)
          ((member (first form) '(src src-sext src-bits src-raw src-reg))
           (agx-src-form spec (second form) w
                         (ecase (first form) (src :value) (src-sext :sext) (src-bits :bits)
                                (src-raw :raw) (src-reg :reg))))
          ((eq (first form) 'src-case)
           (agx-operand-cond-idx spec :srcs (second form) w (lambda (c idx o) (declare (ignore c o)) idx)))
          ((eq (first form) 'fsrc) (agx-fsrc-form spec (second form) w :f32))
          ((eq (first form) 'hsrc) (agx-fsrc-form spec (second form) w :f16))
          ((eq (first form) 'dst-bits) (agx-dst-bits-form spec (second form) w))
          ((eq (first form) 'dst) (agx-dst-form spec (second form) w (agx-sem-expand (third form) spec w)))
          ((eq (first form) 'mod) (agx-named-form spec :mods (second form) w))
          ((eq (first form) 'imm) (agx-named-form spec :imms (second form) w))
          ((eq (first form) 'has-mod)
           (if (find (second form) (agx-prop spec :mods) :key #'first :test #'string=) t nil))
          ((eq (first form) 'opnd-val)
           (destructuring-bind (key n) (rest form)
             (let ((c (agx-one-case spec key n)) (o (gensym "O")))
               `(let ((,o ,(agx-extract-form w (second (agx-operand-of spec key n)))))
                  (declare (ignorable ,o))
                  ,(agx-case-index-form c o)))))
          ((eq (first form) 'opnd-mod)
           (destructuring-bind (key n name) (rest form)
             (let* ((c (agx-one-case spec key n)) (m (agx-case-mod c name)) (o (gensym "O")))
               (unless m (error "~A's ~(~A~) ~D has no modifier ~S" (first spec) key n name))
               `(let ((,o ,(agx-extract-form w (second (agx-operand-of spec key n)))))
                  ,(agx-extract-form o (third m))))))
          (t (mapcar (lambda (x) (agx-sem-expand x spec w)) form)))))

(defmacro defagxsem (name kind &body body)
  "the meaning of instruction NAME (gen/isa.lisp), run as KIND (:lane :live :once)"
  (agx-insn name)
  (unless (member kind '(:lane :live :once)) (error "DEFAGXSEM ~A: kind ~S" name kind))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *agx-sems* (cons '(,name ,kind ,body) (remove ,name *agx-sems* :key #'first :test #'string=)))
     ,name))

;;; ---- the meanings

(defun agx-shift-amount (s)
  "the shift modifier's left shift (the \"shift\" enumeration: 0 to lsl 4)"
  (declare (type (unsigned-byte 32) s))
  (if (> s 4) (progn (agx-refuse +agx-refuse-shift+ s) 0) s))

(defun agx-bitmask (m)
  "the bitfield instructions' mask of M bits, 0 for all 32"
  (declare (type (unsigned-byte 32) m))
  (if (= m 0) #xFFFFFFFF (1- (ash 1 m))))

(defun agx-shl64 (v s)
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) s))
  (if (>= s 64) 0 (wrap 64 (ash v s))))

(defun agx-shr64 (v s)
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) s))
  (if (>= s 64) 0 (ash v (- s))))

(defagxsem "mfsr" :lane (dst 0 (agx-sr cpu (mod "sr"))))
(defagxsem "ldimm16" :lane (dst 0 (imm "imm")))
(defagxsem "ldimm32" :lane (dst 0 (imm "imm")))

;; iadd: A + (B << shift); isub: A - (B << shift); imadd: A * B + (C << shift); imsub: A * B - (C << shift)
(defagxsem "iadd" :lane
  (when (= (mod "saturate") 1) (agx-refuse +agx-refuse-saturate+ 0))
  (dst 0 (wrap 64 (+ (src 0) (agx-shl64 (src 1) (agx-shift-amount (mod "shift")))))))
(defagxsem "isub" :lane
  (when (= (mod "saturate") 1) (agx-refuse +agx-refuse-saturate+ 0))
  (dst 0 (wrap 64 (- (src 0) (agx-shl64 (src 1) (agx-shift-amount (mod "shift")))))))
(defagxsem "imadd" :lane
  (when (= (mod "saturate") 1) (agx-refuse +agx-refuse-saturate+ 0))
  (dst 0 (wrap 64 (+ (wrap 64 (* (src 0) (src 1))) (agx-shl64 (src 2) (agx-shift-amount (mod "shift")))))))
(defagxsem "imsub" :lane
  (when (= (mod "saturate") 1) (agx-refuse +agx-refuse-saturate+ 0))
  (dst 0 (wrap 64 (- (wrap 64 (* (src 0) (src 1))) (agx-shl64 (src 2) (agx-shift-amount (mod "shift")))))))

;; the bitfield instructions on 32 bits, the shift (C & #x7F), the mask of "bitmask" bits (applegpu)
(defagxsem "bfi" :lane
  (let ((s (logand (src 2) #x7F)) (m (agx-bitmask (imm "bitmask"))))
    (dst 0 (logand #xFFFFFFFF (logior (logand (src 0) (lognot (agx-shl64 m s))) (agx-shl64 (logand (src 1) m) s))))))
(defagxsem "bfeil" :lane
  (let ((s (logand (src 2) #x7F)) (m (agx-bitmask (imm "bitmask"))))
    (dst 0 (logand #xFFFFFFFF (logior (logand (src 0) (lognot m)) (logand (agx-shr64 (src 1) s) m))))))
(defagxsem "extr" :lane
  (let ((s (logand (src 2) #x7F)) (m (agx-bitmask (imm "bitmask"))))
    (dst 0 (logand (agx-shr64 (logior (logand (src 0) #xFFFFFFFF) (ash (logand (src 1) #xFFFFFFFF) 32)) s) m))))
(defagxsem "asr" :lane
  (let ((s (logand (src 1) #x7F)))
    (dst 0 (wrap 64 (ash (sext 64 (src-sext 0)) (- (min s 63)))))))

;; the bit operations of two sources (the "binbitop" group) and one (the "unbitop" group)
(defagxsem "mov" :lane (dst 0 (src 0)))
(defagxsem "mov_a" :lane (dst 0 (src 0)))
(defagxsem "not" :lane (dst 0 (wrap 64 (lognot (src 0)))))
(defagxsem "not_a" :lane (dst 0 (wrap 64 (lognot (src 0)))))
(defagxsem "zero" :lane (dst 0 0))
(defagxsem "one" :lane (dst 0 #xFFFFFFFFFFFFFFFF))
(defagxsem "and" :lane (dst 0 (logand (src 0) (src 1))))
(defagxsem "or" :lane (dst 0 (logior (src 0) (src 1))))
(defagxsem "xor" :lane (dst 0 (logxor (src 0) (src 1))))
(defagxsem "nand" :lane (dst 0 (wrap 64 (lognot (logand (src 0) (src 1))))))
(defagxsem "nor" :lane (dst 0 (wrap 64 (lognot (logior (src 0) (src 1))))))
(defagxsem "xnor" :lane (dst 0 (wrap 64 (lognot (logxor (src 0) (src 1))))))
(defagxsem "andn1" :lane (dst 0 (logand (wrap 64 (lognot (src 0))) (src 1))))
(defagxsem "andn2" :lane (dst 0 (logand (src 0) (wrap 64 (lognot (src 1))))))
(defagxsem "orn1" :lane (dst 0 (logior (wrap 64 (lognot (src 0))) (src 1))))
(defagxsem "orn2" :lane (dst 0 (logior (src 0) (wrap 64 (lognot (src 1))))))

;; csel: C or D by the compare of A and B
(defagxsem "icsel" :lane
  (dst 0 (if (= (agx-icmp (mod "condition") (src-raw 0) (src-bits 0) (src-raw 1) (src-bits 1)) 1) (src 2) (src 3))))

;; the control flow on r0l ([APPLEGPU] applegpu.py: IfICmp, ElseICmp, WhileICmp, PopExec)
(defun agx-set-r0l (cpu v)
  (declare (type agx cpu) (type (unsigned-byte 32) v))
  (with-isa (agx)
    (set-reg gpr 0 (logand v #xFFFF))
    (setf (agx-exec cpu) (if (= (reg gpr 0) 0) 1 0))))

(defun agx-r0l (cpu)
  (declare (type agx cpu))
  (with-isa (agx) (reg gpr 0)))

(defagxsem "if_icmp" :live
  (let ((v (agx-r0l cpu)) (n (imm "nest")))
    (agx-set-r0l cpu (cond ((/= v 0) (+ v n))
                           ((= (agx-icmp (mod "cond") (src-raw 0) (src-bits 0) (src-raw 1) (src-bits 1)) 0) 1)
                           (t v)))))
(defagxsem "else_icmp" :live
  (let ((v (agx-r0l cpu)) (n (imm "nest")))
    (agx-set-r0l cpu (cond ((= v 0) n)
                           ((= v 1) (if (= (agx-icmp (mod "cond") (src-raw 0) (src-bits 0) (src-raw 1) (src-bits 1)) 1) 0 1))
                           (t v)))))
(defagxsem "while_icmp" :live
  (let ((v (agx-r0l cpu)) (n (imm "nest")))
    (agx-set-r0l cpu (if (< v n)
                         (if (= (agx-icmp (mod "cond") (src-raw 0) (src-bits 0) (src-raw 1) (src-bits 1)) 1) 0 n)
                         v))))
(defagxsem "pop_exec" :live
  (let ((v (agx-r0l cpu)) (n (imm "nest")))
    (agx-set-r0l cpu (if (> v n) (- v n) 0))))
(defagxsem "update_exec" :live (agx-set-r0l cpu (agx-r0l cpu)))

;; jumps on the group's execution bits: pc + offset (signed 32 bits, from this instruction)
(defagxsem "jmp_any" :once (when (agx-any-exec) (setq next (wrap 64 (+ pc (imm "offset"))))))
(defagxsem "jmp_none" :once (unless (agx-any-exec) (setq next (wrap 64 (+ pc (imm "offset"))))))

;; the scoreboard's wait: every load is done when it runs here
(defagxsem "wait" :once nil)
(defagxsem "stop" :once (agx-stop-all) (setq next 0))

;; the barriers: a group runs alone, its memory is coherent (cdm.lisp refuses a threadgroup of two SIMD groups
;; or more when the shader has a threadgroup barrier)
(defagxsem "barrier" :once (when (> *agx-simdgroups* 1) (agx-refuse +agx-refuse-barrier+ *agx-simdgroups*)))
(defagxsem "memory_barrier" :once nil)
(defagxsem "memory_barrier_2" :once nil)
(defagxsem "memory_barrier_3" :once nil)
(defagxsem "device_barrier_1" :once nil)
(defagxsem "device_barrier_2" :once nil)

;; device memory: the address is A + ((O << shift) + i) * the item's size, rounded down to it, for each i of the
;; mask; the values go to (come from) contiguous registers from R, 16 or 32 bits each (applegpu's
;; DeviceLoadInstructionDesc); a shift of 3 counts as 2
(defun agx-item-bytes (format)
  (declare (type (unsigned-byte 32) format))
  (cond ((= format 0) 1) ((= format 1) 2) ((= format 2) 4) ((= format 3) 2)
        (t (agx-refuse +agx-refuse-format+ format) 0)))

(defun agx-mem (cpu store base off shift format mask r size32)
  "a device load (STORE 0) or store (1) of thread CPU"
  (declare (type agx cpu) (type (unsigned-byte 64) base off) (type (unsigned-byte 32) store shift format mask r size32))
  (let* ((item (agx-item-bytes format)) (sh (if (= shift 3) 2 shift)) (halves (if (= size32 1) 2 1)) (k 0))
    (declare (type (unsigned-byte 32) item k))
    (cond ((= mask 0) (agx-refuse +agx-refuse-short+ 0))
          ((= item 0) nil)
          ((and (= item 4) (= size32 0)) (agx-refuse +agx-refuse-format+ format))
          (t (dotimes (i 4)
               (when (logbitp i mask)
                 (let ((a (logand (wrap 64 (+ base (wrap 64 (* (wrap 64 (+ (agx-shl64 off sh) i)) item))))
                                  (wrap 64 (lognot (- item 1))))))
                   (if (= store 1)
                       (agx-vm-write a item (agx-gpr-read cpu (+ r (* k halves)) halves))
                       (agx-gpr-write cpu (+ r (* k halves)) halves (agx-vm-read a item))))
                 (incf k)))))))

(defagxsem "load" :lane
  (agx-mem cpu 0 (src 0) (src 1) (mod "shift") (mod "format") (mod "mask") (opnd-val :dests 0)
           (opnd-mod :dests 0 "size32")))
(defagxsem "store" :lane
  (agx-mem cpu 1 (src 1) (src 2) (mod "shift") (mod "format") (mod "mask") (opnd-val :srcs 0)
           (opnd-mod :srcs 0 "size32")))

;; a register's halves to the uniform registers: as many halves as the mask has bits (Mesa's agx_pack.c: a
;; uniform store is 16-bit, its mask the halves)
(defagxsem "uniform_store" :lane
  (let ((n (logcount (logand (ash w -52) 15))) (u (opnd-val :dests 0)) (r (opnd-val :srcs 0)))
    (agx-uni-write cpu u n (agx-gpr-read cpu r n))))

;;; ---- conversions (Convert group)

(defagxsem "u8_to_f" :lane
  (dst 0 (agx-int-to-f 0 8 (src 0) (dst-bits 0) (mod "round"))))
(defagxsem "s8_to_f" :lane
  (dst 0 (agx-int-to-f 1 8 (src 0) (dst-bits 0) (mod "round"))))
(defagxsem "u16_to_f" :lane
  (dst 0 (agx-int-to-f 0 16 (src 0) (dst-bits 0) (mod "round"))))
(defagxsem "s16_to_f" :lane
  (dst 0 (agx-int-to-f 1 16 (src 0) (dst-bits 0) (mod "round"))))
(defagxsem "u32_to_f" :lane
  (dst 0 (agx-int-to-f 0 32 (src 0) (dst-bits 0) (mod "round"))))
(defagxsem "s32_to_f" :lane
  (dst 0 (agx-int-to-f 1 32 (src 0) (dst-bits 0) (mod "round"))))
(defagxsem "f_to_u16" :lane
  (dst 0 (agx-f-to-u16 (src-bits 0) (src-raw 0) (mod "round"))))
(defagxsem "f_to_s16" :lane
  (dst 0 (agx-f-to-s16 (src-bits 0) (src-raw 0) (mod "round"))))
(defagxsem "f_to_u32" :lane
  (dst 0 (agx-f-to-u32 (src-bits 0) (src-raw 0) (mod "round"))))
(defagxsem "f_to_s32" :lane
  (dst 0 (agx-f-to-s32 (src-bits 0) (src-raw 0) (mod "round"))))

;;; ---- high-half shift and bitfield operations (Shift/bitfield group)

(defagxsem "shlhi" :lane
  (let* ((s (logand (src 2) #x7F))
         (m (agx-bitmask (imm "bitmask")))
         (m-hi (logand #xFFFFFFFF (agx-shr64 (agx-shl64 m s) 32)))
         (ins (logand #xFFFFFFFF (agx-shr64 (agx-shl64 (logand (src 1) m) s) 32))))
    (dst 0 (logand #xFFFFFFFF (logior (logand (src 0) (lognot m-hi)) ins)))))

(defagxsem "shrhi" :lane
  (let* ((s (logand (src 2) #x7F))
         (m (agx-bitmask (imm "bitmask")))
         (shifted (logand #xFFFFFFFF (agx-shr64 (ash (logand (src 1) #xFFFFFFFF) 32) s))))
    (dst 0 (logand #xFFFFFFFF (logior (logand (src 0) (lognot m)) (logand shifted m))))))

(defagxsem "asrh" :lane
  (let* ((s (logand (src 2) #x7F))
         (m (agx-bitmask (imm "bitmask")))
         (pair (logior (logand (src 0) #xFFFFFFFF) (ash (logand (src 1) #xFFFFFFFF) 32))))
    (dst 0 (logand (wrap 64 (ash (sext 64 pair) (- (min s 63)))) m))))

;;; ---- floating-point binary and ternary ALU

(defagxsem "ffma" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (ffma :f32 :rne (fsrc 0) (fsrc 1) (fsrc 2)) (mod "saturate")) (dst-bits 0))))
(defagxsem "fadd" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (fadd :f32 :rne (fsrc 0) (fsrc 1)) (mod "saturate")) (dst-bits 0))))
(defagxsem "fmul" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (fmul :f32 :rne (fsrc 0) (fsrc 1)) (mod "saturate")) (dst-bits 0))))
(defagxsem "hfma" :lane
  (dst 0 (agx-f16-sat (ffma :f16 :rne (hsrc 0) (hsrc 1) (hsrc 2)) (mod "saturate"))))
(defagxsem "hadd" :lane
  (dst 0 (agx-f16-sat (fadd :f16 :rne (hsrc 0) (hsrc 1)) (mod "saturate"))))
(defagxsem "hmul" :lane
  (dst 0 (agx-f16-sat (fmul :f16 :rne (hsrc 0) (hsrc 1)) (mod "saturate"))))

;;; ---- integer unary and bit interleave (intunop, intl)

(defagxsem "bitrev" :lane (dst 0 (agx-bitrev32 (logand (src 0) #xFFFFFFFF))))
(defagxsem "popcnt" :lane (dst 0 (logcount (logand (src 0) #xFFFFFFFF))))
(defagxsem "ffs" :lane (dst 0 (agx-ffs32 (logand (src 0) #xFFFFFFFF))))
(defagxsem "intl" :lane (dst 0 (agx-intl (logand (src 0) #xFFFF) (logand (src 1) #xFFFF))))

;;; ---- floating-point unary and quad derivatives (funop group)

(defagxsem "floor" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (fround-int :f32 :rdn (fsrc 0)) (mod "saturate")) (dst-bits 0))))
(defagxsem "ceil" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (fround-int :f32 :rup (fsrc 0)) (mod "saturate")) (dst-bits 0))))
(defagxsem "trunc" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (fround-int :f32 :rtz (fsrc 0)) (mod "saturate")) (dst-bits 0))))
(defagxsem "rint" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (fround-int :f32 :rne (fsrc 0)) (mod "saturate")) (dst-bits 0))))
(defagxsem "rcp" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (fdiv :f32 :rne #x3F800000 (fsrc 0)) (mod "saturate")) (dst-bits 0))))
(defagxsem "rsqrt" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (fdiv :f32 :rne #x3F800000 (fsqrt :f32 :rne (fsrc 0))) (mod "saturate"))
                         (dst-bits 0))))
(defagxsem "rsqrts" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (agx-rsqrts (fsrc 0)) (mod "saturate")) (dst-bits 0))))
(defagxsem "log2" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (flog2 :f32 (fsrc 0)) (mod "saturate")) (dst-bits 0))))
(defagxsem "exp2" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (fexp2 :f32 (fsrc 0)) (mod "saturate")) (dst-bits 0))))
(defagxsem "sinr" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (agx-sinr (fsrc 0)) (mod "saturate")) (dst-bits 0))))
(defagxsem "sinc" :lane
  (dst 0 (agx-f32-to-dst (agx-f32-sat (agx-sinc (fsrc 0)) (mod "saturate")) (dst-bits 0))))

(defagxsem "dfdx" :once
  (dotimes (l +agx-simd+)
    (let ((cpu (aref *agx-lanes* l)))
      (setf (aref *agx-scratch* l) (fsrc 0))))
  (dotimes (l +agx-simd+)
    (let ((cpu (aref *agx-lanes* l)))
      (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
        (let ((lo (logand (aref *agx-scratch* (logand l #x1E)) #xFFFFFFFF))
              (hi (logand (aref *agx-scratch* (logior l 1)) #xFFFFFFFF)))
          (dst 0 (agx-f32-to-dst (agx-f32-sat (fsub :f32 :rne hi lo) (mod "saturate")) (dst-bits 0))))))))

(defagxsem "dfdy" :once
  (dotimes (l +agx-simd+)
    (let ((cpu (aref *agx-lanes* l)))
      (setf (aref *agx-scratch* l) (fsrc 0))))
  (dotimes (l +agx-simd+)
    (let ((cpu (aref *agx-lanes* l)))
      (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
        (let ((lo (logand (aref *agx-scratch* (logand l #x1D)) #xFFFFFFFF))
              (hi (logand (aref *agx-scratch* (logior l 2)) #xFFFFFFFF)))
          (dst 0 (agx-f32-to-dst (agx-f32-sat (fsub :f32 :rne hi lo) (mod "saturate")) (dst-bits 0))))))))

;;; ---- floating-point compare control flow and select

(defagxsem "if_fcmp" :live
  (let ((v (agx-r0l cpu)) (n (imm "nest")))
    (agx-set-r0l cpu (cond ((/= v 0) (+ v n))
                           ((= (agx-fcmp (mod "cond") (fsrc 0) (fsrc 1)) 0) 1)
                           (t v)))))
(defagxsem "else_fcmp" :live
  (let ((v (agx-r0l cpu)) (n (imm "nest")))
    (agx-set-r0l cpu (cond ((= v 0) n)
                           ((= v 1) (if (= (agx-fcmp (mod "cond") (fsrc 0) (fsrc 1)) 1) 0 1))
                           (t v)))))
(defagxsem "while_fcmp" :live
  (let ((v (agx-r0l cpu)) (n (imm "nest")))
    (agx-set-r0l cpu (if (< v n)
                         (if (= (agx-fcmp (mod "cond") (fsrc 0) (fsrc 1)) 1) 0 n)
                         v))))
(defagxsem "fcsel" :lane
  (dst 0 (if (= (agx-fcmp (mod "condition") (fsrc 0) (fsrc 1)) 1) (src 2) (src 3))))

;;; ---- trap, call, return, incomplete jump

(defun agx-all-exec ()
  "True when every live thread in the SIMD group has exec = 1 (and at least one is live)"
  (let ((any nil) (all t))
    (dotimes (l +agx-simd+ (and any all))
      (let ((cpu (aref *agx-lanes* l)))
        (when (= (agx-live cpu) 1)
          (setq any t)
          (when (= (agx-exec cpu) 0) (setq all nil)))))))

(defun agx-first-active-lane ()
  (let ((found 0))
    (declare (type (unsigned-byte 32) found))
    (dotimes (l +agx-simd+ found)
      (let ((cpu (aref *agx-lanes* l)))
        (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
          (return l))))))

(defun agx-call-push (ret-pc)
  (declare (type (unsigned-byte 64) ret-pc))
  (when (< *agx-call-depth* 32)
    (setf (aref *agx-call-stack* *agx-call-depth*) ret-pc)
    (setq *agx-call-depth* (1+ *agx-call-depth*))))

(defun agx-call-pop ()
  (if (> *agx-call-depth* 0)
      (progn (setq *agx-call-depth* (1- *agx-call-depth*))
             (aref *agx-call-stack* *agx-call-depth*))
      0))

(defagxsem "trap" :once
  (agx-stop-all)
  (setq *agx-trapped* 1 next 0))

(defagxsem "jmp_incomplete" :once
  (unless (agx-all-exec)
    (setq next (wrap 64 (+ pc (sext 8 (imm "offset")))))))

(defagxsem "call" :once
  (agx-call-push next)
  (setq next (wrap 64 (+ pc (imm "offset")))))

(defagxsem "call_reg" :once
  (let* ((cpu (aref *agx-lanes* (agx-first-active-lane)))
         (target (logand (src 0) #xFFFFFFFF)))
    (agx-call-push next)
    (setq next (logior (logand pc #xFFFFFFFF00000000) target))))

(defagxsem "ret" :once
  (if (> *agx-call-depth* 0)
      (setq next (agx-call-pop))
      (let* ((cpu (aref *agx-lanes* (agx-first-active-lane)))
             (target (logand (src 0) #xFFFFFFFF)))
        (if (= target 0)
            (progn (agx-stop-all) (setq next 0))
            (setq next (logior (logand pc #xFFFFFFFF00000000) target))))))

;;; ---- subgroup ballot, shuffle, quad/simd reductions and exclusive prefix scans

(defagxsem "icmp_ballot" :once
  (let ((all-mask 0) (qmode (mod "quad")) (c (mod "condition")))
    (declare (type (unsigned-byte 32) all-mask qmode c))
    (dotimes (l +agx-simd+)
      (let ((cpu (aref *agx-lanes* l)))
        (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1)
                   (= (agx-icmp c (src-raw 0) (src-bits 0) (src-raw 1) (src-bits 1)) 1))
          (setq all-mask (logior all-mask (ash 1 l))))))
    (dotimes (l +agx-simd+)
      (let ((cpu (aref *agx-lanes* l)))
        (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
          (dst 0 (if (= qmode 1) all-mask (ldb (byte 4 (logand l #x1C)) all-mask))))))))

(defagxsem "fcmp_ballot" :once
  (let ((all-mask 0) (qmode (mod "quad")) (c (mod "condition")))
    (declare (type (unsigned-byte 32) all-mask qmode c))
    (dotimes (l +agx-simd+)
      (let ((cpu (aref *agx-lanes* l)))
        (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1)
                   (= (agx-fcmp c (fsrc 0) (fsrc 1)) 1))
          (setq all-mask (logior all-mask (ash 1 l))))))
    (dotimes (l +agx-simd+)
      (let ((cpu (aref *agx-lanes* l)))
        (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
          (dst 0 (if (= qmode 1) all-mask (ldb (byte 4 (logand l #x1C)) all-mask))))))))

(defagxsem "shuffle" :once
  (dotimes (l +agx-simd+)
    (let ((cpu (aref *agx-lanes* l)))
      (setf (aref *agx-scratch* l) (src 0)
            (aref *agx-scratch2* l) (src 1))))
  (let ((qmode (mod "quad")) (rot (mod "rotate")) (op (mod "op")))
    (declare (type (unsigned-byte 32) qmode rot op))
    (let ((width (if (= qmode 1) 32 4)))
      (declare (type (unsigned-byte 32) width))
      (dotimes (l +agx-simd+)
        (let ((cpu (aref *agx-lanes* l)))
          (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
            (let* ((base (if (= qmode 1) 0 (logand l #x1C)))
                   (local (- l base))
                   (idx (logand (aref *agx-scratch2* l) 31))
                   (tlocal (cond ((= op 0) idx)
                                 ((= op 1) (logxor local idx))
                                 ((= op 2) (- local idx))
                                 (t (+ local idx))))
                   (val (cond ((= rot 1)
                               (aref *agx-scratch* (+ base (logand tlocal (1- width)))))
                              ((and (>= tlocal 0) (< tlocal width))
                               (aref *agx-scratch* (+ base tlocal)))
                              (t (aref *agx-scratch* l)))))
              (dst 0 val))))))))

(defun agx-subop-identity (op bits)
  "Identity element for AGX subgroup arithmetic subop OP at width BITS (16 or 32)"
  (declare (type (unsigned-byte 32) op bits))
  (let ((mask (if (= bits 16) #xFFFF #xFFFFFFFF)))
    (declare (type (unsigned-byte 32) mask))
    (cond ((= op 0) mask)
          ((= op 1) 0)
          ((= op 2) 0)
          ((= op 3) (if (= bits 16) #x3C00 #x3F800000))
          ((= op 4) 0)
          ((= op 5) (if (= bits 16) #x7C00 #x7F800000))
          ((= op 7) (if (= bits 16) #xFC00 #xFF800000))
          ((= op 16) 0)
          ((= op 20) (if (= bits 16) #x7FFF #x7FFFFFFF))
          ((= op 22) (if (= bits 16) #x8000 #x80000000))
          ((= op 28) mask)
          ((= op 30) 0)
          (t 0))))

(defun agx-subop-combine (op bits a b)
  "Binary reduction step for AGX subgroup arithmetic subop OP at width BITS (16 or 32)"
  (declare (type (unsigned-byte 32) op bits a b))
  (let* ((mask (if (= bits 16) #xFFFF #xFFFFFFFF))
         (x (logand a mask))
         (y (logand b mask)))
    (declare (type (unsigned-byte 32) mask x y))
    (cond ((= op 0) (logand x y))
          ((= op 1) (if (= bits 16) (fadd :f16 :rne x y) (fadd :f32 :rne x y)))
          ((= op 2) (logior x y))
          ((= op 3) (if (= bits 16) (fmul :f16 :rne x y) (fmul :f32 :rne x y)))
          ((= op 4) (logxor x y))
          ((= op 5) (if (= bits 16) (fminnum :f16 x y) (fminnum :f32 x y)))
          ((= op 7) (if (= bits 16) (fmaxnum :f16 x y) (fmaxnum :f32 x y)))
          ((= op 16) (logand (+ x y) mask))
          ((= op 20) (if (< (sext bits x) (sext bits y)) x y))
          ((= op 22) (if (> (sext bits x) (sext bits y)) x y))
          ((= op 28) (if (< x y) x y))
          ((= op 30) (if (> x y) x y))
          (t x))))

(defagxsem "quad" :once
  (let ((op (mod "op")) (prefix (mod "prefix")) (bits (dst-bits 0)))
    (declare (type (unsigned-byte 32) op prefix bits))
    (dotimes (l +agx-simd+)
      (let ((cpu (aref *agx-lanes* l)))
        (setf (aref *agx-scratch* l) (src 0))))
    (dotimes (q 8)
      (let ((base (* q 4)) (acc (agx-subop-identity op bits)))
        (declare (type (unsigned-byte 32) base acc))
        (if (= prefix 0)
            (progn
              (dotimes (k 4)
                (let ((cpu (aref *agx-lanes* (+ base k))))
                  (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
                    (setq acc (agx-subop-combine op bits acc (logand (aref *agx-scratch* (+ base k)) #xFFFFFFFF))))))
              (dotimes (k 4)
                (let ((cpu (aref *agx-lanes* (+ base k))))
                  (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
                    (dst 0 acc)))))
            (dotimes (k 4)
              (let ((cpu (aref *agx-lanes* (+ base k))))
                (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
                  (let ((cur acc))
                    (declare (type (unsigned-byte 32) cur))
                    (setq acc (agx-subop-combine op bits acc (logand (aref *agx-scratch* (+ base k)) #xFFFFFFFF)))
                    (dst 0 cur))))))))))

(defagxsem "simd" :once
  (let ((op (mod "op")) (prefix (mod "prefix")) (bits (dst-bits 0)))
    (declare (type (unsigned-byte 32) op prefix bits))
    (dotimes (l +agx-simd+)
      (let ((cpu (aref *agx-lanes* l)))
        (setf (aref *agx-scratch* l) (src 0))))
    (let ((acc (agx-subop-identity op bits)))
      (declare (type (unsigned-byte 32) acc))
      (if (= prefix 0)
          (progn
            (dotimes (l +agx-simd+)
              (let ((cpu (aref *agx-lanes* l)))
                (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
                  (setq acc (agx-subop-combine op bits acc (logand (aref *agx-scratch* l) #xFFFFFFFF))))))
            (dotimes (l +agx-simd+)
              (let ((cpu (aref *agx-lanes* l)))
                (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
                  (dst 0 acc)))))
          (dotimes (l +agx-simd+)
            (let ((cpu (aref *agx-lanes* l)))
              (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1))
                (let ((cur acc))
                  (declare (type (unsigned-byte 32) cur))
                  (setq acc (agx-subop-combine op bits acc (logand (aref *agx-scratch* l) #xFFFFFFFF)))
                  (dst 0 cur)))))))))

;;; ---- threadgroup local memory, per-thread stack, atomics, state stores, spill map/unmap

(defun agx-local-read (addr bytes)
  (declare (type (unsigned-byte 32) addr bytes))
  (let ((v 0))
    (declare (type (unsigned-byte 64) v))
    (dotimes (i bytes v)
      (setq v (logior v (ash (the (unsigned-byte 64) (aref *agx-local-mem* (logand (+ addr i) #xFFFF))) (* 8 i)))))))

(defun agx-local-write (addr bytes v)
  (declare (type (unsigned-byte 32) addr bytes) (type (unsigned-byte 64) v))
  (dotimes (i bytes)
    (setf (aref *agx-local-mem* (logand (+ addr i) #xFFFF)) (ldb (byte 8 (* 8 i)) v))))

(defun agx-stack-read (lane addr bytes)
  (declare (type (unsigned-byte 32) lane addr bytes))
  (let ((base (* lane 4096)) (v 0))
    (declare (type (unsigned-byte 32) base) (type (unsigned-byte 64) v))
    (dotimes (i bytes v)
      (setq v (logior v (ash (the (unsigned-byte 64) (aref *agx-stack* (+ base (logand (+ addr i) 4095)))) (* 8 i)))))))

(defun agx-stack-write (lane addr bytes v)
  (declare (type (unsigned-byte 32) lane addr bytes) (type (unsigned-byte 64) v))
  (let ((base (* lane 4096)))
    (declare (type (unsigned-byte 32) base))
    (dotimes (i bytes)
      (setf (aref *agx-stack* (+ base (logand (+ addr i) 4095))) (ldb (byte 8 (* 8 i)) v)))))

(defun agx-atomic-op (op old val cmp)
  "Apply AGX atomic opcode OP to OLD with VAL (and CMP for cmpxchg, op = 3)"
  (declare (type (unsigned-byte 32) op old val cmp))
  (cond ((= op 0) (wrap 32 (+ old val)))
        ((= op 1) (wrap 32 (- old val)))
        ((= op 2) val)
        ((= op 3) (if (= old cmp) val old))
        ((= op 4) (if (< old val) old val))
        ((= op 5) (if (< (sext 32 old) (sext 32 val)) old val))
        ((= op 6) (if (> old val) old val))
        ((= op 7) (if (> (sext 32 old) (sext 32 val)) old val))
        ((= op 8) (logand old val))
        ((= op 9) (logior old val))
        ((= op 10) (logxor old val))
        (t old)))

(defagxsem "atomic" :lane
  (let* ((op (mod "op"))
         (sreg (src-reg 0))
         (val (logand (agx-gpr-read cpu sreg 2) #xFFFFFFFF))
         (cmp (if (= op 3) (logand (agx-gpr-read cpu (+ sreg 2) 2) #xFFFFFFFF) 0))
         (addr (logand (wrap 64 (+ (src 1) (wrap 64 (* (src 2) 4)))) (wrap 64 (lognot 3))))
         (old (logand (agx-vm-read addr 4) #xFFFFFFFF))
         (nv (agx-atomic-op op old val cmp)))
    (agx-vm-write addr 4 nv)
    (dst 0 old)))

(defagxsem "latomic" :lane
  (let* ((op (mod "op"))
         (sreg (src-reg 0))
         (val (logand (agx-gpr-read cpu sreg 2) #xFFFFFFFF))
         (cmp (if (= op 3) (logand (agx-gpr-read cpu (+ sreg 2) 2) #xFFFFFFFF) 0))
         (addr (logand (wrap 32 (+ (src 1) (wrap 32 (* (src 2) 4)))) #xFFFC))
         (old (logand (agx-local-read addr 4) #xFFFFFFFF))
         (nv (agx-atomic-op op old val cmp)))
    (agx-local-write addr 4 nv)
    (dst 0 old)))

(defun agx-lmem (cpu store base off format mask r size32)
  (declare (type agx cpu) (type (unsigned-byte 64) base off)
           (type (unsigned-byte 32) store format mask r size32))
  (let* ((item (agx-item-bytes format)) (halves (if (= size32 1) 2 1)) (k 0))
    (declare (type (unsigned-byte 32) item halves k))
    (cond ((= mask 0) (agx-refuse +agx-refuse-short+ 0))
          ((= item 0) nil)
          ((and (= item 4) (= size32 0)) (agx-refuse +agx-refuse-format+ format))
          (t (dotimes (i 4)
               (when (logbitp i mask)
                 (let ((a (logand (wrap 32 (+ base (wrap 32 (* (wrap 32 (+ off i)) item))))
                                  (wrap 32 (lognot (- item 1))))))
                   (if (= store 1)
                       (agx-local-write a item (agx-gpr-read cpu (+ r (* k halves)) halves))
                       (agx-gpr-write cpu (+ r (* k halves)) halves (agx-local-read a item))))
                 (incf k)))))))

(defagxsem "lload" :lane
  (agx-lmem cpu 0 (src 0) (src 1) (mod "format") (mod "mask") (opnd-val :dests 0)
            (opnd-mod :dests 0 "size32")))

(defagxsem "lstore" :lane
  (agx-lmem cpu 1 (src 1) (src 2) (mod "format") (mod "mask") (opnd-val :srcs 0)
            (opnd-mod :srcs 0 "size32")))

(defun agx-smem (cpu lane store off shift format mask r size32)
  (declare (type agx cpu) (type (unsigned-byte 64) off)
           (type (unsigned-byte 32) lane store shift format mask r size32))
  (let* ((item (agx-item-bytes format)) (sh (if (= shift 3) 2 shift)) (halves (if (= size32 1) 2 1)) (k 0))
    (declare (type (unsigned-byte 32) item sh halves k))
    (cond ((= mask 0) (agx-refuse +agx-refuse-short+ 0))
          ((= item 0) nil)
          ((and (= item 4) (= size32 0)) (agx-refuse +agx-refuse-format+ format))
          (t (dotimes (i 4)
               (when (logbitp i mask)
                 (let ((a (logand (wrap 32 (+ (agx-sp cpu) (wrap 32 (* (wrap 32 (+ (agx-shl64 off sh) i)) item))))
                                  (wrap 32 (lognot (- item 1))))))
                   (if (= store 1)
                       (agx-stack-write lane a item (agx-gpr-read cpu (+ r (* k halves)) halves))
                       (agx-gpr-write cpu (+ r (* k halves)) halves (agx-stack-read lane a item))))
                 (incf k)))))))

(defagxsem "stack_adjust" :lane
  (setf (agx-sp cpu) (wrap 32 (+ (agx-sp cpu) (src-sext 0)))))

(defagxsem "stack_load" :lane
  (agx-smem cpu l 0 (src 0) (mod "shift") (mod "format") (mod "mask") (opnd-val :dests 0)
            (opnd-mod :dests 0 "size32")))

(defagxsem "stack_store" :lane
  (agx-smem cpu l 1 (src 1) (mod "shift") (mod "format") (mod "mask") (opnd-val :srcs 0)
            (opnd-mod :srcs 0 "size32")))

(defagxsem "uniform_store_unk" :lane
  (let* ((r (opnd-val :srcs 0))
         (size32 (opnd-mod :srcs 0 "size32"))
         (halves (if (= size32 1) 2 1))
         (mask (mod "mask"))
         (sh (let ((s (mod "shift"))) (if (= s 3) 2 s)))
         (base (wrap 32 (agx-shl64 (src 1) sh)))
         (k 0))
    (declare (type (unsigned-byte 32) r size32 halves mask sh base k))
    (dotimes (i 4)
      (when (logbitp i mask)
        (agx-uni-write cpu (wrap 32 (+ base (* i halves))) halves (agx-gpr-read cpu (+ r (* k halves)) halves))
        (incf k)))))

(defagxsem "tex_state_store" :lane
  (dst 0 (wrap 64 (+ (src 0) (src 1)))))

(defagxsem "sampler_state_store" :lane
  (dst 0 (wrap 64 (+ (src 0) (src 1)))))

(defagxsem "map" :lane
  (let ((slot (+ (* l 256) (logand (imm "v") 255))))
    (setf (aref *agx-spill* slot) (logand (src 0) #xFFFFFFFF))))

(defagxsem "unmap" :lane
  (let ((slot (+ (* l 256) (logand (imm "v") 255))))
    (agx-gpr-write cpu (src-reg 0) 2 (aref *agx-spill* slot))))

;;; ---- additional barriers, pixel sync, doorbell

(defagxsem "image_barrier_1" :once nil)
(defagxsem "image_barrier_2" :once nil)
(defagxsem "image_barrier_3" :once nil)
(defagxsem "image_barrier_4" :once nil)
(defagxsem "flush_memory_to_texture" :once nil)
(defagxsem "unknown_barrier_1" :once nil)
(defagxsem "unknown_barrier_2" :once nil)
(defagxsem "pixwait" :once nil)
(defagxsem "pixrel" :once nil)

(defagxsem "doorbell" :once
  (setq *agx-doorbell* (imm "imm")
        *agx-doorbell-count* (wrap 32 (1+ *agx-doorbell-count*))))

(defagxsem "jmp_if_skipping_doorbell" :once
  (when (/= *agx-skip-doorbell* 0)
    (setq next (wrap 64 (+ pc (sext 8 (imm "offset")))))))

;;; ---- vertex varyings, fragment tilebuffer, sample mask, depth/stencil, interpolation

(defagxsem "no_var" :once
  (setq *agx-no-varyings* 1))

(defagxsem "st_var" :lane
  (let ((slot (+ (* l 64) (logand (src 1) 63))))
    (setf (aref *agx-varyings* slot) (logand (src 0) #xFFFFFFFF))))

(defun agx-tile-index (cpu coord-case coord-reg coord-val offset)
  (declare (type agx cpu) (type (unsigned-byte 32) coord-case coord-reg coord-val offset))
  (let* ((x (if (= coord-case 1) (logand (agx-gpr-read cpu coord-reg 1) 15) (logand (agx-frag-x cpu) 15)))
         (y (if (= coord-case 1) (logand (agx-gpr-read cpu (+ coord-reg 1) 1) 15) (logand (agx-frag-y cpu) 15))))
    (declare (type (unsigned-byte 32) x y))
    (declare (ignorable coord-val))
    (logand (+ (* (+ (* y 16) x) 4) offset) 1023)))

(defagxsem "ld_tile" :lane
  (let* ((r (opnd-val :dests 0))
         (size32 (opnd-mod :dests 0 "size32"))
         (halves (if (= size32 1) 2 1))
         (mask (mod "mask"))
         (base (agx-tile-index cpu (src-case 0) (src-reg 0) (logand (src 0) #xFFFFFFFF) (imm "offset")))
         (k 0))
    (declare (type (unsigned-byte 32) r size32 halves mask base k))
    (dotimes (i 4)
      (when (logbitp i mask)
        (let ((v (aref *agx-tile-mem* (logand (+ base i) 1023))))
          (agx-gpr-write cpu (+ r (* k halves)) halves v))
        (incf k)))))

(defagxsem "st_tile" :lane
  (let* ((r (opnd-val :srcs 0))
         (size32 (opnd-mod :srcs 0 "size32"))
         (halves (if (= size32 1) 2 1))
         (mask (mod "mask"))
         (base (agx-tile-index cpu (src-case 1) (src-reg 1) (logand (src 1) #xFFFFFFFF) (imm "offset")))
         (k 0))
    (declare (type (unsigned-byte 32) r size32 halves mask base k))
    (dotimes (i 4)
      (when (logbitp i mask)
        (setf (aref *agx-tile-mem* (logand (+ base i) 1023))
              (logand (agx-gpr-read cpu (+ r (* k halves)) halves) #xFFFFFFFF))
        (incf k)))))

(defagxsem "sample_mask" :lane
  (let* ((target (logand (src 0) #xFFFF))
         (val (logand (src 1) #xFFFF))
         (cur (agx-sample-mask cpu))
         (nxt (logior (logand cur (lognot target)) (logand target val))))
    (declare (type (unsigned-byte 32) target val cur nxt))
    (setf (agx-sample-mask cpu) (logand nxt #xFFFF))
    (when (= (logand nxt #xFFFF) 0) (setf (agx-exec cpu) 0))))

(defagxsem "zs_emit" :lane
  (let ((smask (logand (src 0) #xFFFF))
        (zcase (src-case 1))
        (zreg (src-reg 1)))
    (declare (type (unsigned-byte 32) smask zcase zreg))
    (when (/= (logand (agx-sample-mask cpu) smask) 0)
      (cond ((= zcase 1)
             (setf (agx-depth cpu) (logand (agx-gpr-read cpu zreg 2) #xFFFFFFFF)))
            ((= zcase 2)
             (setf (agx-stencil cpu) (logand (agx-gpr-read cpu zreg 1) #xFFFF)))
            ((= zcase 3)
             (setf (agx-depth cpu) (logand (agx-gpr-read cpu zreg 2) #xFFFFFFFF)
                   (agx-stencil cpu) (logand (agx-gpr-read cpu (+ zreg 2) 1) #xFFFF)))))))

(defun agx-cf-eval (cf fx fy)
  "Evaluate coefficient plane CF (A*fx + B*fy + C) in binary32"
  (declare (type (unsigned-byte 32) cf fx fy))
  (let* ((base (* (logand cf 255) 3))
         (a (aref *agx-cf* base))
         (b (aref *agx-cf* (+ base 1)))
         (c (aref *agx-cf* (+ base 2))))
    (declare (type (unsigned-byte 32) base a b c))
    (ffma :f32 :rne a fx (ffma :f32 :rne b fy c))))

(defagxsem "ldcf" :lane
  (let* ((r (opnd-val :dests 0))
         (size32 (opnd-mod :dests 0 "size32"))
         (halves (if (= size32 1) 2 1))
         (base (* (logand (src 0) 255) 3)))
    (declare (type (unsigned-byte 32) r size32 halves base))
    (dotimes (k 3)
      (let ((v (aref *agx-cf* (+ base k))))
        (agx-gpr-write cpu (+ r (* k halves)) halves (agx-f32-to-dst v (if (= size32 1) 32 16)))))))

(defagxsem "iter" :lane
  (let* ((r (opnd-val :dests 0))
         (size32 (opnd-mod :dests 0 "size32"))
         (cnt (1+ (opnd-mod :dests 0 "count")))
         (halves (if (= size32 1) 2 1))
         (cf (logand (src 0) 255))
         (fx (agx-frag-x cpu))
         (fy (agx-frag-y cpu)))
    (declare (type (unsigned-byte 32) r size32 cnt halves cf fx fy))
    (dotimes (k cnt)
      (let ((v (agx-cf-eval (logand (+ cf k) 255) fx fy)))
        (agx-gpr-write cpu (+ r (* k halves)) halves (agx-f32-to-dst v (if (= size32 1) 32 16)))))))

(defagxsem "iterproj" :lane
  (let* ((r (opnd-val :dests 0))
         (size32 (opnd-mod :dests 0 "size32"))
         (cnt (1+ (opnd-mod :dests 0 "count")))
         (halves (if (= size32 1) 2 1))
         (cf (logand (src 0) 255))
         (cfw (logand (src 1) 255))
         (fx (agx-frag-x cpu))
         (fy (agx-frag-y cpu))
         (wval (agx-cf-eval cfw fx fy))
         (inv-w (fdiv :f32 :rne #x3F800000 wval)))
    (declare (type (unsigned-byte 32) r size32 cnt halves cf cfw fx fy wval inv-w))
    (dotimes (k cnt)
      (let ((v (fmul :f32 :rne (agx-cf-eval (logand (+ cf k) 255) fx fy) inv-w)))
        (agx-gpr-write cpu (+ r (* k halves)) halves (agx-f32-to-dst v (if (= size32 1) 32 16)))))))

;;; ---- texture sampling and image writes (smpf, smpi, imgw, imgwblk)

(defun agx-tex-resolve (heap-case heap-val tex-case tex-val)
  (declare (type (unsigned-byte 32) heap-case tex-case) (type (unsigned-byte 64) heap-val tex-val))
  (cond ((= tex-case 0) (aref *agx-ts* (logand tex-val 127)))
        ((/= heap-case 0) (wrap 64 (+ heap-val (wrap 64 (* tex-val 64)))))
        (t (aref *agx-ts* (logand tex-val 127)))))

(declaim (notinline agx-tex-sample agx-img-write))

(defun agx-tex-sample (cpu is-int tex-addr samp-addr coord-reg coord-bits dim mask query-lod shadow
                       zs-case zs-reg dst-reg dst-size32)
  "Sample/fetch texels from VM backing at TEX-ADDR into DST-REG; notinline hook for host override"
  (declare (type agx cpu) (type (unsigned-byte 64) tex-addr samp-addr)
           (type (unsigned-byte 32) is-int coord-reg coord-bits dim mask query-lod shadow
                 zs-case zs-reg dst-reg dst-size32)
           (ignorable samp-addr))
  (let* ((chalves (if (= coord-bits 32) 2 1))
         (dhalves (if (= dst-size32 1) 2 1))
         (raw-x (logand (agx-gpr-read cpu coord-reg chalves) #xFFFFFFFF))
         (raw-y (if (>= dim 1) (logand (agx-gpr-read cpu (+ coord-reg chalves) chalves) #xFFFFFFFF) 0))
         (cx (if (= is-int 1)
                 raw-x
                 (let ((fx (if (= coord-bits 16) (fcvt :f32 :f16 :rne (logand raw-x #xFFFF)) raw-x)))
                   (wrap 32 (fcvt-to-int :f32 :rdn fx 0 65535)))))
         (cy (if (= is-int 1)
                 raw-y
                 (let ((fy (if (= coord-bits 16) (fcvt :f32 :f16 :rne (logand raw-y #xFFFF)) raw-y)))
                   (wrap 32 (fcvt-to-int :f32 :rdn fy 0 65535)))))
         (row (if (= dim 0) cx (+ (* cy 64) cx)))
         (k 0))
    (declare (type (unsigned-byte 32) chalves dhalves raw-x raw-y cx cy row k))
    (cond ((= query-lod 1)
           (dotimes (i 4)
             (when (logbitp i mask)
               (agx-gpr-write cpu (+ dst-reg (* k dhalves)) dhalves 0)
               (incf k))))
          ((/= shadow 0)
           (let* ((ref (if (/= zs-case 0) (logand (agx-gpr-read cpu zs-reg 2) #xFFFFFFFF) 0))
                  (texz (if (/= tex-addr 0)
                            (logand (agx-vm-read (wrap 64 (+ tex-addr (* row 16))) 4) #xFFFFFFFF)
                            0))
                  (pass (if (= (fle :f32 ref texz) 1) #x3F800000 0)))
             (dotimes (i 4)
               (when (logbitp i mask)
                 (agx-gpr-write cpu (+ dst-reg (* k dhalves)) dhalves
                                (agx-f32-to-dst pass (if (= dst-size32 1) 32 16)))
                 (incf k)))))
          (t
           (dotimes (i 4)
             (when (logbitp i mask)
               (let ((v (if (/= tex-addr 0)
                            (agx-vm-read (wrap 64 (+ tex-addr (* row 16) (* i 4))) (if (= dst-size32 1) 4 2))
                            0)))
                 (agx-gpr-write cpu (+ dst-reg (* k dhalves)) dhalves v))
               (incf k)))))))

(defun agx-img-write (cpu tex-addr coord-reg coord-bits src-reg src-bits dim blk)
  "Write texel/block from SRC-REG into VM image backing at TEX-ADDR; notinline hook for host override"
  (declare (type agx cpu) (type (unsigned-byte 64) tex-addr)
           (type (unsigned-byte 32) coord-reg coord-bits src-reg src-bits dim blk)
           (ignorable blk))
  (when (/= tex-addr 0)
    (let* ((chalves (if (= coord-bits 32) 2 1))
           (shalves (if (= src-bits 32) 2 1))
           (cx (logand (agx-gpr-read cpu coord-reg chalves) #xFFFFFFFF))
           (cy (if (>= dim 1) (logand (agx-gpr-read cpu (+ coord-reg chalves) chalves) #xFFFFFFFF) 0))
           (row (if (= dim 0) cx (+ (* cy 64) cx))))
      (declare (type (unsigned-byte 32) chalves shalves cx cy row))
      (dotimes (i 4)
        (agx-vm-write (wrap 64 (+ tex-addr (* row 16) (* i 4)))
                      (if (= src-bits 32) 4 2)
                      (agx-gpr-read cpu (+ src-reg (* i shalves)) shalves))))))

(defagxsem "smpf" :lane
  (let ((tex (agx-tex-resolve (src-case 0) (src 0) (src-case 1) (src 1)))
        (samp (aref *agx-ss* (logand (src 2) 127))))
    (agx-tex-sample cpu 0 tex samp (src-reg 3) (src-bits 3) (mod "dim") (mod "mask")
                    (mod "query_lod") (mod "shadow") (src-case 5) (src-reg 5)
                    (opnd-val :dests 0) (opnd-mod :dests 0 "size32"))))

(defagxsem "smpi" :lane
  (let ((tex (agx-tex-resolve (src-case 0) (src 0) (src-case 1) (src 1)))
        (samp (aref *agx-ss* (logand (src 2) 127))))
    (agx-tex-sample cpu 1 tex samp (src-reg 3) (src-bits 3) (mod "dim") (mod "mask")
                    (mod "query_lod") (mod "shadow") (src-case 5) (src-reg 5)
                    (opnd-val :dests 0) (opnd-mod :dests 0 "size32"))))

(defagxsem "imgw" :lane
  (let ((tex (agx-tex-resolve (src-case 1) (src 1) (src-case 2) (src 2))))
    (agx-img-write cpu tex (src-reg 3) (src-bits 3) (src-reg 0) (src-bits 0) (mod "dim") 0)))

(defagxsem "imgwblk" :lane
  (let ((tex (agx-tex-resolve (src-case 1) (src 1) (src-case 2) (src 2))))
    (agx-img-write cpu tex (src-reg 3) (src-bits 3) (src-reg 0) 16 (mod "dim") 1)))

;;; ---- the executor

(declaim (type (unsigned-byte 32) *agx-simdgroups*))
(defvar *agx-simdgroups* 1 "the SIMD groups of the threadgroup that runs (cdm.lisp)")

(defun agx-any-exec ()
  (let ((r nil))
    (dotimes (l +agx-simd+ r)
      (let ((cpu (aref *agx-lanes* l)))
        (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1)) (setq r t))))))

(defun agx-stop-all ()
  (dotimes (l +agx-simd+) (setf (agx-live (aref *agx-lanes* l)) 0)))

(defun agx-fetch (pc)
  "the 16 bytes at PC, the longest instruction and more, as one little-endian integer"
  (declare (type (unsigned-byte 64) pc))
  (logior (agx-vm-read32u pc)
          (ash (the (unsigned-byte 128) (agx-vm-read32u (wrap 64 (+ pc 4)))) 32)
          (ash (the (unsigned-byte 128) (agx-vm-read32u (wrap 64 (+ pc 8)))) 64)
          (ash (the (unsigned-byte 128) (agx-vm-read32u (wrap 64 (+ pc 12)))) 96)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun agx-mask-val-bitstring (mask val)
    "Format a 128-bit MSB-first CORE:PARSE-ENCODING bitstring from MASK and VAL."
    (with-output-to-string (s)
      (loop for bit from 127 downto 0
            do (write-char (if (logbitp bit mask) (if (logbitp bit val) #\1 #\0) #\.) s))))

  (defun agx-definsn-entries ()
    "Return ((base-idx sym name mask val spec) ...) for all AGX DEFINSN entries:
     indices 0..N-1 match (AGX-INSN-LIST) (long form when a short mask differs),
     followed by -SHORT variants for instructions whose short form omits high fixed bits."
    (let ((primary nil) (shorts nil))
      (loop for spec in (agx-insn-list)
            for idx from 0
            for name = (first spec)
            for lengths = (agx-prop spec :lengths)
            for lb = (agx-prop spec :length-bit)
            for exact = (agx-prop spec :exact)
            for mask = (car exact)
            for val = (cdr exact)
            do (if (and (cdr lengths) (>= lb 0))
                   (let* ((short (* 8 (first lengths)))
                          (low-mask (1- (ash 1 short)))
                          (hi-mask (logand mask (lognot low-mask)))
                          (hi-val (logand val (lognot low-mask))))
                     (if (/= hi-mask 0)
                         (progn
                           (push (list idx (intern (string-upcase name) :isa.agx) name
                                       (logior mask (ash 1 lb)) (logior val (ash 1 lb)) spec)
                                 primary)
                           (when (= hi-val 0)
                             (push (list idx (intern (format nil "~A-SHORT" (string-upcase name)) :isa.agx)
                                         name
                                         (logior (logand mask low-mask) (ash 1 lb))
                                         (logand val low-mask)
                                         spec)
                                   shorts)))
                         (push (list idx (intern (string-upcase name) :isa.agx) name mask val spec)
                               primary)))
                   (push (list idx (intern (string-upcase name) :isa.agx) name mask val spec)
                         primary)))
      (nconc (nreverse primary) (nreverse shorts))))

  (defun agx-definsn-body (base-idx spec)
    "Semantics body for AGX DEFINSN entry of SPEC (operates on INSN, *AGX-PC*, *AGX-NEXT*)."
    (let ((es (agx-exec-spec spec)))
      (if (null es)
          `((agx-refuse +agx-refuse-insn+ ,base-idx)
            (setq *agx-next* 0)
            0)
          (destructuring-bind (kind body) (rest (agx-sem (first es)))
            (let ((b (agx-sem-expand `(progn ,@body) es 'insn)))
              (ecase kind
                (:once
                 `((let ((w insn) (pc *agx-pc*) (next *agx-next*))
                     (declare (type (unsigned-byte 128) w) (type (unsigned-byte 64) pc next) (ignorable w pc next))
                     ,b
                     (setq *agx-next* next)
                     next)))
                (:lane
                 `((let ((w insn))
                     (declare (type (unsigned-byte 128) w) (ignorable w))
                     (dotimes (l +agx-simd+)
                       (let ((cpu (aref *agx-lanes* l)))
                         (when (and (= (agx-live cpu) 1) (= (agx-exec cpu) 1)) ,b))))
                   *agx-next*))
                (:live
                 `((let ((w insn))
                     (declare (type (unsigned-byte 128) w) (ignorable w))
                     (dotimes (l +agx-simd+)
                       (let ((cpu (aref *agx-lanes* l)))
                         (when (= (agx-live cpu) 1) ,b))))
                   *agx-next*)))))))))

(defmacro define-agx-definsns ()
  `(progn
     ,@(loop for (base-idx sym name mask val spec) in (agx-definsn-entries)
             for enc = (agx-mask-val-bitstring mask val)
             for disp = (or (agx-prop spec :display) name)
             collect `(definsn agx ,sym ,enc
                        (:asm ,disp)
                        (:doc ,name)
                        ,@(agx-definsn-body base-idx spec)))))

(define-agx-definsns)

(defun agx-illegal (cpu insn)
  (declare (type agx cpu) (type (unsigned-byte 128) insn) (ignore cpu insn))
  (agx-refuse +agx-refuse-illegal+ *agx-pc*)
  (setq *agx-next* 0)
  0)

(define-decoder agx-decode agx)
(define-executor agx-execute agx :illegal agx-illegal)
(define-index-executor agx-execute-index agx :illegal agx-illegal)

(defmacro define-agx-base-index-fn ()
  (let ((entries (agx-definsn-entries)))
    `(defun agx-decode-base-index (raw)
       "Map a CORE:DEFINSN AGX-DECODE index to its base DEFAGX-INSN index (0..N-1), or -1."
       (declare (type (signed-byte 32) raw))
       (case raw
         ,@(loop for (base-idx) in entries
                 for raw-idx from 0
                 when (/= raw-idx base-idx)
                   collect `(,raw-idx ,base-idx))
         (otherwise raw)))))

(define-agx-base-index-fn)

(defun agx-run-simdgroup (pc limit)
  "run the group's live threads (*AGX-LANES*) from PC until stop, a refusal or LIMIT instructions: 0 when they
   stopped, else the refusal's code"
  (declare (type (unsigned-byte 64) pc) (type (unsigned-byte 32) limit))
  (setq *agx-call-depth* 0 *agx-trapped* 0)
  (let ((steps 0) (done 0))
    (declare (type (unsigned-byte 32) steps))
    (loop while (and (= done 0) (/= pc 0) (= *agx-refusal* 0))
          do (if (>= steps limit)
                 (progn (agx-refuse +agx-refuse-steps+ pc) (setq done 1))
                 (let* ((w (agx-fetch pc))
                        (raw (agx-decode w)))
                   (declare (type (unsigned-byte 128) w) (type (signed-byte 32) raw))
                   (incf steps)
                   (if (< raw 0)
                       (progn (agx-refuse +agx-refuse-illegal+ pc) (setq done 1))
                       (let ((bi (agx-decode-base-index raw)))
                         (declare (type (signed-byte 32) bi))
                         (setq *agx-pc* pc
                               *agx-next* (wrap 64 (+ pc (agx-insn-length bi w))))
                         (agx-execute-index (aref *agx-lanes* 0) raw w)
                         (setq pc *agx-next*))))))
    (setq *agx-steps* (wrap 32 (+ *agx-steps* steps)))
    *agx-refusal*))
