;;;; sass128-fpu.lisp - Unified 128-bit NVSASS scalar FPU semantics and shared helpers across SM86 and SM89.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Consolidates sm86-fpu.lisp, shared rounding/modifier/compare helpers,
;;;; FSEL/FSWZADD/F2IP, and SM89 scalar FPU & conversion paths.

(in-package :isa.nvsass)

;;; ---- Shared FPU modifier, rounding, saturation, FTZ/DAZ, and compare helpers --

(defmacro rm-of (rnd)
  "Map SM86/SM89 2-bit rounding field (0 RNE, 1 RDN, 2 RUP, 3 RTZ) to core float mode."
  `(case ,rnd (0 0) (1 4) (2 3) (t 2)))

(defmacro canon (fmt x)
  "Canonical quiet NaN for a NaN result in float format FMT."
  (let ((v (gensym "V")))
    `(let ((,v ,x))
       (if (fnan-p ,fmt ,v)
           ,(ecase fmt
              (:bf16 #x7FC0)
              (:f16 #x7FFF)
              (:f32 #x7FFFFFFF)
              (:f64 #x7FFFFFFFFFFFFFFF))
           ,v))))

(defmacro fmod (fmt x absolute negate)
  "Apply SASS |x| then -x modifiers in float format FMT."
  (let ((v (gensym "V")))
    `(let ((,v (if (= ,absolute 1) (fabs ,fmt ,x) ,x)))
       (if (= ,negate 1) (fneg ,fmt ,v) ,v))))

(defmacro fmod32 (x absolute negate)
  `(fmod :f32 ,x ,absolute ,negate))

(defmacro sass128-daz (fmt ftz x)
  `(if (= ,ftz 1) (fdaz ,fmt ,x) ,x))

(defmacro sass128-ftz (fmt ftz x)
  `(if (= ,ftz 1) (fftz ,fmt ,x) ,x))

(defmacro daz32 (x ftz)
  `(sass128-daz :f32 ,ftz ,x))

(defmacro ftz32 (x ftz)
  `(sass128-ftz :f32 ,ftz ,x))

(defmacro sm89-fmod (fmt bits abs-p neg-p)
  `(fmod ,fmt ,bits ,abs-p ,neg-p))

(defmacro sm89-daz (fmt ftz x)
  `(sass128-daz ,fmt ,ftz ,x))

(defmacro sm89-ftz (fmt ftz x)
  `(sass128-ftz ,fmt ,ftz ,x))


(defmacro defsm89-fn (name params &body body)
  "Define a hygienic, single-evaluation macro helper for SM89 instruction bodies."
  (when (stringp (car body)) (pop body))
  (loop while (and (consp (car body)) (eq (caar body) 'declare)) do (pop body))
  (let ((gs (mapcar (lambda (p) (gensym (symbol-name p))) params)))
    `(defmacro ,name ,gs
       (list 'let
             (list ,@(mapcar (lambda (p g) `(list ',p ,g)) params gs))
             ,@(mapcar (lambda (form) `',form) body)))))

;; 4-way rounding dispatch wrappers so core macros always see literal keywords.
(defmacro define-sass128-rnd4 (name core-op pre-params post-params)
  "Define NAME as a 4-way rounding dispatch macro splicing literal :rne/:rdn/:rup/:rtz into CORE-OP."
  `(defmacro ,name (,@pre-params rnd ,@post-params)
     (list 'case rnd
           ,@(loop for k in '(0 1 2 t)
                   for rm in '(:rne :rdn :rup :rtz)
                   collect `(list ',k (list ',core-op ,@pre-params ,rm ,@post-params))))))

(define-sass128-rnd4 sm89-fround      fround-int  (fmt)          (a))
(define-sass128-rnd4 sm89-fadd        fadd        (fmt)          (a b))
(define-sass128-rnd4 sm89-fmul        fmul        (fmt)          (a b))
(define-sass128-rnd4 sm89-ffma        ffma        (fmt)          (a b c))
(define-sass128-rnd4 sm89-fcvt        fcvt        (to-fmt from-fmt) (a))
(define-sass128-rnd4 sm89-fcvt-to-int fcvt-to-int (fmt)          (a lo hi))
(define-sass128-rnd4 sm89-int-to-f    int-to-f    (dst-fmt)      (i))

(defmacro sm89-fsat (fmt bits)
  "Clamp FMT value to [0.0, 1.0]; negative and NaN produce +0.0."
  (let ((g (gensym "S"))
        (one (ecase fmt
               (:f16  #x3c00)
               (:bf16 #x3f80)
               (:f32  '(fconst :f32 1.0))
               (:f64  '(fconst :f64 1.0d0)))))
    `(let ((,g ,bits))
       (cond ((= (flt ,fmt ,one ,g) 1) ,one)
             ((= (flt ,fmt 0 ,g) 1) ,g)
             (t 0)))))

(defmacro gpu-sat (fmt x sat)
  "Apply conditional .SAT clamp [+0, 1.0] (NaN/negative -> +0)."
  (if (eq fmt :f32)
      (let ((v (gensym "V")))
        `(let ((,v ,x)) (if (= ,sat 1) (fsat ,v) ,v)))
      `(if (= ,sat 1) (sm89-fsat ,fmt ,x) ,x)))

(defmacro fcompare-fmt (fmt cmp a b)
  "Compare FMT operands A and B under gpu.sail 4-bit FCompare code CMP -> 0 or 1."
  (let ((x (gensym "A")) (y (gensym "B")) (u (gensym "U")) (c (gensym "C")))
    `(let* ((,x ,a) (,y ,b) (,u (funord ,fmt ,x ,y)) (,c ,cmp))
       (if (or (= ,c 0) (= ,c 15) (= ,c 7) (= ,c 8) (= ,c 5) (= ,c 13))
           (case ,c (0 0) (15 1) (7 (- 1 ,u)) (5 (- 1 (logior ,u (feq ,fmt ,x ,y))))
                    (13 (- 1 (feq ,fmt ,x ,y))) (t ,u))
           (logior (if (>= ,c 9) ,u 0)
                   (case (if (>= ,c 9) (- ,c 8) ,c)
                     (1 (flt ,fmt ,x ,y)) (2 (feq ,fmt ,x ,y)) (3 (fle ,fmt ,x ,y))
                     (4 (flt ,fmt ,y ,x)) (t (fle ,fmt ,y ,x))))))))

(defmacro fcompare (cmp a b) `(fcompare-fmt :f32 ,cmp ,a ,b))

(defmacro f64-pair (lo hi)
  "Combine low and high 32-bit words into a 64-bit IEEE double pattern."
  `(logior ,lo (ash ,hi 32)))

(defmacro set-dst-pair (val)
  "Write 64-bit value VAL to GPR pair rd, rd + 1 (writes to RZ dropped)."
  (let ((v (gensym "V")))
    `(let ((,v ,val))
       (set-reg gpr rd (wrap 32 ,v))
       (unless (= rd 255) (set-reg gpr (wrap 8 (+ rd 1)) (ash ,v -32))))))

(defmacro half-at (bits idx)
  `(bit-field ,bits (* 16 ,idx) 16))

(defmacro pack-half2 (lo hi)
  `(logior (ash (wrap 16 ,hi) 16) (wrap 16 ,lo)))

;; Unsigned-shifted clamp (i ^ 0x80000000) keeps bounds in 0..0xFFFFFFFF so SPIR-V tiles all s8/u8/relu variants.
(defmacro f2ip-part (r lo-u hi-u rm)
  (let ((x (gensym "X")) (i (gensym "I")) (u (gensym "U")) (c (gensym "C")))
    `(let* ((,x (fround-int :f32 ,rm (reg gpr ,r)))
            (,i (if (fnan-p :f32 ,x)
                    0
                    (wrap 32 (fcvt-to-int :f32 ,rm ,x -2147483648 2147483647))))
            (,u (logxor ,i #x80000000))
            (,c (if (< ,u ,lo-u) ,lo-u ,u)))
       (wrap 8 (if (< ,hi-u ,c) ,hi-u ,c)))))

(defmacro sm89-f2ip-part (r s8 relu rnd)
  (let ((v (gensym "V")) (i (gensym "I")))
    `(let ((,v (reg gpr ,r)))
       (if (fnan-p :f32 ,v)
           0
           (let ((,i (fcvt-to-int :f32 :rtz (sm89-fround :f32 ,rnd ,v) -128 255)))
             (wrap 8 (cond ((= ,s8 0) (if (< ,i 0) 0 ,i))
                           ((= ,relu 1) (if (< ,i 0) 0 (if (> ,i 127) 127 ,i)))
                           (t (if (> ,i 127) 127 ,i)))))))))


(defsm89-fn sass128-scale-f32 (scale)
  "SM89 FMUL scale bits: 1=D8, 2=D4, 3=D2, 4=noscale, 5=M2, 6=M4, 7=M8."
  ;; Callers guard (= scale 0) so every branch returns a 32-bit float constant.
  (case scale
    (1 #x3e000000) ; 0.125
    (2 #x3e800000) ; 0.25
    (3 #x3f000000) ; 0.5
    (5 #x40000000) ; 2.0
    (6 #x40800000) ; 4.0
    (7 #x41000000) ; 8.0
    (t #x3f800000))) ; 1.0

(defsm89-fn sm89-check-reg64 (r)
  "Even non-R254 register (or RZ=255) check for 64-bit register pairs."
  (when (and (/= r 255) (or (= r 254) (= (bit-at r 0) 1)))
    (raise :illegal)))

;; COS/SIN on SM86 take turns (multiplied by 2*pi = #x40C90FDB before trig).
(defmacro mufu-trig (fn x)
  (let ((r (gensym "R")) (m (gensym "M")))
    `(let* ((,r (fmul :f32 :rne ,x #x40C90FDB))
            (,m (fabs :f32 ,r)))
       (cond ((= (fle :f32 ,m (fconst :f32 6.283185)) 1) (fapprox :f32 :abs ,(if (eq fn 'fsin) -205 -204) (,fn :f32 ,r)))
             ((= (fle :f32 ,m (fconst :f32 314.1592)) 1) (fapprox :f32 :abs -147 (,fn :f32 ,r)))
             (t (fapprox :f32 :none 0 (,fn :f32 ,r)))))))

(defmacro mufu-lg2 (x)
  (let ((v (gensym "V")) (l (gensym "L")))
    `(let* ((,v ,x) (,l (flog2 :f32 ,v)))
       (if (and (= (flt :f32 (fconst :f32 0.5) ,v) 1) (= (flt :f32 ,v (fconst :f32 2.0)) 1))
           (fapprox :f32 :abs -220 ,l)
           (fapprox :f32 :rel -220 ,l)))))

;;; ---- single-precision floating point --------------------------------------

(defsm89-fn sm89-exec-fadd (ra-val b-raw ftz rnd sat rd)
  (let* ((a (sm89-daz :f32 ftz ra-val))
         (b (sm89-daz :f32 ftz b-raw))
         (r (sm89-ftz :f32 ftz (sm89-fadd :f32 rnd a b))))
    (set-reg gpr rd (if (= sat 1) (sm89-fsat :f32 r) r))))

(defmacro defsm89-fadd-form (name doc b-expr &optional cbuf-guard)
  `(defsm89 ,name (:doc ,doc)
     ,(let ((call `(sm89-exec-fadd (sm89-fmod :f32 (reg gpr ra) a-abs a-neg) ,b-expr ftz rnd sat rd)))
        (if cbuf-guard `(if (= cbuf-cx 1) (raise :not-described) ,call) call))))

(defsm89-fn sm89-mufu-f32 (op x)
  "Single-precision MUFU multi-function unit operation OP (0..5, 8)."
  (case op
    (0 (fapprox :f32 :abs -204 (fcos :f32 x)))
    (1 (fapprox :f32 :abs -205 (fsin :f32 x)))
    (2 (fapprox :f32 :ulp 20 (fexp2 :f32 x)))
    (3 (fapprox :f32 :abs -220 (flog2 :f32 x)))
    (4 (fapprox :f32 :ulp 10 (fdiv :f32 :rne (fconst :f32 1.0) x)))
    (5 (fapprox :f32 :rel -229 (fdiv :f32 :rne (fconst :f32 1.0) (fsqrt :f32 :rne x))))
    (8 (fapprox :f32 :rel -230 (fsqrt :f32 :rne x)))
    (t 0)))

(defsm89-fn sm89-mufu-exec (mufuop width src hsel abs-b neg-b rd)
  (cond
    ((>= mufuop 10) (raise :illegal))
    ((= mufuop 9) (raise :not-described)) ; TANH
    ((= width 1)                          ; FP16 MUFU
     (cond
       ((or (= mufuop 6) (= mufuop 7) (> hsel 1)) (raise :illegal))
       (t (let* ((h (if (= hsel 1) (bit-field src 16 16) (wrap 16 src)))
                 (x16 (sm89-fmod :f16 h abs-b neg-b))
                 (y32 (sm89-mufu-f32 mufuop (fcvt :f32 :f16 :rne x16))))
            (set-reg gpr rd (wrap 32 (fcvt :f16 :f32 :rne y32)))))))
    ((or (= mufuop 6) (= mufuop 7))       ; RCP64H / RSQ64H
     (let* ((x64 (sm89-fmod :f64 (ash src 32) abs-b neg-b))
            (y64 (if (= mufuop 6)
                     (fapprox :f64 :none 0 (fdiv :f64 :rne (fconst :f64 1.0d0) x64))
                     (fapprox :f64 :none 0 (fdiv :f64 :rne (fconst :f64 1.0d0) (fsqrt :f64 :rne x64))))))
       (set-reg gpr rd (bit-field y64 32 32))))
    (t (set-reg gpr rd (sm89-mufu-f32 mufuop (sm89-fmod :f32 src abs-b neg-b))))))

(defmacro defsm89-unary-b (stem doc fn prefix-args &key pair-guard tail-args no-hsel no-hi)
  "Define -rr, -ir, -cr, and -ur SM89 forms forwarding B-operand to FN."
  (let ((rr (%sass128-sym stem "-RR"))
        (ir (%sass128-sym stem "-IR"))
        (cr (%sass128-sym stem "-CR"))
        (ur (%sass128-sym stem "-UR"))
        (hsel-arg (if no-hsel 0 'hsel)))
    `(progn
       (defsm89 ,rr (:doc ,(concatenate 'string doc " (register)"))
         ,@(when pair-guard `((when ,pair-guard (sm89-check-reg64 rb))))
         (,fn ,@prefix-args (reg gpr rb)
              ,@(unless no-hi (list (if pair-guard `(if (= rb 255) 0 (reg gpr (wrap 8 (+ rb 1)))) nil)))
              ,hsel-arg b-abs b-neg rd ,@tail-args))
       (defsm89 ,ir (:doc ,(concatenate 'string doc " (immediate)"))
         (,fn ,@prefix-args imm ,@(unless no-hi '(nil)) 0 0 0 rd ,@tail-args))
       (defsm89 ,cr (:doc ,(concatenate 'string doc " (cbuf)"))
         (if (= cbuf-cx 1)
             (raise :not-described)
             (,fn ,@prefix-args (cbuf cbuf-bank cbuf-offset)
                  ,@(unless no-hi (list (if pair-guard `(cbuf cbuf-bank (+ cbuf-offset 4)) nil)))
                  ,hsel-arg b-abs b-neg rd ,@tail-args)))
       (defsm89 ,ur (:doc ,(concatenate 'string doc " (uniform)"))
         ,(if pair-guard
              `(let ((u0 (wrap 6 ub)))
                 (,fn ,@prefix-args (reg ugpr u0)
                      ,@(unless no-hi `((if (= u0 63) 0 (reg ugpr (wrap 6 (+ u0 1))))))
                      ,hsel-arg b-abs b-neg rd ,@tail-args))
              `(,fn ,@prefix-args (reg ugpr (wrap 6 ub)) ,@(unless no-hi '(nil)) ,hsel-arg b-abs b-neg rd ,@tail-args))))))

;;; ---- scalar float/int conversions and rounding ----------------------------

(defmacro sm89-f2f-exec (srcfmt dstfmt ftz rnd lo hi hsel abs-b neg-b rd)
  (let ((g-sf (gensym "SF")) (g-df (gensym "DF")) (g-ftz (gensym "FTZ"))
        (g-rnd (gensym "RND")) (g-lo (gensym "LO"))
        (g-hsel (gensym "HSEL")) (g-abs (gensym "ABS")) (g-neg (gensym "NEG")) (g-rd (gensym "RD")))
    `(let ((,g-sf ,srcfmt) (,g-df ,dstfmt) (,g-ftz ,ftz) (,g-rnd ,rnd)
           (,g-lo ,lo) (,g-hsel ,hsel) (,g-abs ,abs-b) (,g-neg ,neg-b) (,g-rd ,rd))
       (cond
         ((or (= ,g-sf 4) (= ,g-df 5)) (raise :not-described)) ; E6M9
         ((and (= ,g-sf 1) (> ,g-hsel 1)) (raise :illegal))
         ((= ,g-sf ,g-df) (raise :illegal))
         ((= ,g-sf 1) ; :f16 -> :f32 / :f64
          (let* ((x16 (sm89-daz :f16 ,g-ftz (sm89-fmod :f16 (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo)) ,g-abs ,g-neg))))
            (case ,g-df
              (2 (set-reg gpr ,g-rd (sm89-ftz :f32 ,g-ftz (sm89-fcvt :f32 :f16 ,g-rnd x16))))
              (3 (sm89-check-reg64 ,g-rd)
                 (let ((r (sm89-fcvt :f64 :f16 ,g-rnd x16)))
                   (set-reg gpr ,g-rd (wrap 32 r))
                   (unless (= ,g-rd 255) (set-reg gpr (wrap 8 (+ ,g-rd 1)) (bit-field r 32 32)))))
              (t (raise :illegal)))))
         ((= ,g-sf 2) ; :f32 -> :f16 / :bf16 / :f64
          (let ((x32 (sm89-daz :f32 ,g-ftz (sm89-fmod :f32 ,g-lo ,g-abs ,g-neg))))
            (case ,g-df
              (1 (set-reg gpr ,g-rd (wrap 32 (sm89-ftz :f16 ,g-ftz (sm89-fcvt :f16 :f32 ,g-rnd x32)))))
              (4 (set-reg gpr ,g-rd (wrap 32 (sm89-ftz :bf16 ,g-ftz (sm89-fcvt :bf16 :f32 ,g-rnd x32)))))
              (3 (sm89-check-reg64 ,g-rd)
                 (let ((r (sm89-fcvt :f64 :f32 ,g-rnd x32)))
                   (set-reg gpr ,g-rd (wrap 32 r))
                   (unless (= ,g-rd 255) (set-reg gpr (wrap 8 (+ ,g-rd 1)) (bit-field r 32 32)))))
              (t (raise :illegal)))))
         ((= ,g-sf 3) ; :f64 -> :f16 / :f32
          (let ((x64 (sm89-fmod :f64 ,(if hi `(f64-pair ,g-lo ,hi) `(ash ,g-lo 32)) ,g-abs ,g-neg)))
            (case ,g-df
              (1 (set-reg gpr ,g-rd (wrap 32 (sm89-ftz :f16 ,g-ftz (sm89-fcvt :f16 :f64 ,g-rnd x64)))))
              (2 (set-reg gpr ,g-rd (sm89-ftz :f32 ,g-ftz (sm89-fcvt :f32 :f64 ,g-rnd x64))))
              (t (raise :illegal)))))
         (t (raise :illegal))))))

(defmacro sm89-f2i-one (fmt dstfmt rnd ntz x)
  `(if (and (= ,ntz 1) (fnan-p ,fmt ,x))
       0
       (case ,dstfmt
         (0 (sm89-fcvt-to-int ,fmt ,rnd ,x 0 255))
         (1 (sm89-fcvt-to-int ,fmt ,rnd ,x -128 127))
         (2 (sm89-fcvt-to-int ,fmt ,rnd ,x 0 65535))
         (3 (sm89-fcvt-to-int ,fmt ,rnd ,x -32768 32767))
         (4 (sm89-fcvt-to-int ,fmt ,rnd ,x 0 ,(1- (ash 1 32))))
         (5 (sm89-fcvt-to-int ,fmt ,rnd ,x ,(- (ash 1 31)) ,(1- (ash 1 31))))
         (6 (sm89-fcvt-to-int ,fmt ,rnd ,x 0 ,(1- (ash 1 64))))
         (t (sm89-fcvt-to-int ,fmt ,rnd ,x ,(- (ash 1 63)) ,(1- (ash 1 63)))))))

(defmacro sm89-f2i-exec (srcfmt dstfmt ftz rnd ntz lo hi hsel abs-b neg-b rd is64)
  (let ((g-sf (gensym "SF")) (g-df (gensym "DF")) (g-ftz (gensym "FTZ"))
        (g-rnd (gensym "RND")) (g-ntz (gensym "NTZ")) (g-lo (gensym "LO"))
        (g-hsel (gensym "HSEL")) (g-abs (gensym "ABS")) (g-neg (gensym "NEG")) (g-rd (gensym "RD")))
    `(let ((,g-sf ,srcfmt) (,g-df ,dstfmt) (,g-ftz ,ftz) (,g-rnd ,rnd) (,g-ntz ,ntz)
           (,g-lo ,lo) (,g-hsel ,hsel) (,g-abs ,abs-b) (,g-neg ,neg-b) (,g-rd ,rd))
       (when (or ,(if is64 `(< ,g-df 4) `(or (> ,g-df 5) (= ,g-sf 3)))
                 (= ,g-sf 0)
                 (and (= ,g-sf 1) (> ,g-hsel 1)))
         (raise :illegal))
       (let ((val (case ,g-sf
                    (1 (let ((x (sm89-daz :f16 ,g-ftz (sm89-fmod :f16 (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo)) ,g-abs ,g-neg))))
                         (sm89-f2i-one :f16 ,g-df ,g-rnd ,g-ntz x)))
                    (2 (let ((x (sm89-daz :f32 ,g-ftz (sm89-fmod :f32 ,g-lo ,g-abs ,g-neg))))
                         (sm89-f2i-one :f32 ,g-df ,g-rnd ,g-ntz x)))
                    (t (let ((x (sm89-fmod :f64 ,(if hi `(f64-pair ,g-lo ,hi) `(ash ,g-lo 32)) ,g-abs ,g-neg)))
                         (sm89-f2i-one :f64 ,g-df ,g-rnd ,g-ntz x))))))
         ,(if is64
              `(if (>= ,g-df 6)
                   (progn
                     (sm89-check-reg64 ,g-rd)
                     (set-reg gpr ,g-rd (wrap 32 val))
                     (unless (= ,g-rd 255) (set-reg gpr (wrap 8 (+ ,g-rd 1)) (bit-field val 32 32))))
                   (set-reg gpr ,g-rd (wrap 32 val)))
              `(set-reg gpr ,g-rd (wrap 32 val)))))))

(defmacro sm89-i2f-convert (dstfmt rnd iv rd)
  `(case ,dstfmt
     (1 (set-reg gpr ,rd (wrap 32 (sm89-int-to-f :f16 ,rnd ,iv))))
     (2 (set-reg gpr ,rd (sm89-int-to-f :f32 ,rnd ,iv)))
     (3 (sm89-check-reg64 ,rd)
        (let ((r (sm89-int-to-f :f64 ,rnd ,iv)))
          (set-reg gpr ,rd (wrap 32 r))
          (unless (= ,rd 255) (set-reg gpr (wrap 8 (+ ,rd 1)) (bit-field r 32 32)))))
     (t (raise :illegal))))

(defmacro sm89-i2f-exec (srcfmt dstfmt rnd lo hi hsel rd)
  (let ((g-sf (gensym "SF")) (g-df (gensym "DF")) (g-rnd (gensym "RND"))
        (g-lo (gensym "LO")) (g-hsel (gensym "HSEL")) (g-rd (gensym "RD")))
    `(let ((,g-sf ,srcfmt) (,g-df ,dstfmt) (,g-rnd ,rnd)
           (,g-lo ,lo) (,g-hsel ,hsel) (,g-rd ,rd))
       (when (and (or (= ,g-sf 2) (= ,g-sf 3)) (> ,g-hsel 1))
         (raise :illegal))
       (case ,g-sf
         (0 (sm89-i2f-convert ,g-df ,g-rnd (bit-field ,g-lo (* ,g-hsel 8) 8) ,g-rd))
         (1 (sm89-i2f-convert ,g-df ,g-rnd (sext 8 (bit-field ,g-lo (* ,g-hsel 8) 8)) ,g-rd))
         (2 (sm89-i2f-convert ,g-df ,g-rnd (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo)) ,g-rd))
         (3 (sm89-i2f-convert ,g-df ,g-rnd (sext 16 (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo))) ,g-rd))
         (4 (sm89-i2f-convert ,g-df ,g-rnd ,g-lo ,g-rd))
         (5 (sm89-i2f-convert ,g-df ,g-rnd (sext 32 ,g-lo) ,g-rd))
         (6 (sm89-i2f-convert ,g-df ,g-rnd ,(if hi `(logior ,g-lo (ash ,hi 32)) g-lo) ,g-rd))
         (t (sm89-i2f-convert ,g-df ,g-rnd (sext 64 ,(if hi `(logior ,g-lo (ash ,hi 32)) g-lo)) ,g-rd))))))

(defmacro defsm89-i2f-forms (stem doc)
  `(progn
     (defsm89 ,(intern (format nil "~A-RR" stem) :isa.nvsass) (:doc ,(format nil "~A (register)" doc))
       (let ((sf (logior (ash srcfmt-hi 1) srcfmt-lo)))
         (when (>= sf 6) (sm89-check-reg64 rb))
         (sm89-i2f-exec sf dstfmt rnd (reg gpr rb) (if (= rb 255) 0 (reg gpr (wrap 8 (+ rb 1)))) hsel rd)))
     (defsm89 ,(intern (format nil "~A-IR" stem) :isa.nvsass) (:doc ,(format nil "~A (immediate)" doc))
       (let ((sf (logior (ash srcfmt-hi 1) srcfmt-lo)))
         (sm89-i2f-exec sf dstfmt rnd imm (if (= (bit-at sf 0) 1) (if (= (bit-at imm 31) 1) #xFFFFFFFF 0) 0) 0 rd)))
     (defsm89 ,(intern (format nil "~A-CR" stem) :isa.nvsass) (:doc ,(format nil "~A (cbuf)" doc))
       (if (= cbuf-cx 1)
           (raise :not-described)
           (sm89-i2f-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd
                          (cbuf cbuf-bank cbuf-offset) (cbuf cbuf-bank (+ cbuf-offset 4)) hsel rd)))
     (defsm89 ,(intern (format nil "~A-UR" stem) :isa.nvsass) (:doc ,(format nil "~A (uniform)" doc))
       (let ((sf (logior (ash srcfmt-hi 1) srcfmt-lo))
             (u0 (wrap 6 ub)))
         (sm89-i2f-exec sf dstfmt rnd (reg ugpr u0)
                        (if (= u0 63) 0 (reg ugpr (wrap 6 (+ u0 1)))) hsel rd)))))

(defmacro sm89-frnd-exec (fmt ftz rnd lo hi hsel abs-b neg-b rd)
  (let ((g-fmt (gensym "FMT")) (g-ftz (gensym "FTZ")) (g-rnd (gensym "RND"))
        (g-lo (gensym "LO")) (g-hsel (gensym "HSEL")) (g-abs (gensym "ABS"))
        (g-neg (gensym "NEG")) (g-rd (gensym "RD")))
    `(let ((,g-fmt ,fmt) (,g-ftz ,ftz) (,g-rnd ,rnd) (,g-lo ,lo)
           (,g-hsel ,hsel) (,g-abs ,abs-b) (,g-neg ,neg-b) (,g-rd ,rd))
       (case ,g-fmt
         (5  (when (> ,g-hsel 1) (raise :illegal))
             (let ((x (sm89-daz :f16 ,g-ftz (sm89-fmod :f16 (if (= ,g-hsel 1) (bit-field ,g-lo 16 16) (wrap 16 ,g-lo)) ,g-abs ,g-neg))))
               (set-reg gpr ,g-rd (wrap 32 (sm89-ftz :f16 ,g-ftz (sm89-fround :f16 ,g-rnd x))))))
         (10 (let ((x (sm89-daz :f32 ,g-ftz (sm89-fmod :f32 ,g-lo ,g-abs ,g-neg))))
               (set-reg gpr ,g-rd (sm89-ftz :f32 ,g-ftz (sm89-fround :f32 ,g-rnd x)))))
         (15 (sm89-check-reg64 ,g-rd)
             (let* ((x (sm89-fmod :f64 ,(if hi `(f64-pair ,g-lo ,hi) `(ash ,g-lo 32)) ,g-abs ,g-neg))
                    (r (sm89-fround :f64 ,g-rnd x)))
               (set-reg gpr ,g-rd (wrap 32 r))
               (unless (= ,g-rd 255) (set-reg gpr (wrap 8 (+ ,g-rd 1)) (bit-field r 32 32)))))
         (t (raise :illegal))))))

;;; ---- Unified Scalar FPU Definitions --------------------------------------

(defmacro define-sass128-fpu (isa)
  "Define scalar FPU instructions (shared FSEL/FSWZADD/F2IP plus SM86/SM89 scalar FPU) for 128-bit NVSASS ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (is-sm89 (eq isa-sym 'sm89))
         (def-mac (%sass128-sym "DEF" isa-sym))
         (defalu-mac (%sass128-sym "DEF" isa-sym "-ALU"))
         (lane-slot (%sass128-sym isa-sym "-LANE")))
    `(progn
       (,defalu-mac fsel (:doc "FSEL: floating-point select by predicate at 87")
         (set-dst uni (if (= (pred-at uni f87w3 b90) 1)
                          (fmod32 op-a abs-a neg-a)
                          (fmod32 op-b abs-b neg-b))))

       ;; UNVERIFIED: Bit 77 in f72w19 ignored per Sail mask &~0x20.
       (,def-mac fswzadd (:doc "FSWZADD: quad-lane swizzled f32 addition of Ra and Rb")
         (if (/= (logandc2 f72w19 #x20) 0)
             (raise :not-described)
             (let* ((lane (logand (,lane-slot cpu) 3))
                    (shift (- 6 (* 2 lane)))
                    (mode (bit-field f32w8 shift 2))
                    (a (reg gpr ra))
                    (b (reg gpr f64w8))
                    (x (if (= mode 1) (fneg :f32 a) a))
                    (y (if (= mode 2) (fneg :f32 b) b)))
               (set-reg gpr rd (if (= mode 3)
                                   b
                                   ,(if is-sm89
                                        `(fadd :f32 :rne x y)
                                        `(canon :f32 (fadd :f32 :rne x y))))))))

       (,def-mac f2ip (:doc "F2IP: round two f32 registers to saturated 8-bit ints packed with Rc")
         (if (/= (logandc2 f72w8 #xD8) #x04)
             (raise :not-described)
             ,(if is-sm89
                  `(let* ((s8 (bit-at f72w8 4))
                          (relu (bit-at f72w8 3))
                          (rnd (bit-field f72w8 6 2))
                          (p0 (sm89-f2ip-part ra s8 relu rnd))
                          (p1 (sm89-f2ip-part f32w8 s8 relu rnd))
                          (v (logior (ash p0 8) p1)))
                     (set-reg gpr rd (logior (ash (wrap 16 (reg gpr f64w8)) 16) v)))
                  `(let* ((s8 (bit-at f72w8 4))
                          (relu (bit-at f72w8 3))
                          (rm (rm-of (bit-field f72w8 6 2)))
                          (lo-u (if (and (= s8 1) (= relu 0)) #x7FFFFF80 #x80000000))
                          (hi-u (if (= s8 1) #x8000007F #x800000FF))
                          (p0 (f2ip-part ra lo-u hi-u rm))
                          (p1 (f2ip-part f32w8 lo-u hi-u rm))
                          (v (logior (ash p0 8) p1)))
                     (set-reg gpr rd (logior (ash (wrap 16 (reg gpr f64w8)) 16) v))))))

       ,@(if is-sm89
             '(
              (defsm89-fadd-form fadd-rr "FADD (register-register)"  (sm89-fmod :f32 (reg gpr rb) b-abs b-neg))
              (defsm89-fadd-form fadd-ri "FADD (register-immediate)" imm)
              (defsm89-fadd-form fadd-rc "FADD (register-cbuf)"      (sm89-fmod :f32 (cbuf cbuf-bank cbuf-offset) c-abs c-neg) t)
              (defsm89-fadd-form fadd-ru "FADD (register-uniform)"   (sm89-fmod :f32 (reg ugpr (wrap 6 uc)) c-abs c-neg))
              (defsm89-fadd-form fadd-ir "FADD (immediate-register)" imm)
              (defsm89-fadd-form fadd-cr "FADD (cbuf-register)"      (sm89-fmod :f32 (cbuf cbuf-bank cbuf-offset) b-abs b-neg) t)
              (defsm89-fadd-form fadd-ur "FADD (uniform-register)"   (sm89-fmod :f32 (reg ugpr (wrap 6 ub)) b-abs b-neg))

              (defsm89-alu fmul (:doc "FMUL")
                (if (or (= scale 0) (and (= ftz 1) (= fmz 1)))
                    (raise :illegal)
                    (let* ((ftzp (logior ftz fmz))
                           (a (sm89-daz :f32 ftzp (sm89-fmod :f32 op-a abs-a neg-a)))
                           (b (sm89-daz :f32 ftzp (sm89-fmod :f32 op-b abs-b neg-b)))
                           (prod (if (and (= fmz 1)
                                          (or (fzero-p :f32 a) (fzero-p :f32 b)))
                                     (ash (logxor (bit-at a 31) (bit-at b 31)) 31)
                                     (sm89-fmul :f32 rnd a b)))
                           (scaled (if (= scale 4)
                                       prod
                                       (if (and (= fmz 1) (fzero-p :f32 prod))
                                           prod
                                           (sm89-fmul :f32 rnd prod (sass128-scale-f32 scale)))))
                           (r (sm89-ftz :f32 ftzp scaled)))
                      (set-dst uni (if (= sat 1) (sm89-fsat :f32 r) r)))))

              (defsm89-alu ffma (:doc "FFMA")
                (if (and (= ftz 1) (= fmz 1))
                    (raise :illegal)
                    (let* ((ftzp (logior ftz fmz))
                           (a (sm89-daz :f32 ftzp (sm89-fmod :f32 op-a abs-a neg-a)))
                           (b (sm89-daz :f32 ftzp (sm89-fmod :f32 op-b abs-b neg-b)))
                           (c (sm89-daz :f32 ftzp (sm89-fmod :f32 op-c abs-c neg-c)))
                           (acc (if (and (= fmz 1)
                                         (or (fzero-p :f32 a) (fzero-p :f32 b)))
                                    (sm89-fadd :f32 rnd (ash (logxor (bit-at a 31) (bit-at b 31)) 31) c)
                                    (sm89-ffma :f32 rnd a b c)))
                           (r (sm89-ftz :f32 ftzp acc)))
                      (set-dst uni (if (= sat 1) (sm89-fsat :f32 r) r)))))

              (defsm89-alu fmnmx (:doc "FMNMX")
                (if (= xorsign 1)
                    (raise :not-described)
                    (let* ((a (sm89-daz :f32 ftz (sm89-fmod :f32 op-a abs-a neg-a)))
                           (b (sm89-daz :f32 ftz (sm89-fmod :f32 op-b abs-b neg-b)))
                           (pp (pred-at uni pred-s pred-s-not))
                           (res (if (and (= nan 1) (or (fnan-p :f32 a) (fnan-p :f32 b)))
                                    (fdefault-nan :f32)
                                    (if (= pp 1) (fmaxnum :f32 a b) (fminnum :f32 a b)))))
                      (set-dst uni (sm89-ftz :f32 ftz res)))))

              (defsm89-alu fset (:doc "FSET.BF")
                (if (= bop 3)
                    (raise :illegal)
                    (let* ((a (sm89-daz :f32 ftz (sm89-fmod :f32 op-a abs-a neg-a)))
                           (b (sm89-daz :f32 ftz (sm89-fmod :f32 op-b abs-b neg-b)))
                           (c (fcompare-fmt :f32 cmp a b))
                           (pp (pred-at uni pred-s pred-s-not))
                           (res (pred-combine bop c pp)))
                      (set-dst uni (if (= res 1) #x3f800000 0)))))

              (defsm89-alu fsetp (:doc "FSETP")
                (if (= bop 3)
                    (raise :illegal)
                    (let* ((a (sm89-daz :f32 ftz (sm89-fmod :f32 op-a abs-a neg-a)))
                           (b (sm89-daz :f32 ftz (sm89-fmod :f32 op-b abs-b neg-b)))
                           (c (fcompare-fmt :f32 cmp a b))
                           (pp (pred-at uni pred-s pred-s-not)))
                      (set-pred-at uni pred-d  (pred-combine bop c pp))
                      (set-pred-at uni pred-dn (pred-combine bop (logxor c 1) pp)))))

              (defsm89-unary-b mufu "MUFU" sm89-mufu-exec (mufuop width) :no-hi t)
              (defsm89-unary-b f2f "F2F" sm89-f2f-exec (srcfmt dstfmt ftz rnd))
              (defsm89-unary-b f2i "F2I" sm89-f2i-exec (srcfmt (logior (ash dstfmt-hi 1) dstfmt-lo) ftz rnd ntz)
                :pair-guard (= srcfmt 3) :tail-args (nil))
              (defsm89-i2f-forms i2f   "I2F")
              (defsm89-unary-b frnd "FRND" sm89-frnd-exec ((logior (ash fmt-hi 2) fmt-lo) ftz rnd))
              )
             '(
              ;;; ---- FADD, FMUL, FFMA ([sm86.sail] FArith) --------------------------------------

              (defsm86-alu fadd (:doc "FADD: floating-point addition")
                (let ((a (daz32 (fmod32 op-a abs-a neg-a) ftz))
                      (b (daz32 (fmod32 op-second abs-second neg-second) ftz)))
                  (set-dst uni (gpu-sat :f32 (canon :f32 (ftz32 (fadd :f32 (rm-of rnd) a b) ftz)) sat))))

              (defsm86-alu fmul (:doc "FMUL: floating-point multiply with 2^(scale - 4) scaling")
                (if (= scale 0)
                    (raise :not-described)
                    (let* ((a (daz32 (fmod32 op-a abs-a neg-a) ftz))
                           (b (daz32 (fmod32 op-b abs-b neg-b) ftz))
                           (p (ftz32 (fmul :f32 (rm-of rnd) a b) ftz))
                           (s (if (= scale 4) p (fmul :f32 :rne p (sass128-scale-f32 scale)))))
                      (set-dst uni (gpu-sat :f32 (canon :f32 s) sat)))))

              (defsm86-alu ffma (:doc "FFMA: fused floating-point multiply-add")
                (let ((a (daz32 (fmod32 op-a abs-a neg-a) ftz))
                      (b (daz32 (fmod32 op-b abs-b neg-b) ftz))
                      (c (daz32 (fmod32 op-c abs-c neg-c) ftz)))
                  (set-dst uni (gpu-sat :f32 (canon :f32 (ftz32 (ffma :f32 (rm-of rnd) a b c) ftz)) sat))))

              ;;; ---- FMNMX, FSET, FSETP, FSEL ---------------------------------------------------

              (defsm86-alu fmnmx (:doc "FMNMX: floating-point min where pred-s holds, else max")
                (let ((a (daz32 (fmod32 op-a abs-a neg-a) b80))
                      (b (daz32 (fmod32 op-b abs-b neg-b) b80)))
                  (set-dst uni
                           (cond ((and (fnan-p :f32 a) (fnan-p :f32 b)) #x7FFFFFFF)
                                 ((fnan-p :f32 a) b)
                                 ((fnan-p :f32 b) a)
                                 ((= (pred-at uni f87w3 b90) 1) (fmin :f32 a b))
                                 (t (fmax :f32 a b))))))

              (defsm86-alu fset (:doc "FSET: floating-point comparison to 1.0 or 0.0")
                (let* ((a (daz32 (fmod32 op-a abs-a neg-a) b80))
                       (b (daz32 (fmod32 op-b abs-b neg-b) b80))
                       (r (pred-combine f74w2 (fcompare f76w4 a b) (pred-at uni f87w3 b90))))
                  (set-dst uni (if (= r 1) #x3F800000 0))))

              (defsm86-alu fsetp (:doc "FSETP: floating-point comparison into predicate pair")
                (let* ((a (daz32 (fmod32 op-a abs-a neg-a) b80))
                       (b (daz32 (fmod32 op-b abs-b neg-b) b80))
                       (test (fcompare cmp a b))
                       (p (pred-at uni pred-s pred-s-not)))
                  (set-pred-at uni pred-d (pred-combine bop test p))
                  (set-pred-at uni pred-dn (pred-combine bop (- 1 test) p))))


              (defsm86-alu mufu (:doc "MUFU: special math function (COS, SIN, EX2, LG2, RCP, RSQ, SQRT)")
                (cond ((and (= b73 1) (= b61 1)) (raise :not-described))
                      ((or (> f74w6 8) (= f74w6 6) (= f74w6 7)) (raise :not-described))
                      (t (let* ((src (if (= b73 1) (fcvt :f32 :f16 :rne (bit-field op-b (* 16 b60) 16)) op-b))
                                (x (fmod32 src abs-b neg-b))
                                (r (case f74w6
                                     (0 (mufu-trig fcos x))
                                     (1 (mufu-trig fsin x))
                                     (2 (fapprox :f32 :ulp 20 (fexp2 :f32 x)))
                                     (3 (mufu-lg2 x))
                                     (4 (fapprox :f32 :ulp 10 (fdiv :f32 :rne (fconst :f32 1.0) x)))
                                     (5 (fapprox :f32 :rel -229 (fdiv :f32 :rne (fconst :f32 1.0) (fsqrt :f32 :rne x))))
                                     (t (fapprox :f32 :rel -230 (fsqrt :f32 :rne x)))))
                                (c (canon :f32 r)))
                           (set-dst uni (if (= b73 1) (canon :f16 (fcvt :f16 :f32 :rne c)) c))))))

              ;;; ---- F2F, F2I, I2F, FRND --------------------------------------------------------

              (defsm86-alu f2f (:doc "F2F: float to half conversion")
                (if (or (/= f75w2 1) (/= f84w2 2) (/= f78w2 0))
                    (raise :not-described)
                    (set-dst uni (canon :f16 (fcvt :f16 :f32 :rne (fmod32 op-b abs-b neg-b))))))

              (defsm86-alu f2i (:doc "F2I: float to 8/16/32-bit integer")
                (if (or (= f75w2 3) (and (/= f84w2 1) (/= f84w2 2)))
                    (raise :not-described)
                    (let* ((from (if (= f84w2 1) (fcvt :f32 :f16 :rne (bit-field op-b (* 16 b60) 16)) op-b))
                           (x (fround-int :f32 (rm-of f78w2) (fmod32 from abs-b neg-b))))
                      (set-dst uni
                               (if (fnan-p :f32 x)
                                   0
                                   (case f75w2
                                     (0 (if (= b72 1)
                                            (wrap 32 (fcvt-to-int :f32 (rm-of f78w2) x -128 127))
                                            (fcvt-to-int :f32 (rm-of f78w2) x 0 255)))
                                     (1 (if (= b72 1)
                                            (wrap 32 (fcvt-to-int :f32 (rm-of f78w2) x -32768 32767))
                                            (fcvt-to-int :f32 (rm-of f78w2) x 0 65535)))
                                     (t (wrap 32 (if (= b72 1)
                                                     (fcvt-to-int :f32 (rm-of f78w2) x -2147483648 2147483647)
                                                     (fcvt-to-int :f32 (rm-of f78w2) x 0 #xFFFFFFFF))))))))))

              (defsm86-alu i2f (:doc "I2F: 8/16/32-bit integer to float")
                (if (or (/= f75w2 2) (= f84w2 3) (/= f78w2 0))
                    (raise :not-described)
                    (let* ((raw (cond ((= f84w2 0) (bit-field op-b (* 8 f60w2) 8))
                                      ((= f84w2 1) (bit-field op-b (* 16 (bit-at f60w2 1)) 16))
                                      (t op-b)))
                           (val (if (= b74 1)
                                    (cond ((= f84w2 0) (sext 8 raw))
                                          ((= f84w2 1) (sext 16 raw))
                                          (t (sext 32 raw)))
                                    raw)))
                      (set-dst uni (int-to-f :f32 0 val)))))

              (defsm86-alu frnd (:doc "FRND: round float to integral float")
                (if (or (/= f75w2 2) (/= f84w2 2))
                    (raise :not-described)
                    (set-dst uni (canon :f32 (fround-int :f32 (rm-of f78w2) (fmod32 op-b abs-b neg-b))))))
              )))))

(defmacro define-sass128-fpu-for-model ()
  `(define-sass128-fpu ,(%sass128-sym (nvsass-model))))

(define-sass128-fpu-for-model)
