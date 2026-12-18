;;;; sass128-fpu.lisp - Shared 128-bit NVSASS FPU helpers, FSEL, FSWZADD, and F2IP across SM86 and SM89.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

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

(defmacro sm89-fround (fmt rnd a)
  "Round3: 0=ROUND (:rne), 1=FLOOR (:rdn), 2=CEIL (:rup), 3=TRUNC (:rtz)."
  `(case ,rnd
     (0 (fround-int ,fmt :rne ,a))
     (1 (fround-int ,fmt :rdn ,a))
     (2 (fround-int ,fmt :rup ,a))
     (t (fround-int ,fmt :rtz ,a))))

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

;;; ---- Shared FSEL, FSWZADD, and F2IP definitions ----------------------------

(defmacro define-sass128-fpu-common (isa)
  "Define shared FPU instructions (FSEL, FSWZADD, F2IP) for 128-bit NVSASS ISA."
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
                     (set-reg gpr rd (logior (ash (wrap 16 (reg gpr f64w8)) 16) v)))))))))

(defmacro define-sass128-fpu-common-for-model ()
  `(define-sass128-fpu-common ,(%sass128-sym (nvsass-model))))

(define-sass128-fpu-common-for-model)
