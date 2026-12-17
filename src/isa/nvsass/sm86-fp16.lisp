;;;; fp16.lisp - SM86 packed FP16x2 and mixed conversion ops: HADD2, HMUL2, HMNMX2, HFMA2, HSETP2, F2FP, I2FP, F2IP, FSWZADD.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Semantics from ScarletNX's Sail ([SCARLETNX] sm86.sail: execute_HADD2,
;;;; execute_HMUL2, execute_HMNMX2, execute_HFMA2, execute_HSETP2,
;;;; execute_F2FP, execute_I2F, execute_F2IP, execute_FSWZADD) using core
;;;; IEEE-754 :f16 / :bf16 / :f32 primitives (docs/float.md).
;;;;
;;;; * Half2 swizzles (sw): 0 = (h0, h1), 1 = float operand (refused),
;;;;   2 = (h0, h0), 3 = (h1, h1).
;;;; * HFMA2 uses single-rounding (ffma :f16 :rne), matching SM86 hardware's
;;;;   exact single rounding (ScarletNX's SumToOdd avoids f32 double-rounding).
;;;; * HSETP2 encodes pred-d (81:3) and pred-dn (84:3), which gen/enc.lisp omits
;;;;   because tools/sailscaf left dynamic Field(81 + 3*k, 3) undecoded; their
;;;;   encodings are re-declared below without changing encoding order/count.
;;;; * UNVERIFIED: Subnormal FTZ interaction on HMUL2 (bits 76, 80) and edge
;;;;   rounding behaviors not captured on Ampere hardware.

(in-package :isa.nvsass)

;;; ---- Shared Half2 helpers -------------------------------------------------------

(defmacro half-at (bits idx)
  `(bit-field ,bits (* 16 ,idx) 16))

(defmacro pack-half2 (lo hi)
  `(logior (ash (wrap 16 ,hi) 16) (wrap 16 ,lo)))

(defmacro unpack-half-pair (bits sw abs-p neg-p lo-var hi-var &body body)
  "Bind LO-VAR and HI-VAR to SW-swizzled, abs/neg-modified f16 halves of BITS; refuses sw=1."
  (let ((b (gensym "B")) (s (gensym "SW")) (h (gensym "H")))
    `(let ((,b ,bits) (,s ,sw))
       (if (= ,s 1)
           (raise :not-described)
           (let* ((,h (if (>= ,s 2) (half-at ,b (- ,s 2)) 0))
                  (,lo-var (fmod :f16 (if (>= ,s 2) ,h (half-at ,b 0)) ,abs-p ,neg-p))
                  (,hi-var (fmod :f16 (if (>= ,s 2) ,h (half-at ,b 1)) ,abs-p ,neg-p)))
             ,@body)))))

(defmacro unpack-half-pair-f32 (bits sw abs-p neg-p lo-var hi-var &body body)
  "Bind LO-VAR and HI-VAR to SW-swizzled halves of BITS widened to :f32 with abs/neg; refuses sw=1.
   Every IEEE binary16 value (including subnormals and +-0) widens losslessly to binary32."
  (let ((b (gensym "B")) (s (gensym "SW")) (h (gensym "H")))
    `(let ((,b ,bits) (,s ,sw))
       (if (= ,s 1)
           (raise :not-described)
           (let* ((,h (if (>= ,s 2) (half-at ,b (- ,s 2)) 0))
                  (,lo-var (fmod :f32 (fcvt :f32 :f16 :rne (if (>= ,s 2) ,h (half-at ,b 0))) ,abs-p ,neg-p))
                  (,hi-var (fmod :f32 (fcvt :f32 :f16 :rne (if (>= ,s 2) ,h (half-at ,b 1))) ,abs-p ,neg-p)))
             ,@body)))))

(defmacro half-nminmax-f32 (min-p a b)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (canon :f16 (fcvt :f16 :f32 :rne
                         (cond ((and (fnan-p :f32 ,x) (fnan-p :f32 ,y)) #x7FFFFFFF)
                               ((fnan-p :f32 ,x) ,y)
                               ((fnan-p :f32 ,y) ,x)
                               ((= ,min-p 1) (fmin :f32 ,x ,y))
                               (t (fmax :f32 ,x ,y))))))))

;;; ---- HADD2, HMUL2, HMNMX2 ([sm86.sail] execute_HADD2/HMUL2/HMNMX2) ------------

;; UNVERIFIED: HADD2.FTZ (bit 80) subnormal flush not applied per Sail.
;; Exact single rounding: IEEE binary16 addition widened to binary32 (p2 = 24 >= 2*p1 + 2) cannot double-round under RNE.
(defsm86-alu hadd2 (:doc "HADD2: packed f16x2 addition (bit 78 emits scalar f32 of low half)")
  (unpack-half-pair-f32 op-a f74w2 abs-a neg-a a0 a1
    (unpack-half-pair-f32 op-second f60w2 abs-second neg-second b0 b1
      (let ((r0 (canon :f16 (fcvt :f16 :f32 :rne (gpu-sat :f32 (fadd :f32 :rne a0 b0) b77))))
            (r1 (canon :f16 (fcvt :f16 :f32 :rne (gpu-sat :f32 (fadd :f32 :rne a1 b1) b77)))))
        (set-dst uni (if (= b78 1)
                         (canon :f32 (fcvt :f32 :f16 :rne (bit-field r0 0 16)))
                         (pack-half2 r0 r1)))))))

;; UNVERIFIED: HMUL2 FTZ/zero bits 76/80 unmodeled per Sail; mode bits f78w2 /= 0 refused.
;; Exact single rounding: 11-bit f16 significands have an exact 22-bit product in f32 (exp [-48, 30]).
(defsm86-alu hmul2 (:doc "HMUL2: packed f16x2 multiply")
  (if (/= f78w2 0)
      (raise :not-described)
      (unpack-half-pair-f32 op-a f74w2 abs-a neg-a a0 a1
        (unpack-half-pair-f32 op-second f60w2 abs-second neg-second b0 b1
          (let ((r0 (canon :f16 (fcvt :f16 :f32 :rne (gpu-sat :f32 (fmul :f32 :rne a0 b0) b77))))
                (r1 (canon :f16 (fcvt :f16 :f32 :rne (gpu-sat :f32 (fmul :f32 :rne a1 b1) b77)))))
            (set-dst uni (pack-half2 r0 r1)))))))

(defsm86-alu hmnmx2 (:doc "HMNMX2: packed f16x2 min where pred at 87 holds, else max")
  (unpack-half-pair-f32 op-a f74w2 abs-a neg-a a0 a1
    (unpack-half-pair-f32 op-second f60w2 abs-second neg-second b0 b1
      (let ((mp (pred-at uni f87w3 b90)))
        (set-dst uni (pack-half2 (half-nminmax-f32 mp a0 b0) (half-nminmax-f32 mp a1 b1)))))))

;;; ---- HFMA2 ([sm86.sail] execute_HFMA2) ----------------------------------------

(defmacro hfma2-extract-f32 (sw bits h0-nh1 swap-p abs-p neg-p lo-var hi-var &body body)
  "Bind LO-VAR and HI-VAR to SW-swizzled, H0_NH1-swapped, abs/neg-modified f16 halves of BITS widened to :f32; refuses sw=1."
  (let ((b (gensym "B")) (s (gensym "SW")) (h (gensym "H"))
        (t0 (gensym "T0")) (t1 (gensym "T1")) (s0 (gensym "S0")) (s1 (gensym "S1")))
    `(let ((,b ,bits) (,s ,sw))
       (cond ((= ,s 1) (raise :not-described))
             ((and ,swap-p (= ,h0-nh1 1) (or (/= ,s 0) (/= ,abs-p 0))) (raise :not-described))
             (t (let* ((,h (if (>= ,s 2) (half-at ,b (- ,s 2)) 0))
                       (,t0 (fcvt :f32 :f16 :rne (if (>= ,s 2) ,h (half-at ,b 0))))
                       (,t1 (fcvt :f32 :f16 :rne (if (>= ,s 2) ,h (half-at ,b 1))))
                       (,s0 (if (and ,swap-p (= ,h0-nh1 1)) (fneg :f32 ,t1) ,t0))
                       (,s1 (if (and ,swap-p (= ,h0-nh1 1)) ,t0 ,t1))
                       (,lo-var (fmod :f32 ,s0 ,abs-p ,neg-p))
                       (,hi-var (fmod :f32 ,s1 ,abs-p ,neg-p)))
                  ,@body))))))

(defmacro hfma2-fma-f16 (a b c sat relu holds)
  "Exact single-rounded RNE binary16 FMA of widened binary32 operands A, B, C via FastTwoSum + 1-ULP tie nudge."
  (let ((p (gensym "P")) (s (gensym "S")) (p-lt (gensym "PLT"))
        (hi (gensym "HI")) (lo (gensym "LO")) (e (gensym "E"))
        (sb (gensym "SB")) (eb (gensym "EB")) (nudge (gensym "ND"))
        (d (gensym "D")) (s-adj (gensym "SA")) (sat-v (gensym "SV")) (rel-v (gensym "RV")))
    `(let* ((,p (fmul :f32 :rne ,a ,b))
            (,s (fadd :f32 :rne ,p ,c))
            (,p-lt (< (logand (wrap 32 ,p) #x7FFFFFFF) (logand (wrap 32 ,c) #x7FFFFFFF)))
            (,hi (if ,p-lt ,c ,p))
            (,lo (if ,p-lt ,p ,c))
            (,e (fadd :f32 :rne (fsub :f32 :rne ,hi ,s) ,lo))
            (,sb (wrap 32 ,s))
            (,eb (wrap 32 ,e))
            (,nudge (logand (logand (b2i (< (logand ,sb #x7FFFFFFF) #x47800000))
                                    (- 1 (bit-at ,sb 0)))
                            (b2i (/= (logand ,eb #x7FFFFFFF) 0))))
            (,d (fmul :f32 :rne ,s #x33C00000))
            (,s-adj (if (= ,nudge 1)
                        (if (= (bit-at (logxor ,sb ,eb) 31) 0)
                            (fadd :f32 :rne ,s ,d)
                            (fsub :f32 :rne ,s ,d))
                        ,s))
            (,sat-v (gpu-sat :f32 ,s-adj ,sat))
            (,rel-v (if (and (= ,relu 1) (= ,holds 1) (= (fle :f32 ,sat-v 0) 1)) 0 ,sat-v)))
       (canon :f16 (fcvt :f16 :f32 :rne ,rel-v)))))

;; Operand at bits 64..71 carries swizzle f81w2, abs b83, neg b84; the other
;; operand (rb in -rr/-cr/-ur, cb/uc in -rc/-ru) carries f60w2 and b-/c-abs/neg.
;; Exact single rounding: a*b is exact in f32, TwoSum + halfway check eliminates f32->f16 double rounding.
(defsm86-alu hfma2 (:doc "HFMA2: packed f16x2 fused multiply-add with optional H0_NH1, SAT, RELU")
  (if (or (= b78 1) (= b85 1) (and (= b79 1) (= b77 1)))
      (raise :not-described)
      (let* ((form (bit-field insn 9 3))
             (b-at-64 (or (= form 2) (= form 3) (= form 7)))
             (sw-b (if b-at-64 f81w2 f60w2))
             (abs-bv (if b-at-64 b83 abs-b))
             (neg-bv (if b-at-64 b84 neg-b))
             (sw-c (if b-at-64 f60w2 f81w2))
             (abs-cv (if b-at-64 abs-c b83))
             (neg-cv (if b-at-64 neg-c b84)))
        (hfma2-extract-f32 f74w2 op-a b86 nil abs-a neg-a a0 a1
          (hfma2-extract-f32 sw-b op-b b86 t abs-bv neg-bv b0 b1
            (hfma2-extract-f32 sw-c op-c b86 nil abs-cv neg-cv c0 c1
              (let* ((holds (pred-at uni f87w3 b90))
                     (r0 (hfma2-fma-f16 a0 b0 c0 b77 b79 holds))
                     (r1 (hfma2-fma-f16 a1 b1 c1 b77 b79 holds)))
                (set-dst uni (pack-half2 r0 r1)))))))))

;;; ---- HSETP2 ([sm86.sail] execute_HSETP2) --------------------------------------
;; Re-declare HSETP2 encodings to expose pred-d (81:3) and pred-dn (84:3)
;; omitted by dynamic Field(81 + 3*k, 3) in Sail; encoding count unchanged.
(defsm86enc hsetp2-rr "..................................... b90:1 f87w3:3 pred-dn:3 pred-d:3 b80:1 f76w4:4 f74w2:2 a-abs:1 a-neg:1 b71:1 f69w2:2 f64w5:5 b-neg:1 b-abs:1 f60w2:2 .................... rb:8 ra:8 ........ pred-not:1 pred:3 001000110100" :sail "execute_HSETP2" :form 0)
(defsm86enc hsetp2-ri "..................................... b90:1 f87w3:3 pred-dn:3 pred-d:3 b80:1 f76w4:4 f74w2:2 a-abs:1 a-neg:1 b71:1 f69w2:2 f64w5:5 .. f60w2:2 ............................ ra:8 ........ pred-not:1 pred:3 010000110100" :sail "execute_HSETP2" :form 0)
(defsm86enc hsetp2-rc ".................................... cbuf-cx:1 b90:1 f87w3:3 pred-dn:3 pred-d:3 b80:1 f76w4:4 f74w2:2 a-abs:1 a-neg:1 b71:1 f69w2:2 f64w5:5 c-neg:1 c-abs:1 f60w2:2 . cbuf-bank:5 cbuf-offset:16 ...... ra:8 ........ pred-not:1 pred:3 011000110100" :sail "execute_HSETP2" :form 0)

(defsm86-alu hsetp2 (:doc "HSETP2: packed f16x2 comparison into pred-d (low) and pred-dn (high)")
  (if (or (= b80 1) (/= b71 0) (/= f64w5 0))
      (raise :not-described)
      (unpack-half-pair-f32 op-a f74w2 abs-a neg-a a0 a1
        (unpack-half-pair-f32 op-second f60w2 abs-second neg-second b0 b1
          (let ((acc (pred-at 0 f87w3 b90))
                (c0 (fcompare-fmt :f32 f76w4 a0 b0))
                (c1 (fcompare-fmt :f32 f76w4 a1 b1)))
            (set-pred pred-d (pred-combine f69w2 c0 acc))
            (set-pred pred-dn (pred-combine f69w2 c1 acc)))))))

;;; ---- F2FP, I2FP, F2IP, FSWZADD ([sm86.sail] execute_F2FP/I2F/F2IP/FSWZADD) ----

(defsm86-alu f2fp (:doc "F2FP: pack two f32 operands into f16x2 or bf16x2 (or merge into c)")
  (if (= b78 1)
      (let* ((low (canon :f16 (fcvt :f16 :f32 :rne (fmod :f32 op-b abs-b neg-b))))
             (keep (half-at op-c b72)))
        (set-dst uni (pack-half2 low keep)))
      (let ((hi (fmod :f32 op-a abs-a neg-a))
            (lo (fmod :f32 op-second abs-second neg-second)))
        (if (= b76 1)
            (set-dst uni (pack-half2 (canon :bf16 (fcvt :bf16 :f32 :rne lo))
                                     (canon :bf16 (fcvt :bf16 :f32 :rne hi))))
            (set-dst uni (pack-half2 (canon :f16 (fcvt :f16 :f32 :rne lo))
                                     (canon :f16 (fcvt :f16 :f32 :rne hi))))))))

;; UNVERIFIED: I2FP uses RNE per non-double hardware rule unless directed mode differs.
(defsm86-alu i2fp (:doc "I2FP: 8/16/32-bit integer to float")
  (if (or (/= f75w2 2) (= f84w2 3))
      (raise :not-described)
      (let* ((raw (cond ((= f84w2 0) (bit-field op-b (* 8 f60w2) 8))
                        ((= f84w2 1) (bit-field op-b (* 16 (bit-at f60w2 1)) 16))
                        (t op-b)))
             (val (if (= b74 1)
                      (cond ((= f84w2 0) (sext 8 raw))
                            ((= f84w2 1) (sext 16 raw))
                            (t (sext 32 raw)))
                      raw)))
        (set-dst uni (int-to-f :f32 (rm-of f78w2) val)))))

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

(defsm86 f2ip (:doc "F2IP: round two f32 registers to saturated 8-bit ints packed with Rc")
  (if (/= (logandc2 f72w8 #xD8) #x04)
      (raise :not-described)
      (let* ((s8 (bit-at f72w8 4))
             (relu (bit-at f72w8 3))
             (rm (rm-of (bit-field f72w8 6 2)))
             (lo-u (if (and (= s8 1) (= relu 0)) #x7FFFFF80 #x80000000))
             (hi-u (if (= s8 1) #x8000007F #x800000FF))
             (p0 (f2ip-part ra lo-u hi-u rm))
             (p1 (f2ip-part f32w8 lo-u hi-u rm))
             (v (logior (ash p0 8) p1)))
        (set-reg gpr rd (logior (ash (wrap 16 (reg gpr f64w8)) 16) v)))))

;; UNVERIFIED: Bit 77 in f72w19 ignored per Sail mask &~0x20.
(defsm86 fswzadd (:doc "FSWZADD: quad-lane swizzled f32 addition of Ra and Rb")
  (if (/= (logandc2 f72w19 #x20) 0)
      (raise :not-described)
      (let* ((lane (logand (sm86-lane cpu) 3))
             (shift (- 6 (* 2 lane)))
             (mode (bit-field f32w8 shift 2))
             (a (reg gpr ra))
             (b (reg gpr f64w8))
             (x (if (= mode 1) (fneg :f32 a) a))
             (y (if (= mode 2) (fneg :f32 b) b)))
        (set-reg gpr rd (if (= mode 3) b (canon :f32 (fadd :f32 :rne x y)))))))
