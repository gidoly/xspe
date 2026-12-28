;;;; sass128-fp16.lisp - Unified 128-bit NVSASS packed FP16/BF16 and Ada FP8 semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Consolidates sm86-fp16.lisp (HADD2, HMUL2, HMNMX2, HFMA2, HSETP2, F2FP,
;;;; I2FP) and SM89 packed FP16/BF16 & Ada Lovelace FP8 (E4M3FN/E5M2) paths.

(in-package :isa.nvsass)

;;; ---- Shared Half2 helpers -------------------------------------------------------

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

(defmacro half-pack-f16 (v)
  "Flush canonical f16 NaN (#x7FFF) to +0 when packing to f16 (matching SM53 half-pack-f32)."
  (let ((h (gensym "H")))
    `(let ((,h ,v)) (if (= ,h #x7FFF) 0 ,h))))

(defmacro half-nminmax-f32 (min-p a b)
  (let ((x (gensym "A")) (y (gensym "B")))
    `(let ((,x ,a) (,y ,b))
       (canon :f16 (fcvt :f16 :f32 :rne
                         (cond ((and (fnan-p :f32 ,x) (fnan-p :f32 ,y)) #x7FFFFFFF)
                               ((fnan-p :f32 ,x) ,y)
                               ((fnan-p :f32 ,y) ,x)
                               ((= ,min-p 1) (fmin :f32 ,x ,y))
                               (t (fmax :f32 ,x ,y))))))))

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

;;; ---- SM89 packed half/bfloat16 & FP8 helpers ---------------------------

(defsm89-fn sm89-i2fp-exec (srcfmt dstfmt rnd src rd)
  (if (or (/= dstfmt 2) (and (/= srcfmt 4) (/= srcfmt 5)) (and (/= rnd 0) (/= rnd 3)))
      (raise :illegal)
      (sm89-i2f-exec srcfmt dstfmt rnd src 0 0 rd)))

(defsm89-fn sm89-hvec-extract (word iswz abs-p neg-p ftz is-bf16)
  "Extract 2x16-bit packed lanes (H1 in bits 31:16, H0 in bits 15:0) using
   ISWZB/ISWZ code (0=H1_H0, 1=invalid, 2=H0_H0, 3=H1_H1, 4=H0_NH1)."
  (when (or (= iswz 1) (> iswz 4)) (raise :illegal))
  (let* ((w0 (wrap 16 word))
         (w1 (bit-field word 16 16))
         (lo (case iswz (0 w0) (2 w0) (3 w1) (t (logxor w1 #x8000))))
         (hi (case iswz (0 w1) (2 w0) (3 w1) (t w0))))
    (if (= is-bf16 1)
        (logior (ash (sm89-daz :bf16 ftz (sm89-fmod :bf16 hi abs-p neg-p)) 16)
                (sm89-daz :bf16 ftz (sm89-fmod :bf16 lo abs-p neg-p)))
        (logior (ash (sm89-daz :f16 ftz (sm89-fmod :f16 hi abs-p neg-p)) 16)
                (sm89-daz :f16 ftz (sm89-fmod :f16 lo abs-p neg-p))))))

(defsm89-fn sm89-exec-hadd2 (wa wb ftz sat ofmt rd)
  (let* ((r0 (sm89-ftz :f16 ftz (fadd :f16 :rne (wrap 16 wa) (wrap 16 wb))))
         (r1 (sm89-ftz :f16 ftz (fadd :f16 :rne (bit-field wa 16 16) (bit-field wb 16 16))))
         (s0 (if (= sat 1) (sm89-fsat :f16 r0) r0))
         (s1 (if (= sat 1) (sm89-fsat :f16 r1) r1)))
    (if (= ofmt 1)
        (set-reg gpr rd (fcvt :f32 :f16 :rne s0))
        (set-reg gpr rd (logior (ash s1 16) s0)))))

(defmacro defsm89-hvec-form (name doc exec-fn src &key b-abs b-neg ftz-var tail wrap-let imm-daz bf)
  "Define a binary packed half/bfloat16 instruction form (HADD2/HMUL2/HMNMX2/HSETP2)."
  (let* ((fv (or ftz-var 'ftz))
         (bfv (or bf 0))
         (a-ext `(sm89-hvec-extract (reg gpr ra) iswza a-abs a-neg ,fv ,bfv))
         (b-ext (ecase src
                  (:reg `(sm89-hvec-extract (reg gpr rb) iswzb ,b-abs ,b-neg ,fv ,bfv))
                  (:imm (if imm-daz
                            `(if (= ,fv 1) (logior (ash (fdaz :f16 (bit-field imm 16 16)) 16) (fdaz :f16 (wrap 16 imm))) imm)
                            `(sm89-hvec-extract imm 0 0 0 ,fv ,bfv)))
                  (:cbuf `(sm89-hvec-extract (cbuf cbuf-bank cbuf-offset) iswzb ,b-abs ,b-neg ,fv ,bfv))
                  (:ugpr-c `(sm89-hvec-extract (reg ugpr (wrap 6 uc)) iswzb ,b-abs ,b-neg ,fv ,bfv))
                  (:ugpr-b `(sm89-hvec-extract (reg ugpr (wrap 6 ub)) iswzb ,b-abs ,b-neg ,fv ,bfv))))
         (call `(,exec-fn ,a-ext ,b-ext ,@tail))
         (wrapped (if wrap-let `(let* ,wrap-let ,call) call)))
    `(defsm89 ,name (:doc ,doc)
       ,(if (eq src :cbuf) `(if (= cbuf-cx 1) (raise :not-described) ,wrapped) wrapped))))

(defsm89-fn sm89-exec-hmul2 (wa wb ftz fmz sat ofmt rd)
  (cond
    ((or (and (= ftz 1) (= fmz 1)) (= ofmt 1)) (raise :illegal))
    (t (let* ((ftzp (logior ftz fmz))
              (a0 (wrap 16 wa)) (a1 (bit-field wa 16 16))
              (b0 (wrap 16 wb)) (b1 (bit-field wb 16 16))
              (m0 (sm89-ftz :f16 ftzp (if (and (= fmz 1) (or (fzero-p :f16 a0) (fzero-p :f16 b0)))
                                          (ash (logxor (bit-at a0 15) (bit-at b0 15)) 15)
                                          (fmul :f16 :rne a0 b0))))
              (m1 (sm89-ftz :f16 ftzp (if (and (= fmz 1) (or (fzero-p :f16 a1) (fzero-p :f16 b1)))
                                          (ash (logxor (bit-at a1 15) (bit-at b1 15)) 15)
                                          (fmul :f16 :rne a1 b1))))
              (s0 (if (= sat 1) (sm89-fsat :f16 m0) m0))
              (s1 (if (= sat 1) (sm89-fsat :f16 m1) m1)))
         (set-reg gpr rd (logior (ash s1 16) s0))))))

(defsm89-fn sm89-exec-hfma2 (wa wb wc ofmt fmz ftz satrelu rd)
  (cond
    ((or (= ofmt 1) (= satrelu 3) (and (= ftz 1) (= fmz 1))) (raise :illegal))
    ((or (= ofmt 3) (= satrelu 2)) (raise :not-described)) ; E6M9_V2 or RELU variant
    (t (let ((ftzp (logior ftz fmz))
             (a0 (wrap 16 wa)) (a1 (bit-field wa 16 16))
             (b0 (wrap 16 wb)) (b1 (bit-field wb 16 16))
             (c0 (wrap 16 wc)) (c1 (bit-field wc 16 16)))
         (if (= ofmt 2) ; BF16_V2
             (let ((r0 (sm89-ftz :bf16 ftzp (ffma :bf16 :rne a0 b0 c0)))
                   (r1 (sm89-ftz :bf16 ftzp (ffma :bf16 :rne a1 b1 c1))))
               (set-reg gpr rd (logior (ash r1 16) r0)))
             (let* ((f0 (sm89-ftz :f16 ftzp
                          (if (and (= fmz 1) (or (fzero-p :f16 a0) (fzero-p :f16 b0)))
                              (fadd :f16 :rne (ash (logxor (bit-at a0 15) (bit-at b0 15)) 15) c0)
                              (ffma :f16 :rne a0 b0 c0))))
                    (f1 (sm89-ftz :f16 ftzp
                          (if (and (= fmz 1) (or (fzero-p :f16 a1) (fzero-p :f16 b1)))
                              (fadd :f16 :rne (ash (logxor (bit-at a1 15) (bit-at b1 15)) 15) c1)
                              (ffma :f16 :rne a1 b1 c1))))
                    (s0 (if (= satrelu 1) (sm89-fsat :f16 f0) f0))
                    (s1 (if (= satrelu 1) (sm89-fsat :f16 f1) f1)))
               (set-reg gpr rd (logior (ash s1 16) s0))))))))

(defmacro defsm89-hfma2-form (name doc b-kind c-kind &optional cbuf-guard)
  "Define one HFMA2 3-operand instruction form."
  (let* ((a-ext '(sm89-hvec-extract (reg gpr ra) iswza a-abs a-neg ftzp bf))
         (b-swz '(logior (ash iswzb-hi 2) iswzb-lo))
         (b-ext (ecase b-kind
                  (:reg `(sm89-hvec-extract (reg gpr rb) ,b-swz b-abs b-neg ftzp bf))
                  (:imm '(sm89-hvec-extract imm 0 0 0 ftzp bf))
                  (:cbuf `(sm89-hvec-extract (cbuf cbuf-bank cbuf-offset) ,b-swz b-abs b-neg ftzp bf))
                  (:ugpr `(sm89-hvec-extract (reg ugpr (wrap 6 ub)) ,b-swz b-abs b-neg ftzp bf))))
         (c-ext (ecase c-kind
                  (:reg '(sm89-hvec-extract (reg gpr rc) iswzc c-abs c-neg ftzp bf))
                  (:imm '(sm89-hvec-extract imm 0 0 0 ftzp bf))
                  (:cbuf '(sm89-hvec-extract (cbuf cbuf-bank cbuf-offset) iswzc c-abs c-neg ftzp bf))
                  (:ugpr '(sm89-hvec-extract (reg ugpr (wrap 6 uc)) iswzc c-abs c-neg ftzp bf))))
         (body `(let* ((ofmt (logior (ash ofmt-hi 1) ofmt-lo))
                       (bf (if (= ofmt 2) 1 0))
                       (ftzp (logior ftz fmz)))
                  (sm89-exec-hfma2 ,a-ext ,b-ext ,c-ext ofmt fmz ftz (logior (ash sat-hi 1) sat-lo) rd))))
    `(defsm89 ,name (:doc ,doc)
       ,(if cbuf-guard `(if (= cbuf-cx 1) (raise :not-described) ,body) body))))

(defsm89-fn sm89-exec-hmnmx2 (wa wb ofmt ftz nan xorsign pp rd)
  (cond
    ((= ofmt 1) (raise :illegal))
    ((or (= ofmt 3) (= xorsign 1)) (raise :not-described))
    (t (let ((a0 (wrap 16 wa)) (a1 (bit-field wa 16 16))
             (b0 (wrap 16 wb)) (b1 (bit-field wb 16 16)))
         (if (= ofmt 2) ; BF16_V2
             (let ((r0 (if (and (= nan 1) (or (fnan-p :bf16 a0) (fnan-p :bf16 b0)))
                           (fdefault-nan :bf16)
                           (if (= pp 1) (fmaxnum :bf16 a0 b0) (fminnum :bf16 a0 b0))))
                   (r1 (if (and (= nan 1) (or (fnan-p :bf16 a1) (fnan-p :bf16 b1)))
                           (fdefault-nan :bf16)
                           (if (= pp 1) (fmaxnum :bf16 a1 b1) (fminnum :bf16 a1 b1)))))
               (set-reg gpr rd (logior (ash r1 16) r0)))
             (let ((r0 (sm89-ftz :f16 ftz
                         (if (and (= nan 1) (or (fnan-p :f16 a0) (fnan-p :f16 b0)))
                             (fdefault-nan :f16)
                             (if (= pp 1) (fmaxnum :f16 a0 b0) (fminnum :f16 a0 b0)))))
                   (r1 (sm89-ftz :f16 ftz
                         (if (and (= nan 1) (or (fnan-p :f16 a1) (fnan-p :f16 b1)))
                             (fdefault-nan :f16)
                             (if (= pp 1) (fmaxnum :f16 a1 b1) (fminnum :f16 a1 b1))))))
               (set-reg gpr rd (logior (ash r1 16) r0))))))))

(defsm89-fn sm89-exec-hsetp2 (wa wb cmp bop h-and pred-s pred-s-not pred-d pred-dn)
  (cond
    ((= bop 3) (raise :illegal))
    ((= h-and 1) (raise :not-described))
    (t (let* ((c0 (fcompare-fmt :f16 cmp (wrap 16 wa) (wrap 16 wb)))
              (c1 (fcompare-fmt :f16 cmp (bit-field wa 16 16) (bit-field wb 16 16)))
              (pp (pred-at 0 pred-s pred-s-not)))
         (set-pred pred-d  (pred-combine bop c0 pp))
         (set-pred pred-dn (pred-combine bop c1 pp))))))

;;; ---- Ada Lovelace FP8 (E4M3FN / E5M2) and packed F2FP --------------------

(defsm89-fn sm89-norm-to-e5m2 (sign e sig24 rnd satfinite)
  "Round normalized (-1)^SIGN * 2^E * SIG24/2^23 to 8-bit E5M2 (bias 15)."
  (let ((be (+ e 15)))
    (cond
      ((>= be 1)
       (let* ((m (bit-field sig24 21 2))
              (g (bit-at sig24 20))
              (s (if (/= (bit-field sig24 0 20) 0) 1 0))
              (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand m 1) 1))) 1 0))
              (m2 (+ m inc))
              (be2 (if (= m2 4) (+ be 1) be))
              (mf (if (= m2 4) 0 m2)))
         (if (>= be2 31)
             (logior (ash sign 7) (if (= satfinite 1) #x7b #x7c))
             (logior (ash sign 7) (ash be2 2) mf))))
      (t (let ((sh (- 1 be)))
           (if (> sh 4)
               (ash sign 7)
               (let* ((rsh (+ 21 sh))
                      (v (ash sig24 (- rsh)))
                      (g (bit-at sig24 (- rsh 1)))
                      (s (if (/= (bit-field sig24 0 (- rsh 1)) 0) 1 0))
                      (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand v 1) 1))) 1 0))
                      (r (+ v inc)))
                 (logior (ash sign 7) r))))))))

(defsm89-fn sm89-norm-to-e4m3 (sign e sig24 rnd satfinite)
  "Round normalized (-1)^SIGN * 2^E * SIG24/2^23 to 8-bit E4M3FN (bias 7, max 448, 0x7F NaN)."
  (let ((be (+ e 7)))
    (cond
      ((>= be 1)
       (let* ((m (bit-field sig24 20 3))
              (g (bit-at sig24 19))
              (s (if (/= (bit-field sig24 0 19) 0) 1 0))
              (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand m 1) 1))) 1 0))
              (m2 (+ m inc))
              (be2 (if (= m2 8) (+ be 1) be))
              (mf (if (= m2 8) 0 m2)))
         (if (or (> be2 15) (and (= be2 15) (= mf 7)))
             (logior (ash sign 7) (if (= satfinite 1) #x7e #x7f))
             (logior (ash sign 7) (ash be2 3) mf))))
      (t (let ((sh (- 1 be)))
           (if (> sh 5)
               (ash sign 7)
               (let* ((rsh (+ 20 sh))
                      (v (ash sig24 (- rsh)))
                      (g (bit-at sig24 (- rsh 1)))
                      (s (if (/= (bit-field sig24 0 (- rsh 1)) 0) 1 0))
                      (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand v 1) 1))) 1 0))
                      (r (+ v inc)))
                 (logior (ash sign 7) r))))))))

(defsm89-fn sm89-f32-to-fp8 (x dstfmt rnd satfinite relu)
  "Convert IEEE F32 bits X to 8-bit E5M2 (DSTFMT=4) or E4M3FN (DSTFMT=5)."
  (let ((sign (bit-at x 31))
        (exp  (bit-field x 23 8))
        (frac (bit-field x 0 23)))
    (cond
      ((and (= exp 255) (/= frac 0)) (logior (ash sign 7) #x7f)) ; NaN
      ((and (= relu 1) (= sign 1)) 0)
      ((= exp 255)
       (if (= dstfmt 4)
           (logior (ash sign 7) (if (= satfinite 1) #x7b #x7c))
           (logior (ash sign 7) (if (= satfinite 1) #x7e #x7f))))
      ((= exp 0) (ash sign 7))
      ((= dstfmt 4) (sm89-norm-to-e5m2 sign (- exp 127) (logior (ash 1 23) frac) rnd satfinite))
      (t            (sm89-norm-to-e4m3 sign (- exp 127) (logior (ash 1 23) frac) rnd satfinite)))))

(defsm89-fn sm89-f16-to-fp8 (x dstfmt rnd satfinite relu)
  "Convert IEEE F16 bits X to 8-bit E5M2 (DSTFMT=4) or E4M3FN (DSTFMT=5)."
  (let ((sign (bit-at x 15))
        (exp  (bit-field x 10 5))
        (frac (bit-field x 0 10)))
    (cond
      ((and (= exp 31) (/= frac 0)) (logior (ash sign 7) #x7f)) ; NaN
      ((and (= relu 1) (= sign 1)) 0)
      ((= exp 31)
       (if (= dstfmt 4)
           (logior (ash sign 7) (if (= satfinite 1) #x7b #x7c))
           (logior (ash sign 7) (if (= satfinite 1) #x7e #x7f))))
      ((and (= exp 0) (= frac 0)) (ash sign 7))
      ((= exp 0)
       (if (= dstfmt 4)
           (let* ((m (bit-field frac 8 2))
                  (g (bit-at frac 7))
                  (s (if (/= (bit-field frac 0 7) 0) 1 0))
                  (inc (if (and (= rnd 0) (= g 1) (or (= s 1) (= (logand m 1) 1))) 1 0)))
             (logior (ash sign 7) (+ m inc)))
           (ash sign 7)))
      ((= dstfmt 4) (sm89-norm-to-e5m2 sign (- exp 15) (ash (logior (ash 1 10) frac) 13) rnd satfinite))
      (t            (sm89-norm-to-e4m3 sign (- exp 15) (ash (logior (ash 1 10) frac) 13) rnd satfinite)))))

(defsm89-fn sm89-fp8-to-f16 (x8 srcfmt relu)
  "Upconvert 8-bit E5M2 (SRCFMT=2) or E4M3FN (SRCFMT=3) to 16-bit IEEE F16."
  (let ((sign (bit-at x8 7)))
    (if (= srcfmt 2) ; E5M2 -> F16 (identical 5-bit exponent bias 15)
        (let ((exp (bit-field x8 2 5))
              (m   (bit-field x8 0 2)))
          (cond
            ((and (= exp 31) (/= m 0)) (fdefault-nan :f16))
            ((and (= relu 1) (= sign 1)) 0)
            ((and (= exp 0) (= m 0)) (ash sign 15))
            ((= exp 31) (logior (ash sign 15) #x7c00))
            (t (logior (ash sign 15) (ash exp 10) (ash m 8)))))
        ;; E4M3FN -> F16
        (let ((exp (bit-field x8 3 4))
              (m   (bit-field x8 0 3)))
          (cond
            ((and (= exp 15) (= m 7)) (fdefault-nan :f16))
            ((and (= relu 1) (= sign 1)) 0)
            ((and (= exp 0) (= m 0)) (ash sign 15))
            ((= exp 0) ; subnormal M * 2^-9 -> exact normal F16
             (let* ((k (cond ((= (bit-at m 2) 1) 2)
                             ((= (bit-at m 1) 1) 1)
                             (t 0)))
                    (be (+ 6 k))
                    (f  (ash (logand m (- (ash 1 k) 1)) (- 10 k))))
               (logior (ash sign 15) (ash be 10) f)))
            (t (logior (ash sign 15) (ash (+ exp 8) 10) (ash m 7))))))))

(defsm89-fn sm89-f32-to-f16-sat (x rnd satfinite relu)
  (let* ((v (if (and (= relu 1) (not (fnan-p :f32 x)) (= (bit-at x 31) 1)) 0 x))
         (r (if (= rnd 3) (fcvt :f16 :f32 :rtz v) (fcvt :f16 :f32 :rne v))))
    (if (and (= satfinite 1) (finf-p :f16 r))
        (logior (ash (bit-at r 15) 15) #x7bff)
        r)))

(defsm89-fn sm89-f32-to-bf16-sat (x rnd satfinite relu)
  (let* ((v (if (and (= relu 1) (not (fnan-p :f32 x)) (= (bit-at x 31) 1)) 0 x))
         (r (if (= rnd 3) (fcvt :bf16 :f32 :rtz v) (fcvt :bf16 :f32 :rne v))))
    (if (and (= satfinite 1) (finf-p :bf16 r))
        (logior (ash (bit-at r 15) 15) #x7f7f)
        r)))

(defsm89-fn sm89-f32-to-tf32 (x rnd relu)
  "Convert IEEE F32 to TF32 (sign + 8b exp + 10b mantissa in bits 31..13)."
  (let ((sign (bit-at x 31))
        (exp  (bit-field x 23 8))
        (frac (bit-field x 0 23)))
    (cond
      ((and (= exp 255) (/= frac 0)) #x7fc00000) ; qNaN
      ((and (= relu 1) (= sign 1)) 0)
      ((= exp 255) (logand x #xFFFFE000))
      ((= exp 0) (ash sign 31))
      ((= rnd 3) (logand x #xFFFFE000))
      (t (let* ((m10 (bit-field x 13 10))
                (g   (bit-at x 12))
                (s   (if (/= (bit-field x 0 12) 0) 1 0))
                (inc (if (and (= g 1) (or (= s 1) (= (logand m10 1) 1))) 1 0))
                (rounded (wrap 32 (+ (logand x #xFFFFE000) (ash inc 13)))))
           rounded)))))

;;; ---- Unified FP16 / FP8 Definitions ------------------------------------

(defmacro define-sass128-fp16 (isa)
  "Define packed FP16/BF16 and FP8 conversion instructions for 128-bit NVSASS ISA."
  (let* ((isa-sym (%sass128-sym isa))
         (is-sm89 (eq isa-sym 'sm89)))
    `(progn
       ,@(if is-sm89
             '(
              (defsm89 i2fp-rr (:doc "I2FP (register)")
                (sm89-i2fp-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd (reg gpr rb) rd))
              (defsm89 i2fp-ir (:doc "I2FP (immediate)")
                (sm89-i2fp-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd imm rd))
              (defsm89 i2fp-cr (:doc "I2FP (cbuf)")
                (if (= cbuf-cx 1)
                    (raise :not-described)
                    (sm89-i2fp-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd (cbuf cbuf-bank cbuf-offset) rd)))
              (defsm89 i2fp-ur (:doc "I2FP (uniform)")
                (sm89-i2fp-exec (logior (ash srcfmt-hi 1) srcfmt-lo) dstfmt rnd (reg ugpr (wrap 6 ub)) rd))

              (defsm89-hvec-form hadd2-rr "HADD2 (register-register)"  sm89-exec-hadd2 :reg    :b-abs b-abs :b-neg b-neg :tail (ftz sat ofmt rd) :imm-daz t)
              (defsm89-hvec-form hadd2-ri "HADD2 (register-immediate)" sm89-exec-hadd2 :imm    :tail (ftz sat ofmt rd) :imm-daz t)
              (defsm89-hvec-form hadd2-rc "HADD2 (register-cbuf)"      sm89-exec-hadd2 :cbuf   :b-abs c-abs :b-neg c-neg :tail (ftz sat ofmt rd))
              (defsm89-hvec-form hadd2-ru "HADD2 (register-uniform)"   sm89-exec-hadd2 :ugpr-c :b-abs c-abs :b-neg c-neg :tail (ftz sat ofmt rd))
              (defsm89-hvec-form hadd2-ir "HADD2 (immediate-register)" sm89-exec-hadd2 :imm    :tail (ftz sat ofmt rd) :imm-daz t)
              (defsm89-hvec-form hadd2-cr "HADD2 (cbuf-register)"      sm89-exec-hadd2 :cbuf   :b-abs b-abs :b-neg b-neg :tail (ftz sat ofmt rd))
              (defsm89-hvec-form hadd2-ur "HADD2 (uniform-register)"   sm89-exec-hadd2 :ugpr-b :b-abs b-abs :b-neg b-neg :tail (ftz sat ofmt rd))

              (defsm89-hvec-form hmul2-rr "HMUL2 (register)"  sm89-exec-hmul2 :reg    :b-abs b-abs :b-neg b-neg :ftz-var ftzp :tail (ftz fmz sat ofmt rd) :wrap-let ((ftzp (logior ftz fmz))))
              (defsm89-hvec-form hmul2-ir "HMUL2 (immediate)" sm89-exec-hmul2 :imm    :ftz-var ftzp :tail (ftz fmz sat ofmt rd) :wrap-let ((ftzp (logior ftz fmz))) :imm-daz t)
              (defsm89-hvec-form hmul2-cr "HMUL2 (cbuf)"      sm89-exec-hmul2 :cbuf   :b-abs b-abs :b-neg b-neg :ftz-var ftzp :tail (ftz fmz sat ofmt rd) :wrap-let ((ftzp (logior ftz fmz))))
              (defsm89-hvec-form hmul2-ur "HMUL2 (uniform)"   sm89-exec-hmul2 :ugpr-b :b-abs b-abs :b-neg b-neg :ftz-var ftzp :tail (ftz fmz sat ofmt rd) :wrap-let ((ftzp (logior ftz fmz))))

              (defsm89-hfma2-form hfma2-rr "HFMA2 (RRR)" :reg  :reg)
              (defsm89-hfma2-form hfma2-ri "HFMA2 (RRI)" :reg  :imm)
              (defsm89-hfma2-form hfma2-rc "HFMA2 (RRC)" :reg  :cbuf t)
              (defsm89-hfma2-form hfma2-ir "HFMA2 (RIR)" :imm  :reg)
              (defsm89-hfma2-form hfma2-cr "HFMA2 (RCR)" :cbuf :reg  t)
              (defsm89-hfma2-form hfma2-ur "HFMA2 (RUR)" :ugpr :reg)
              (defsm89-hfma2-form hfma2-ru "HFMA2 (RRU)" :reg  :ugpr)

              (defsm89-hvec-form hmnmx2-rr "HMNMX2 (register)"  sm89-exec-hmnmx2 :reg    :b-abs b-abs :b-neg b-neg :tail (ofmt ftz nan xorsign (pred-at 0 pred-s pred-s-not) rd) :wrap-let ((ofmt (logior (ash ofmt-hi 1) ofmt-lo)) (bf (if (= ofmt 2) 1 0))) :bf bf)
              (defsm89-hvec-form hmnmx2-ir "HMNMX2 (immediate)" sm89-exec-hmnmx2 :imm    :tail (ofmt ftz nan xorsign (pred-at 0 pred-s pred-s-not) rd) :wrap-let ((ofmt (logior (ash ofmt-hi 1) ofmt-lo)) (bf (if (= ofmt 2) 1 0))) :bf bf)
              (defsm89-hvec-form hmnmx2-cr "HMNMX2 (cbuf)"      sm89-exec-hmnmx2 :cbuf   :b-abs b-abs :b-neg b-neg :tail (ofmt ftz nan xorsign (pred-at 0 pred-s pred-s-not) rd) :wrap-let ((ofmt (logior (ash ofmt-hi 1) ofmt-lo)) (bf (if (= ofmt 2) 1 0))) :bf bf)
              (defsm89-hvec-form hmnmx2-ur "HMNMX2 (uniform)"   sm89-exec-hmnmx2 :ugpr-b :b-abs b-abs :b-neg b-neg :tail (ofmt ftz nan xorsign (pred-at 0 pred-s pred-s-not) rd) :wrap-let ((ofmt (logior (ash ofmt-hi 1) ofmt-lo)) (bf (if (= ofmt 2) 1 0))) :bf bf)

              (defsm89-hvec-form hsetp2-rr "HSETP2 (register)"  sm89-exec-hsetp2 :reg  :b-abs b-abs :b-neg b-neg :tail (cmp bop h-and pred-s pred-s-not pred-d pred-dn))
              (defsm89-hvec-form hsetp2-ri "HSETP2 (immediate)" sm89-exec-hsetp2 :imm  :tail (cmp bop h-and pred-s pred-s-not pred-d pred-dn))
              (defsm89-hvec-form hsetp2-rc "HSETP2 (cbuf)"      sm89-exec-hsetp2 :cbuf :b-abs c-abs :b-neg c-neg :tail (cmp bop h-and pred-s pred-s-not pred-d pred-dn))

              (defsm89-alu f2fp (:doc "F2FP (packed float and Ada FP8 conversion)")
                (let ((merge  (logior (ash merge-hi 1) merge-lo))
                      (dstfmt (logior (ash dstfmt-hi 1) dstfmt-lo)))
                  (cond
                    ((>= rnd 4) (raise :not-described)) ; .RS stochastic rounding
                    ((or (= dstfmt 2) (> dstfmt 5))
                     (if (= dstfmt 2) (raise :not-described) (raise :illegal))) ; E6M9 refused
                    ((and (/= rnd 0) (/= rnd 3)) (raise :illegal))
                    (t
                     (case merge
                       (0 ; PACK_AB: F32 Ra -> [31:16], F32 Rb -> [15:0]
                        (cond ((/= srcfmt 0) (raise :illegal))
                              ((= dstfmt 0) (set-dst uni (logior (ash (sm89-f32-to-f16-sat op-a rnd satfinite relu) 16)
                                                                 (sm89-f32-to-f16-sat op-b rnd satfinite relu))))
                              ((= dstfmt 1) (set-dst uni (logior (ash (sm89-f32-to-bf16-sat op-a rnd satfinite relu) 16)
                                                                 (sm89-f32-to-bf16-sat op-b rnd satfinite relu))))
                              (t (raise :illegal))))
                       (1 ; MERGE_C: Rc.extract -> [31:16], F32 Rb -> [15:0]
                        (let ((hi (if (= extract 1) (bit-field op-c 16 16) (wrap 16 op-c))))
                          (cond ((/= srcfmt 0) (raise :illegal))
                                ((= dstfmt 0) (set-dst uni (logior (ash hi 16) (sm89-f32-to-f16-sat op-b rnd satfinite relu))))
                                ((= dstfmt 1) (set-dst uni (logior (ash hi 16) (sm89-f32-to-bf16-sat op-b rnd satfinite relu))))
                                (t (raise :illegal)))))
                       (2 ; UNPACK_B: 2x FP8 (from Rb.H0 or Rb.H1 via extract-b) -> 2x F16
                        (if (or (/= dstfmt 0) (< srcfmt 2) (/= satfinite 0) (/= rnd 0))
                            (raise :illegal)
                            (let* ((half (if (= extract-b 1) (bit-field op-b 16 16) (wrap 16 op-b)))
                                   (b0 (wrap 8 half))
                                   (b1 (bit-field half 8 8)))
                              (set-dst uni (logior (ash (sm89-fp8-to-f16 b1 srcfmt relu) 16)
                                                   (sm89-fp8-to-f16 b0 srcfmt relu))))))
                       (3 ; PACK_B: F32 Rb -> TF32 Rd
                        (if (or (/= srcfmt 0) (/= dstfmt 3) (/= satfinite 0))
                            (raise :illegal)
                            (set-dst uni (sm89-f32-to-tf32 op-b rnd relu))))
                       (4 ; UNPACK_B_MERGE_C: 2x F16 Rb -> 2x FP8 in [15:0], Rc.extract -> [31:16]
                        (if (or (/= srcfmt 1) (and (/= dstfmt 4) (/= dstfmt 5)) (/= rnd 0))
                            (raise :illegal)
                            (let ((hi (if (= extract 1) (bit-field op-c 16 16) (wrap 16 op-c)))
                                  (f0 (wrap 16 op-b))
                                  (f1 (bit-field op-b 16 16)))
                              (set-dst uni (logior (ash hi 16)
                                                   (ash (sm89-f16-to-fp8 f1 dstfmt rnd satfinite relu) 8)
                                                   (sm89-f16-to-fp8 f0 dstfmt rnd satfinite relu))))))
                       (5 ; PACK_AB_MERGE_C: F32 Ra, F32 Rb -> 2x FP8 in [15:0], Rc.extract -> [31:16]
                        (if (or (/= srcfmt 0) (and (/= dstfmt 4) (/= dstfmt 5)) (/= rnd 0))
                            (raise :illegal)
                            (let ((hi (if (= extract 1) (bit-field op-c 16 16) (wrap 16 op-c))))
                              (set-dst uni (logior (ash hi 16)
                                                   (ash (sm89-f32-to-fp8 op-a dstfmt rnd satfinite relu) 8)
                                                   (sm89-f32-to-fp8 op-b dstfmt rnd satfinite relu))))))
                       (t (raise :illegal)))))))
              )
             '(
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
                                       (pack-half2 (half-pack-f16 r0) (half-pack-f16 r1))))))))

              ;; UNVERIFIED: HMUL2 FTZ/zero bits 76/80 unmodeled per Sail; mode bits f78w2 /= 0 refused.
              ;; Exact single rounding: 11-bit f16 significands have an exact 22-bit product in f32 (exp [-48, 30]).
              (defsm86-alu hmul2 (:doc "HMUL2: packed f16x2 multiply")
                (if (/= f78w2 0)
                    (raise :not-described)
                    (unpack-half-pair-f32 op-a f74w2 abs-a neg-a a0 a1
                      (unpack-half-pair-f32 op-second f60w2 abs-second neg-second b0 b1
                        (let ((r0 (canon :f16 (fcvt :f16 :f32 :rne (gpu-sat :f32 (fmul :f32 :rne a0 b0) b77))))
                              (r1 (canon :f16 (fcvt :f16 :f32 :rne (gpu-sat :f32 (fmul :f32 :rne a1 b1) b77)))))
                          (set-dst uni (pack-half2 (half-pack-f16 r0) (half-pack-f16 r1))))))))

              (defsm86-alu hmnmx2 (:doc "HMNMX2: packed f16x2 min where pred at 87 holds, else max")
                (unpack-half-pair-f32 op-a f74w2 abs-a neg-a a0 a1
                  (unpack-half-pair-f32 op-second f60w2 abs-second neg-second b0 b1
                    (let ((mp (pred-at uni f87w3 b90)))
                      (set-dst uni (pack-half2 (half-nminmax-f32 mp a0 b0) (half-nminmax-f32 mp a1 b1)))))))

              ;;; ---- HFMA2 ([sm86.sail] execute_HFMA2) ----------------------------------------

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
              )))))

(defmacro define-sass128-fp16-for-model ()
  `(define-sass128-fp16 ,(%sass128-sym (nvsass-sem-isa))))

(define-sass128-fp16-for-model)
