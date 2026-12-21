;;;; extfeat.lisp - tests for BC.cond, BFCVT, FJCVTZS, FRINT{32,64}{Z,X}, SYSL and system/PAuth hints (a64_extfeat).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.a64)

(defvar *cpu* (make-a64))

(defun e-check (label got want)
  (unless (equal got want)
    (error "~A failed: got ~S want ~S" label got want)))

(defun e-run (word &key (pc #x1000) (nzcv 0) (fpcr 0) (v1 0) (x16 0) (x30 0))
  (setf (a64-pc *cpu*) pc
        (a64-nzcv *cpu*) nzcv
        (a64-fpcr *cpu*) fpcr
        (a64-fpsr *cpu*) 0
        (a64-exc *cpu*) 0
        (aref (a64-v *cpu*) 0) 0
        (aref (a64-v *cpu*) 1) v1
        (aref (a64-x *cpu*) 0) 0
        (aref (a64-x *cpu*) 16) x16
        (aref (a64-x *cpu*) 30) x30)
  (a64-execute *cpu* word))

(defun e-step (word &key (pc #x1000) (nzcv 0))
  (with-isa (a64) (set-mem 32 pc word))
  (setf (a64-pc *cpu*) pc
        (a64-nzcv *cpu*) nzcv
        (a64-exc *cpu*) 0)
  (a64-step *cpu*)
  (a64-pc *cpu*))

;; 1. BC.cond (FEAT_HBC): bc.eq #16 (#x54000090)
(e-check "bc.eq taken" (e-step #x54000090 :pc #x1000 :nzcv #b0100) #x1010)
(e-check "bc.eq not taken" (e-step #x54000090 :pc #x1000 :nzcv #b0000) #x1004)
(format t "bc.cond checks passed~%")

;; 2. BFCVT (FEAT_BF16): bfcvt h0, s1 (#x1E634020)
(dolist (c '((#x3F800000 #x3F80 "1.0")
             (#x3FC00000 #x3FC0 "1.5")
             (#x3F808000 #x3F80 "tie to even down")
             (#x3F818000 #x3F82 "tie to even up")
             (#x00400000 #x0000 "+subnormal flush")
             (#x80400000 #x8000 "-subnormal flush")
             (#x7F7FFFFF #x7F80 "max finite rounds to +inf")
             (#x7F800000 #x7F80 "+inf")
             (#x7F800001 #x7FC0 "sNaN quietened")))
  (e-run #x1E634020 :v1 (first c))
  (e-check (third c) (list (aref (a64-v *cpu*) 0) (a64-fpsr *cpu*)) (list (second c) 0)))
(format t "bfcvt checks passed~%")

;; 3. FJCVTZS (FEAT_JSCVT): fjcvtzs w0, d1 (#x1E7E0020)
(dolist (c (list (list (fconst :f64 42.0) 42 4 0 "exact +42")
                 (list (fconst :f64 -42.0) #xFFFFFFD6 4 0 "exact -42")
                 (list #x0000000000000000 0 4 0 "+0.0 -> Z=1")
                 (list #x8000000000000000 0 0 0 "-0.0 -> Z=0")
                 (list (fconst :f64 3.75) 3 0 16 "3.75 -> IXC, Z=0")
                 (list (fconst :f64 -2147483648.0) #x80000000 4 0 "-2^31 exact")
                 (list #xC1E0000000100000 #x80000000 0 16 "-2^31-0.5 -> IXC, Z=0")
                 (list (fconst :f64 2147483648.0) #x80000000 0 1 "+2^31 -> IOC, Z=0")
                 (list #x41F0000000500000 5 0 1 "2^32+5 -> mod 2^32 = 5, IOC")
                 (list #x4590000000000000 0 0 1 "2^90 -> 0, IOC")
                 (list #x7FF0000000000000 0 0 1 "+Inf -> 0, IOC")
                 (list #x7FF8000000000000 0 0 1 "qNaN -> 0, IOC")))
  (e-run #x1E7E0020 :v1 (first c))
  (e-check (fifth c)
           (list (aref (a64-x *cpu*) 0) (a64-nzcv *cpu*) (logand (a64-fpsr *cpu*) 31))
           (list (second c) (third c) (fourth c))))
(format t "fjcvtzs checks passed~%")

;; 4. FRINT{32,64}{Z,X} (FEAT_FRINTTS)
;; frint32z s0, s1 (#x1E284020): 2.75 -> 2.0 + IXC; 2^31 -> -2^31 + IOC; +Inf -> -2^31 + IOC
(e-run #x1E284020 :v1 (fconst :f32 2.75))
(e-check "frint32z.s 2.75" (list (aref (a64-v *cpu*) 0) (logand (a64-fpsr *cpu*) 31))
         (list (fconst :f32 2.0) 16))
(e-run #x1E284020 :v1 (fconst :f32 2147483648.0))
(e-check "frint32z.s +2^31" (list (aref (a64-v *cpu*) 0) (logand (a64-fpsr *cpu*) 31))
         (list (fconst :f32 -2147483648.0) 1))
;; frint32x s0, s1 (#x1E28C020): 2.75 (RNE) -> 3.0 + IXC
(e-run #x1E28C020 :v1 (fconst :f32 2.75))
(e-check "frint32x.s 2.75" (list (aref (a64-v *cpu*) 0) (logand (a64-fpsr *cpu*) 31))
         (list (fconst :f32 3.0) 16))
;; frint64z d0, d1 (#x1E694020): -3.75 -> -3.0 + IXC; +Inf -> -2^63 + IOC
(e-run #x1E694020 :v1 (fconst :f64 -3.75))
(e-check "frint64z.d -3.75" (list (aref (a64-v *cpu*) 0) (logand (a64-fpsr *cpu*) 31))
         (list (fconst :f64 -3.0) 16))
(e-run #x1E694020 :v1 #x7FF0000000000000)
(e-check "frint64z.d +Inf" (list (aref (a64-v *cpu*) 0) (logand (a64-fpsr *cpu*) 31))
         (list #xC3E0000000000000 1))
;; frint64x d0, d1 (#x1E69C020): -3.75 (RNE) -> -4.0 + IXC; exact 5.0 -> 5.0, no flags
(e-run #x1E69C020 :v1 (fconst :f64 -3.75))
(e-check "frint64x.d -3.75" (list (aref (a64-v *cpu*) 0) (logand (a64-fpsr *cpu*) 31))
         (list (fconst :f64 -4.0) 16))
(e-run #x1E69C020 :v1 (fconst :f64 5.0))
(e-check "frint64x.d 5.0" (list (aref (a64-v *cpu*) 0) (logand (a64-fpsr *cpu*) 31))
         (list (fconst :f64 5.0) 0))
(format t "frint32/64 checks passed~%")

;; 5. SYSL and feature-gated system hints + PAuth hints
(e-run #xD5280000)
(e-check "sysl illegal" (a64-exc *cpu*) +exc-illegal+)
(dolist (w '(#xD503245F #xD50322DF #xD503229F #xD50320DF #xD503227F #xD503233F #xD50323BF))
  (e-run w)
  (e-check "hint ok" (a64-exc *cpu*) 0))
(e-run #xD503251F :x16 #xF) ; chkfeat with :gcs -> clears bit 0
(e-check "chkfeat x16" (aref (a64-x *cpu*) 16) #xE)
(format t "sysl/hints checks passed~%")
