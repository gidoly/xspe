;;;; g4.lisp - the Tensor G4 model (a64_g4): the Pixel 9's features and the facts they were read with.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.a64)

(defun g-check (label got want)
  (unless (equal got want)
    (error "~A failed: got ~S want ~S" label got want)))

;; the features the tree has an instruction description for
(g-check "fp16" (if (a64-has :fp16) 1 0) 1)
(g-check "lse" (if (a64-has :lse) 1 0) 1)
(g-check "rdm" (if (a64-has :rdm) 1 0) 1)
(g-check "jscvt" (if (a64-has :jscvt) 1 0) 1)
(g-check "rcpc" (if (a64-has :rcpc) 1 0) 1)
(g-check "rcpc2" (if (a64-has :rcpc2) 1 0) 1)
(g-check "dotprod" (if (a64-has :dotprod) 1 0) 1)
(g-check "flagm" (if (a64-has :flagm) 1 0) 1)
(g-check "frintts" (if (a64-has :frintts) 1 0) 1)
(g-check "pauth" (if (a64-has :pauth) 1 0) 1)
(g-check "bti" (if (a64-has :bti) 1 0) 1)
(g-check "dgh" (if (a64-has :dgh) 1 0) 1)
(g-check "bf16" (if (a64-has :bf16) 1 0) 1)

;; The extensions exercised by the G4 and MTE tests.
(g-check "sve" (if (a64-has :sve) 1 0) 1)
(g-check "sve2" (if (a64-has :sve2) 1 0) 1)
(g-check "i8mm" (if (a64-has :i8mm) 1 0) 1)
(g-check "mte" (if (a64-has :mte) 1 0) 1)

;; the facts behind them (AT_HWCAP, AT_HWCAP2, PR_SVE_GET_VL, PR_GET_TAGGED_ADDR_CTRL on the Pixel 9)
(g-check "hwcap" (model-prop 'g4 :hwcap) #xefffffff)
(g-check "hwcap2" (model-prop 'g4 :hwcap2) #x805ef3ff)
(g-check "SVE vector length" (model-prop 'g4 :sve-vl) 16)
(g-check "tagged addresses" (model-prop 'g4 :tagged-addr) #x1)

;; SVE's predicate state exists in an SVE model: P0-P15 and FFR, one bit a vector byte
(let ((cpu (make-a64)))
  (setf (aref (a64-pred cpu) 0) 3
        (a64-ffr cpu) 1)
  (g-check "p0" (aref (a64-pred cpu) 0) 3)
  (g-check "ffr" (a64-ffr cpu) 1))

;; USDOT V1.4S, V2.16B, V3.16B (FEAT_I8MM): unsigned V2 bytes times signed V3 bytes, added to V1.
;; V2 is 1 in every byte, V3 is #xFF (-1 signed) in every byte, V1's lane 0 is 5: lane 0 is 5 - 4,
;; the others 0 - 4.
(let ((cpu (make-a64)))
  (with-isa (a64)
    (set-mem 32 #x1000 (isa-encode 'isa.a64::a64 'usdot-advsimd-vec :rd 1 :rn 2 :rm 3 :q 1)))
  (setf (a64-pc cpu) #x1000
        (a64-exc cpu) 0
        (aref (a64-v cpu) 1) 5
        (aref (a64-v cpu) 2) #x01010101010101010101010101010101
        (aref (a64-v cpu) 3) #xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF)
  (a64-step cpu)
  (g-check "usdot lane 0" (logand (aref (a64-v cpu) 1) #xFFFFFFFF) 1)
  (g-check "usdot lane 1" (logand (ash (aref (a64-v cpu) 1) -32) #xFFFFFFFF) #xFFFFFFFC))

;; EOR3 Z1.D, Z2.D, Z3.D (SVE2): Z1 = Z1 EOR Z2 EOR Z3, and Z is V at the 128-bit vector length
(let ((cpu (make-a64))
      (x #x0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F0F)
      (y #x00FF00FF00FF00FF00FF00FF00FF00FF)
      (zz #x0000FFFF0000FFFF0000FFFF0000FFFF))
  (with-isa (a64)
    (set-mem 32 #x1000 (isa-encode 'isa.a64::a64 'eor3-z-zzz :zdn 1 :zm 2 :zk 3)))
  (setf (a64-pc cpu) #x1000
        (a64-exc cpu) 0
        (aref (a64-v cpu) 1) x
        (aref (a64-v cpu) 2) y
        (aref (a64-v cpu) 3) zz)
  (a64-step cpu)
  (g-check "eor3" (aref (a64-v cpu) 1) (logxor x y zz)))

;; SQADD Z1.S, P0/M, Z1.S, Z2.S (SVE2): lanes 0 and 2 active (a predicate bit a byte, 4 each for
;; 32-bit lanes), so lane 0 saturates high, lane 1 keeps Z1, lane 2 saturates low
(let ((cpu (make-a64)))
  (with-isa (a64)
    (set-mem 32 #x1000 (isa-encode 'isa.a64::a64 'sqadd-z-p-zz :zdn 1 :zm 2 :pg 0 :size 2)))
  (setf (a64-pc cpu) #x1000
        (a64-exc cpu) 0
        (aref (a64-v cpu) 1) (logior #x7FFFFFFF (ash 5 32) (ash #x80000000 64))
        (aref (a64-v cpu) 2) (logior 1 (ash 7 32) (ash #x80000000 64))
        (aref (a64-pred cpu) 0) #x0101)
  (a64-step cpu)
  (g-check "sqadd saturates high" (logand (aref (a64-v cpu) 1) #xFFFFFFFF) #x7FFFFFFF)
  (g-check "sqadd merges" (logand (ash (aref (a64-v cpu) 1) -32) #xFFFFFFFF) 5)
  (g-check "sqadd saturates low" (logand (ash (aref (a64-v cpu) 1) -64) #xFFFFFFFF) #x80000000))

;; the rest of the predicated saturating family: V1 <- the operation on V1 and V2, in the P0 lanes
(defun sve-run (name x y mask)
  "the V1 result of NAME Z1.S, P0/M, Z1.S, Z2.S with V1 X, V2 Y and P0 MASK"
  (let ((cpu (make-a64)))
    (with-isa (a64) (set-mem 32 #x1000 (isa-encode 'isa.a64::a64 name :zdn 1 :zm 2 :pg 0 :size 2)))
    (setf (a64-pc cpu) #x1000
          (a64-exc cpu) 0
          (aref (a64-v cpu) 1) x
          (aref (a64-v cpu) 2) y
          (aref (a64-pred cpu) 0) mask)
    (a64-step cpu)
    (aref (a64-v cpu) 1)))

(let ((r (sve-run 'isa.a64::sqsub-z-p-zz (logior #x80000000 (ash 5 32)) 1 #x1)))
  (g-check "sqsub saturates low" (logand r #xFFFFFFFF) #x80000000)
  (g-check "sqsub merges" (logand (ash r -32) #xFFFFFFFF) 5))
(g-check "uqadd saturates" (logand (sve-run 'isa.a64::uqadd-z-p-zz #xFFFFFFFF 1 #x1) #xFFFFFFFF) #xFFFFFFFF)
(g-check "uqsub saturates" (logand (sve-run 'isa.a64::uqsub-z-p-zz 1 2 #x1) #xFFFFFFFF) 0)

;; the predicated merging family (ADD, SUB, AND, ORR, EOR, BIC): lane 0 active, lane 1 merges
(g-check "add merges" (let ((r (sve-run 'isa.a64::add-z-p-zz #x0000000900000005 #x0000000100000007 #x1)))
                        (list (logand r #xFFFFFFFF) (logand (ash r -32) #xFFFFFFFF)))
         '(12 9))
(g-check "sub wraps" (logand (sve-run 'isa.a64::sub-z-p-zz 5 7 #x1) #xFFFFFFFF) #xFFFFFFFE)
(g-check "and" (logand (sve-run 'isa.a64::and-z-p-zz #xF0F0 #x0FF0 #x1) #xFFFFFFFF) #x00F0)
(g-check "orr" (logand (sve-run 'isa.a64::orr-z-p-zz #xF0F0 #x0FF0 #x1) #xFFFFFFFF) #xFFF0)
(g-check "eor" (logand (sve-run 'isa.a64::eor-z-p-zz #xFFFF #x0FF0 #x1) #xFFFFFFFF) #xF00F)
(g-check "bic" (logand (sve-run 'isa.a64::bic-z-p-zz #xFFFF #x0FF0 #x1) #xFFFFFFFF) #xF00F)

;; the predicated unary forms: V1 <- ABS/NEG of Z2 in the P0 lanes, the other V1 lanes keep their value
(defun sve-run-un (name x init mask)
  "the V1 result of NAME Z1.S, P0/M, Z2.S with Z2 X, V1 INIT and P0 MASK"
  (let ((cpu (make-a64)))
    (with-isa (a64) (set-mem 32 #x1000 (isa-encode 'isa.a64::a64 name :zd 1 :zn 2 :pg 0 :size 2)))
    (setf (a64-pc cpu) #x1000
          (a64-exc cpu) 0
          (aref (a64-v cpu) 1) init
          (aref (a64-v cpu) 2) x
          (aref (a64-pred cpu) 0) mask)
    (a64-step cpu)
    (aref (a64-v cpu) 1)))

(g-check "abs merges" (let ((r (sve-run-un 'isa.a64::abs-z-p-z #xFFFFFFFB #x0000006300000042 #x1)))
                        (list (logand r #xFFFFFFFF) (logand (ash r -32) #xFFFFFFFF)))
         '(5 99))
(g-check "neg" (let ((r (sve-run-un 'isa.a64::neg-z-p-z 3 #x0000006300000042 #x1)))
                 (list (logand r #xFFFFFFFF) (logand (ash r -32) #xFFFFFFFF)))
         '(#xFFFFFFFD 99))

;; the signed/unsigned splits: -1 is below 1 signed and above it unsigned
(g-check "smax signed" (logand (sve-run 'isa.a64::smax-z-p-zz #xFFFFFFFF 1 #x1) #xFFFFFFFF) 1)
(g-check "umax unsigned" (logand (sve-run 'isa.a64::umax-z-p-zz #xFFFFFFFF 1 #x1) #xFFFFFFFF) #xFFFFFFFF)
(g-check "smin signed" (logand (sve-run 'isa.a64::smin-z-p-zz #xFFFFFFFF 1 #x1) #xFFFFFFFF) #xFFFFFFFF)
(g-check "umin unsigned" (logand (sve-run 'isa.a64::umin-z-p-zz #xFFFFFFFF 1 #x1) #xFFFFFFFF) 1)
(g-check "sabd signed" (logand (sve-run 'isa.a64::sabd-z-p-zz 1 5 #x1) #xFFFFFFFF) 4)
(g-check "uabd" (logand (sve-run 'isa.a64::uabd-z-p-zz 5 2 #x1) #xFFFFFFFF) 3)
(g-check "mul wraps" (logand (sve-run 'isa.a64::mul-z-p-zz #x10000 #x10000 #x1) #xFFFFFFFF) 0)

;; SVE2's accumulating absolute difference: unpredicated, the destination a third register
(defun sve-run-acc (name zda zn zm)
  "the Zda result of NAME Zda.S, Zn.S, Zm.S with the three registers"
  (let ((cpu (make-a64)))
    (with-isa (a64) (set-mem 32 #x1000 (isa-encode 'isa.a64::a64 name :zda 1 :zn 2 :zm 3 :size 2)))
    (setf (a64-pc cpu) #x1000
          (a64-exc cpu) 0
          (aref (a64-v cpu) 1) zda
          (aref (a64-v cpu) 2) zn
          (aref (a64-v cpu) 3) zm)
    (a64-step cpu)
    (aref (a64-v cpu) 1)))

(g-check "saba" (logand (sve-run-acc 'isa.a64::saba-z-zzz 10 1 5) #xFFFFFFFF) 14)
(g-check "uaba" (logand (sve-run-acc 'isa.a64::uaba-z-zzz 10 5 2) #xFFFFFFFF) 13)
