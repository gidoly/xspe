;;;; neon-sh.lisp - Advanced SIMD shifts: by immediate (with accumulate, insert, rounding, narrowing, widening) and by register.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As neon-int.lisp. A shift by immediate takes its element size from the
;;;; leading one of L:imm6 (or of imm6 for the narrowing and widening forms,
;;;; or of VMOVL's imm3H) and its amount from the rest ([instrs32] VSHR_A1 ...).
;;;; A shift by register takes the signed low byte of each element of Vn:
;;;; positive left, negative right. A shift by the element size or more gives
;;;; what the pseudocode's exact integers give (0, or the sign for a signed
;;;; right shift; a rounding shift by exactly the size the rounding bit), here
;;;; tested before the shift so that no shift of a 64-bit value is by 64 or
;;;; more. A saturating left shift tests the bits it would shift out
;;;; (QSHL) rather than forming the wider product.

(in-package :isa.a32)

;;; ---- the sizes ---------------------------------------------------------------------

;; (shift-sized kind body...): BODY with ESIZE (and ESIZE2) the element size
;; and SH the shift amount. KIND :right and :left read L:imm6 (VSHR, VSHL
;; ...), :narrow and :long imm6 (VSHRN, VSHLL: ESIZE the narrow size); a
;; leading one below bit 3 is another encoding's (UNDEFINED here)
(defmacro shift-sized (kind &body body)
  (let* ((sizes (if (member kind '(:right :left)) '(64 32 16 8) '(32 16 8)))
         (amount (lambda (e)
                   (ecase kind
                     (:right (if (= e 64) '(- 64 imm6) `(- ,(* 2 e) imm6)))
                     (:left (if (= e 64) 'imm6 `(- imm6 ,e)))
                     (:narrow `(- ,(* 2 e) imm6))
                     (:long `(- imm6 ,e))))))
    `(let ((li ,(if (member kind '(:right :left)) '(logior (ash l 6) imm6) 'imm6)))
       (cond ,@(mapcar (lambda (e)
                         `((>= li ,(if (member kind '(:right :left)) (if (= e 64) 64 e) e))
                           (let ((sh ,(funcall amount e)))
                             ,@(sublis (list (cons 'esize e) (cons 'esize2 (* 2 e))) body))))
                       sizes)
             (t (raise :illegal))))))

;;; ---- element shifts -------------------------------------------------------------------

;; X (ESIZE bits) shifted right by SH (1 or more), unsigned where U (each
;; branch of one signedness, so that a 64-bit one stays within 64 bits)
(defmacro shr-elem (esize x sh u)
  `(if (>= ,sh ,esize)
       (if (= ,u 1) 0 (ash (sext ,esize ,x) ,(- 1 esize)))
       (if (= ,u 1) (ash ,x (- ,sh)) (ash (sext ,esize ,x) (- ,sh)))))
;; the same, rounded: plus the last bit shifted out
(defmacro rshr-elem (esize x sh u)
  `(cond ((> ,sh ,esize) 0)
         ((= ,sh ,esize) (if (= ,u 1) (bit-at ,x ,(- esize 1)) 0))
         ((= ,u 1) (+ (ash ,x (- ,sh)) (bit-at ,x (- ,sh 1))))
         (t (+ (ash (sext ,esize ,x) (- ,sh)) (bit-at ,x (- ,sh 1))))))
;; X shifted left by SH (0 or more): 0 from ESIZE up
(defmacro shl-elem (esize x sh) `(if (>= ,sh ,esize) 0 (wrap ,esize (ash ,x ,sh))))

;; the integer V (an element read signed or unsigned) shifted left by K (0 or
;; more), saturated to ESIZE bits, unsigned where DU (QC)
(defmacro qshl (esize v k du)
  (let ((x (gensym "X")) (s (gensym "K")) (hi (gensym "HI")))
    `(let ((,x ,v) (,s ,k))
       (cond ((= ,x 0) 0)
             ((and (= ,du 1) (< ,x 0)) (set-qc) 0)
             ((= ,s 0) (wrap ,esize ,x))
             ((>= ,s ,esize)
              (set-qc)
              (if (= ,du 1) ,(- (ash 1 esize) 1) (if (< ,x 0) ,(- (ash 1 (- esize 1))) ,(- (ash 1 (- esize 1)) 1))))
             ((= ,du 1)
              (if (/= (ash ,x (- ,s ,esize)) 0)
                  (progn (set-qc) ,(- (ash 1 esize) 1))
                  (wrap ,esize (ash (wrap ,esize ,x) ,s))))
             (t (let ((,hi (ash ,x (- (+ ,s 1) ,esize))))
                  (if (or (= ,hi 0) (= ,hi -1))
                      (wrap ,esize (ash (wrap ,esize ,x) ,s))
                      (progn (set-qc) (if (< ,x 0) ,(- (ash 1 (- esize 1))) ,(- (ash 1 (- esize 1)) 1))))))))))

;;; ---- by immediate ----------------------------------------------------------------------

(defmacro neon-shift-imm (kind expr)
  `(if (q-odd-p vd vm)
       (raise :illegal)
       (let ((dd (dn-of vd d)) (mm (dn-of vm m)))
         (shift-sized ,kind (neon-map2 esize (dd mm) (x z) ,expr)))))

;; VSHR, VSRA, VRSHR, VRSRA
(defvfp (vshr-a1 vshr-t1) (neon-shift-imm :right (shr-elem esize x sh u)))
(defvfp (vsra-a1 vsra-t1) (neon-shift-imm :right (+ z (shr-elem esize x sh u))))
(defvfp (vrshr-a1 vrshr-t1) (neon-shift-imm :right (rshr-elem esize x sh u)))
(defvfp (vrsra-a1 vrsra-t1) (neon-shift-imm :right (+ z (rshr-elem esize x sh u))))
;; VSRI: the bits of X >> SH inserted, Vd's above them kept
(defvfp (vsri-a1 vsri-t1)
  (neon-shift-imm :right (let ((mask (shr-elem esize (ones-of esize) sh 1)))
                           (logior (logand z (lognot mask)) (shr-elem esize x sh 1)))))
;; VSHL, VSLI (by immediate)
(defvfp (vshl-i-a1 vshl-i-t1) (neon-shift-imm :left (shl-elem esize x sh)))
(defvfp (vsli-a1 vsli-t1)
  (neon-shift-imm :left (let ((mask (shl-elem esize (ones-of esize) sh)))
                          (logior (logand z (lognot mask)) (shl-elem esize x sh)))))
;; VQSHL, VQSHLU (by immediate): source unsigned where U and op, destination where U; U 0 op 0 UNDEFINED
(defvfp (vqshl-i-a1 vqshl-i-t1)
  (if (and (= u 0) (= op 0))
      (raise :illegal)
      (neon-shift-imm :left (qshl esize (int-of esize x (logand u op)) sh u))))

;; the narrowing ones: D[d] from Q[m] (Vm even); VSHRN, VRSHRN, VQSHRN,
;; VQSHRUN (U 1 op 0), VQRSHRN, VQRSHRUN
(defmacro neon-shift-narrow (expr)
  `(if (= (logand vm 1) 1)
       (raise :illegal)
       (let ((dd (dn-of vd d)) (a (dpair (dn-of vm m))))
         (shift-sized :narrow (set-dreg dd (lanes esize (i) (let ((x (el esize2 a i))) ,expr)))))))
(defvfp (vshrn-a1 vshrn-t1) (neon-shift-narrow (shr-elem esize2 x sh 1)))
(defvfp (vrshrn-a1 vrshrn-t1) (neon-shift-narrow (rshr-elem esize2 x sh 1)))
(defvfp (vqshrn-a1 vqshrn-t1)
  (if (and (= u 0) (= op 0)) (raise :illegal) (neon-shift-narrow (satq esize (shr-elem esize2 x sh (logand u op)) u))))
(defvfp (vqrshrn-a1 vqrshrn-t1)
  (if (and (= u 0) (= op 0)) (raise :illegal) (neon-shift-narrow (satq esize (rshr-elem esize2 x sh (logand u op)) u))))

;; VSHLL (A1: by imm6 - esize, 1 or more), VMOVL (by 0, imm3H): Q[d] (Vd even) from D[m]
(defvfp (vshll-a1 vshll-t1)
  (if (= (logand vd 1) 1)
      (raise :illegal)
      (let ((a (dreg (dn-of vm m))))
        (shift-sized :long (set-dpair (dn-of vd d) (long-lanes esize (i) (ash (int-of esize (el esize a i) u) sh)))))))
(defvfp (vmovl-a1 vmovl-t1)
  (if (= (logand vd 1) 1)
      (raise :illegal)
      (let ((a (dreg (dn-of vm m))) (imm6 (ash imm3h 3)))
        (shift-sized :long (set-dpair (dn-of vd d) (long-lanes esize (i) (int-of esize (el esize a i) u)))))))

;;; ---- by register ---------------------------------------------------------------------------

;; X shifted by the signed low byte S of the element: VSHL, VRSHL (ROUND)
(defmacro shift-reg (esize x s u round)
  `(if (>= ,s 0)
       (shl-elem ,esize ,x ,s)
       ,(if round `(rshr-elem ,esize ,x (- ,s) ,u) `(shr-elem ,esize ,x (- ,s) ,u))))
;; VQSHL, VQRSHL (by register): saturated where shifted left
(defmacro qshift-reg (esize x s u round)
  `(if (>= ,s 0)
       (qshl ,esize (int-of ,esize ,x ,u) ,s ,u)
       (wrap ,esize ,(if round `(rshr-elem ,esize ,x (- ,s) ,u) `(shr-elem ,esize ,x (- ,s) ,u)))))

(defmacro neon-shift-reg (expr)
  `(neon-3same (0 1 2 3) (neon-map3 esize (dd mm nn) (x y z) (let ((s (sext 8 (logand y #xFF)))) ,expr))))
(defvfp (vshl-r-a1 vshl-r-t1) (neon-shift-reg (shift-reg esize x s u nil)))
(defvfp (vrshl-a1 vrshl-t1) (neon-shift-reg (shift-reg esize x s u t)))
(defvfp (vqshl-r-a1 vqshl-r-t1) (neon-shift-reg (qshift-reg esize x s u nil)))
(defvfp (vqrshl-a1 vqrshl-t1) (neon-shift-reg (qshift-reg esize x s u t)))
