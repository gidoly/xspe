;;;; neon-perm.lisp - Advanced SIMD's permutes and immediates: VDUP, VEXT, VTBL, VTBX, VZIP, VUZP, VTRN, VSWP, VREV, VMOV, VMVN, VORR, VBIC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As vfp.lisp: [instrs32]'s decode and execute functions, an A32 and a T32
;;;; encoding on one body (DEFVFP), on neon.lisp's vocabulary. Each result is
;;;; formed from the registers as they were before it is written (the
;;;; pseudocode's Din), so VTBL's table may hold its destination and VZIP's,
;;;; VUZP's, VTRN's and VSWP's two registers change together. Where those
;;;; name one register twice (Dd = Dm) the pseudocode gives UNKNOWN bits:
;;;; (undefined 64) here. VEXT of Q registers takes its bytes from the 256
;;;; bits Qm:Qn one by one, so no value wider than 128 bits is formed.
;;;;
;;;; The immediates are AdvSIMDExpandImm (Arm ARM F1.4.6): cmode<3:1> picks a
;;;; 32-bit or 16-bit pattern of the byte imm8 (i:imm3:imm4) shifted, or with
;;;; ones below it (110x), a byte replicated (1110, op 0), a byte mask, each
;;;; bit of imm8 a byte of ones (1110, op 1), or an f32 (1111, op 0; op 1 is
;;;; UNDEFINED). VMOV writes it, VMVN its complement, VORR ORs it in and VBIC
;;;; clears its bits.

(in-package :isa.a32)

;;; ---- the immediates ------------------------------------------------------------------

;; AdvSIMDExpandImm(OP, CMODE, IMM8), a 64-bit value
(defmacro adv-simd-imm (op cmode imm8)
  (let ((o (gensym "OP")) (c (gensym "CM")) (i (gensym "I")))
    `(let ((,o ,op) (,c ,cmode) (,i ,imm8))
       (case (ash ,c -1)
         (0 (* ,i #x0000000100000001))
         (1 (* (ash ,i 8) #x0000000100000001))
         (2 (* (ash ,i 16) #x0000000100000001))
         (3 (* (ash ,i 24) #x0000000100000001))
         (4 (* ,i #x0001000100010001))
         (5 (* (ash ,i 8) #x0001000100010001))
         (6 (* (if (= (bit-at ,c 0) 0) (logior (ash ,i 8) #xFF) (logior (ash ,i 16) #xFFFF)) #x0000000100000001))
         (t (cond ((and (= (bit-at ,c 0) 0) (= ,o 0)) (* ,i #x0101010101010101))
                  ((= (bit-at ,c 0) 0) (lanes 8 (k) (if (= (bit-at ,i k) 1) #xFF 0)))
                  (t (* (logior (ash (bit-at ,i 7) 31) (ash (- 1 (bit-at ,i 6)) 30)
                                (if (= (bit-at ,i 6) 1) #x3E000000 0) (ash (logand ,i 63) 19))
                        #x0000000100000001))))))))

;; the immediate of an encoding: i:imm3:imm4, cmode in bits 11-8
(defmacro neon-imm8 () `(logior (ash i 7) (ash imm3 4) imm4))
(defmacro neon-cmode () `(bit-field insn 8 4))

;; VMOV, VMVN, VORR, VBIC (immediate) ([instrs32] VMOV_i_Op_A ...): OP the
;; expansion's op, KIND what is done with it
(defmacro neon-imm-op (op kind)
  `(if (q-odd-p vd)
       (raise :illegal)
       (let ((cmode (neon-cmode)) (dd (dn-of vd d)))
         (if (and (= cmode 15) (= ,op 1))
             (raise :illegal)
             (let ((imm (adv-simd-imm ,op cmode (neon-imm8))))
               (dotimes (r (+ q 1))
                 ,(ecase kind
                    (:mov '(set-dreg (+ dd r) imm))
                    (:mvn '(set-dreg (+ dd r) (logxor imm #xFFFFFFFFFFFFFFFF)))
                    (:orr '(set-dreg (+ dd r) (logior (dreg (+ dd r)) imm)))
                    (:bic '(set-dreg (+ dd r) (logand (dreg (+ dd r)) (logxor imm #xFFFFFFFFFFFFFFFF)))))))))))

;;; ---- the execute functions ---------------------------------------------------------

;; VDUP (general-purpose register) ([instrs32] VDUP_r_Op_A): B:E 00 a word, 01 a halfword, 10 a byte
(defmacro vdup-r-op ()
  `(let ((be (logior (ash b 1) e)) (dd (dn-of vd d)))
     (cond ((or (q-odd-p vd) (= be 3)) (raise :illegal))
           ((= rt 15) (raise :unpredictable))
           (t (let ((x (r rt))
                    (size (case be (0 2) (1 1) (t 0))))
                (neon-sized (0 1 2)
                  (let ((v (lanes esize (k) x))) (dotimes (rr (+ q 1)) (set-dreg (+ dd rr) v)))))))))

;; VDUP (scalar) ([instrs32] VDUP_s_Op_A): imm4 xxx1 a byte, xx10 a halfword, x100 a word
(defmacro vdup-s-op ()
  `(if (or (= (logand imm4 7) 0) (q-odd-p vd))
       (raise :illegal)
       (let* ((dd (dn-of vd d)) (src (dreg (dn-of vm m)))
              (size (cond ((= (bit-at imm4 0) 1) 0) ((= (bit-at imm4 1) 1) 1) (t 2)))
              (index (ash imm4 (- (+ size 1)))))
         (neon-sized (0 1 2)
           (let ((v (lanes esize (k) (el esize src index)))) (dotimes (rr (+ q 1)) (set-dreg (+ dd rr) v)))))))

;; VEXT: neon.lisp (VEXT-OP), as the encodings whose size 11 is VEXT's run it too

;; VTBL, VTBX ([instrs32] VTBL_Op_A): each byte of Dm an index into the
;; len + 1 registers from Dn; out of range: 0 (VTBL, op 0) or Dd's byte kept (VTBX)
(defmacro vtbl-op ()
  `(let ((dd (dn-of vd d)) (nn (dn-of vn n)) (mm (dn-of vm m)) (tlen (+ len 1)))
     (if (> (+ nn tlen) 32)
         (raise :unpredictable)
         (let ((idx (dreg mm)) (old (dreg dd)))
           (set-dreg dd (lanes 8 (k) (let ((j (el 8 idx k)))
                                       (cond ((< j (* 8 tlen)) (el 8 (dreg (+ nn (ash j -3))) (logand j 7)))
                                             ((= op 0) 0)
                                             (t (el 8 old k))))))))))

;; VTRN ([instrs32] VTRN_Op_A): Dd's odd elements and Dm's even ones exchanged, in each register pair
(defmacro vtrn-op ()
  `(if (or (= size 3) (q-odd-p vd vm))
       (raise :illegal)
       (let ((dd (dn-of vd d)) (mm (dn-of vm m)))
         (dotimes (rr (+ q 1))
           (if (= dd mm)
               (set-dreg (+ dd rr) (undefined 64))
               (let ((x (dreg (+ dd rr))) (y (dreg (+ mm rr))))
                 (neon-sized (0 1 2)
                   (set-dreg (+ dd rr) (lanes esize (k) (if (= (logand k 1) 1) (el esize y (- k 1)) (el esize x k))))
                   (set-dreg (+ mm rr) (lanes esize (k) (if (= (logand k 1) 0) (el esize x (+ k 1)) (el esize y k)))))))))))

;; VZIP, VUZP ([instrs32] VZIP_Op_A, VUZP_Op_A): of D or Q registers (the
;; elements of 64 or 128 bits); size 11, and size 10 of D registers, UNDEFINED
(defmacro vzip-op (unzip)
  (flet ((body (w)
           (let ((get (if (= w 64) 'dreg 'qreg)) (put (if (= w 64) 'set-dreg 'set-qreg))
                 (lanesw (if (= w 64) 'lanes 'lanes128)))
             `(let ((x (,get dd)) (y (,get mm)))
                (neon-sized (0 1 2)
                  (let ((ne (floor ,w esize)))
                    ,(if unzip
                         ;; Vm:Vd's even elements to Vd, the odd ones to Vm
                         `(macrolet ((zel (j) `(if (< ,j ne) (el esize x ,j) (el esize y (- ,j ne)))))
                            (,put dd (,lanesw esize (k) (zel (* 2 k))))
                            (,put mm (,lanesw esize (k) (zel (+ (* 2 k) 1)))))
                         ;; Vd's and Vm's elements interleaved, the low half to Vd
                         `(macrolet ((zel (j) `(if (= (logand ,j 1) 0) (el esize x (ash ,j -1)) (el esize y (ash ,j -1)))))
                            (,put dd (,lanesw esize (k) (zel k)))
                            (,put mm (,lanesw esize (k) (zel (+ k ne))))))))))))
    `(if (or (= size 3) (and (= q 0) (= size 2)) (q-odd-p vd vm))
         (raise :illegal)
         (let ((dd (dn-of vd d)) (mm (dn-of vm m)))
           (cond ((= dd mm) (if (= q 1) (set-qreg dd (logior (ash (undefined 64) 64) (undefined 64))) (set-dreg dd (undefined 64))))
                 ((= q 1) ,(body 128))
                 (t ,(body 64)))))))

;; VSWP ([instrs32] VSWP_Op_A)
(defmacro vswp-op ()
  `(if (or (/= size 0) (q-odd-p vd vm))
       (raise :illegal)
       (let ((dd (dn-of vd d)) (mm (dn-of vm m)))
         (dotimes (rr (+ q 1))
           (if (= dd mm)
               (set-dreg (+ dd rr) (undefined 64))
               (let ((x (dreg (+ dd rr))) (y (dreg (+ mm rr))))
                 (set-dreg (+ dd rr) y)
                 (set-dreg (+ mm rr) x)))))))

;; VREV16, VREV32, VREV64 ([instrs32] VREV16_Op_A): the elements reversed
;; in each container of 16 (op 10), 32 (01) or 64 (00) bits; op + size >= 3 UNDEFINED
(defmacro vrev-op ()
  `(if (or (>= (+ op size) 3) (q-odd-p vd vm))
       (raise :illegal)
       (let ((dd (dn-of vd d)) (mm (dn-of vm m))
             ;; elements in a container, less one: the index's bits that flip
             (flip (- (ash 1 (- 3 (+ op size))) 1)))
         (dotimes (rr (+ q 1))
           (let ((x (dreg (+ mm rr))))
             (neon-sized (0 1 2)
               (set-dreg (+ dd rr) (lanes esize (k) (el esize x (logxor k flip))))))))))

;;; ---- A32 and T32 ----------------------------------------------------------------------
(defvfp (vdup-r-a1 vdup-r-t1) (vdup-r-op))
(defvfp (vdup-s-a1 vdup-s-t1) (vdup-s-op))
(defvfp (vext-a1 vext-t1) (vext-op))
(defvfp (vtbl-a1 vtbl-t1) (vtbl-op))
(defvfp (vtrn-a1 vtrn-t1) (vtrn-op))
(defvfp (vzip-a1 vzip-t1) (vzip-op nil))
(defvfp (vuzp-a1 vuzp-t1) (vzip-op t))
(defvfp (vswp-a1 vswp-t1) (vswp-op))
(defvfp (vrev16-a1 vrev16-t1) (vrev-op))

(defvfp (vmov-i-a1 vmov-i-t1) (neon-imm-op 0 :mov))
(defvfp (vmov-i-a3 vmov-i-t3) (neon-imm-op 0 :mov))
(defvfp (vmov-i-a4 vmov-i-t4) (neon-imm-op 0 :mov))
(defvfp (vmov-i-a5 vmov-i-t5) (neon-imm-op 1 :mov))
(defvfp (vmvn-i-a1 vmvn-i-t1) (neon-imm-op 1 :mvn))
(defvfp (vmvn-i-a2 vmvn-i-t2) (neon-imm-op 1 :mvn))
(defvfp (vmvn-i-a3 vmvn-i-t3) (neon-imm-op 1 :mvn))
(defvfp (vorr-i-a1 vorr-i-t1) (neon-imm-op 0 :orr))
(defvfp (vorr-i-a2 vorr-i-t2) (neon-imm-op 0 :orr))
(defvfp (vbic-i-a1 vbic-i-t1) (neon-imm-op 1 :bic))
(defvfp (vbic-i-a2 vbic-i-t2) (neon-imm-op 1 :bic))
