;;;; ext.lisp - AArch32 extends, byte reversals, bit fields and counts: the Sail's execute functions, and A32's encodings of them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As int.lisp. The extends rotate Rm right by 0, 8, 16 or 24 bits first
;;;; (ROR(R[m], rotation)); the A forms add Rn (each halfword apart for the
;;;; 16 forms).

(in-package :isa.a32)

;; SXTB, SXTH, UXTB, UXTH and their A forms ([instrs32] SXTB_Op_A ...): the
;; low byte or halfword of the rotated Rm, extended, plus Rn (N nil: none)
(defmacro xt-op (d m n rotate size signed)
  (let ((v (gensym "V")))
    `(let ((,v (bit-field (rotr 32 (r ,m) (* 8 ,rotate)) 0 ,size)))
       (set-r ,d (wrap 32 (+ ,(if n `(r ,n) 0) ,(if signed `(sext ,size ,v) v)))))))

;; SXTB16, UXTB16 and SXTAB16, UXTAB16: bytes 0 and 2 of the rotated Rm,
;; each extended to a halfword, plus Rn's halfwords
(defmacro xt16-op (d m n rotate signed)
  (let ((v (gensym "V")) (lo (gensym "LO")) (hi (gensym "HI")))
    `(let* ((,v (rotr 32 (r ,m) (* 8 ,rotate)))
            (,lo (+ ,(if n `(bit-field (r ,n) 0 16) 0)
                    ,(if signed `(sext 8 (bit-field ,v 0 8)) `(bit-field ,v 0 8))))
            (,hi (+ ,(if n `(bit-field (r ,n) 16 16) 0)
                    ,(if signed `(sext 8 (bit-field ,v 16 8)) `(bit-field ,v 16 8)))))
       (set-r ,d (logior (ash (wrap 16 ,hi) 16) (wrap 16 ,lo))))))

;; CLZ, RBIT, REV, REV16, REVSH ([instrs32] CLZ_Op_A ...)
(defmacro clz-op (d m) `(set-r ,d (clz 32 (r ,m))))
(defmacro rbit-op (d m) `(set-r ,d (bitrev 32 (r ,m))))
(defmacro rev-op (d m) `(set-r ,d (bswap 32 (r ,m))))
(defmacro rev16-op (d m)
  (let ((v (gensym "V")))
    `(let ((,v (r ,m)))
       (set-r ,d (logior (ash (bswap 16 (bit-field ,v 16 16)) 16) (bswap 16 (bit-field ,v 0 16)))))))
(defmacro revsh-op (d m) `(set-r ,d (wrap 32 (sext 16 (bswap 16 (bit-field (r ,m) 0 16))))))

;; BFC, BFI ([instrs32] BFC_Op_A, BFI_Op_A): bits lsb-msb of Rd cleared, or
;; replaced by Rn's low bits
(defmacro bfi-op (d n lsb msb)
  (let ((mask (gensym "MASK")))
    `(let ((,mask (ash (ones (+ (- ,msb ,lsb) 1)) ,lsb)))
       (set-r ,d (logior (logand (r ,d) (wrap 32 (lognot ,mask)))
                         ,(if n `(logand (ash (r ,n) ,lsb) ,mask) 0))))))

;; SBFX, UBFX ([instrs32] SBFX_Op_A, UBFX_Op_A): bits lsb-msb of Rn, extended
;; (the core's SEXT takes a constant width: the sign is extended by hand,
;; a candidate as A64's BFE)
(defmacro bfx-op (d n lsb width signed)
  (let ((v (gensym "V")) (w (gensym "W")))
    `(let* ((,w ,width) (,v (bit-field (r ,n) ,lsb ,w)))
       (set-r ,d ,(if signed
                      `(wrap 32 (- ,v (ash (bit-at ,v (- ,w 1)) ,w)))
                      v)))))

;;; ---- A32 ------------------------------------------------------------------------------
;; Rn 1111 is the plain form's encoding, taken first
(defa32 sxtb-a1 (unless-pc (rd rm) (xt-op rd rm nil rotate 8 t)))
(defa32 sxth-a1 (unless-pc (rd rm) (xt-op rd rm nil rotate 16 t)))
(defa32 uxtb-a1 (unless-pc (rd rm) (xt-op rd rm nil rotate 8 nil)))
(defa32 uxth-a1 (unless-pc (rd rm) (xt-op rd rm nil rotate 16 nil)))
(defa32 sxtab-a1 (unless-pc (rd rm) (xt-op rd rm rn rotate 8 t)))
(defa32 sxtah-a1 (unless-pc (rd rm) (xt-op rd rm rn rotate 16 t)))
(defa32 uxtab-a1 (unless-pc (rd rm) (xt-op rd rm rn rotate 8 nil)))
(defa32 uxtah-a1 (unless-pc (rd rm) (xt-op rd rm rn rotate 16 nil)))
(defa32 sxtb16-a1 (unless-pc (rd rm) (xt16-op rd rm nil rotate t)))
(defa32 uxtb16-a1 (unless-pc (rd rm) (xt16-op rd rm nil rotate nil)))
(defa32 sxtab16-a1 (unless-pc (rd rm) (xt16-op rd rm rn rotate t)))
(defa32 uxtab16-a1 (unless-pc (rd rm) (xt16-op rd rm rn rotate nil)))
(defa32 clz-a1 (unless-pc (rd rm) (clz-op rd rm)))
(defa32 rbit-a1 (unless-pc (rd rm) (rbit-op rd rm)))
(defa32 rev-a1 (unless-pc (rd rm) (rev-op rd rm)))
(defa32 rev16-a1 (unless-pc (rd rm) (rev16-op rd rm)))
(defa32 revsh-a1 (unless-pc (rd rm) (revsh-op rd rm)))
;; msb below lsb is UNPREDICTABLE; Rn 1111 is BFC's encoding, taken first
(defa32 bfc-a1 (if (or (= rd 15) (< msb lsb)) (raise :unpredictable) (bfi-op rd nil lsb msb)))
(defa32 bfi-a1 (if (or (= rd 15) (< msb lsb)) (raise :unpredictable) (bfi-op rd rn lsb msb)))
;; lsb + widthm1 past bit 31 is UNPREDICTABLE
(defa32 sbfx-a1 (if (or (= rd 15) (= rn 15) (> (+ lsb widthm1) 31)) (raise :unpredictable)
                    (bfx-op rd rn lsb (+ widthm1 1) t)))
(defa32 ubfx-a1 (if (or (= rd 15) (= rn 15) (> (+ lsb widthm1) 31)) (raise :unpredictable)
                    (bfx-op rd rn lsb (+ widthm1 1) nil)))
