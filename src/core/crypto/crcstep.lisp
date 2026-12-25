;;;; crcstep.lisp - the steps of the CRCs and of GHASH: words that a host may have an instruction for (core/step.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A CRC goes on by eight bytes at once (A64's CRC32X and CRC32CX; x86 has the Castagnoli one alone), or by carry-less
;;;; products, which fold 64 bytes into the 64 bytes behind them (by crc.lisp's constants). GHASH's products in GF(2^128)
;;;; are made of the same. lib's kernels say which of them they take (crc-modes.lisp).

(in-package :core)

;; the CRC of the eight bytes X after those of CRC, neither inverted
(define-step crc32-word8 (32 crc (64 x)) (values (crc32-le crc x 64 #xEDB88320)))
(define-step crc32c-word8 (32 crc (64 x)) (values (crc32-le crc x 64 #x82F63B78)))

;; the carry-less product of the low words of A and B, of the high ones, and of a high one with a low one, low word first
(defmacro clmul-words (a b) `(let ((p (clmul 64 ,a ,b))) (declare (type (unsigned-byte 128) p)) (values (wrap 64 p) (wrap 64 (ash p -64)))))
(define-step clmul-low (64 (a0 a1) (b0 b1)) (clmul-words a0 b0))
(define-step clmul-high (64 (a0 a1) (b0 b1)) (clmul-words a1 b1))
(define-step clmul-cross (64 (a0 a1) (b0 b1)) (clmul-words a1 b0))

;; for what goes into a vector whole
(define-step words-xor (64 (a0 a1) (b0 b1)) (values (logxor a0 b0) (logxor a1 b1)))
(define-step words-xor3 (64 (a0 a1) (b0 b1) (c0 c1))
  (multiple-value-bind (x0 x1) (words-xor a0 a1 b0 b1) (words-xor x0 x1 c0 c1)))

;; X folded into D, which stands further on: K the powers of the polynomial for the two words of X
(define-step clmul-fold (64 (x0 x1) (k0 k1) (d0 d1))
  (multiple-value-bind (l0 l1) (clmul-low x0 x1 k0 k1)
    (multiple-value-bind (h0 h1) (clmul-high x0 x1 k0 k1)
      (values (logxor l0 h0 d0) (logxor l1 h1 d1)))))
