;;;; sha1blocks.lisp - SHA-1 (FIPS 180-4) over guest memory: one kernel for every host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SHA1-BLOCKS is written with the hash's steps (shastep.lisp): the build puts the host's own instructions in their place
;;;; where it finds them (core/step.lisp), and a host with none runs the text.

(in-package :lib)

(declaim (type (simple-array (unsigned-byte 32) (5)) *sha1-rt-msg*))
(defparameter *sha1-rt-msg* (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0))

(defun sha1-init (h)
  "H, five words, set to the FIPS 180-4 SHA-1 initial hash value."
  (declare (type (simple-array (unsigned-byte 32) (5)) h))
  (setf (aref h 0) #x67452301 (aref h 1) #xEFCDAB89 (aref h 2) #x98BADCFE
        (aref h 3) #x10325476 (aref h 4) #xC3D2E1F0)
  nil)

(define-kernel sha1-blocks (h ea nblocks)
  "Compress NBLOCKS consecutive 64-byte blocks at guest EA into H."
  (declare (type (simple-array (unsigned-byte 32) (5)) h) (type u32 ea nblocks))
  (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3)) (e (aref h 4)))
    (declare (type u32 a b c d e))
    (macrolet
        ((rounds ()
           ;; S0 to S3 the schedule words of the four rounds to come, S0 always summed with E; after the last four
           ;; rounds there are none
           `(let ((s0 (sha-sum e ,(sha-w 0))) (s1 ,(sha-w 1)) (s2 ,(sha-w 2)) (s3 ,(sha-w 3)))
              (declare (type u32 s0 s1 s2 s3))
              ,@(loop for i below 80 by 4
                      collect (labels ((w (n) (sha-w (+ i n))))
                                `(multiple-value-bind (n0 n1 n2 n3)
                                     (sha1-e-sum a b c d ,@(if (< i 76) (mapcar #'w '(4 5 6 7)) '(0 0 0 0)))
                                   (declare (type u32 n0 n1 n2 n3))
                                   (multiple-value-setq (a b c d)
                                     (,(nth (floor i 20) '(sha1-rounds4-ch sha1-rounds4-parity1 sha1-rounds4-maj sha1-rounds4-parity2))
                                      a b c d s0 s1 s2 s3))
                                   (setq s0 n0 s1 n1 s2 n2 s3 n3)
                                   ,@(when (< i 64)
                                       `((multiple-value-setq (,(w 0) ,(w 1) ,(w 2) ,(w 3))
                                           (sha1-next4 ,@(loop for n below 16 collect (w n)))))))))
              (setq e s0))))
      (dotimes (n nblocks)
        (let ((p (wrap 32 (+ ea (* 64 n)))) (a0 a) (b0 b) (c0 c) (d0 d) (e0 e))
          (declare (type u32 p a0 b0 c0 d0 e0))
          (with-sha-words (p sha-order4) (rounds))
          (setq a (sha-sum a a0) b (sha-sum b b0) c (sha-sum c c0) d (sha-sum d d0) e (sha-sum e e0)))))
    (setf (aref h 0) a (aref h 1) b (aref h 2) c (aref h 3) d (aref h 4) e))
  nil)

(defun sha1-block (h ea)
  "Compress one 64-byte block at guest EA into H."
  (declare (type (simple-array (unsigned-byte 32) (5)) h) (type u32 ea))
  (sha1-blocks h ea 1))

(defun sha1-message (ea n out)
  "SHA-1 of the N bytes at guest EA, writing its 20-byte digest to OUT."
  (declare (type u32 ea n out))
  (let* ((h *sha1-rt-msg*) (whole (ash n -6)) (left (logand n 63)) (top *stage-top*) (tail (stage-alloc 128))
         (blocks (if (< left 56) 1 2)) (bits (ash (the u64 n) 3)))
    (declare (type u32 whole left top tail blocks) (type u64 bits))
    (sha1-init h)
    (when (> whole 0) (sha1-blocks h ea whole))
    (dotimes (i 128) (mem-write 8 (+ tail i) 0))
    (dotimes (i left) (mem-write 8 (+ tail i) (mem-read 8 (+ ea (ash whole 6) i))))
    (mem-write 8 (+ tail left) #x80)
    (dotimes (i 8) (mem-write 8 (- (+ tail (* 64 blocks)) 1 i) (ldb (byte 8 (* 8 i)) bits)))
    (sha1-blocks h tail blocks)
    (dotimes (i 5)
      (dotimes (k 4) (mem-write 8 (+ out (* 4 i) k) (ldb (byte 8 (- 24 (* 8 k))) (aref h i)))))
    (setq *stage-top* top)
    nil))
