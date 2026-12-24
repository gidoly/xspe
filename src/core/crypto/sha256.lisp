;;;; sha256.lisp - SHA-256 (FIPS 180-4) over guest memory: one kernel for every host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [FIPS180] 6.2: the eight working words H0-H7 start at the initial hash
;;;; value (SHA256-INIT); each 64-byte block of the padded message, read big
;;;; endian from the flat space, goes through 64 rounds with the constants
;;;; K0-K63 (SHA256-BLOCK / SHA256-BLOCKS). The padding (a 1 bit, zeros, the
;;;; length in bits as 64 bits) is the caller's: a device that hashes (Tegra's
;;;; SE) knows where its message ends. SHA256-MESSAGE hashes a whole message in
;;;; the flat space, its padding in the staging area. SHA256-BLOCKS is written
;;;; with the hash's steps (shastep.lisp), and the build puts the host's own
;;;; instructions in their place where it finds them (core/step.lisp).

(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sha256-primes (n)
    (let ((ps nil) (k 2))
      (loop while (< (length ps) n) do
        (when (loop for p in ps never (= 0 (mod k p))) (setq ps (append ps (list k))))
        (setq k (+ k 1)))
      ps))
  (defun sha256-iroot (x r)
    "the integer R-th root of X, rounded down"
    (let ((lo 0) (hi (+ x 1)))
      (loop while (< (+ lo 1) hi) do
        (let ((mid (floor (+ lo hi) 2)))
          (if (<= (expt mid r) x) (setq lo mid) (setq hi mid))))
      lo))
  (defun sha256-frac-root (p r)
    "the first 32 bits of the fractional part of P's R-th root"
    (ldb (byte 32 0) (sha256-iroot (* p (expt 2 (* 32 r))) r)))
  (defun sha256-k-list () (mapcar (lambda (p) (sha256-frac-root p 3)) (sha256-primes 64)))
  (defun sha256-h-list () (mapcar (lambda (p) (sha256-frac-root p 2)) (sha256-primes 8))))

(declaim (type (simple-array (unsigned-byte 32) (8)) *sha256-h0*)
         (type (simple-array (unsigned-byte 32) (8)) *sha256-msg*))
(defparameter *sha256-h0* (make-array 8 :element-type '(unsigned-byte 32) :initial-contents (sha256-h-list)))
(defparameter *sha256-msg* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

(defun sha256-init (h)
  "H, eight words, set to the initial hash value"
  (declare (type (simple-array (unsigned-byte 32) (8)) h))
  (dotimes (i 8) (setf (aref h i) (aref *sha256-h0* i)))
  nil)

(define-kernel sha256-blocks (h ea nblocks)
  "Compress NBLOCKS consecutive 64-byte blocks at flat EA into H."
  (declare (type (simple-array (unsigned-byte 32) (8)) h) (type u32 ea nblocks))
  (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
        (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
    (declare (type u32 a b c d e f g hh))
    (macrolet
        ((rounds ()
           ;; four rounds use up four words of the schedule, whose variables take the four words after the latest
           `(progn
              ,@(loop with k = (sha256-k-list) for i below 64 by 4
                      collect (labels ((w (n) (sha-w (+ i n))) (k (n) (nth (+ i n) k)))
                                `(multiple-value-bind (k0 k1 k2 k3)
                                     (if-step sha256-rounds2
                                         (sha-add4 ,@(mapcar #'w '(0 1 2 3)) ,@(mapcar #'k '(0 1 2 3)))
                                         (values ,@(loop for n below 4 collect `(sha-sum ,(k n) ,(w n)))))
                                   (declare (type u32 k0 k1 k2 k3))
                                   (multiple-value-setq (a b c d e f g hh) (sha256-rounds4 a b c d e f g hh k0 k1 k2 k3))
                                   ,@(when (< i 48)
                                       `((multiple-value-setq (,(w 0) ,(w 1) ,(w 2) ,(w 3))
                                           (sha256-next4 ,@(loop for n below 16 collect (w n))))))))))))
      (dotimes (n nblocks)
        (let ((p (wrap 32 (+ ea (* 64 n)))) (a0 a) (b0 b) (c0 c) (d0 d) (e0 e) (f0 f) (g0 g) (h0 hh))
          (declare (type u32 p a0 b0 c0 d0 e0 f0 g0 h0))
          (with-sha-words (p sha-order4) (rounds))
          (setq a (sha-sum a a0) b (sha-sum b b0) c (sha-sum c c0) d (sha-sum d d0)
                e (sha-sum e e0) f (sha-sum f f0) g (sha-sum g g0) hh (sha-sum hh h0)))))
    (setf (aref h 0) a (aref h 1) b (aref h 2) c (aref h 3) d
          (aref h 4) e (aref h 5) f (aref h 6) g (aref h 7) hh))
  nil)

(defun sha256-block (h ea)
  "the 64-byte block at flat EA compressed into H"
  (declare (type (simple-array (unsigned-byte 32) (8)) h) (type u32 ea))
  (sha256-blocks h ea 1))

(defun sha256-message (ea n out)
  "the SHA-256 of the N bytes at flat EA, its 32 bytes to OUT"
  (declare (type u32 ea n out))
  (let* ((h *sha256-msg*) (whole (ash n -6)) (left (logand n 63)) (top *stage-top*) (tail (stage-alloc 128))
         (blocks (if (< left 56) 1 2)) (bits (ash (the u64 n) 3)))
    (declare (type u32 whole left top tail blocks) (type u64 bits))
    (sha256-init h)
    (when (> whole 0) (sha256-blocks h ea whole))
    (dotimes (i 128) (mem-write 8 (+ tail i) 0))
    (dotimes (i left) (mem-write 8 (+ tail i) (mem-read 8 (+ ea (ash whole 6) i))))
    (mem-write 8 (+ tail left) #x80)
    (dotimes (i 8) (mem-write 8 (- (+ tail (* 64 blocks)) 1 i) (ldb (byte 8 (* 8 i)) bits)))
    (sha256-blocks h tail blocks)
    (dotimes (i 8)
      (dotimes (k 4) (mem-write 8 (+ out (* 4 i) k) (ldb (byte 8 (- 24 (* 8 k))) (aref h i)))))
    (setq *stage-top* top)
    nil))
