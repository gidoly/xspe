;;;; sha256.lisp - SHA-256 (FIPS 180-4): the compression of one block, on a state the caller holds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [FIPS180] 6.2: the eight working words H0-H7 start at the initial hash
;;;; value (SHA256-INIT); each 64-byte block of the padded message, read big
;;;; endian from the flat space, goes through 64 rounds with the constants
;;;; K0-K63 (SHA256-BLOCK). The padding (a 1 bit, zeros, the length in bits
;;;; as 64 bits) is the caller's: a device that hashes (Tegra's SE) knows
;;;; where its message ends. SHA256-MESSAGE hashes a whole message in the
;;;; flat space, its padding in the staging area. The constants are worked out at compile time
;;;; from their definition: the first 32 bits of the fractional parts of the
;;;; cube roots of the first 64 primes, and of the square roots of the
;;;; first 8 primes for the initial value.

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

(declaim (type (simple-array (unsigned-byte 32) (64)) *sha256-k*)
         (type (simple-array (unsigned-byte 32) (8)) *sha256-h0*))
(defparameter *sha256-k* (make-array 64 :element-type '(unsigned-byte 32) :initial-contents (sha256-k-list)))
(defparameter *sha256-h0* (make-array 8 :element-type '(unsigned-byte 32) :initial-contents (sha256-h-list)))

(declaim (type (simple-array (unsigned-byte 32) (64)) *sha256-w*))
(defparameter *sha256-w* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(defmacro sha256-rotr (x k) `(wrap 32 (logior (ash ,x (- ,k)) (ash ,x (- 32 ,k)))))

(defun sha256-init (h)
  "H, eight words, set to the initial hash value"
  (declare (type (simple-array (unsigned-byte 32) (8)) h))
  (dotimes (i 8) (setf (aref h i) (aref *sha256-h0* i)))
  nil)

(defun sha256-block (h ea)
  "the 64-byte block at flat EA compressed into H"
  (declare (type (simple-array (unsigned-byte 32) (8)) h) (type u32 ea))
  (let ((w *sha256-w*))
    (dotimes (i 16)
      (setf (aref w i) (logior (ash (mem-read 8 (+ ea (* 4 i))) 24) (ash (mem-read 8 (+ ea (* 4 i) 1)) 16)
                               (ash (mem-read 8 (+ ea (* 4 i) 2)) 8) (mem-read 8 (+ ea (* 4 i) 3)))))
    (loop for i from 16 below 64 do
      (let* ((x (aref w (- i 15))) (y (aref w (- i 2)))
             (s0 (logxor (sha256-rotr x 7) (sha256-rotr x 18) (ash x -3)))
             (s1 (logxor (sha256-rotr y 17) (sha256-rotr y 19) (ash y -10))))
        (setf (aref w i) (wrap 32 (+ (aref w (- i 16)) s0 (aref w (- i 7)) s1)))))
    (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
          (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
      (declare (type u32 a b c d e f g hh))
      (dotimes (i 64)
        (let* ((s1 (logxor (sha256-rotr e 6) (sha256-rotr e 11) (sha256-rotr e 25)))
               (ch (logxor (logand e f) (logand (logxor e #xFFFFFFFF) g)))
               (t1 (wrap 32 (+ hh s1 ch (aref *sha256-k* i) (aref w i))))
               (s0 (logxor (sha256-rotr a 2) (sha256-rotr a 13) (sha256-rotr a 22)))
               (maj (logxor (logand a b) (logand a c) (logand b c)))
               (t2 (wrap 32 (+ s0 maj))))
          (setq hh g g f f e e (wrap 32 (+ d t1)) d c c b b a a (wrap 32 (+ t1 t2)))))
      (setf (aref h 0) (wrap 32 (+ (aref h 0) a)) (aref h 1) (wrap 32 (+ (aref h 1) b))
            (aref h 2) (wrap 32 (+ (aref h 2) c)) (aref h 3) (wrap 32 (+ (aref h 3) d))
            (aref h 4) (wrap 32 (+ (aref h 4) e)) (aref h 5) (wrap 32 (+ (aref h 5) f))
            (aref h 6) (wrap 32 (+ (aref h 6) g)) (aref h 7) (wrap 32 (+ (aref h 7) hh)))))
  nil)

(declaim (type (simple-array (unsigned-byte 32) (8)) *sha256-msg*))
(defparameter *sha256-msg* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

(defun sha256-message (ea n out)
  "the SHA-256 of the N bytes at flat EA, its 32 bytes to OUT"
  (declare (type u32 ea n out))
  (let* ((h *sha256-msg*) (whole (floor n 64)) (left (- n (* 64 whole))) (top *stage-top*) (tail (stage-alloc 128))
         (blocks (if (< left 56) 1 2)))
    (declare (type u32 whole left top tail blocks))
    (sha256-init h)
    (dotimes (b whole) (sha256-block h (+ ea (* 64 b))))
    (dotimes (i 128) (mem-write 8 (+ tail i) 0))
    (dotimes (i left) (mem-write 8 (+ tail i) (mem-read 8 (+ ea (* 64 whole) i))))
    (mem-write 8 (+ tail left) #x80)
    (dotimes (i 8) (mem-write 8 (- (+ tail (* 64 blocks)) 1 i) (ldb (byte 8 (* 8 i)) (* 8 n))))
    (dotimes (b blocks) (sha256-block h (+ tail (* 64 b))))
    (dotimes (i 8)
      (dotimes (k 4) (mem-write 8 (+ out (* 4 i) k) (ldb (byte 8 (- 24 (* 8 k))) (aref h i)))))
    (setq *stage-top* top)
    nil))
