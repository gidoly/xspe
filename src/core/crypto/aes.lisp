;;;; aes.lisp - the tables and transformations of AES ([FIPS197]), shared by every guest ISA and library that names them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The S-box and its inverse ([FIPS197] 5.1.1, 5.3.2) and the GF(2^8)
;;;; products MixColumns and InvMixColumns take (by 2, 3, 9, 11, 13, 14:
;;;; 4.2, 5.1.3, 5.3.3) are tables made at transpile time from their
;;;; definitions. The state is the 128-bit value whose byte i (bits 8i to
;;;; 8i + 7) is row i mod 4 of column i / 4 ([FIPS197] 3.4, the input bytes
;;;; in order): AES-NI (src/isa/x86/aes.lisp), the A64 and A32 Cryptographic
;;;; Extension (src/isa/a64/crypto.lisp, src/isa/a32/crypto.lisp) and
;;;; src/core/crypto/aes-modes.lisp's byte arrays all read it so. A word (SubWord,
;;;; RotWord: 5.2) is 32 bits, byte 0 its low 8. Which transformation an
;;;; instruction applies, and to which register, stays with its ISA.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the product of A and B in GF(2^8) of AES: x^8 + x^4 + x^3 + x + 1 ([FIPS197] 4.2)
  (defun aes-gf-mul (a b)
    (let ((p 0))
      (dotimes (k 8 p)
        (when (oddp b) (setq p (logxor p a)))
        (setq a (logand (logxor (ash a 1) (if (>= a 128) #x11B 0)) #xFF) b (ash b -1)))))
  ;; SubBytes' S-box: the inverse (a^254, 0 for 0), then the affine map ([FIPS197] 5.1.1)
  (defun aes-sbox-entry (i)
    (let ((b 1) (s 0))
      (dotimes (k 254) (setq b (aes-gf-mul b i)))
      (when (= i 0) (setq b 0))
      (setq s b)
      (dotimes (k 4) (setq b (logand (logior (ash b 1) (ash b -7)) #xFF) s (logxor s b)))
      (logxor s #x63)))
  ;; the byte of the state that byte I takes in ShiftRows (DIR 1) or InvShiftRows (DIR -1): row r = I mod 4 of
  ;; column c = I / 4 is row r of column (c + DIR * r) mod 4 ([FIPS197] 5.1.2, 5.3.1)
  (defun aes-shift-index (i dir)
    (+ (* 4 (mod (+ (floor i 4) (* dir (mod i 4))) 4)) (mod i 4))))

(declaim (type (simple-array (unsigned-byte 8) (256)) *aes-sbox* *aes-inv-sbox*
               *aes-mul2* *aes-mul3* *aes-mul9* *aes-mul11* *aes-mul13* *aes-mul14*))
;; (aes-byte-table (i) expr): the 256 bytes whose entry I is EXPR, made at transpile time
(defmacro aes-byte-table ((i) expr)
  `(let ((v (make-array 256 :element-type '(unsigned-byte 8)))) (dotimes (,i 256 v) (setf (aref v ,i) ,expr))))
(defvar *aes-sbox* (aes-byte-table (i) (aes-sbox-entry i)))
(defvar *aes-inv-sbox*
  (let ((v (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (i 256 v) (setf (aref v (aes-sbox-entry i)) i))))
(defvar *aes-mul2* (aes-byte-table (i) (aes-gf-mul i 2)))
(defvar *aes-mul3* (aes-byte-table (i) (aes-gf-mul i 3)))
(defvar *aes-mul9* (aes-byte-table (i) (aes-gf-mul i 9)))
(defvar *aes-mul11* (aes-byte-table (i) (aes-gf-mul i 11)))
(defvar *aes-mul13* (aes-byte-table (i) (aes-gf-mul i 13)))
(defvar *aes-mul14* (aes-byte-table (i) (aes-gf-mul i 14)))

;;; ---- one byte of the state ----------------------------------------------------------------

(defmacro aes-shift-byte (s i dir)
  "byte I of ShiftRows (DIR 1) or InvShiftRows (DIR -1) of the state S; I a number or a variable"
  (if (and (integerp i) (integerp dir))
      `(lane-le 8 ,s ,(aes-shift-index i dir))
      `(lane-le 8 ,s (+ (* 4 (mod (+ (floor ,i 4) (* ,dir (mod ,i 4))) 4)) (mod ,i 4)))))

(defmacro aes-mix-byte (s i inv)
  "byte I of MixColumns of the state S: 2 a_r ^ 3 a_r+1 ^ a_r+2 ^ a_r+3 of its column's bytes, r = I mod 4
   ([FIPS197] 5.1.3); INV: InvMixColumns, 14 a_r ^ 11 a_r+1 ^ 13 a_r+2 ^ 9 a_r+3 (5.3.3)"
  (flet ((mix (a0 a1 a2 a3)
           (if inv
               `(logxor (aref *aes-mul14* ,a0) (aref *aes-mul11* ,a1) (aref *aes-mul13* ,a2) (aref *aes-mul9* ,a3))
               `(logxor (aref *aes-mul2* ,a0) (aref *aes-mul3* ,a1) ,a2 ,a3))))
    (if (integerp i)
        (let ((col (* 4 (floor i 4))) (row (mod i 4)))
          (apply #'mix (loop for k below 4 collect `(lane-le 8 ,s ,(+ col (mod (+ row k) 4))))))
        `(let* ((col (* 4 (floor ,i 4))) (row (mod ,i 4))
                (a0 (lane-le 8 ,s (+ col row))) (a1 (lane-le 8 ,s (+ col (mod (+ row 1) 4))))
                (a2 (lane-le 8 ,s (+ col (mod (+ row 2) 4)))) (a3 (lane-le 8 ,s (+ col (mod (+ row 3) 4)))))
           ,(mix 'a0 'a1 'a2 'a3)))))

;;; ---- the whole state --------------------------------------------------------------------

(defmacro aes-shift-rows (state &optional (dir 1))
  "ShiftRows of the 128-bit STATE (DIR -1: InvShiftRows)"
  (let ((s (gensym "S")))
    `(let ((,s ,state))
       (logior ,@(loop for i below 16 collect `(ash (aes-shift-byte ,s ,i ,dir) ,(* 8 i)))))))
(defmacro aes-inv-shift-rows (state) `(aes-shift-rows ,state -1))

(defmacro aes-sub-bytes (state &optional (n 16) (table '*aes-sbox*))
  "SubBytes of the STATE's N bytes (TABLE *aes-inv-sbox*: InvSubBytes)"
  (let ((s (gensym "S")))
    `(let ((,s ,state))
       (vlanes-le 8 ,n (i) (aref ,table (lane-le 8 ,s i))))))
(defmacro aes-inv-sub-bytes (state) `(aes-sub-bytes ,state 16 *aes-inv-sbox*))

(defmacro aes-mix-columns (state &optional inv)
  "MixColumns of the 128-bit STATE (INV: InvMixColumns)"
  (let ((s (gensym "S")))
    `(let ((,s ,state))
       (logior ,@(loop for i below 16 collect `(ash (aes-mix-byte ,s ,i ,inv) ,(* 8 i)))))))
(defmacro aes-inv-mix-columns (state) `(aes-mix-columns ,state t))

(defmacro aes-sub-word (word) "SubWord of a 32-bit WORD ([FIPS197] 5.2)" `(aes-sub-bytes ,word 4))
(defmacro aes-rot-word (word)
  "RotWord of a 32-bit WORD ([FIPS197] 5.2): [a0 a1 a2 a3] to [a1 a2 a3 a0], byte 0 the low 8 bits"
  (let ((w (gensym "W")))
    `(let ((,w ,word)) (logior (ash ,w -8) (ash (wrap 8 ,w) 24)))))
