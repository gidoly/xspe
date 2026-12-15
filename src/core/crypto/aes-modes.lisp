;;;; aes-modes.lisp - AES-128/256 (FIPS-197) and the CBC, CTR, ECB and XTS modes over guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Content protection is mostly AES (the PS3's SELF metadata, sections,
;;;; NPDRM layer and disc sectors use 128- and 256-bit CBC, CTR and ECB; the
;;;; Switch's NCA headers XTS).
;;;;
;;;; One cipher context, held in globals: (aes-set-key ea bits) or
;;;; (aes-set-key-table table off bits) loads and expands a key,
;;;; (aes-set-iv ea) / (aes-set-iv-table table off) / (aes-set-iv-sector n)
;;;; the IV or counter. The modes then work in place on N bytes of guest
;;;; memory at EA; CBC and ECB take whole blocks, CTR any length, and both
;;;; CBC and CTR leave the IV ready to continue the stream. XTS
;;;; ([IEEE1619]) takes its two keys itself (AES-XTS, below).
;;;;
;;;; The state is 16 bytes in FIPS-197 input order: byte 4c + r is row r of
;;;; column c. The S-boxes and GF(2^8) products are src/core/crypto/aes.lisp's
;;;; ([FIPS197]).

(in-package :lib)

;;; ---- the context ---------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 8) (16)) *aes-state* *aes-tmp* *aes-iv* *aes-block*)
         (type (simple-array (unsigned-byte 8) (32)) *aes-key*)
         (type (simple-array (unsigned-byte 8) (240)) *aes-rk*)
         (type (unsigned-byte 8) *aes-rounds*))
(defparameter *aes-state* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-tmp* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-iv* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-block* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-key* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-rk* (make-array 240 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-rounds* 10)

(defmacro sbox (x) `(aref *aes-sbox* ,x))

(defun aes-expand-key (nk)
  "expand the NK-word key in *aes-key* (NK 4 or 8) into the round keys"
  (declare (type (unsigned-byte 8) nk))
  (let ((rcon 1) (words (* 4 (+ nk 7))))
    (declare (type (unsigned-byte 8) rcon))
    (setq *aes-rounds* (+ nk 6))
    (dotimes (i (* 4 nk)) (setf (aref *aes-rk* i) (aref *aes-key* i)))
    (loop for i from nk below words do
      (let* ((p (* 4 (- i 1)))
             (t0 (aref *aes-rk* p)) (t1 (aref *aes-rk* (+ p 1)))
             (t2 (aref *aes-rk* (+ p 2))) (t3 (aref *aes-rk* (+ p 3))))
        (declare (type (unsigned-byte 8) t0 t1 t2 t3))
        (cond ((= (mod i nk) 0)            ; SubWord(RotWord(w)) + Rcon
               (let ((r0 t0))
                 (setq t0 (logxor (sbox t1) rcon) t1 (sbox t2) t2 (sbox t3) t3 (sbox r0))
                 (setq rcon (aref *aes-mul2* rcon))))
              ((and (= nk 8) (= (mod i nk) 4))
               (setq t0 (sbox t0) t1 (sbox t1) t2 (sbox t2) t3 (sbox t3))))
        (let ((q (* 4 (- i nk))) (d (* 4 i)))
          (setf (aref *aes-rk* d) (logxor (aref *aes-rk* q) t0)
                (aref *aes-rk* (+ d 1)) (logxor (aref *aes-rk* (+ q 1)) t1)
                (aref *aes-rk* (+ d 2)) (logxor (aref *aes-rk* (+ q 2)) t2)
                (aref *aes-rk* (+ d 3)) (logxor (aref *aes-rk* (+ q 3)) t3)))))))

(defun aes-set-key (ea bits)
  "load the BITS-bit key (128 or 256) at guest EA"
  (declare (type u32 ea) (type (unsigned-byte 16) bits))
  (dotimes (i (floor bits 8)) (setf (aref *aes-key* i) (mem-read 8 (+ ea i))))
  (aes-expand-key (floor bits 32)))

;; load a BITS-bit key from offset OFF of a compile-time table
(defmacro aes-set-key-table (table off bits)
  (let ((o (gensym "OFF")) (i (gensym "I")))
    `(let ((,o ,off))
       (dotimes (,i ,(floor bits 8)) (setf (aref *aes-key* ,i) (aref ,table (+ ,o ,i))))
       (aes-expand-key ,(floor bits 32)))))

(defun aes-set-iv (ea)
  (declare (type u32 ea))
  (dotimes (i 16) (setf (aref *aes-iv* i) (mem-read 8 (+ ea i)))))

(defmacro aes-set-iv-table (table off)
  (let ((o (gensym "OFF")) (i (gensym "I")))
    `(let ((,o ,off))
       (dotimes (,i 16) (setf (aref *aes-iv* ,i) (aref ,table (+ ,o ,i)))))))

(defun aes-set-iv-zero ()
  (dotimes (i 16) (setf (aref *aes-iv* i) 0)))

(defun aes-set-iv-sector (n)
  "the IV N as a big-endian 128-bit number (a disc sector's, say)"
  (declare (type u32 n))
  (aes-set-iv-zero)
  (dotimes (i 4) (setf (aref *aes-iv* (- 15 i)) (ldb (byte 8 (* 8 i)) n))))

;;; ---- the rounds -------------------------------------------------------------------------

(defun aes-add-round-key (round)
  (declare (type (unsigned-byte 8) round))
  (let ((o (* 16 round)))
    (dotimes (i 16)
      (setf (aref *aes-state* i) (logxor (aref *aes-state* i) (aref *aes-rk* (+ o i)))))))

;; SubBytes and ShiftRows together: row r of column c comes from column
;; c + r (encryption) or c - r (decryption)
(defun aes-sub-shift ()
  (dotimes (i 16) (setf (aref *aes-tmp* i) (aref *aes-state* i)))
  (dotimes (c 4)
    (dotimes (r 4)
      (setf (aref *aes-state* (+ (* 4 c) r))
            (sbox (aref *aes-tmp* (+ (* 4 (mod (+ c r) 4)) r)))))))

(defun aes-inv-sub-shift ()
  (dotimes (i 16) (setf (aref *aes-tmp* i) (aref *aes-state* i)))
  (dotimes (c 4)
    (dotimes (r 4)
      (setf (aref *aes-state* (+ (* 4 c) r))
            (aref *aes-inv-sbox* (aref *aes-tmp* (+ (* 4 (mod (- (+ c 4) r) 4)) r)))))))

;; (mix-column c (m0 m1 m2 m3)): multiply column C by the circulant matrix
;; whose first row is M0..M3 (each 1, 2, 3, 9, 11, 13 or 14)
(defmacro mix-column (c coefs)
  (let ((a (loop for r below 4 collect (gensym "A"))) (base (gensym "B")))
    (flet ((times (m x) (if (= m 1) x `(aref ,(intern (format nil "*AES-MUL~D*" m) :core) ,x))))
      `(let* ((,base (* 4 ,c))
              ,@(loop for v in a for r from 0 collect `(,v (aref *aes-state* (+ ,base ,r)))))
         ,@(loop for r below 4
                 collect `(setf (aref *aes-state* (+ ,base ,r))
                                (logxor ,@(loop for k below 4
                                                collect (times (nth (mod (- k r) 4) coefs)
                                                               (nth k a))))))))))

(defun aes-mix-state ()
  (dotimes (c 4) (mix-column c (2 3 1 1))))

(defun aes-inv-mix-state ()
  (dotimes (c 4) (mix-column c (14 11 13 9))))

(defun aes-encrypt-state ()
  (aes-add-round-key 0)
  (loop for round from 1 below *aes-rounds* do
    (aes-sub-shift)
    (aes-mix-state)
    (aes-add-round-key round))
  (aes-sub-shift)
  (aes-add-round-key *aes-rounds*))

(defun aes-decrypt-state ()
  (aes-add-round-key *aes-rounds*)
  (loop for round from (- *aes-rounds* 1) downto 1 do
    (aes-inv-sub-shift)
    (aes-add-round-key round)
    (aes-inv-mix-state))
  (aes-inv-sub-shift)
  (aes-add-round-key 0))

;;; ---- modes over guest memory ---------------------------------------------------------------

(defun aes-load (ea)
  (declare (type u32 ea))
  (dotimes (i 16) (setf (aref *aes-state* i) (mem-read 8 (+ ea i)))))

(defun aes-store (ea)
  (declare (type u32 ea))
  (dotimes (i 16) (mem-write 8 (+ ea i) (aref *aes-state* i))))

(defun aes-ecb-encrypt (ea n)
  (declare (type u32 ea n))
  (dotimes (b (floor n 16))
    (aes-load (+ ea (* 16 b)))
    (aes-encrypt-state)
    (aes-store (+ ea (* 16 b)))))

(defun aes-ecb-decrypt (ea n)
  (declare (type u32 ea n))
  (dotimes (b (floor n 16))
    (aes-load (+ ea (* 16 b)))
    (aes-decrypt-state)
    (aes-store (+ ea (* 16 b)))))

(defun aes-cbc-encrypt (ea n)
  (declare (type u32 ea n))
  (dotimes (b (floor n 16))
    (let ((p (+ ea (* 16 b))))
      (dotimes (i 16)
        (setf (aref *aes-state* i) (logxor (mem-read 8 (+ p i)) (aref *aes-iv* i))))
      (aes-encrypt-state)
      (aes-store p)
      (dotimes (i 16) (setf (aref *aes-iv* i) (aref *aes-state* i))))))

(defun aes-cbc-decrypt (ea n)
  (declare (type u32 ea n))
  (dotimes (b (floor n 16))
    (let ((p (+ ea (* 16 b))))
      (aes-load p)
      (dotimes (i 16) (setf (aref *aes-block* i) (aref *aes-state* i)))
      (aes-decrypt-state)
      (dotimes (i 16)
        (mem-write 8 (+ p i) (logxor (aref *aes-state* i) (aref *aes-iv* i)))
        (setf (aref *aes-iv* i) (aref *aes-block* i))))))

(defun aes-ctr-increment ()
  "add 1 to the counter, a big-endian 128-bit number"
  (let ((i 15) (carry 1))
    (declare (type (signed-byte 8) i) (type (unsigned-byte 1) carry))
    (loop while (and (>= i 0) (= carry 1)) do
      (let ((v (+ (aref *aes-iv* i) 1)))
        (setf (aref *aes-iv* i) (wrap 8 v))
        (setq carry (if (> v 255) 1 0)))
      (setq i (- i 1)))))

(defun aes-ctr (ea n)
  "XOR N bytes at EA with the key stream of the counter in *aes-iv*
   (encryption and decryption are the same); the counter moves on by one
   per block started"
  (declare (type u32 ea n))
  (let ((done 0))
    (declare (type u32 done))
    (loop while (< done n) do
      (dotimes (i 16) (setf (aref *aes-state* i) (aref *aes-iv* i)))
      (aes-encrypt-state)
      (aes-ctr-increment)
      (let ((k (min 16 (- n done))))
        (dotimes (i k)
          (mem-write 8 (+ ea done i) (logxor (mem-read 8 (+ ea done i)) (aref *aes-state* i))))
        (setq done (+ done k))))))

;;; ---- XTS ([IEEE1619]) ---------------------------------------------------------------------
;;;
;;; A data unit (a sector) of SIZE bytes, whole blocks: its tweak, the sector's
;;; number as 16 bytes, encrypted with the second key (T); block J of the
;;; sector is decrypted (or encrypted) with the first key between two XORs
;;; with T times x^J in GF(2^128) (x^128 + x^7 + x^2 + x + 1, the bytes
;;; little-endian: a shift left by one bit, 87h into byte 0 when bit 127 falls
;;; out). IEEE 1619 writes the number little-endian; the Switch's NCA headers
;;; and its eMMC write it big-endian ([SWITCHBREW] "NCA"): BIG 1.

(declaim (type (simple-array (unsigned-byte 8) (16)) *aes-xts-t*))
(defparameter *aes-xts-t* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

(defun aes-xts-tweak (key sector big)
  "*AES-XTS-T*: the tweak of SECTOR (BIG 1: its number big-endian), encrypted with the second key at KEY + 16"
  (declare (type u32 key big) (type u64 sector))
  (aes-set-key (+ key 16) 128)
  (dotimes (i 16) (setf (aref *aes-state* i) 0))
  (dotimes (i 8) (setf (aref *aes-state* (if (= big 1) (- 15 i) i)) (ldb (byte 8 (* 8 i)) sector)))
  (aes-encrypt-state)
  (dotimes (i 16) (setf (aref *aes-xts-t* i) (aref *aes-state* i))))

(defun aes-xts-next ()
  "*AES-XTS-T* times x in GF(2^128)"
  (let ((carry 0))
    (declare (type (unsigned-byte 1) carry))
    (dotimes (i 16)
      (let ((b (aref *aes-xts-t* i)))
        (setf (aref *aes-xts-t* i) (wrap 8 (logior (ash b 1) carry)))
        (setq carry (ldb (byte 1 7) b))))
    (when (= carry 1) (setf (aref *aes-xts-t* 0) (logxor (aref *aes-xts-t* 0) #x87)))))

(defun aes-xts (key ea n sector size big decrypt)
  "the N bytes at EA, whole sectors of SIZE bytes from SECTOR, decrypted (DECRYPT 1) or encrypted in place with the
   two 128-bit keys at KEY (the data's, then the tweak's); BIG 1: the sector's number big-endian"
  (declare (type u32 key ea n size big decrypt) (type u64 sector))
  (dotimes (s (floor n size))
    (aes-xts-tweak key (+ sector s) big)
    (aes-set-key key 128)
    (dotimes (b (floor size 16))
      (let ((p (+ ea (* s size) (* 16 b))))
        (dotimes (i 16) (setf (aref *aes-state* i) (logxor (mem-read 8 (+ p i)) (aref *aes-xts-t* i))))
        (if (= decrypt 1) (aes-decrypt-state) (aes-encrypt-state))
        (dotimes (i 16) (mem-write 8 (+ p i) (logxor (aref *aes-state* i) (aref *aes-xts-t* i))))
        (aes-xts-next)))))
