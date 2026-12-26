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
         (type (simple-array (unsigned-byte 8) (32)) *aes-key* *aes-xts-key*)
         (type (simple-array (unsigned-byte 8) (240)) *aes-rk* *aes-drk*)
         (type (simple-array u32 (60)) *aes-rk32* *aes-xts-rk32*)
         (type (simple-array u32 (256)) *aes-te0* *aes-te1* *aes-te2* *aes-te3*)
         (type (unsigned-byte 8) *aes-rounds* *aes-drk-valid* *aes-xts-rounds*)
         (type (unsigned-byte 16) *aes-key-bits* *aes-xts-key-bits*))
(defparameter *aes-state* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-tmp* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-iv* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-block* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-key* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-xts-key* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-rk* (make-array 240 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-drk* (make-array 240 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-rk32* (make-array 60 :element-type 'u32 :initial-element 0))
(defparameter *aes-xts-rk32* (make-array 60 :element-type 'u32 :initial-element 0))
(defparameter *aes-rounds* 10)
(defparameter *aes-drk-valid* 0)
(defparameter *aes-xts-rounds* 10)
(defparameter *aes-key-bits* 0)
(defparameter *aes-xts-key-bits* 0)

;; 32-bit FIPS-197 forward round T-tables (SubBytes + ShiftRows + MixColumns) derived at transpile time from
;; *aes-sbox*, *aes-mul2*, and *aes-mul3*, with column rows 0..3 packed little-endian into bits 0..31.
(defmacro aes-te-table (c0 c1 c2 c3)
  (flet ((term (m s)
           (if (= m 1) s `(aref ,(intern (format nil "*AES-MUL~D*" m) :core) ,s))))
    `(let ((v (make-array 256 :element-type 'u32 :initial-element 0)))
       (dotimes (i 256 v)
         (let ((s (aref *aes-sbox* i)))
           (setf (aref v i)
                 (logior ,(term c0 's)
                         (ash ,(term c1 's) 8)
                         (ash ,(term c2 's) 16)
                         (ash ,(term c3 's) 24))))))))

(defvar *aes-te0* (aes-te-table 2 1 1 3))
(defvar *aes-te1* (aes-te-table 3 2 1 1))
(defvar *aes-te2* (aes-te-table 1 3 2 1))
(defvar *aes-te3* (aes-te-table 1 1 3 2))

(defmacro sbox (x) `(aref *aes-sbox* ,x))

(defun aes-expand-key (nk)
  "expand the NK-word key in *aes-key* (NK 4 or 8) into the round keys"
  (declare (type (unsigned-byte 8) nk))
  (let ((rcon 1) (words (* 4 (+ nk 7))))
    (declare (type (unsigned-byte 8) rcon))
    (setq *aes-rounds* (+ nk 6)
          *aes-drk-valid* 0)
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
                (aref *aes-rk* (+ d 3)) (logxor (aref *aes-rk* (+ q 3)) t3)))))
    (dotimes (i words)
      (let ((d (* 4 i)))
        (setf (aref *aes-rk32* i)
              (logior (the u32 (aref *aes-rk* d))
                      (ash (the u32 (aref *aes-rk* (+ d 1))) 8)
                      (ash (the u32 (aref *aes-rk* (+ d 2))) 16)
                      (ash (the u32 (aref *aes-rk* (+ d 3))) 24)))))))

(defun aes-set-key (ea bits)
  "load the BITS-bit key (128 or 256) at guest EA"
  (declare (type u32 ea) (type (unsigned-byte 16) bits))
  (let ((n (floor bits 8)) (same (if (= *aes-key-bits* bits) 1 0)))
    (declare (type u32 n) (type (unsigned-byte 1) same))
    (dotimes (i n)
      (let ((b (mem-read 8 (+ ea i))))
        (when (/= b (aref *aes-key* i))
          (setq same 0)
          (setf (aref *aes-key* i) b))))
    (when (= same 0)
      (setq *aes-key-bits* bits)
      (aes-expand-key (floor bits 32)))))

;; load a BITS-bit key from offset OFF of a compile-time table
(defmacro aes-set-key-table (table off bits)
  (let ((o (gensym "OFF")) (i (gensym "I")) (b (gensym "B")) (same (gensym "SAME")))
    `(let ((,o ,off) (,same (if (= *aes-key-bits* ,bits) 1 0)))
       (declare (type (unsigned-byte 1) ,same))
       (dotimes (,i ,(floor bits 8))
         (let ((,b (aref ,table (+ ,o ,i))))
           (when (/= ,b (aref *aes-key* ,i))
             (setq ,same 0)
             (setf (aref *aes-key* ,i) ,b))))
       (when (= ,same 0)
         (setq *aes-key-bits* ,bits)
         (aes-expand-key ,(floor bits 32))))))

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

;; Register-resident 32-bit T-table round macros (SubBytes + ShiftRows + MixColumns + AddRoundKey).
(defmacro aes-t-round (s0 s1 s2 s3 d0 d1 d2 d3 rbase &optional (rk32 '*aes-rk32*))
  `(let ((rb ,rbase))
     (setq ,d0 (logxor (aref *aes-te0* (logand ,s0 #xFF))
                       (aref *aes-te1* (logand (ash ,s1 -8) #xFF))
                       (aref *aes-te2* (logand (ash ,s2 -16) #xFF))
                       (aref *aes-te3* (ash ,s3 -24))
                       (aref ,rk32 rb))
           ,d1 (logxor (aref *aes-te0* (logand ,s1 #xFF))
                       (aref *aes-te1* (logand (ash ,s2 -8) #xFF))
                       (aref *aes-te2* (logand (ash ,s3 -16) #xFF))
                       (aref *aes-te3* (ash ,s0 -24))
                       (aref ,rk32 (+ rb 1)))
           ,d2 (logxor (aref *aes-te0* (logand ,s2 #xFF))
                       (aref *aes-te1* (logand (ash ,s3 -8) #xFF))
                       (aref *aes-te2* (logand (ash ,s0 -16) #xFF))
                       (aref *aes-te3* (ash ,s1 -24))
                       (aref ,rk32 (+ rb 2)))
           ,d3 (logxor (aref *aes-te0* (logand ,s3 #xFF))
                       (aref *aes-te1* (logand (ash ,s0 -8) #xFF))
                       (aref *aes-te2* (logand (ash ,s1 -16) #xFF))
                       (aref *aes-te3* (ash ,s2 -24))
                       (aref ,rk32 (+ rb 3))))))

(defmacro aes-t-final (s0 s1 s2 s3 d0 d1 d2 d3 rbase &optional (rk32 '*aes-rk32*))
  `(let ((rb ,rbase))
     (setq ,d0 (logxor (the u32 (sbox (logand ,s0 #xFF)))
                       (ash (the u32 (sbox (logand (ash ,s1 -8) #xFF))) 8)
                       (ash (the u32 (sbox (logand (ash ,s2 -16) #xFF))) 16)
                       (ash (the u32 (sbox (ash ,s3 -24))) 24)
                       (aref ,rk32 rb))
           ,d1 (logxor (the u32 (sbox (logand ,s1 #xFF)))
                       (ash (the u32 (sbox (logand (ash ,s2 -8) #xFF))) 8)
                       (ash (the u32 (sbox (logand (ash ,s3 -16) #xFF))) 16)
                       (ash (the u32 (sbox (ash ,s0 -24))) 24)
                       (aref ,rk32 (+ rb 1)))
           ,d2 (logxor (the u32 (sbox (logand ,s2 #xFF)))
                       (ash (the u32 (sbox (logand (ash ,s3 -8) #xFF))) 8)
                       (ash (the u32 (sbox (logand (ash ,s0 -16) #xFF))) 16)
                       (ash (the u32 (sbox (ash ,s1 -24))) 24)
                       (aref ,rk32 (+ rb 2)))
           ,d3 (logxor (the u32 (sbox (logand ,s3 #xFF)))
                       (ash (the u32 (sbox (logand (ash ,s0 -8) #xFF))) 8)
                       (ash (the u32 (sbox (logand (ash ,s1 -16) #xFF))) 16)
                       (ash (the u32 (sbox (ash ,s2 -24))) 24)
                       (aref ,rk32 (+ rb 3))))))

(defmacro aes-pack-u32 (arr off)
  `(logior (the u32 (aref ,arr ,off))
           (ash (the u32 (aref ,arr (+ ,off 1))) 8)
           (ash (the u32 (aref ,arr (+ ,off 2))) 16)
           (ash (the u32 (aref ,arr (+ ,off 3))) 24)))

(defmacro aes-unpack-u32 (arr off w)
  (let ((v (gensym "W")))
    `(let ((,v ,w))
       (setf (aref ,arr ,off) (logand ,v #xFF)
             (aref ,arr (+ ,off 1)) (logand (ash ,v -8) #xFF)
             (aref ,arr (+ ,off 2)) (logand (ash ,v -16) #xFF)
             (aref ,arr (+ ,off 3)) (ash ,v -24)))))

(defmacro aes-encrypt-4w-rk (rk32 rounds-expr in0 in1 in2 in3 out0 out1 out2 out3)
  `(let ((s0 (logxor ,in0 (aref ,rk32 0)))
         (s1 (logxor ,in1 (aref ,rk32 1)))
         (s2 (logxor ,in2 (aref ,rk32 2)))
         (s3 (logxor ,in3 (aref ,rk32 3)))
         (t0 0) (t1 0) (t2 0) (t3 0)
         (nr ,rounds-expr) (r 1))
     (declare (type u32 s0 s1 s2 s3 t0 t1 t2 t3) (type (unsigned-byte 8) nr r))
     (loop while (< (+ r 1) nr) do
       (aes-t-round s0 s1 s2 s3 t0 t1 t2 t3 (* 4 r) ,rk32)
       (aes-t-round t0 t1 t2 t3 s0 s1 s2 s3 (* 4 (+ r 1)) ,rk32)
       (setq r (+ r 2)))
     (aes-t-round s0 s1 s2 s3 t0 t1 t2 t3 (* 4 (- nr 1)) ,rk32)
     (aes-t-final t0 t1 t2 t3 ,out0 ,out1 ,out2 ,out3 (* 4 nr) ,rk32)))

(defmacro aes-encrypt-4w (in0 in1 in2 in3 out0 out1 out2 out3)
  `(aes-encrypt-4w-rk *aes-rk32* *aes-rounds* ,in0 ,in1 ,in2 ,in3 ,out0 ,out1 ,out2 ,out3))

(defun aes-ensure-drk ()
  "Lazily populate *aes-drk* with the FIPS-197 Section 5.3.5 Equivalent Inverse Cipher
   round keys: drk[0] = rk[Nr], drk[r] = InvMixColumns(rk[Nr - r]), drk[Nr] = rk[0]."
  (when (= *aes-drk-valid* 0)
    (let ((nr *aes-rounds*))
      (declare (type (unsigned-byte 8) nr))
      (let ((hi (* 16 nr)))
        (dotimes (i 16)
          (setf (aref *aes-drk* i) (aref *aes-rk* (+ hi i))
                (aref *aes-drk* (+ hi i)) (aref *aes-rk* i))))
      (loop for r from 1 below nr do
        (let ((src (* 16 (- nr r))) (dst (* 16 r)))
          (dotimes (i 16) (setf (aref *aes-state* i) (aref *aes-rk* (+ src i))))
          (aes-inv-mix-state)
          (dotimes (i 16) (setf (aref *aes-drk* (+ dst i)) (aref *aes-state* i)))))
      (setq *aes-drk-valid* 1))))

(defun aes-encrypt-state ()
  (let ((o0 0) (o1 0) (o2 0) (o3 0))
    (declare (type u32 o0 o1 o2 o3))
    (aes-encrypt-4w (aes-pack-u32 *aes-state* 0) (aes-pack-u32 *aes-state* 4)
                    (aes-pack-u32 *aes-state* 8) (aes-pack-u32 *aes-state* 12)
                    o0 o1 o2 o3)
    (aes-unpack-u32 *aes-state* 0 o0)
    (aes-unpack-u32 *aes-state* 4 o1)
    (aes-unpack-u32 *aes-state* 8 o2)
    (aes-unpack-u32 *aes-state* 12 o3)))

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

(defun aes-cbc-decrypt-sw (ea n)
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

(declaim (type u32 *aes-ctr-hw-kind* *aes-ctr-hw-tiers* *aes-ctr-hw-static* *aes-ctr-hw-req*
               *aes-ctr-hw-width* *aes-ctr-hw-pad* *aes-ctr-hw-bpv*
               *aes-ctr-hw-epoch* *aes-ctr-hw-checked* *aes-ctr-hw-ok* *aes-ctr-hw-active*)
         (type (simple-array u32 (3)) *aes-ctr-hw-tier-req* *aes-ctr-hw-tier-width*
               *aes-ctr-hw-tier-bpv* *aes-ctr-hw-tier-pad*)
         (type (simple-array u32 (36)) *aes-ctr-hw-tier-off* *aes-ctr-hw-tier-len* *aes-ctr-hw-entry*)
         (type (simple-array u64 (10240)) *aes-ctr-hw-pool64*)
         (type (simple-array (unsigned-byte 8) (4096)) *aes-ctr-hw-scratch*))
(defvar *aes-ctr-hw-kind* 0)
(defvar *aes-ctr-hw-tiers* 0)
(defvar *aes-ctr-hw-static* 0)
(defvar *aes-ctr-hw-req* 0)
(defvar *aes-ctr-hw-width* 0)
(defvar *aes-ctr-hw-pad* 0)
(defvar *aes-ctr-hw-bpv* 0)
(defvar *aes-ctr-hw-tier-req* (make-array 3 :element-type 'u32 :initial-element 0))
(defvar *aes-ctr-hw-tier-width* (make-array 3 :element-type 'u32 :initial-element 0))
(defvar *aes-ctr-hw-tier-bpv* (make-array 3 :element-type 'u32 :initial-element 0))
(defvar *aes-ctr-hw-tier-pad* (make-array 3 :element-type 'u32 :initial-element 0))
(defvar *aes-ctr-hw-tier-off* (make-array 36 :element-type 'u32 :initial-element 0))
(defvar *aes-ctr-hw-tier-len* (make-array 36 :element-type 'u32 :initial-element 0))
(defvar *aes-ctr-hw-pool64* (make-array 10240 :element-type 'u64 :initial-element 0))
(defparameter *aes-ctr-hw-scratch* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aes-ctr-hw-epoch* #xFFFFFFFF)
(defvar *aes-ctr-hw-checked* 0)
(defvar *aes-ctr-hw-ok* 0)
(defvar *aes-ctr-hw-active* #xFFFFFFFF)
(defparameter *aes-ctr-hw-entry* (make-array 36 :element-type 'u32 :initial-element #xFFFFFFFF))

(defun aes-ctr-hw-select ()
  "Dynamic/portable builds only: test the startup-cached host feature bitmask across
   generated tiers (widest -> narrowest). Native/fixed-model builds pre-activate tier 0
   at build time (*aes-ctr-hw-static* = 1) with zero runtime feature checks."
  (when (= *aes-ctr-hw-static* 1)
    (setq *aes-ctr-hw-checked* 1 *aes-ctr-hw-ok* 1 *aes-ctr-hw-active* 0)
    (return-from aes-ctr-hw-select 1))
  (setq *aes-ctr-hw-checked* 1
        *aes-ctr-hw-ok* 0
        *aes-ctr-hw-active* #xFFFFFFFF
        *aes-ctr-hw-bpv* 0)
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i *aes-ctr-hw-tiers*) do
      (let ((req (aref *aes-ctr-hw-tier-req* i)))
        (declare (type u32 req))
        (when (host-crypto-features-ok-p *aes-ctr-hw-kind* req)
          (setq *aes-ctr-hw-active* i
                *aes-ctr-hw-ok* 1
                *aes-ctr-hw-req* req
                *aes-ctr-hw-width* (aref *aes-ctr-hw-tier-width* i)
                *aes-ctr-hw-pad* (aref *aes-ctr-hw-tier-pad* i)
                *aes-ctr-hw-bpv* (aref *aes-ctr-hw-tier-bpv* i))
          (return-from aes-ctr-hw-select 1)))
      (setq i (+ i 1))))
  0)

(defun aes-mode-hw-entry (mode)
  "Resolve and commit native AES kernel entry for MODE (0=CTR, 1=CBC-DEC, 2=XTS-ENC, 3=XTS-DEC)
   and *aes-rounds* -> entry offset, or #xFFFFFFFF if unavailable."
  (declare (type u32 mode))
  (when (or (= *aes-ctr-hw-kind* 0) (= *aes-ctr-hw-tiers* 0) (>= mode 4))
    (return-from aes-mode-hw-entry #xFFFFFFFF))
  (when (= *aes-ctr-hw-static* 0)
    (when (= *aes-ctr-hw-checked* 0)
      (aes-ctr-hw-select))
    (when (or (= *aes-ctr-hw-ok* 0) (>= *aes-ctr-hw-active* *aes-ctr-hw-tiers*))
      (return-from aes-mode-hw-entry #xFFFFFFFF)))
  (when (= *aes-ctr-hw-ok* 0)
    (return-from aes-mode-hw-entry #xFFFFFFFF))
  (let ((rslot (cond ((= *aes-rounds* 10) 0) ((= *aes-rounds* 12) 1) ((= *aes-rounds* 14) 2) (t 3))))
    (declare (type u32 rslot))
    (when (= rslot 3) (return-from aes-mode-hw-entry #xFFFFFFFF))
    (let ((ep (host-code-epoch-kern)))
      (declare (type u32 ep))
      (when (/= ep *aes-ctr-hw-epoch*)
        (dotimes (i 36) (setf (aref *aes-ctr-hw-entry* i) #xFFFFFFFF))
        (setq *aes-ctr-hw-epoch* ep)))
    (let* ((idx (+ (* mode 9) (* *aes-ctr-hw-active* 3) rslot))
           (entry (aref *aes-ctr-hw-entry* idx)))
      (declare (type u32 idx entry))
      (when (= entry #xFFFFFFFF)
        (let ((off (aref *aes-ctr-hw-tier-off* idx))
              (len (aref *aes-ctr-hw-tier-len* idx)))
          (declare (type u32 off len))
          (when (or (= len 0) (> len 4096) (> (+ off len) 81920))
            (return-from aes-mode-hw-entry #xFFFFFFFF))
          (let ((wbase (ash off -3)) (i 0))
            (declare (type u32 wbase i))
            (loop while (< i len) do
              (let ((w (aref *aes-ctr-hw-pool64* (+ wbase (ash i -3)))))
                (declare (type u64 w))
                (dotimes (b 8)
                  (when (< i len)
                    (setf (aref *aes-ctr-hw-scratch* i) (logand (the u32 w) #xFF))
                    (setq w (ash w -8) i (+ i 1)))))))
          (setq entry (host-code-commit-kern *aes-ctr-hw-scratch* len))
          (when (= entry #xFFFFFFFF) (return-from aes-mode-hw-entry #xFFFFFFFF))
          (setf (aref *aes-ctr-hw-entry* idx) entry)))
      entry)))

(defun aes-mode-hw-run (mode ea blocks rk state16)
  "Run compiled native AES kernel for MODE (0=CTR, 1=CBC-DEC, 2=XTS-ENC, 3=XTS-DEC)
   and *aes-rounds* on BLOCKS 16-byte blocks at guest EA -> 1 if executed in hardware
   (updating STATE16 in place), 0 to fall back to software."
  (declare (type u32 mode ea blocks))
  (when (= blocks 0) (return-from aes-mode-hw-run 0))
  (let ((entry (aes-mode-hw-entry mode)))
    (declare (type u32 entry))
    (if (= entry #xFFFFFFFF) 0 (host-code-run-mem entry ea blocks rk state16))))

(defun aes-ctr-hw-run (ea blocks)
  "Run the compiled native AES-CTR kernel for *aes-rounds* on BLOCKS full 16-byte blocks."
  (declare (type u32 ea blocks))
  (aes-mode-hw-run 0 ea blocks *aes-rk* *aes-iv*))

(defun aes-ctr-hw-run-wide (ea blocks)
  "Run the compiled native AES-CTR kernel for *aes-rounds* on BLOCKS full 16-byte blocks in wide memory."
  (declare (type u64 ea) (type u32 blocks))
  (when (= blocks 0) (return-from aes-ctr-hw-run-wide 0))
  (let ((entry (aes-mode-hw-entry 0)))
    (declare (type u32 entry))
    (if (= entry #xFFFFFFFF) 0 (host-code-run-wmem entry ea blocks *aes-rk* *aes-iv*))))

(defun aes-cbc-decrypt (ea n)
  "Decrypt N bytes (whole 16-byte blocks) at EA in AES-CBC mode, updating *aes-iv* in place."
  (declare (type u32 ea n))
  (let ((blocks (ash n -4)))
    (declare (type u32 blocks))
    (when (= blocks 0) (return-from aes-cbc-decrypt nil))
    (when (/= *aes-ctr-hw-kind* 0)
      (aes-ensure-drk)
      (when (= (aes-mode-hw-run 1 ea blocks *aes-drk* *aes-iv*) 1)
        (return-from aes-cbc-decrypt nil)))
    (aes-cbc-decrypt-sw ea n)))

(defun aes-ctr-sw (ea n)
  "Software T-table AES-CTR over N bytes at EA; updates *aes-iv* in place."
  (declare (type u32 ea n))
  (let* ((done 0)
         (iv0 (aes-pack-u32 *aes-iv* 0))
         (iv1 (aes-pack-u32 *aes-iv* 4))
         (iv2 (aes-pack-u32 *aes-iv* 8))
         (iv3 (aes-pack-u32 *aes-iv* 12))
         (be0 (bswap 32 iv0))
         (be1 (bswap 32 iv1))
         (be2 (bswap 32 iv2))
         (be3 (bswap 32 iv3))
         (o0 0) (o1 0) (o2 0) (o3 0))
    (declare (type u32 done iv0 iv1 iv2 iv3 be0 be1 be2 be3 o0 o1 o2 o3))
    (loop while (< done n) do
      (aes-encrypt-4w iv0 iv1 iv2 iv3 o0 o1 o2 o3)
      ;; Increment big-endian 128-bit counter in registers; fast path updates iv3 alone.
      (setq be3 (wrap 32 (+ be3 1)) iv3 (bswap 32 be3))
      (when (= be3 0)
        (setq be2 (wrap 32 (+ be2 1)) iv2 (bswap 32 be2))
        (when (= be2 0)
          (setq be1 (wrap 32 (+ be1 1)) iv1 (bswap 32 be1))
          (when (= be1 0)
            (setq be0 (wrap 32 (+ be0 1)) iv0 (bswap 32 be0)))))
      (let ((rem (- n done)))
        (declare (type u32 rem))
        (if (>= rem 16)
            (let ((p (+ ea done))
                  (w0 (logior (the u64 o0) (ash (the u64 o1) 32)))
                  (w1 (logior (the u64 o2) (ash (the u64 o3) 32))))
              (declare (type u32 p) (type u64 w0 w1))
              (mem-write 64 p (logxor (mem-read 64 p :le) w0) :le)
              (mem-write 64 (+ p 8) (logxor (mem-read 64 (+ p 8) :le) w1) :le)
              (setq done (+ done 16)))
            (progn
              (aes-unpack-u32 *aes-state* 0 o0)
              (aes-unpack-u32 *aes-state* 4 o1)
              (aes-unpack-u32 *aes-state* 8 o2)
              (aes-unpack-u32 *aes-state* 12 o3)
              (dotimes (i rem)
                (mem-write 8 (+ ea done i) (logxor (mem-read 8 (+ ea done i)) (aref *aes-state* i))))
              (setq done n)))))
    (aes-unpack-u32 *aes-iv* 0 iv0)
    (aes-unpack-u32 *aes-iv* 4 iv1)
    (aes-unpack-u32 *aes-iv* 8 iv2)
    (aes-unpack-u32 *aes-iv* 12 iv3)))

(defun aes-ctr (ea n)
  "XOR N bytes at EA with the key stream of the counter in *aes-iv*
   (encryption and decryption are the same); the counter moves on by one
   per block started"
  (declare (type u32 ea n))
  (let ((done 0) (blocks (ash n -4)))
    (declare (type u32 done blocks))
    (when (and (> blocks 0) (= (aes-ctr-hw-run ea blocks) 1))
      (setq done (ash blocks 4))
      (when (= done n) (return-from aes-ctr nil)))
    (when (< done n)
      (aes-ctr-sw (+ ea done) (- n done)))))

(defun aes-ctr-sw-wide (ea n)
  "Software T-table AES-CTR over N bytes at wide guest address EA; updates *aes-iv* in place."
  (declare (type u64 ea) (type u32 n))
  (let* ((done 0)
         (iv0 (aes-pack-u32 *aes-iv* 0))
         (iv1 (aes-pack-u32 *aes-iv* 4))
         (iv2 (aes-pack-u32 *aes-iv* 8))
         (iv3 (aes-pack-u32 *aes-iv* 12))
         (be0 (bswap 32 iv0))
         (be1 (bswap 32 iv1))
         (be2 (bswap 32 iv2))
         (be3 (bswap 32 iv3))
         (o0 0) (o1 0) (o2 0) (o3 0))
    (declare (type u32 done iv0 iv1 iv2 iv3 be0 be1 be2 be3 o0 o1 o2 o3))
    (loop while (< done n) do
      (aes-encrypt-4w iv0 iv1 iv2 iv3 o0 o1 o2 o3)
      (setq be3 (wrap 32 (+ be3 1)) iv3 (bswap 32 be3))
      (when (= be3 0)
        (setq be2 (wrap 32 (+ be2 1)) iv2 (bswap 32 be2))
        (when (= be2 0)
          (setq be1 (wrap 32 (+ be1 1)) iv1 (bswap 32 be1))
          (when (= be1 0)
            (setq be0 (wrap 32 (+ be0 1)) iv0 (bswap 32 be0)))))
      (let ((rem (- n done)))
        (declare (type u32 rem))
        (if (>= rem 16)
            (let ((p (+ ea done))
                  (w0 (logior (the u64 o0) (ash (the u64 o1) 32)))
                  (w1 (logior (the u64 o2) (ash (the u64 o3) 32))))
              (declare (type u64 p w0 w1))
              (wmem-write 64 p (logxor (wmem-read 64 p :le) w0) :le)
              (wmem-write 64 (+ p 8) (logxor (wmem-read 64 (+ p 8) :le) w1) :le)
              (setq done (+ done 16)))
            (progn
              (aes-unpack-u32 *aes-state* 0 o0)
              (aes-unpack-u32 *aes-state* 4 o1)
              (aes-unpack-u32 *aes-state* 8 o2)
              (aes-unpack-u32 *aes-state* 12 o3)
              (dotimes (i rem)
                (wmem-write 8 (+ ea done i) (logxor (wmem-read 8 (+ ea done i)) (aref *aes-state* i))))
              (setq done n)))))
    (aes-unpack-u32 *aes-iv* 0 iv0)
    (aes-unpack-u32 *aes-iv* 4 iv1)
    (aes-unpack-u32 *aes-iv* 8 iv2)
    (aes-unpack-u32 *aes-iv* 12 iv3)))

(defun aes-ctr-wide (ea n)
  "XOR N bytes at wide guest address EA with the key stream of *aes-iv*; updates *aes-iv* in place."
  (declare (type u64 ea) (type u32 n))
  (let ((done 0) (blocks (ash n -4)))
    (declare (type u32 done blocks))
    (when (and (> blocks 0) (= (aes-ctr-hw-run-wide ea blocks) 1))
      (setq done (ash blocks 4))
      (when (= done n) (return-from aes-ctr-wide nil)))
    (when (< done n)
      (aes-ctr-sw-wide (+ ea done) (- n done)))))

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

(defun aes-xts-set-tweak-key (ea bits)
  "Cache the BITS-bit XTS tweak key at guest EA into *aes-xts-rk32*."
  (declare (type u32 ea) (type (unsigned-byte 16) bits))
  (let ((n (floor bits 8)) (same (if (= *aes-xts-key-bits* bits) 1 0)))
    (declare (type u32 n) (type (unsigned-byte 1) same))
    (dotimes (i n)
      (let ((b (mem-read 8 (+ ea i))))
        (when (/= b (aref *aes-xts-key* i))
          (setq same 0)
          (setf (aref *aes-xts-key* i) b))))
    (when (= same 0)
      (aes-set-key ea bits)
      (setq *aes-xts-key-bits* bits
            *aes-xts-rounds* *aes-rounds*)
      (dotimes (i 60)
        (setf (aref *aes-xts-rk32* i) (aref *aes-rk32* i))))))

(defun aes-xts-tweak-cached (sector big)
  "Compute *AES-XTS-T* for SECTOR using the cached tweak key in *aes-xts-rk32*."
  (declare (type u64 sector) (type u32 big))
  (let ((in0 0) (in1 0) (in2 0) (in3 0)
        (o0 0) (o1 0) (o2 0) (o3 0))
    (declare (type u32 in0 in1 in2 in3 o0 o1 o2 o3))
    (if (= big 1)
        (setq in2 (bswap 32 (wrap 32 (ash sector -32)))
              in3 (bswap 32 (wrap 32 sector)))
        (setq in0 (wrap 32 sector)
              in1 (wrap 32 (ash sector -32))))
    (aes-encrypt-4w-rk *aes-xts-rk32* *aes-xts-rounds* in0 in1 in2 in3 o0 o1 o2 o3)
    (aes-unpack-u32 *aes-xts-t* 0 o0)
    (aes-unpack-u32 *aes-xts-t* 4 o1)
    (aes-unpack-u32 *aes-xts-t* 8 o2)
    (aes-unpack-u32 *aes-xts-t* 12 o3)))

(defun aes-xts-tweak (key sector big)
  "*AES-XTS-T*: the tweak of SECTOR (BIG 1: its number big-endian), encrypted with the second key at KEY + 16"
  (declare (type u32 key big) (type u64 sector))
  (aes-xts-set-tweak-key (+ key 16) 128)
  (aes-xts-tweak-cached sector big))

(defun aes-xts-next ()
  "*AES-XTS-T* times x in GF(2^128)"
  (let ((carry 0))
    (declare (type (unsigned-byte 1) carry))
    (dotimes (i 16)
      (let ((b (aref *aes-xts-t* i)))
        (setf (aref *aes-xts-t* i) (wrap 8 (logior (ash b 1) carry)))
        (setq carry (ldb (byte 1 7) b))))
    (when (= carry 1) (setf (aref *aes-xts-t* 0) (logxor (aref *aes-xts-t* 0) #x87)))))

(defun aes-xts-sector-sw (ea blocks decrypt)
  "Software fallback for one XTS sector of BLOCKS 16-byte blocks at EA using *aes-xts-t*."
  (declare (type u32 ea blocks decrypt))
  (dotimes (b blocks)
    (let ((p (+ ea (* 16 b))))
      (dotimes (i 16) (setf (aref *aes-state* i) (logxor (mem-read 8 (+ p i)) (aref *aes-xts-t* i))))
      (if (= decrypt 1) (aes-decrypt-state) (aes-encrypt-state))
      (dotimes (i 16) (mem-write 8 (+ p i) (logxor (aref *aes-state* i) (aref *aes-xts-t* i))))
      (aes-xts-next))))

(defun aes-xts-sw (key bits ea n sector size big decrypt)
  "Software AES-XTS over N bytes (whole sectors of SIZE bytes) with two BITS-bit keys at KEY."
  (declare (type u32 key ea n size big decrypt) (type (unsigned-byte 16) bits) (type u64 sector))
  (when (or (= size 0) (< n size)) (return-from aes-xts-sw nil))
  (let ((kbytes (floor bits 8))
        (blocks (ash size -4)))
    (declare (type u32 kbytes blocks))
    (aes-xts-set-tweak-key (+ key kbytes) bits)
    (aes-set-key key bits)
    (dotimes (s (floor n size))
      (aes-xts-tweak-cached (+ sector s) big)
      (aes-xts-sector-sw (+ ea (* s size)) blocks decrypt))))

(defun aes-xts-bits (key bits ea n sector size big decrypt)
  "AES-XTS over N bytes (whole sectors of SIZE bytes from SECTOR) with two BITS-bit keys
   (128 or 256) at KEY (data key, then tweak key); BIG 1: sector number big-endian."
  (declare (type u32 key ea n size big decrypt) (type (unsigned-byte 16) bits) (type u64 sector))
  (when (or (= size 0) (< n size)) (return-from aes-xts-bits nil))
  (let ((kbytes (floor bits 8))
        (blocks (ash size -4))
        (mode (if (= decrypt 1) 3 2)))
    (declare (type u32 kbytes blocks mode))
    (aes-xts-set-tweak-key (+ key kbytes) bits)
    (aes-set-key key bits)
    (when (and (= decrypt 1) (/= *aes-ctr-hw-kind* 0))
      (aes-ensure-drk))
    (dotimes (s (floor n size))
      (let ((p (+ ea (* s size))))
        (declare (type u32 p))
        (aes-xts-tweak-cached (+ sector s) big)
        (unless (and (> blocks 0)
                     (= (aes-mode-hw-run mode p blocks
                                         (if (= decrypt 1) *aes-drk* *aes-rk*)
                                         *aes-xts-t*)
                        1))
          (aes-xts-sector-sw p blocks decrypt))))))

(defun aes-xts (key ea n sector size big decrypt)
  "the N bytes at EA, whole sectors of SIZE bytes from SECTOR, decrypted (DECRYPT 1) or encrypted in place with the
   two 128-bit keys at KEY (the data's, then the tweak's); BIG 1: the sector's number big-endian"
  (declare (type u32 key ea n size big decrypt) (type u64 sector))
  (aes-xts-bits key 128 ea n sector size big decrypt))
