;;;; crypto.lisp - A64 CRC32 and CRC32C, and the Cryptographic Extension's AES, SHA-1 and SHA-256 instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The same rules as src/isa/a32/crypto.lisp (kept apart so that a32 is
;;;; not changed; README.md names the choice), on the A64 operands of the
;;;; Sail ([a64.sail] execute_aarch64_instrs_integer_crc,
;;;; _vector_crypto_aes_*, _sha2op_*, _sha3op_*). The Cortex-A57 has CRC32
;;;; and the crypto ([A57TRM]).
;;;;
;;;; CRC32: the pseudocode's BitReverse(Poly32Mod2(BitReverse(acc):0 EOR
;;;; BitReverse(val):0, poly)) is the reflected CRC of val's bytes, the least
;;;; significant first, from acc, with no final inversion: one table lookup
;;;; per byte, the tables (of the reflected polynomials 0xEDB88320 for
;;;; 0x04C11DB7 and 0x82F63B78 for CRC32C's 0x1EDC6F41) made at transpile time.
;;;;
;;;; AES: byte i of the state is bits 8i to 8i + 7 of the register (column
;;;; i / 4, row i mod 4: [FIPS197]'s order): AESE is SubBytes(ShiftRows(Vd
;;;; EOR Vn)), AESD the inverses, AESMC MixColumns(Vn), AESIMC its inverse,
;;;; with the S-boxes and GF(2^8) products of src/core/crypto/aes.lisp.
;;;; SHA1C, SHA1P, SHA1M, SHA1H, SHA1SU0, SHA1SU1, SHA256H, SHA256H2,
;;;; SHA256SU0, SHA256SU1 follow the pseudocode's SHA1hash and SHA256hash
;;;; ([FIPS180]), word e of a register its bits 32e to 32e + 31. PMULL is
;;;; vlong.lisp's.

(in-package :isa.a64)

;;; ---- tables -------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun crc-entry (i poly)
    (let ((c i)) (dotimes (k 8 c) (setq c (if (oddp c) (logxor (ash c -1) poly) (ash c -1)))))))

(declaim (type (simple-array (unsigned-byte 32) (256)) *crc32-table* *crc32c-table*))
;; (table-of type (i) expr): a 256-entry table of TYPE, entry I being EXPR, made at transpile time
(defmacro table-of (type (i) expr)
  `(let ((v (make-array 256 :element-type ',type))) (dotimes (,i 256 v) (setf (aref v ,i) ,expr))))
(defvar *crc32-table* (table-of (unsigned-byte 32) (i) (crc-entry i #xEDB88320)))
(defvar *crc32c-table* (table-of (unsigned-byte 32) (i) (crc-entry i #x82F63B78)))

;;; ---- CRC32 ------------------------------------------------------------------------------
;; CRC32B/H/W/X, CRC32CB/H/W/X (C 1): Rm's low 8 << sz bits from Wn; sz 11
;; needs the 64-bit form (sf 1), the others the 32-bit one
(defmacro crc32-body (sf c)
  (let ((poly (if (= c 1) #x82F63B78 #xEDB88320)))
    (if (= sf 1)
        `(if (/= sz 3)
             (raise :illegal)
             (set-x rd 32 (crc32-le (xreg rn 32) (xreg rm 64) 64 ,poly)))
        `(cond ((= sz 0) (set-x rd 32 (crc32-le (xreg rn 32) (xreg rm 64) 8 ,poly)))
               ((= sz 1) (set-x rd 32 (crc32-le (xreg rn 32) (xreg rm 64) 16 ,poly)))
               ((= sz 2) (set-x rd 32 (crc32-le (xreg rn 32) (xreg rm 64) 32 ,poly)))
               (t (raise :illegal))))))
(defa64 crc32-32 (:doc "crc32b, crc32h, crc32w") (crc32-body 0 0))
(defa64 crc32-64 (:doc "crc32x") (crc32-body 1 0))
(defa64 crc32c-32 (:doc "crc32cb, crc32ch, crc32cw") (crc32-body 0 1))
(defa64 crc32c-64 (:doc "crc32cx") (crc32-body 1 1))

;;; ---- AES ----------------------------------------------------------------------------------
;; the S-boxes, the GF(2^8) products and one byte of ShiftRows (aes-shift-byte) or MixColumns
;; (aes-mix-byte) are src/core/crypto/aes.lisp's
(defa64 aese-advsimd (:doc "aese")
  (let ((s (logxor (vreg rd) (vreg rn))))
    (set-reg vreg rd (vlanes-le 8 16 (i) (aref *aes-sbox* (aes-shift-byte s i 1))))))
(defa64 aesd-advsimd (:doc "aesd")
  (let ((s (logxor (vreg rd) (vreg rn))))
    (set-reg vreg rd (vlanes-le 8 16 (i) (aref *aes-inv-sbox* (aes-shift-byte s i -1))))))
(defa64 aesmc-advsimd (:doc "aesmc")
  (let ((s (vreg rn))) (set-reg vreg rd (vlanes-le 8 16 (i) (aes-mix-byte s i nil)))))
(defa64 aesimc-advsimd (:doc "aesimc")
  (let ((s (vreg rn))) (set-reg vreg rd (vlanes-le 8 16 (i) (aes-mix-byte s i t)))))

;;; ---- SHA-1, SHA-256 -------------------------------------------------------------------------
;; four words as a register's value
(defmacro words128 (w0 w1 w2 w3) `(logior ,w0 (ash ,w1 32) (ash ,w2 64) (ash ,w3 96)))

;; SHA1C, SHA1P, SHA1M: four rounds of SHA1hash with FN (SHAchoose,
;; SHAparity, SHAmajority) on X = Qd, Y = Sn, W = Vm
(defmacro sha1-rounds (fn)
  `(let* ((x (vreg rd)) (w (vreg rm))
          (x0 (el 32 x 0)) (x1 (el 32 x 1)) (x2 (el 32 x 2)) (x3 (el 32 x 3))
          (y (el 32 (vreg rn) 0)))
     (dotimes (e 4)
       (let* ((tt ,(ecase fn
                     (:choose '(logxor (logand (logxor x2 x3) x1) x3))
                     (:parity '(logxor x1 x2 x3))
                     (:majority '(logior (logand x1 x2) (logand (logior x1 x2) x3)))))
              (y2 (wrap 32 (+ y (rotl 32 x0 5) tt (el 32 w e)))))
         (setq y x3 x3 x2 x2 (rotl 32 x1 30) x1 x0 x0 y2)))
     (set-reg vreg rd (words128 x0 x1 x2 x3))))
(defa64 sha1c-advsimd (:doc "sha1c") (sha1-rounds :choose))
(defa64 sha1p-advsimd (:doc "sha1p") (sha1-rounds :parity))
(defa64 sha1m-advsimd (:doc "sha1m") (sha1-rounds :majority))

;; SHA1H: ROL(Sn, 30)
(defa64 sha1h-advsimd (:doc "sha1h") (set-v rd 32 (rotl 32 (el 32 (vreg rn) 0) 30)))
;; SHA1SU0: (Vn<63:0>:Vd<127:64>) EOR Vd EOR Vm
(defa64 sha1su0-advsimd (:doc "sha1su0")
  (let ((x (vreg rd)) (y (vreg rn)) (z (vreg rm)))
    (set-reg vreg rd (logxor (logior (ash x -64) (ash (wrap 64 y) 64)) x z))))
;; SHA1SU1: T = Vd EOR (Vn >> 32); the words ROL 1, the last EOR ROL(T<31:0>, 2)
(defa64 sha1su1-advsimd (:doc "sha1su1")
  (let ((tt (logxor (vreg rd) (ash (vreg rn) -32))))
    (set-reg vreg rd
             (words128 (rotl 32 (el 32 tt 0) 1) (rotl 32 (el 32 tt 1) 1) (rotl 32 (el 32 tt 2) 1)
                       (logxor (rotl 32 (el 32 tt 3) 1) (rotl 32 (el 32 tt 0) 2))))))

;; SHA256hash(X, Y, W, part1): four rounds; X if PART1 else Y
(defmacro sha256-hash (xv yv wv part1)
  `(let* ((xq ,xv) (yq ,yv) (w ,wv)
          (x0 (el 32 xq 0)) (x1 (el 32 xq 1)) (x2 (el 32 xq 2)) (x3 (el 32 xq 3))
          (y0 (el 32 yq 0)) (y1 (el 32 yq 1)) (y2 (el 32 yq 2)) (y3 (el 32 yq 3)))
     (dotimes (e 4)
       (let* ((chs (logxor (logand y0 y1) (logand (logxor y0 #xFFFFFFFF) y2)))
              (maj (logxor (logand x0 x1) (logand x0 x2) (logand x1 x2)))
              (tt (wrap 32 (+ y3 (logxor (rotr 32 y0 6) (rotr 32 y0 11) (rotr 32 y0 25)) chs (el 32 w e))))
              (nx3 (wrap 32 (+ tt x3)))
              (ny3 (wrap 32 (+ tt (logxor (rotr 32 x0 2) (rotr 32 x0 13) (rotr 32 x0 22)) maj))))
         ;; <Y, X> = ROL(Y:X, 32)
         (setq x3 x2 x2 x1 x1 x0 x0 ny3
               y3 y2 y2 y1 y1 y0 y0 nx3)))
     ,(if part1 '(words128 x0 x1 x2 x3) '(words128 y0 y1 y2 y3))))
;; SHA256H: SHA256hash(Qd, Qn, Vm, TRUE); SHA256H2: SHA256hash(Qn, Qd, Vm, FALSE)
(defa64 sha256h-advsimd (:doc "sha256h")
  (set-reg vreg rd (sha256-hash (vreg rd) (vreg rn) (vreg rm) t)))
(defa64 sha256h2-advsimd (:doc "sha256h2")
  (set-reg vreg rd (sha256-hash (vreg rn) (vreg rd) (vreg rm) nil)))
;; SHA256SU0: T = Vn<31:0>:Vd<127:32>; word e sigma0(T_e) + Vd_e
(defa64 sha256su0-advsimd (:doc "sha256su0")
  (let* ((x (vreg rd)) (tt (logior (ash x -32) (ash (el 32 (vreg rn) 0) 96))))
    (set-reg vreg rd
             (vlanes-le 32 4 (e) (let ((v (el 32 tt e)))
                                   (+ (logxor (rotr 32 v 7) (rotr 32 v 18) (ash v -3)) (el 32 x e)))))))
;; SHA256SU1: T0 = Vm<31:0>:Vn<127:32>, T1 = Vm<127:64>; words 0-1 from T1,
;; words 2-3 from the result's words 0-1: sigma1(.) + Vd_e + T0_e
(defa64 sha256su1-advsimd (:doc "sha256su1")
  (let* ((x (vreg rd)) (z (vreg rm))
         (t0 (logior (ash (vreg rn) -32) (ash (el 32 z 0) 96)))
         (r0 (wrap 32 (+ (let ((v (el 32 z 2))) (logxor (rotr 32 v 17) (rotr 32 v 19) (ash v -10)))
                         (el 32 x 0) (el 32 t0 0))))
         (r1 (wrap 32 (+ (let ((v (el 32 z 3))) (logxor (rotr 32 v 17) (rotr 32 v 19) (ash v -10)))
                         (el 32 x 1) (el 32 t0 1))))
         (r2 (wrap 32 (+ (logxor (rotr 32 r0 17) (rotr 32 r0 19) (ash r0 -10)) (el 32 x 2) (el 32 t0 2))))
         (r3 (wrap 32 (+ (logxor (rotr 32 r1 17) (rotr 32 r1 19) (ash r1 -10)) (el 32 x 3) (el 32 t0 3)))))
    (set-reg vreg rd (words128 r0 r1 r2 r3))))
