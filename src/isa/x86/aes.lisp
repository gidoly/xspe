;;;; aes.lisp - the AES transformations the AES-NI pages name (ShiftRows, SubBytes, MixColumns, their inverses, SubWord, RotWord).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Operation sections of AESENC, AESENCLAST, AESDEC, AESDECLAST,
;;;; AESIMC and AESKEYGENASSIST ([SDM] Vol. 2A) call the transformations of
;;;; [FIPS197] by their names and do not define them: sdmgen reads each call
;;;; as the macro of the same name below, each the transformation of
;;;; src/core/crypto/aes.lisp. The state is the 128-bit operand, byte i its bits 8i
;;;; to 8i + 7: row i mod 4 of column i / 4 ([FIPS197] 3.4, the input bytes
;;;; in order; as src/isa/a64/crypto.lisp reads AESE). A word of
;;;; AESKEYGENASSIST (X1, X3) is 32 bits, byte 0 its low 8: RotWord([a0 a1
;;;; a2 a3]) = [a1 a2 a3 a0] ([FIPS197] 5.2) is a rotation right by 8 bits.

(in-package :isa.x86)

(defmacro x86-aes-shift-rows (state) "ShiftRows ([FIPS197] 5.1.2)" `(aes-shift-rows ,state))
(defmacro x86-aes-inv-shift-rows (state) "InvShiftRows ([FIPS197] 5.3.1)" `(aes-inv-shift-rows ,state))
(defmacro x86-aes-sub-bytes (state) "SubBytes ([FIPS197] 5.1.1)" `(aes-sub-bytes ,state))
(defmacro x86-aes-inv-sub-bytes (state) "InvSubBytes ([FIPS197] 5.3.2)" `(aes-inv-sub-bytes ,state))
(defmacro x86-aes-mix-columns (state) "MixColumns ([FIPS197] 5.1.3)" `(aes-mix-columns ,state))
(defmacro x86-aes-inv-mix-columns (state) "InvMixColumns ([FIPS197] 5.3.3)" `(aes-inv-mix-columns ,state))
(defmacro x86-aes-sub-word (word) "SubWord ([FIPS197] 5.2)" `(aes-sub-word ,word))
(defmacro x86-aes-rot-word (word) "RotWord ([FIPS197] 5.2)" `(aes-rot-word ,word))

(defmacro x86-gf2p8-mul (a b)
  "GF(2^8) product modulo x^8 + x^4 + x^3 + x + 1 (#x11B, GF2P8MULB)"
  (let ((va (gensym "A")) (vb (gensym "B")) (p (gensym "P")) (k (gensym "K")))
    `(let ((,va (wrap 8 ,a)) (,vb (wrap 8 ,b)) (,p 0))
       (declare (type (unsigned-byte 16) ,va ,vb ,p))
       (dotimes (,k 8)
         (when (/= (logand ,vb 1) 0) (setq ,p (logxor ,p ,va)))
         (setq ,va (logand (logxor (ash ,va 1) (if (/= (logand ,va #x80) 0) #x11B 0)) #xFF)
               ,vb (ash ,vb -1)))
       (wrap 8 ,p))))

(defun x86-gf2p8-inv (a)
  "multiplicative inverse of byte A in GF(2^8) modulo x^8 + x^4 + x^3 + x + 1 (#x11B); 0 for 0 (GF2P8AFFINEINVQB)"
  (declare (type u64 a))
  (let ((x (wrap 8 a)))
    (declare (type u64 x))
    (if (= x 0)
        0
        (let ((r 1))
          (declare (type u64 r))
          ;; a^254 = a^(2+4+8+16+32+64+128) in GF(2^8)
          (dotimes (k 7)
            (setq x (x86-gf2p8-mul x x))
            (setq r (x86-gf2p8-mul r x)))
          r))))

(defun x86-gf2p8-affine (mat x imm)
  "GF(2) 8x8 bit-matrix product MAT * X + IMM (GF2P8AFFINEQB's affine_byte)"
  (declare (type u64 mat x imm))
  (let ((xb (wrap 8 x)) (res 0))
    (declare (type u64 xb res))
    (dotimes (i 8)
      (let ((p (logand xb (bit-field mat (* 8 (- 7 i)) 8))))
        (declare (type u64 p))
        (setq res (dpb (logxor (logand (popcnt 8 p) 1) (bit-at imm i)) (byte 1 i) res))))
    res))

(defun x86-gf2p8-affine-inv (mat x imm)
  "GF(2) 8x8 bit-matrix product MAT * inv(X) + IMM (GF2P8AFFINEINVQB's affine_inverse_byte)"
  (declare (type u64 mat x imm))
  (x86-gf2p8-affine mat (x86-gf2p8-inv x) imm))

;; SM4 S-box table ([SDM] Vol. 2C, VSM4KEY4, GB/T 32907-2016)
(declaim (type (simple-array (unsigned-byte 8) (256)) *x86-sm4-sbox*))
(defvar *x86-sm4-sbox*
  (make-array 256 :element-type '(unsigned-byte 8) :initial-contents
    '(#xD6 #x90 #xE9 #xFE #xCC #xE1 #x3D #xB7 #x16 #xB6 #x14 #xC2 #x28 #xFB #x2C #x05
      #x2B #x67 #x9A #x76 #x2A #xBE #x04 #xC3 #xAA #x44 #x13 #x26 #x49 #x86 #x06 #x99
      #x9C #x42 #x50 #xF4 #x91 #xEF #x98 #x7A #x33 #x54 #x0B #x43 #xED #xCF #xAC #x62
      #xE4 #xB3 #x1C #xA9 #xC9 #x08 #xE8 #x95 #x80 #xDF #x94 #xFA #x75 #x8F #x3F #xA6
      #x47 #x07 #xA7 #xFC #xF3 #x73 #x17 #xBA #x83 #x59 #x3C #x19 #xE6 #x85 #x4F #xA8
      #x68 #x6B #x81 #xB2 #x71 #x64 #xDA #x8B #xF8 #xEB #x0F #x4B #x70 #x56 #x9D #x35
      #x1E #x24 #x0E #x5E #x63 #x58 #xD1 #xA2 #x25 #x22 #x7C #x3B #x01 #x21 #x78 #x87
      #xD4 #x00 #x46 #x57 #x9F #xD3 #x27 #x52 #x4C #x36 #x02 #xE7 #xA0 #xC4 #xC8 #x9E
      #xEA #xBF #x8A #xD2 #x40 #xC7 #x38 #xB5 #xA3 #xF7 #xF2 #xCE #xF9 #x61 #x15 #xA1
      #xE0 #xAE #x5D #xA4 #x9B #x34 #x1A #x55 #xAD #x93 #x32 #x30 #xF5 #x8C #xB1 #xE3
      #x1D #xF6 #xE2 #x2E #x82 #x66 #xCA #x60 #xC0 #x29 #x23 #xAB #x0D #x53 #x4E #x6F
      #xD5 #xDB #x37 #x45 #xDE #xFD #x8E #x2F #x03 #xFF #x6A #x72 #x6D #x6C #x5B #x51
      #x8D #x1B #xAF #x92 #xBB #xDD #xBC #x7F #x11 #xD9 #x5C #x41 #x1F #x10 #x5A #xD8
      #x0A #xC1 #x31 #x88 #xA5 #xCD #x7B #xBD #x2D #x74 #xD0 #x12 #xB8 #xE5 #xB4 #xB0
      #x89 #x69 #x97 #x4A #x0C #x96 #x77 #x7E #x65 #xB9 #xF1 #x09 #xC5 #x6E #xC6 #x84
      #x18 #xF0 #x7D #xEC #x3A #xDC #x4D #x20 #x79 #xEE #x5F #x3E #xD7 #xCB #x39 #x48)))

(defun x86-sm4-sbox (w)
  "SM4 non-linear transformation lower_t(W): apply *x86-sm4-sbox* to each byte of the 32-bit word W"
  (declare (type u64 w))
  (logior (aref *x86-sm4-sbox* (bit-field w 0 8))
          (ash (aref *x86-sm4-sbox* (bit-field w 8 8)) 8)
          (ash (aref *x86-sm4-sbox* (bit-field w 16 8)) 16)
          (ash (aref *x86-sm4-sbox* (bit-field w 24 8)) 24)))

(defun x86-crc32 (crc val bits)
  "CRC-32C (Castagnoli, polynomial #x11EDC6F41, reflected #x82F63B78) over the low BITS bits of VAL"
  (declare (type u64 crc val bits))
  (let ((c (wrap 32 crc)) (v val))
    (declare (type u64 c v))
    (dotimes (k bits)
      (let ((b (logand (logxor c v) 1)))
        (declare (type u64 b))
        (setq c (logxor (ash c -1) (if (= b 1) #x82F63B78 0))
              v (ash v -1))))
    (wrap 32 c)))
