;;;; crypto_hw.lisp - Unit tests for 3DS LLE CFG9/PRNG fixes, AES KeyScrambler/CTR/CBC, SHA-256/224/1, and RSA modexp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun test-cfg9-and-prng ()
  ;; CFG9_BOOTENV (#x10010000), CFG9_UNITINFO (#x10010010), PRNG (#x10011000..#x1001100C)
  ;; are accessible on ARM9 (arm9-p = 1) and return 0 on ARM11 (arm9-p = 0).
  (check-eq 1 (lle-read32 1 #x10010000) 0)
  (lle-write32 1 #x10010000 1)
  (check-eq 2 (lle-read32 0 #x10010000) 0)
  (lle-write32 1 #x10010010 #x00000003)
  (check-eq 3 (lle-read32 1 #x10010010) #x00000003)
  (check-eq 4 (lle-read32 0 #x10010010) 0)
  (let ((r1 (lle-read32 1 #x10011000))
        (r2 (lle-read32 1 #x10011000)))
    (declare (type u32 r1 r2))
    (when (= r1 r2)
      (say 0 "FAIL #5: ARM9 PRNG returned constant")
      (setq *fail* (+ *fail* 1))))
  (check-eq 6 (lle-read32 0 #x10011000) 0)
  ;; CFG9_SYSPROT9 (#x10000000) and CFG9_SYSPROT11 (#x10000001) are write-once (sticky-1 latch).
  (lle-write8 1 #x10000000 #x01)
  (check-eq 7 (lle-read8 1 #x10000000) #x01)
  (lle-write8 1 #x10000000 #x00)
  (check-eq 8 (lle-read8 1 #x10000000) #x01)
  (lle-write8 1 #x10000000 #x02)
  (check-eq 9 (lle-read8 1 #x10000000) #x03)
  (lle-write8 1 #x10000001 #x05)
  (lle-write8 1 #x10000001 #x00)
  (check-eq 10 (lle-read8 1 #x10000001) #x05)
  nil)

(defun test-aes-hw ()
  ;; 1. 3DS Hardware KeyScrambler:
  ;;    KeyX = 0123456789ABCDEF0011223344556677
  ;;    KeyY = FEDCBA9876543210FFEEDDCCBBAA9988
  ;;    KeyNormal = 6F0428BB6F0D25CC588B7C84DA80F7F3
  (lle-write8 1 #x10009011 #x2C) ; AES_KEYCNT = slot 0x2C
  (lle-write32 1 #x10009104 #x01234567)
  (lle-write32 1 #x10009104 #x89ABCDEF)
  (lle-write32 1 #x10009104 #x00112233)
  (lle-write32 1 #x10009104 #x44556677)
  (lle-write32 1 #x10009108 #xFEDCBA98)
  (lle-write32 1 #x10009108 #x76543210)
  (lle-write32 1 #x10009108 #xFFEEDDCC)
  (lle-write32 1 #x10009108 #xBBAA9988)
  ;; Load expected KeyNormal directly into slot 0x2D and verify identical ECB ciphertext.
  (lle-write8 1 #x10009011 #x2D)
  (lle-write32 1 #x10009100 #x6F0428BB)
  (lle-write32 1 #x10009100 #x6F0D25CC)
  (lle-write32 1 #x10009100 #x588B7C84)
  (lle-write32 1 #x10009100 #xDA80F7F3)
  (lle-write8 1 #x10009010 #x2C)
  (lle-write32 1 #x10009000 #x38000000) ; ECB encrypt
  (lle-write32 1 #x10009008 #x00112233)
  (lle-write32 1 #x10009008 #x44556677)
  (lle-write32 1 #x10009008 #x8899AABB)
  (lle-write32 1 #x10009008 #xCCDDEEFF)
  (let ((a0 (lle-read32 1 #x1000900C))
        (a1 (lle-read32 1 #x1000900C))
        (a2 (lle-read32 1 #x1000900C))
        (a3 (lle-read32 1 #x1000900C)))
    (declare (type u32 a0 a1 a2 a3))
    (lle-write8 1 #x10009010 #x2D)
    (lle-write32 1 #x10009000 #x38000000)
    (lle-write32 1 #x10009008 #x00112233)
    (lle-write32 1 #x10009008 #x44556677)
    (lle-write32 1 #x10009008 #x8899AABB)
    (lle-write32 1 #x10009008 #xCCDDEEFF)
    (check-eq 20 (lle-read32 1 #x1000900C) a0)
    (check-eq 21 (lle-read32 1 #x1000900C) a1)
    (check-eq 22 (lle-read32 1 #x1000900C) a2)
    (check-eq 23 (lle-read32 1 #x1000900C) a3))

  ;; 2. Multi-block AES-CTR with 128-bit big-endian counter increment + BLKCNT + IRQ9 #15.
  (lle-write32 1 #x10001004 #xFFFFFFFF) ; clear pending IRQ9
  (lle-write32 1 #x10001000 (ash 1 15))  ; enable IRQ9 #15
  (lle-write8 1 #x10009010 #x2C)
  (lle-write32 1 #x10009020 #x00000000)
  (lle-write32 1 #x10009024 #x00000000)
  (lle-write32 1 #x10009028 #x00000000)
  (lle-write32 1 #x1000902C #xFFFFFFFF) ; will carry into word 2 on block 1!
  (lle-write32 1 #x10009004 (ash 2 16)) ; BLKCNT = 2 AES blocks (bits 16..31)
  (lle-write32 1 #x10009000 #x50000000) ; mode 2 (CTR) + IRQ enable (bit 30)
  ;; Block 0: all zeros; AES_BLKCNT is in bits 31:16 of #x10009004 (1 block left -> #x00010000)
  (dotimes (i 4) (lle-write32 1 #x10009008 0))
  (check-eq 24 (lle-read32 1 #x10009004) #x00010000)
  ;; Counter carried to [0, 0, 1, 0]
  (check-eq 25 (lle-read32 1 #x10009028) 1)
  (check-eq 26 (lle-read32 1 #x1000902C) 0)
  ;; Read FIFO count in AES_CNT bits [9:5] should be 4
  (check-eq 27 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 4)
  ;; IRQ9 #15 not yet raised before block 2 completes
  (check-eq 28 (logand (lle-read32 1 #x10001004) (ash 1 15)) 0)
  (let ((k00 (lle-read32 1 #x1000900C))
        (k01 (lle-read32 1 #x1000900C))
        (k02 (lle-read32 1 #x1000900C))
        (k03 (lle-read32 1 #x1000900C)))
    (declare (type u32 k00 k01 k02 k03))
    (check-eq 29 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 0)
    ;; Block 1: all zeros -> must produce different keystream than block 0
    (dotimes (i 4) (lle-write32 1 #x10009008 0))
    (check-eq 30 (lle-read32 1 #x10009004) 0)
    (check-eq 31 (lle-read32 1 #x1000902C) 1)
    ;; IRQ9 #15 raised!
    (check-eq 32 (if (/= (logand (lle-read32 1 #x10001004) (ash 1 15)) 0) 1 0) 1)
    (let ((k10 (lle-read32 1 #x1000900C))
          (k11 (lle-read32 1 #x1000900C))
          (k12 (lle-read32 1 #x1000900C))
          (k13 (lle-read32 1 #x1000900C)))
      (declare (type u32 k10 k11 k12 k13))
      (when (and (= k00 k10) (= k01 k11) (= k02 k12) (= k03 k13))
        (say 0 "FAIL #33: AES-CTR did not increment counter between blocks")
        (setq *fail* (+ *fail* 1)))))
  (lle-write32 1 #x10001004 (ash 1 15))

  ;; 3. Multi-block AES-CBC encrypt -> decrypt roundtrip with IV chaining
  (lle-write32 1 #x10009020 #x11112222)
  (lle-write32 1 #x10009024 #x33334444)
  (lle-write32 1 #x10009028 #x55556666)
  (lle-write32 1 #x1000902C #x77778888)
  (lle-write32 1 #x10009000 #x28000000) ; mode 5 = CBC encrypt
  ;; Block 0 plaintext
  (lle-write32 1 #x10009008 #xAAAAAAAA)
  (lle-write32 1 #x10009008 #xBBBBBBBB)
  (lle-write32 1 #x10009008 #xCCCCCCCC)
  (lle-write32 1 #x10009008 #xDDDDDDDD)
  (let ((c00 (lle-read32 1 #x1000900C))
        (c01 (lle-read32 1 #x1000900C))
        (c02 (lle-read32 1 #x1000900C))
        (c03 (lle-read32 1 #x1000900C)))
    (declare (type u32 c00 c01 c02 c03))
    ;; Block 1 same plaintext -> ciphertext must differ because IV chained!
    (lle-write32 1 #x10009008 #xAAAAAAAA)
    (lle-write32 1 #x10009008 #xBBBBBBBB)
    (lle-write32 1 #x10009008 #xCCCCCCCC)
    (lle-write32 1 #x10009008 #xDDDDDDDD)
    (let ((c10 (lle-read32 1 #x1000900C))
          (c11 (lle-read32 1 #x1000900C))
          (c12 (lle-read32 1 #x1000900C))
          (c13 (lle-read32 1 #x1000900C)))
      (declare (type u32 c10 c11 c12 c13))
      (when (and (= c00 c10) (= c01 c11) (= c02 c12) (= c03 c13))
        (say 0 "FAIL #34: AES-CBC did not chain IV")
        (setq *fail* (+ *fail* 1)))
      ;; Decrypt both blocks with same initial IV
      (lle-write32 1 #x10009020 #x11112222)
      (lle-write32 1 #x10009024 #x33334444)
      (lle-write32 1 #x10009028 #x55556666)
      (lle-write32 1 #x1000902C #x77778888)
      (lle-write32 1 #x10009000 #x20000000) ; mode 4 = CBC decrypt
      (lle-write32 1 #x10009008 c00)
      (lle-write32 1 #x10009008 c01)
      (lle-write32 1 #x10009008 c02)
      (lle-write32 1 #x10009008 c03)
      (check-eq 35 (lle-read32 1 #x1000900C) #xAAAAAAAA)
      (check-eq 36 (lle-read32 1 #x1000900C) #xBBBBBBBB)
      (check-eq 37 (lle-read32 1 #x1000900C) #xCCCCCCCC)
      (check-eq 38 (lle-read32 1 #x1000900C) #xDDDDDDDD)
      (lle-write32 1 #x10009008 c10)
      (lle-write32 1 #x10009008 c11)
      (lle-write32 1 #x10009008 c12)
      (lle-write32 1 #x10009008 c13)
      (check-eq 39 (lle-read32 1 #x1000900C) #xAAAAAAAA)
      (check-eq 40 (lle-read32 1 #x1000900C) #xBBBBBBBB)
      (check-eq 41 (lle-read32 1 #x1000900C) #xCCCCCCCC)
      (check-eq 42 (lle-read32 1 #x1000900C) #xDDDDDDDD)))
  nil)

(defun test-sha-hw ()
  ;; SHA-256("abc") via ARM9 SHA1 engine (#x1000A000), mode 0, BE out (bit 3)
  (lle-write32 1 #x1000A000 #x00000009) ; init + mode 0 (SHA-256) + BE out
  (lle-write8 1 #x1000A080 #x61) ; 'a'
  (lle-write8 1 #x1000A080 #x62) ; 'b'
  (lle-write8 1 #x1000A080 #x63) ; 'c'
  (lle-write32 1 #x1000A000 #x0000000A) ; final + mode 0 + BE out
  (check-eq 50 (lle-read32 1 #x1000A040) #xBA7816BF)
  (check-eq 51 (lle-read32 1 #x1000A044) #x8F01CFEA)
  (check-eq 52 (lle-read32 1 #x1000A048) #x414140DE)
  (check-eq 53 (lle-read32 1 #x1000A04C) #x5DAE2223)
  (check-eq 54 (lle-read32 1 #x1000A050) #xB00361A3)
  (check-eq 55 (lle-read32 1 #x1000A054) #x96177A9C)
  (check-eq 56 (lle-read32 1 #x1000A058) #xB410FF61)
  (check-eq 57 (lle-read32 1 #x1000A05C) #xF20015AD)

  ;; SHA-224("abc") via ARM11 SHA0 engine (#x10101000), mode 1, BE out
  (lle-write32 0 #x10101000 #x00000019) ; init + mode 1 (SHA-224) + BE out
  (lle-write8 0 #x10101080 #x61)
  (lle-write8 0 #x10101080 #x62)
  (lle-write8 0 #x10101080 #x63)
  (lle-write32 0 #x10101000 #x0000001A) ; final + mode 1 + BE out
  (check-eq 60 (lle-read32 0 #x10101040) #x23097D22)
  (check-eq 61 (lle-read32 0 #x10101044) #x3405D822)
  (check-eq 62 (lle-read32 0 #x10101048) #x8642A477)
  (check-eq 63 (lle-read32 0 #x1010104C) #xBDA255B3)
  (check-eq 64 (lle-read32 0 #x10101050) #x2AADBCE4)
  (check-eq 65 (lle-read32 0 #x10101054) #xBDA0B3F7)
  (check-eq 66 (lle-read32 0 #x10101058) #xE36C9DA7)

  ;; SHA-1("abc") via ARM9 SHA1 engine (#x1000A000), mode 2, BE out
  (lle-write32 1 #x1000A000 #x00000029) ; init + mode 2 (SHA-1) + BE out
  (lle-write8 1 #x1000A080 #x61)
  (lle-write8 1 #x1000A080 #x62)
  (lle-write8 1 #x1000A080 #x63)
  (lle-write32 1 #x1000A000 #x0000002A) ; final + mode 2 + BE out
  (check-eq 70 (lle-read32 1 #x1000A040) #xA9993E36)
  (check-eq 71 (lle-read32 1 #x1000A044) #x4706816A)
  (check-eq 72 (lle-read32 1 #x1000A048) #xBA3E2571)
  (check-eq 73 (lle-read32 1 #x1000A04C) #x7850C26C)
  (check-eq 74 (lle-read32 1 #x1000A050) #x9CD0D89D)
  nil)

(defun test-rsa-hw ()
  ;; Clear MOD and TXT, set 2048-bit modulus n = 2^2047 + 0x123456789ABCDEF1
  (dotimes (i 64)
    (lle-write32 1 (+ #x1000B400 (* i 4)) 0)
    (lle-write32 1 (+ #x1000B800 (* i 4)) 0))
  (lle-write32 1 #x1000B400 #x80000000) ; word 0
  (lle-write32 1 #x1000B4F8 #x12345678) ; word 62
  (lle-write32 1 #x1000B4FC #x9ABCDEF1) ; word 63
  ;; m = 2^1024 + 5 (so m^3 wraps modulo 2^2047 + ...)
  (lle-write32 1 (+ #x1000B800 (* 31 4)) #x00000001) ; bit 1024
  (lle-write32 1 #x1000B8FC #x00000005)
  ;; EXPFIFO: e = 3
  (lle-write32 1 #x1000B0F0 3)
  ;; Enable IRQ9 #22 and start RSA with IRQ enable (bit 1) + START (bit 0)
  (lle-write32 1 #x10001004 (ash 1 22))
  (lle-write32 1 #x10001000 (ash 1 22))
  (lle-write32 1 #x1000B000 #x00000003)
  ;; START bit cleared, IRQ9 #22 raised
  (check-eq 80 (logand (lle-read32 1 #x1000B000) 1) 0)
  (check-eq 81 (if (/= (logand (lle-read32 1 #x10001004) (ash 1 22)) 0) 1 0) 1)
  ;; Verify exact 2048-bit wrapped result (m^3 mod n)
  (check-eq 82 (lle-read32 1 #x1000B800) #x7FFFFFFF)
  (check-eq 83 (lle-read32 1 (+ #x1000B800 (* 30 4))) #xDB97530E)
  (check-eq 84 (lle-read32 1 (+ #x1000B800 (* 31 4))) #xCA864268)
  (check-eq 85 (lle-read32 1 (+ #x1000B800 (* 61 4))) #xFFFFFFFD)
  (check-eq 86 (lle-read32 1 (+ #x1000B800 (* 62 4))) #xF0123456)
  (check-eq 87 (lle-read32 1 (+ #x1000B800 (* 63 4))) #x789ABF30)
  (lle-write32 1 #x10001004 (ash 1 22))
  ;; Regression: AES_KEYCNT selects keyslot for KEYFIFO without altering AES_KEYSEL
  (lle-write8 1 #x10009010 #x2C)
  (lle-write8 1 #x10009011 #x2E)
  (lle-write32 1 #x10009100 #x00000000)
  (lle-write32 1 #x10009100 #x00000000)
  (lle-write32 1 #x10009100 #x00000000)
  (lle-write32 1 #x10009100 #x00000000)
  (check-eq 88 (lle-read8 1 #x10009010) #x2C)
  (check-eq 89 (lle-read8 1 #x10009011) #x2E)
  ;; Regression: RSA mod = 3 with large 2048-bit TXT terminates quickly via binary long division
  (dotimes (i 64)
    (lle-write32 1 (+ #x1000B400 (* i 4)) 0)
    (lle-write32 1 (+ #x1000B800 (* i 4)) #xFFFFFFFF))
  (lle-write32 1 #x1000B4FC 3) ; mod = 3
  (lle-write32 1 #x1000B0F0 1) ; exp = 1
  (lle-write32 1 #x1000B000 #x00000001) ; START
  ;; (2^2048 - 1) mod 3 = (4^1024 - 1) mod 3 = (1 - 1) mod 3 = 0
  (check-eq 90 (lle-read32 1 #x1000B8FC) 0)
  ;; Regression: RSA mod = 1 with large TXT yields 0 cleanly
  (dotimes (i 64)
    (lle-write32 1 (+ #x1000B800 (* i 4)) #xFFFFFFFF))
  (lle-write32 1 #x1000B4FC 1) ; mod = 1
  (lle-write32 1 #x1000B0F0 1) ; exp = 1
  (lle-write32 1 #x1000B000 #x00000001) ; START
  (check-eq 91 (lle-read32 1 #x1000B8FC) 0)
  nil)

(defun run-crypto-hw-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-cfg9-and-prng)
  (test-aes-hw)
  (test-sha-hw)
  (test-rsa-hw)
  (say 0 "ctr_lle_crypto: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-crypto-hw-tests) 0)
  (error "ctr_lle_crypto failed"))
