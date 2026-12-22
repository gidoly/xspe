;;;; crypto_slots_sha1.lisp - Unit tests for 3DS LLE crypto Batch 2 hardening:
;;;;   - Isolated concurrent SHA0/SHA1 SHA-1 engines, mode 3 = SHA-1, 2-block padding BLKCNT, SHA_HASH restore
;;;;   - AES DSi/TWL key scrambler (slots 0..3 + KEYCNT bit 6), KEYCNT bit 7 FIFO flush,
;;;;     direct DSi keyslot windows (#x10009040..#x100090FF), 16-bit AES_MAC_BLKCNT/AES_BLKCNT
;;;;   - RSA 4-keyslot isolation (RSA_CNT[7:4]), standard RSA_EXPFIFO (#x1000B200),
;;;;     keyslot exponent reuse across modexp, and RSA_SLOTCNT KEY_SET/WRITE_PROTECT enforcement.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*)
         (type (simple-array u8 (56)) *sha-msg-56*))
(defparameter *fail* 0)
(defparameter *sha-msg-56* (make-array 56 :element-type 'u8 :initial-element 0))

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun sha-feed-56b (arm9-p fifo-addr)
  "Feed the 56-byte FIPS 180-4 2-block boundary message into FIFO-ADDR."
  (declare (type u8 arm9-p) (type u32 fifo-addr))
  ;; "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
  (setf (aref *sha-msg-56*  0) #x61 (aref *sha-msg-56*  1) #x62 (aref *sha-msg-56*  2) #x63 (aref *sha-msg-56*  3) #x64
        (aref *sha-msg-56*  4) #x62 (aref *sha-msg-56*  5) #x63 (aref *sha-msg-56*  6) #x64 (aref *sha-msg-56*  7) #x65
        (aref *sha-msg-56*  8) #x63 (aref *sha-msg-56*  9) #x64 (aref *sha-msg-56* 10) #x65 (aref *sha-msg-56* 11) #x66
        (aref *sha-msg-56* 12) #x64 (aref *sha-msg-56* 13) #x65 (aref *sha-msg-56* 14) #x66 (aref *sha-msg-56* 15) #x67
        (aref *sha-msg-56* 16) #x65 (aref *sha-msg-56* 17) #x66 (aref *sha-msg-56* 18) #x67 (aref *sha-msg-56* 19) #x68
        (aref *sha-msg-56* 20) #x66 (aref *sha-msg-56* 21) #x67 (aref *sha-msg-56* 22) #x68 (aref *sha-msg-56* 23) #x69
        (aref *sha-msg-56* 24) #x67 (aref *sha-msg-56* 25) #x68 (aref *sha-msg-56* 26) #x69 (aref *sha-msg-56* 27) #x6A
        (aref *sha-msg-56* 28) #x68 (aref *sha-msg-56* 29) #x69 (aref *sha-msg-56* 30) #x6A (aref *sha-msg-56* 31) #x6B
        (aref *sha-msg-56* 32) #x69 (aref *sha-msg-56* 33) #x6A (aref *sha-msg-56* 34) #x6B (aref *sha-msg-56* 35) #x6C
        (aref *sha-msg-56* 36) #x6A (aref *sha-msg-56* 37) #x6B (aref *sha-msg-56* 38) #x6C (aref *sha-msg-56* 39) #x6D
        (aref *sha-msg-56* 40) #x6B (aref *sha-msg-56* 41) #x6C (aref *sha-msg-56* 42) #x6D (aref *sha-msg-56* 43) #x6E
        (aref *sha-msg-56* 44) #x6C (aref *sha-msg-56* 45) #x6D (aref *sha-msg-56* 46) #x6E (aref *sha-msg-56* 47) #x6F
        (aref *sha-msg-56* 48) #x6D (aref *sha-msg-56* 49) #x6E (aref *sha-msg-56* 50) #x6F (aref *sha-msg-56* 51) #x70
        (aref *sha-msg-56* 52) #x6E (aref *sha-msg-56* 53) #x6F (aref *sha-msg-56* 54) #x70 (aref *sha-msg-56* 55) #x71)
  (dotimes (i 56)
    (lle-write8 arm9-p fifo-addr (aref *sha-msg-56* i)))
  nil)

(defun test-sha-concurrent-sha1-and-padding ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; 1. Interleaved concurrent SHA-1 on ARM11 SHA0 (mode 2) and ARM9 SHA1 (mode 3)
    (lle-write32 0 #x10101000 #x00000029) ; SHA0: init | mode 2 (SHA-1) | BE out
    (lle-write32 1 #x1000A000 #x00000039) ; SHA1: init | mode 3 (SHA-1) | BE out
    ;; Interleave "hello" into SHA0 and "world" into SHA1
    (lle-write8 0 #x10101080 #x68) ; 'h'
    (lle-write8 1 #x1000A080 #x77) ; 'w'
    (lle-write8 0 #x10101080 #x65) ; 'e'
    (lle-write8 1 #x1000A080 #x6F) ; 'o'
    (lle-write8 0 #x10101080 #x6C) ; 'l'
    (lle-write8 1 #x1000A080 #x72) ; 'r'
    (lle-write8 0 #x10101080 #x6C) ; 'l'
    (lle-write8 1 #x1000A080 #x6C) ; 'l'
    (lle-write8 0 #x10101080 #x6F) ; 'o'
    (lle-write8 1 #x1000A080 #x64) ; 'd'
    (lle-write32 0 #x10101000 #x0000002A) ; SHA0 finalize
    (lle-write32 1 #x1000A000 #x0000003A) ; SHA1 finalize
    ;; SHA-1("hello") = AAF4C61D DCC5E8A2 DABEDE0F 3B482CD9 AEA9434D
    (check-eq 1 (lle-read32 0 #x10101040) #xAAF4C61D)
    (check-eq 2 (lle-read32 0 #x10101044) #xDCC5E8A2)
    (check-eq 3 (lle-read32 0 #x10101048) #xDABEDE0F)
    (check-eq 4 (lle-read32 0 #x1010104C) #x3B482CD9)
    (check-eq 5 (lle-read32 0 #x10101050) #xAEA9434D)
    ;; SHA-1("world") = 7C211433 F0207159 7741E6FF 5A8EA347 89ABBF43
    (check-eq 6 (lle-read32 1 #x1000A040) #x7C211433)
    (check-eq 7 (lle-read32 1 #x1000A044) #xF0207159)
    (check-eq 8 (lle-read32 1 #x1000A048) #x7741E6FF)
    (check-eq 9 (lle-read32 1 #x1000A04C) #x5A8EA347)
    (check-eq 10 (lle-read32 1 #x1000A050) #x89ABBF43)

    ;; 2. 56-byte 2-block padding boundary: SHA-256 on SHA1 engine and SHA-1 on SHA0 engine
    (lle-write32 1 #x1000A000 #x00000009) ; SHA-256 + BE out
    (sha-feed-56b 1 #x1000A080)
    (lle-write32 1 #x1000A000 #x0000000A) ; finalize
    (check-eq 11 (lle-read32 1 #x1000A004) 2) ; 2 blocks compressed
    (check-eq 12 (lle-read32 1 #x1000A040) #x248D6A61)
    (check-eq 13 (lle-read32 1 #x1000A044) #xD20638B8)
    (check-eq 14 (lle-read32 1 #x1000A048) #xE5C02693)
    (check-eq 15 (lle-read32 1 #x1000A04C) #x0C3E6039)
    (check-eq 16 (lle-read32 1 #x1000A050) #xA33CE459)
    (check-eq 17 (lle-read32 1 #x1000A054) #x64FF2167)
    (check-eq 18 (lle-read32 1 #x1000A058) #xF6ECEDD4)
    (check-eq 19 (lle-read32 1 #x1000A05C) #x19DB06C1)

    (lle-write32 0 #x10101000 #x00000029) ; SHA-1 + BE out
    (sha-feed-56b 0 #x10101080)
    (lle-write32 0 #x10101000 #x0000002A) ; finalize
    (check-eq 20 (lle-read32 0 #x10101004) 2) ; 2 blocks compressed
    (check-eq 21 (lle-read32 0 #x10101040) #x84983E44)
    (check-eq 22 (lle-read32 0 #x10101044) #x1C3BD26E)
    (check-eq 23 (lle-read32 0 #x10101048) #xBAAE4AA1)
    (check-eq 24 (lle-read32 0 #x1010104C) #xF95129E5)
    (check-eq 25 (lle-read32 0 #x10101050) #xE54670F1)

    ;; 3. SHA_HASH context write/readback (BE and LE modes)
    (lle-write32 1 #x1000A000 #x00000008) ; BE out
    (lle-write32 1 #x1000A040 #x12345678)
    (check-eq 26 (lle-read32 1 #x1000A040) #x12345678)
    (lle-write32 1 #x1000A000 #x00000000) ; LE out -> byte-swapped view
    (check-eq 27 (lle-read32 1 #x1000A040) #x78563412)
    (lle-write32 1 #x1000A044 #xAABBCCDD) ; write LE
    (lle-write32 1 #x1000A000 #x00000008) ; read BE
    (check-eq 28 (lle-read32 1 #x1000A044) #xDDCCBBAA)
    (check-eq 29 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun test-aes-twl-scrambler-and-slots ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; 1. Direct DSi/TWL keyslot window (slot 2 at #x100090A0):
    ;;    KeyX = 0123456789ABCDEF0011223344556677
    ;;    KeyY = FEDCBA9876543210FFEEDDCCBBAA9988
    ;;    TWL KeyNormal = 640960A9A03D7C693CF9E3FFFBED38A5
    (lle-write32 1 #x100090B0 #x01234567) ; slot 2 KeyX
    (lle-write32 1 #x100090B4 #x89ABCDEF)
    (lle-write32 1 #x100090B8 #x00112233)
    (lle-write32 1 #x100090BC #x44556677)
    (lle-write32 1 #x100090C0 #xFEDCBA98) ; slot 2 KeyY (word 3 triggers TWL scramble)
    (lle-write32 1 #x100090C4 #x76543210)
    (lle-write32 1 #x100090C8 #xFFEEDDCC)
    (lle-write32 1 #x100090CC #xBBAA9988)
    ;; Write expected TWL KeyNormal directly to slot 3 Normal window (#x100090D0..#xDC)
    (lle-write32 1 #x100090D0 #x640960A9)
    (lle-write32 1 #x100090D4 #xA03D7C69)
    (lle-write32 1 #x100090D8 #x3CF9E3FF)
    (lle-write32 1 #x100090DC #xFBED38A5)
    ;; Direct key windows are write-only (read returns 0)
    (check-eq 30 (lle-read32 1 #x100090D0) 0)
    ;; Encrypt identical block with slot 2 and slot 3 -> must match
    (lle-write8 1 #x10009010 2)
    (lle-write32 1 #x10009000 #x38000C00) ; ECB encrypt + flush
    (lle-write32 1 #x10009008 #x00112233)
    (lle-write32 1 #x10009008 #x44556677)
    (lle-write32 1 #x10009008 #x8899AABB)
    (lle-write32 1 #x10009008 #xCCDDEEFF)
    (let ((e0 (lle-read32 1 #x1000900C))
          (e1 (lle-read32 1 #x1000900C))
          (e2 (lle-read32 1 #x1000900C))
          (e3 (lle-read32 1 #x1000900C)))
      (declare (type u32 e0 e1 e2 e3))
      (lle-write8 1 #x10009010 3)
      (lle-write32 1 #x10009000 #x38000C00)
      (lle-write32 1 #x10009008 #x00112233)
      (lle-write32 1 #x10009008 #x44556677)
      (lle-write32 1 #x10009008 #x8899AABB)
      (lle-write32 1 #x10009008 #xCCDDEEFF)
      (check-eq 31 (lle-read32 1 #x1000900C) e0)
      (check-eq 32 (lle-read32 1 #x1000900C) e1)
      (check-eq 33 (lle-read32 1 #x1000900C) e2)
      (check-eq 34 (lle-read32 1 #x1000900C) e3)

      ;; 2. FORCE_DSI_KEYGEN (KEYCNT bit 6 = #x40) on 3DS slot #x25 via KEYXFIFO/KEYYFIFO
      (lle-write8 1 #x10009011 #x65) ; #x40 | #x25
      (lle-write32 1 #x10009104 #x01234567)
      (lle-write32 1 #x10009104 #x89ABCDEF)
      (lle-write32 1 #x10009104 #x00112233)
      (lle-write32 1 #x10009104 #x44556677)
      (lle-write32 1 #x10009108 #xFEDCBA98)
      (lle-write32 1 #x10009108 #x76543210)
      (lle-write32 1 #x10009108 #xFFEEDDCC)
      (lle-write32 1 #x10009108 #xBBAA9988)
      (lle-write8 1 #x10009010 #x25)
      (lle-write32 1 #x10009000 #x38000C00)
      (lle-write32 1 #x10009008 #x00112233)
      (lle-write32 1 #x10009008 #x44556677)
      (lle-write32 1 #x10009008 #x8899AABB)
      (lle-write32 1 #x10009008 #xCCDDEEFF)
      (check-eq 35 (lle-read32 1 #x1000900C) e0)
      (check-eq 36 (lle-read32 1 #x1000900C) e1)
      (check-eq 37 (lle-read32 1 #x1000900C) e2)
      (check-eq 38 (lle-read32 1 #x1000900C) e3)

      ;; 3. KEYCNT bit 7 (#x80) flushes partial KEYFIFO writes before loading slot #x26
      (lle-write8 1 #x10009011 #x26)
      (lle-write32 1 #x10009100 #xDEADBEEF)
      (lle-write32 1 #x10009100 #xCAFEBABE)
      (lle-write8 1 #x10009011 #xA6) ; #x80 (flush) | #x26
      (lle-write32 1 #x10009100 #x640960A9)
      (lle-write32 1 #x10009100 #xA03D7C69)
      (lle-write32 1 #x10009100 #x3CF9E3FF)
      (lle-write32 1 #x10009100 #xFBED38A5)
      (lle-write8 1 #x10009010 #x26)
      (lle-write32 1 #x10009000 #x38000C00)
      (lle-write32 1 #x10009008 #x00112233)
      (lle-write32 1 #x10009008 #x44556677)
      (lle-write32 1 #x10009008 #x8899AABB)
      (lle-write32 1 #x10009008 #xCCDDEEFF)
      (check-eq 39 (lle-read32 1 #x1000900C) e0)
      (check-eq 40 (lle-read32 1 #x1000900C) e1)
      (check-eq 41 (lle-read32 1 #x1000900C) e2)
      (check-eq 42 (lle-read32 1 #x1000900C) e3))

    ;; 4. 16-bit AES_MAC_BLKCNT (#x10009004) and AES_BLKCNT (#x10009006) independence
    (lle-write16 1 #x10009004 3)
    (lle-write16 1 #x10009006 5)
    (check-eq 43 (lle-read16 1 #x10009004) 3)
    (check-eq 44 (lle-read16 1 #x10009006) 5)
    ;; 32-bit read packs AES_BLKCNT (bits 31:16) | AES_MAC_BLKCNT (bits 15:0)
    (check-eq 45 (lle-read32 1 #x10009004) #x00050003)
    (check-eq 46 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun test-rsa-keyslots-and-write-protect ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; Load RSA slot 1 (MOD=3233, EXP=17 via standard RSA_EXPFIFO #x1000B200)
    (lle-write32 1 #x1000B000 #x00000010) ; select slot 1
    (lle-write32 1 #x1000B4FC 3233)
    (lle-write32 1 #x1000B200 17)
    (check-eq 50 (logand (lle-read32 1 #x1000B110) 1) 1) ; KEY_SET auto-latched

    ;; Load RSA slot 2 (MOD=3233, EXP=2753 via standard RSA_EXPFIFO #x1000B200)
    (lle-write32 1 #x1000B000 #x00000020) ; select slot 2
    (lle-write32 1 #x1000B4FC 3233)
    (lle-write32 1 #x1000B200 2753)
    (check-eq 51 (logand (lle-read32 1 #x1000B120) 1) 1)

    ;; Lock slot 1 with WRITE_PROTECT (bit 1) and verify writes are ignored
    (lle-write32 1 #x1000B110 #x00000003)
    (lle-write32 1 #x1000B000 #x00000010) ; select slot 1
    (lle-write32 1 #x1000B4FC 9999)      ; blocked by WRITE_PROTECT
    (lle-write32 1 #x1000B200 5)         ; blocked by WRITE_PROTECT
    (lle-write32 1 #x1000B110 #x00000000) ; sticky-1 WRITE_PROTECT blocks unlock
    (check-eq 52 (lle-read32 1 #x1000B4FC) 3233)
    (check-eq 53 (lle-read32 1 #x1000B110) 3)

    ;; Encrypt with slot 1: 65^17 mod 3233 = 2790
    (lle-write32 1 #x1000B8FC 65)
    (lle-write32 1 #x1000B000 #x00000011) ; slot 1 | START
    (check-eq 54 (lle-read32 1 #x1000B8FC) 2790)

    ;; Decrypt with slot 2 WITHOUT re-uploading EXPFIFO: 2790^2753 mod 3233 = 65
    (lle-write32 1 #x1000B000 #x00000021) ; slot 2 | START
    (check-eq 55 (lle-read32 1 #x1000B8FC) 65)

    ;; Reuse slot 1 a second time WITHOUT re-uploading EXPFIFO: 123^17 mod 3233 = 855
    (lle-write32 1 #x1000B8FC 123)
    (lle-write32 1 #x1000B000 #x00000011) ; slot 1 | START
    (check-eq 56 (lle-read32 1 #x1000B8FC) 855)
    (check-eq 57 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (setq *fail* 0)
  (test-sha-concurrent-sha1-and-padding)
  (test-aes-twl-scrambler-and-slots)
  (test-rsa-keyslots-and-write-protect)
  (say 0 "ctr_lle_crypto_slots_sha1: " (udec *fail*) " failures")
  (when (/= *fail* 0) (error "ctr_lle_crypto_slots_sha1 failed")))

(main)
