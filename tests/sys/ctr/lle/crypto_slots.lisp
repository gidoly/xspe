;;;; crypto_slots.lisp - Unit tests for 3DS LLE RSA 4-keyslot bank/locks, AES 16-word FIFO/DSi keygen, and SHA save/restore.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*)
         (type (simple-array u32 (12)) *aes-ct*)
         (type (simple-array u32 (8)) *sha-exp* *sha-save*))

(defparameter *fail* 0)
(defparameter *aes-ct*   (make-array 12 :element-type 'u32 :initial-element 0))
(defparameter *sha-exp*  (make-array 8  :element-type 'u32 :initial-element 0))
(defparameter *sha-save* (make-array 8  :element-type 'u32 :initial-element 0))

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun test-rsa-slots ()
  ;; Slot 0: modulus = 97, exponent = 5 via real 3DS RSA_EXPFIFO (#x1000B200)
  (lle-write32 1 #x1000B000 #x00000000) ; select slot 0
  (dotimes (i 64)
    (lle-write32 1 (+ #x1000B400 (* i 4)) 0)
    (lle-write32 1 (+ #x1000B800 (* i 4)) 0))
  (lle-write32 1 #x1000B4FC 97)
  (lle-write32 1 #x1000B200 5)
  (check-eq 1 (lle-read32 1 #x1000B100) #x00000001) ; KEY_SET = 1
  (check-eq 2 (lle-read32 1 #x1000B104) 1)          ; SLOTSIZE = 1
  (check-eq 3 (lle-read32 1 #x1000B4FC) 97)

  ;; Lock slot 0 with WRITE_PROTECT (bit 1) + KEY_LOCK (bit 31)
  (lle-write32 1 #x1000B100 #x80000002)
  (check-eq 4 (lle-read32 1 #x1000B100) #x80000003) ; KEY_SET preserved + WP + KEY_LOCK

  ;; Overwrite attempts on locked slot 0 must be ignored; lock cannot be cleared
  (lle-write32 1 #x1000B4FC 55)
  (lle-write32 1 #x1000B200 7)
  (lle-write32 1 #x1000B104 9)
  (lle-write32 1 #x1000B100 0)
  (check-eq 5 (lle-read32 1 #x1000B4FC) 97)
  (check-eq 6 (lle-read32 1 #x1000B104) 1)
  (check-eq 7 (lle-read32 1 #x1000B100) #x80000003)

  ;; Slot 1: modulus = 101, 2-word exponent [0, 3] via #x1000B200
  (lle-write32 1 #x1000B000 #x00000010) ; select slot 1 (bits 5:4 = 1)
  (dotimes (i 64)
    (lle-write32 1 (+ #x1000B400 (* i 4)) 0))
  (lle-write32 1 #x1000B4FC 101)
  (lle-write32 1 #x1000B200 0)
  (lle-write32 1 #x1000B200 3)
  (check-eq 8  (lle-read32 1 #x1000B110) #x00000001) ; slot 1 KEY_SET = 1
  (check-eq 9  (lle-read32 1 #x1000B114) 2)          ; slot 1 SLOTSIZE = 2
  (check-eq 10 (lle-read32 1 #x1000B4FC) 101)
  ;; Run slot 1: 4^3 mod 101 = 64
  (lle-write32 1 #x1000B8FC 4)
  (lle-write32 1 #x1000B000 #x00000011) ; slot 1 + START
  (check-eq 11 (lle-read32 1 #x1000B8FC) 64)

  ;; Switch back to locked slot 0 and run 2 modexp invocations without rewriting EXPFIFO
  (lle-write32 1 #x1000B000 #x00000000) ; select slot 0
  (check-eq 12 (lle-read32 1 #x1000B4FC) 97)
  ;; Run 1: 2^5 mod 97 = 32
  (lle-write32 1 #x1000B8FC 2)
  (lle-write32 1 #x1000B000 #x00000001)
  (check-eq 13 (lle-read32 1 #x1000B8FC) 32)
  ;; Run 2: 3^5 mod 97 = 243 mod 97 = 49
  (lle-write32 1 #x1000B8FC 3)
  (lle-write32 1 #x1000B000 #x00000001)
  (check-eq 14 (lle-read32 1 #x1000B8FC) 49)
  (check-eq 15 (lle-read32 1 #x1000B104) 1)

  ;; Unlocked slot 1: clearing KEY_SET resets SLOTSIZE to 0
  (lle-write32 1 #x1000B110 0)
  (check-eq 16 (lle-read32 1 #x1000B110) 0)
  (check-eq 17 (lle-read32 1 #x1000B114) 0)
  nil)

(defun test-aes-dsi-and-fifo ()
  ;; DSi key scrambler vector:
  ;;   KeyX      = 112233445566778899AABBCCDDEEFF01
  ;;   KeyY      = F0E1D2C3B4A5968778695A4B3C2D1E0F
  ;;   KeyNormal = 738DA030AFC39BF04C7E1F870B73582C
  ;; Direct DSi KeyX/KeyY for slot 0 (#x50/#x60)
  (lle-write32 1 #x10009050 #x11223344)
  (lle-write32 1 #x10009054 #x55667788)
  (lle-write32 1 #x10009058 #x99AABBCC)
  (lle-write32 1 #x1000905C #xDDEEFF01)
  (lle-write32 1 #x10009060 #xF0E1D2C3)
  (lle-write32 1 #x10009064 #xB4A59687)
  (lle-write32 1 #x10009068 #x78695A4B)
  (lle-write32 1 #x1000906C #x3C2D1E0F) ; word 3 triggers DSi scramble for slot 0

  ;; Precomputed KeyNormal directly into slot 1 (#x70)
  (lle-write32 1 #x10009070 #x738DA030)
  (lle-write32 1 #x10009074 #xAFC39BF0)
  (lle-write32 1 #x10009078 #x4C7E1F87)
  (lle-write32 1 #x1000907C #x0B73582C)

  ;; FORCE_DSI_KEYGEN (AES_KEYCNT bit 7) via KEYXFIFO/KEYYFIFO into slot 2
  (lle-write8  1 #x10009011 #x82) ; bit 7 = FORCE_DSI_KEYGEN, slot 2
  (lle-write32 1 #x10009104 #x11223344)
  (lle-write32 1 #x10009104 #x55667788)
  (lle-write32 1 #x10009104 #x99AABBCC)
  (lle-write32 1 #x10009104 #xDDEEFF01)
  (lle-write32 1 #x10009108 #xF0E1D2C3)
  (lle-write32 1 #x10009108 #xB4A59687)
  (lle-write32 1 #x10009108 #x78695A4B)
  (lle-write32 1 #x10009108 #x3C2D1E0F)

  ;; Encrypt one block with slot 0 (direct DSi)
  (lle-write8  1 #x10009010 #x00)
  (lle-write32 1 #x10009000 #x38000000) ; ECB encrypt
  (lle-write32 1 #x10009008 #x01020304)
  (lle-write32 1 #x10009008 #x05060708)
  (lle-write32 1 #x10009008 #x090A0B0C)
  (lle-write32 1 #x10009008 #x0D0E0F10)
  (let ((c0 (lle-read32 1 #x1000900C))
        (c1 (lle-read32 1 #x1000900C))
        (c2 (lle-read32 1 #x1000900C))
        (c3 (lle-read32 1 #x1000900C)))
    (declare (type u32 c0 c1 c2 c3))
    ;; Compare with slot 1 (precomputed KeyNormal at #x70)
    (lle-write8  1 #x10009010 #x01)
    (lle-write32 1 #x10009000 #x38000000)
    (lle-write32 1 #x10009008 #x01020304)
    (lle-write32 1 #x10009008 #x05060708)
    (lle-write32 1 #x10009008 #x090A0B0C)
    (lle-write32 1 #x10009008 #x0D0E0F10)
    (check-eq 20 (lle-read32 1 #x1000900C) c0)
    (check-eq 21 (lle-read32 1 #x1000900C) c1)
    (check-eq 22 (lle-read32 1 #x1000900C) c2)
    (check-eq 23 (lle-read32 1 #x1000900C) c3)

    ;; Compare with slot 2 (FORCE_DSI_KEYGEN via KEYYFIFO + KEY_UPDATE bit 26)
    (lle-write8  1 #x10009010 #x02)
    (lle-write32 1 #x10009000 #x3C000000) ; ECB encrypt + KEY_UPDATE (bit 26)
    (check-eq 24 (logand (lle-read32 1 #x10009000) #x04000000) 0) ; KEY_UPDATE self-cleared
    (lle-write32 1 #x10009008 #x01020304)
    (lle-write32 1 #x10009008 #x05060708)
    (lle-write32 1 #x10009008 #x090A0B0C)
    (lle-write32 1 #x10009008 #x0D0E0F10)
    (check-eq 25 (lle-read32 1 #x1000900C) c0)
    (check-eq 26 (lle-read32 1 #x1000900C) c1)
    (check-eq 27 (lle-read32 1 #x1000900C) c2)
    (check-eq 28 (lle-read32 1 #x1000900C) c3))

  ;; 3-block (12-word) read FIFO queuing & drain
  (lle-write8  1 #x10009010 #x00)
  (lle-write32 1 #x10009000 #x38000000) ; ECB encrypt
  (lle-write32 1 #x10009008 #x11111111)
  (lle-write32 1 #x10009008 #x22222222)
  (lle-write32 1 #x10009008 #x33333333)
  (lle-write32 1 #x10009008 #x44444444)
  (check-eq 30 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 4)
  (lle-write32 1 #x10009008 #x55555555)
  (lle-write32 1 #x10009008 #x66666666)
  (lle-write32 1 #x10009008 #x77777777)
  (lle-write32 1 #x10009008 #x88888888)
  (check-eq 31 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 8)
  (lle-write32 1 #x10009008 #x99999999)
  (lle-write32 1 #x10009008 #xAAAAAAAA)
  (lle-write32 1 #x10009008 #xBBBBBBBB)
  (lle-write32 1 #x10009008 #xCCCCCCCC)
  (check-eq 32 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 12)
  (dotimes (i 12)
    (setf (aref *aes-ct* i) (lle-read32 1 #x1000900C)))
  (check-eq 33 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 0)

  ;; Decrypt all 3 queued blocks back in one batch and verify roundtrip
  (lle-write32 1 #x10009000 #x30000000) ; mode 6 = ECB decrypt
  (dotimes (i 12)
    (lle-write32 1 #x10009008 (aref *aes-ct* i)))
  (check-eq 34 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 12)
  (check-eq 35 (lle-read32 1 #x1000900C) #x11111111)
  (check-eq 36 (lle-read32 1 #x1000900C) #x22222222)
  (check-eq 37 (lle-read32 1 #x1000900C) #x33333333)
  (check-eq 38 (lle-read32 1 #x1000900C) #x44444444)
  (check-eq 39 (lle-read32 1 #x1000900C) #x55555555)
  (check-eq 40 (lle-read32 1 #x1000900C) #x66666666)
  (check-eq 41 (lle-read32 1 #x1000900C) #x77777777)
  (check-eq 42 (lle-read32 1 #x1000900C) #x88888888)
  (check-eq 43 (lle-read32 1 #x1000900C) #x99999999)
  (check-eq 44 (lle-read32 1 #x1000900C) #xAAAAAAAA)
  (check-eq 45 (lle-read32 1 #x1000900C) #xBBBBBBBB)
  (check-eq 46 (lle-read32 1 #x1000900C) #xCCCCCCCC)
  (check-eq 47 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 0)

  ;; FLUSH_READ (bit 10) | FLUSH_WRITE (bit 11) clears both FIFO counts to 0
  (lle-write32 1 #x10009000 #x38000000)
  (dotimes (i 4) (lle-write32 1 #x10009008 #x12345678)) ; 4 words in read FIFO
  (lle-write32 1 #x10009008 #xDEADBEEF)                 ; 2 partial words in write FIFO
  (lle-write32 1 #x10009008 #xCAFEBABE)
  (check-eq 48 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 4)
  (check-eq 49 (ldb (byte 5 0) (lle-read32 1 #x10009000)) 2)
  (lle-write32 1 #x10009000 #x38000C00) ; FLUSH_READ | FLUSH_WRITE
  (check-eq 50 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 0)
  (check-eq 51 (ldb (byte 5 0) (lle-read32 1 #x10009000)) 0)
  (check-eq 52 (logand (lle-read32 1 #x10009000) #x00000C00) 0)
  nil)

(defun test-sha-save-restore ()
  ;; 1. One-shot 67-byte SHA-256 on SHA0 (#x10101000, ARM11)
  (lle-write32 0 #x10101000 #x00000009) ; init + SHA-256 + BE out
  (dotimes (i 67)
    (lle-write8 0 #x10101080 (logand (+ (* i 7) 3) #xFF)))
  (lle-write32 0 #x10101000 #x0000000A) ; final + SHA-256 + BE out
  (dotimes (i 8)
    (setf (aref *sha-exp* i) (lle-read32 0 (+ #x10101040 (* i 4)))))

  ;; 2. Split 64-byte + save/clobber/restore + 3-byte finalize on SHA1 (#x1000A000, ARM9)
  (lle-write32 1 #x1000A000 #x00000009) ; init + SHA-256 + BE out
  (dotimes (i 64)
    (lle-write8 1 #x1000A080 (logand (+ (* i 7) 3) #xFF)))
  (let ((saved-blkcnt (lle-read32 1 #x1000A004)))
    (declare (type u32 saved-blkcnt))
    (check-eq 60 saved-blkcnt 1)
    (dotimes (i 8)
      (setf (aref *sha-save* i) (lle-read32 1 (+ #x1000A040 (* i 4)))))

    ;; Clobber SHA1 engine with an unrelated hash
    (lle-write32 1 #x1000A000 #x00000009)
    (dotimes (i 10)
      (lle-write8 1 #x1000A080 #xAA))
    (lle-write32 1 #x1000A000 #x0000000A)

    ;; Restore SHA1 context (SHA_CNT without init, SHA_HASH[0..7], SHA_BLKCNT)
    (lle-write32 1 #x1000A000 #x00000008) ; SHA-256 + BE out, no init/final
    (dotimes (i 8)
      (lle-write32 1 (+ #x1000A040 (* i 4)) (aref *sha-save* i)))
    (lle-write32 1 #x1000A004 saved-blkcnt)

    ;; Feed final 3 bytes (indices 64..66) and finalize
    (dotimes (j 3)
      (let ((i (+ 64 j)))
        (declare (type u32 i))
        (lle-write8 1 #x1000A080 (logand (+ (* i 7) 3) #xFF))))
    (lle-write32 1 #x1000A000 #x0000000A)

    ;; Compare all 8 hash words bit-for-bit against one-shot SHA0 digest
    (dotimes (i 8)
      (check-eq (+ 70 i)
                (lle-read32 1 (+ #x1000A040 (* i 4)))
                (aref *sha-exp* i))))
  nil)

(defun run-crypto-slots-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-rsa-slots)
  (test-aes-dsi-and-fifo)
  (test-sha-save-restore)
  (say 0 "ctr_lle_crypto_slots: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-crypto-slots-tests) 0)
  (error "ctr_lle_crypto_slots failed"))
