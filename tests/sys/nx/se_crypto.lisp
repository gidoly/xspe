;;;; se_crypto.lisp - tests of the T210 Security Engine (7001_2000h) on the NX SoC bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +se+ #x70012000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun se-key-w (slot word v)
  (w32 (+ +se+ #x31C) (logior (ash slot 4) word))
  (w32 (+ +se+ #x320) v))

(defun se-key-r (slot word)
  (w32 (+ +se+ #x31C) (logior (ash slot 4) word))
  (r32 (+ +se+ #x320)))

(defun se-ll (ll-pa buf-pa size)
  (dev-dma-write32 ll-pa 0)
  (dev-dma-write32 (+ ll-pa 4) buf-pa)
  (dev-dma-write32 (+ ll-pa 8) size))

(defun read-words (pa count)
  (loop for i below count collect (dev-dma-read32 (+ pa (* 4 i)))))

(defun write-words (pa words)
  (loop for w in words for i from 0 do (dev-dma-write32 (+ pa (* 4 i)) w)))

(defun se-run-rng (out-ll out-pa)
  (write-words out-pa '(0 0 0 0))
  (se-ll out-ll out-pa 16)
  (w32 (+ +se+ #x014) (ash 2 12)) ; ALG_RNG, dst=memory
  (w32 (+ +se+ #x304) 0)
  (w32 (+ +se+ #x318) 0)          ; 1 block (16 bytes)
  (w32 (+ +se+ #x024) out-ll)
  (w32 (+ +se+ #x008) 1)
  (read-words out-pa 4))

(defun test-aes-ecb ()
  (soc-reset)
  (let ((key '(#x03020100 #x07060504 #x0B0A0908 #x0F0E0D0C))
        (pt  '(#x33221100 #x77665544 #xBBAA9988 #xFFEEDDCC)))
    (loop for w in key for i from 0 do (se-key-w 0 i w))
    (write-words #x80100200 pt)
    ;; Encrypt
    (se-ll #x80100000 #x80100200 16)
    (se-ll #x80100100 #x80100300 16)
    (w32 (+ +se+ #x014) (ash 1 12)) ; enc-alg=AES, enc-mode=128, dst=memory
    (w32 (+ +se+ #x304) (ash 1 8))  ; slot=0, enc=1, ECB
    (w32 (+ +se+ #x318) 0)          ; 1 block
    (w32 (+ +se+ #x018) #x80100000)
    (w32 (+ +se+ #x024) #x80100100)
    (w32 (+ +se+ #x008) 1)
    (let ((ct (read-words #x80100300 4)))
      (check "SE AES-128 ECB encrypt differs from plaintext" (not (equal ct pt)) t)
      ;; Decrypt
      (se-ll #x80100000 #x80100300 16)
      (se-ll #x80100100 #x80100400 16)
      (w32 (+ +se+ #x014) (ash 1 8)) ; dec-alg=AES, dec-mode=128, dst=memory
      (w32 (+ +se+ #x304) 0)         ; slot=0, enc=0, ECB
      (w32 (+ +se+ #x318) 0)
      (w32 (+ +se+ #x018) #x80100000)
      (w32 (+ +se+ #x024) #x80100100)
      (w32 (+ +se+ #x008) 1)
      (check "SE AES-128 ECB decrypt matches plaintext" (read-words #x80100400 4) pt))))

(defun test-aes-cbc ()
  (soc-reset)
  (let ((key '(#x13121110 #x17161514 #x1B1A1918 #x1F1E1D1C))
        (iv  '(#x01020304 #x05060708 #x090A0B0C #x0D0E0F10))
        (pt  '(#x11111111 #x22222222 #x33333333 #x44444444
               #x55555555 #x66666666 #x77777777 #x88888888)))
    (loop for w in key for i from 0 do (se-key-w 1 i w))
    (loop for w in iv  for i from 0 do (se-key-w 1 (+ 8 i) w))
    (write-words #x80100200 pt)
    ;; Encrypt: slot=1, enc=1, orig IV (bit 7=0), vct=2 (last AES out), xor=2 (before core)
    (se-ll #x80100000 #x80100200 32)
    (se-ll #x80100100 #x80100300 32)
    (w32 (+ +se+ #x014) (ash 1 12))
    (w32 (+ +se+ #x304) (logior (ash 1 24) (ash 1 8) (ash 2 5) (ash 2 1)))
    (w32 (+ +se+ #x318) 1) ; 2 blocks
    (w32 (+ +se+ #x018) #x80100000)
    (w32 (+ +se+ #x024) #x80100100)
    (w32 (+ +se+ #x008) 1)
    (let ((ct (read-words #x80100300 8)))
      (check "SE AES-128 CBC encrypt differs from plaintext" (not (equal ct pt)) t)
      ;; Decrypt: slot=1, enc=0, orig IV (bit 7=0), vct=3 (last mem block), xor=3 (after core)
      (se-ll #x80100000 #x80100300 32)
      (se-ll #x80100100 #x80100400 32)
      (w32 (+ +se+ #x014) (ash 1 8))
      (w32 (+ +se+ #x304) (logior (ash 1 24) (ash 3 5) (ash 3 1)))
      (w32 (+ +se+ #x318) 1) ; 2 blocks
      (w32 (+ +se+ #x018) #x80100000)
      (w32 (+ +se+ #x024) #x80100100)
      (w32 (+ +se+ #x008) 1)
      (check "SE AES-128 CBC decrypt matches plaintext" (read-words #x80100400 8) pt))))

(defun se-ecb-encrypt-slot (slot in-pa out-pa)
  (se-ll #x80100000 in-pa 16)
  (se-ll #x80100100 out-pa 16)
  (w32 (+ +se+ #x014) (ash 1 12))
  (w32 (+ +se+ #x304) (logior (ash slot 24) (ash 1 8)))
  (w32 (+ +se+ #x318) 0)
  (w32 (+ +se+ #x018) #x80100000)
  (w32 (+ +se+ #x024) #x80100100)
  (w32 (+ +se+ #x008) 1)
  (read-words out-pa 4))

(defun test-keytable-access-sticky ()
  (soc-reset)
  (let ((acc-reg (+ +se+ #x284 (* 4 2))))
    (check "KEYTABLE_ACCESS[2] resets to #x7F" (r32 acc-reg) #x7F)
    (se-key-w 2 0 #xA5A55A5A)
    (check "slot 2 key word 0 readable while KEYREAD set" (se-key-r 2 0) #xA5A55A5A)
    (write-words #x80100200 '(0 0 0 0))
    (let ((ct-before (se-ecb-encrypt-slot 2 #x80100200 #x80100300)))
      ;; Clear KEYREAD (bit 0) and KEYUPDATE (bit 1)
      (w32 acc-reg #x7C)
      (check "KEYTABLE_ACCESS[2] cleared bits 0..1" (r32 acc-reg) #x7C)
      (check "slot 2 key word 0 reads 0 after KEYREAD cleared" (se-key-r 2 0) 0)
      ;; Write must be ignored while KEYUPDATE is cleared
      (se-key-w 2 0 #xDEADBEEF)
      (check "slot 2 key write ignored while KEYUPDATE cleared"
             (se-ecb-encrypt-slot 2 #x80100200 #x80100400) ct-before)
      ;; Attempt to re-set sticky bits 0..1 must stay cleared
      (w32 acc-reg #x7F)
      (check "KEYTABLE_ACCESS[2] bits 0..1 remain sticky cleared" (r32 acc-reg) #x7C)
      (check "slot 2 key word 0 still reads 0 after sticky re-set attempt" (se-key-r 2 0) 0))))

(defun test-sha256 ()
  (soc-reset)
  (se-ll #x80100000 #x80100200 3)
  (dev-dma-write32 #x80100200 #x00636261) ; "abc"
  (w32 (+ +se+ #x014) (logior (ash 5 24) (ash 3 12) (ash 1 2))) ; SHA-256, ALG_SHA, dst=HASH_REG
  (w32 (+ +se+ #x200) 1)                                        ; INIT_HASH
  (w32 (+ +se+ #x204) 24) (w32 (+ +se+ #x208) 0)
  (w32 (+ +se+ #x20C) 0)  (w32 (+ +se+ #x210) 0)
  (w32 (+ +se+ #x214) 24) (w32 (+ +se+ #x218) 0)
  (w32 (+ +se+ #x21C) 0)  (w32 (+ +se+ #x220) 0)
  (w32 (+ +se+ #x018) #x80100000)
  (w32 (+ +se+ #x008) 1)
  (check "SE SHA-256(\"abc\") matches FIPS 180-4"
         (loop for i below 8 collect (r32 (+ +se+ #x030 (* 4 i))))
         '(#xBA7816BF #x8F01CFEA #x414140DE #x5DAE2223
           #xB00361A3 #x96177A9C #xB410FF61 #xF20015AD)))

(defun test-rng-deterministic ()
  (soc-reset)
  (let ((r1 (se-run-rng #x80100100 #x80100500)))
    (check "SE RNG produces non-zero output" (not (equal r1 '(0 0 0 0))) t)
    (soc-reset)
    (let ((r2 (se-run-rng #x80100100 #x80100500)))
      (check "SE RNG output is deterministic after reset" r2 r1))))

(defun test-se-irq-gic ()
  (soc-reset)
  (w32 (+ +se+ #x00C) #x10) ; INT_ENABLE bit 4 (OP_DONE)
  (se-run-rng #x80100100 #x80100500)
  (soc-irqs)
  (check "SE OP_DONE sets INT_STATUS bit 4 and GIC SPI 58 (IRQ 90)"
         (list (ldb (byte 1 4) (r32 (+ +se+ #x010)))
               (ldb (byte 1 26) (r32 #x50041208)))
         '(1 1))
  (w32 (+ +se+ #x010) #x1A) ; W1C IN_DONE, OUT_DONE, OP_DONE
  (soc-irqs)
  (check "SE W1C clears INT_STATUS bit 4 and deasserts GIC SPI 58 (IRQ 90)"
         (list (ldb (byte 1 4) (r32 (+ +se+ #x010)))
               (ldb (byte 1 26) (r32 #x50041208)))
         '(0 0))
  (check "SE crypto tests unmapped count is 0" *soc-unmapped* 0))

(test-aes-ecb)
(test-aes-cbc)
(test-keytable-access-sticky)
(test-sha256)
(test-rng-deterministic)
(test-se-irq-gic)
(format t "nx_se_crypto: all passed~%")
