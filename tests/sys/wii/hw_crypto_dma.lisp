;;;; hw_crypto_dma.lisp - Wii LLE Slice 26 tests: Hollywood AES/SHA DMA MMIO and IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w8 (pa v) (gc-write8 pa v))
(defun r8 (pa) (gc-read8 pa))

(gc-reset)
(dol-boot)

;; 1. AES KEY/IV 4-word shift-in FIFO: writing 5 words keeps the 4 most recent words
(let ((src #x10002000)
      (ct1 #x10002100)
      (ct2 #x10002200)
      (match 1))
  (dotimes (i 16)
    (w8 (+ src i) (logand (+ #x10 i) #xFF))
    (w8 (+ ct1 i) 0)
    (w8 (+ ct2 i) 0))
  ;; Push 5 key words and 5 IV words (first word should shift out)
  (w32 #x0D02000C #xAAAAAAAA)
  (w32 #x0D02000C #x00112233)
  (w32 #x0D02000C #x44556677)
  (w32 #x0D02000C #x8899AABB)
  (w32 #x0D02000C #xCCDDEEFF)
  (w32 #x0D020010 #x55555555)
  (w32 #x0D020010 #x01020304)
  (w32 #x0D020010 #x05060708)
  (w32 #x0D020010 #x090A0B0C)
  (w32 #x0D020010 #x0D0E0F10)
  (w32 #x0D020004 src)
  (w32 #x0D020008 ct1)
  (w32 #x0D020000 #x90000000)             ; EXEC | ENABLE, 1 block, IRQ=0
  ;; Now push only the 4 expected key/IV words directly and encrypt again
  (w32 #x0D02000C #x00112233)
  (w32 #x0D02000C #x44556677)
  (w32 #x0D02000C #x8899AABB)
  (w32 #x0D02000C #xCCDDEEFF)
  (w32 #x0D020010 #x01020304)
  (w32 #x0D020010 #x05060708)
  (w32 #x0D020010 #x090A0B0C)
  (w32 #x0D020010 #x0D0E0F10)
  (w32 #x0D020004 src)
  (w32 #x0D020008 ct2)
  (w32 #x0D020000 #x90000000)
  (dotimes (i 16)
    (when (/= (r8 (+ ct1 i)) (r8 (+ ct2 i))) (setq match 0)))
  (format t "aes-fifo: match ~D src ~8,'0X dst ~8,'0X ctrl ~8,'0X~%"
          match (r32 #x0D020004) (r32 #x0D020008) (r32 #x0D020000)))

;; 2. AES IRQ gating (EXEC=0 doesn't raise IRQ; EXEC=1|IRQ=1 raises +hw-irq-aes+) + W1C
(w32 #x0C003000 #xFFFFFFFF)
(w32 #x0D000034 +hw-irq-aes+)
(w32 #x0D020000 #x40000000)               ; IRQ=1, EXEC=0 -> no IRQ
(let ((f0 (r32 #x0D000030))
      (p0 (r32 #x0C003000)))
  (w32 #x0D020000 #xC0000000)             ; EXEC=1, IRQ=1, ENABLE=0 -> IRQ only
  (let ((c1 (r32 #x0D020000))
        (f1 (r32 #x0D000030))
        (p1 (r32 #x0C003000)))
    (w32 #x0D000030 +hw-irq-aes+)
    (w32 #x0C003000 #xFFFFFFFF)
    (format t "aes-irq: pre ~X/~X fire ~8,'0X/~X/~X post ~X/~X~%"
            f0 p0 c1 f1 p1 (r32 #x0D000030) (r32 #x0C003000))))

;; 3. AES CHAIN_IV=1: two 1-block chained encrypts match one 2-block encrypt
(let ((src #x10002300)
      (one #x10002400)
      (two #x10002500)
      (match 1))
  (dotimes (i 32)
    (w8 (+ src i) (logand (+ #x40 i) #xFF))
    (w8 (+ one i) 0)
    (w8 (+ two i) 0))
  (w32 #x0D020004 src)
  (w32 #x0D020008 one)
  (w32 #x0D020000 #x90000001)             ; 2 blocks, CHAIN_IV=0
  (w32 #x0D020004 src)
  (w32 #x0D020008 two)
  (w32 #x0D020000 #x90000000)             ; block 0, CHAIN_IV=0
  (w32 #x0D020004 (+ src 16))
  (w32 #x0D020008 (+ two 16))
  (w32 #x0D020000 #x94000000)             ; block 1, CHAIN_IV=1
  (dotimes (i 32)
    (when (/= (r8 (+ one i)) (r8 (+ two i))) (setq match 0)))
  (format t "aes-chain: match ~D~%" match))

;; 4. SHA MMIO (0D030000h/0D830000h): H0..H4/SRC RW, EXEC/IRQ gating, W1C
(w32 #x0C003000 #xFFFFFFFF)
(w32 #x0D000034 +hw-irq-sha+)
(w32 #x0D030004 #x10003100)
(w32 #x0D030008 #x67452301)
(w32 #x0D03000C #xEFCDAB89)
(w32 #x0D030010 #x98BADCFE)
(w32 #x0D030014 #x10325476)
(w32 #x0D030018 #xC3D2E1F0)
(w32 #x0D030000 #x40000000)               ; IRQ=1, EXEC=0 -> no IRQ
(let ((f0 (r32 #x0D000030))
      (p0 (r32 #x0C003000)))
  (w32 #x0D030000 #x80000000)             ; EXEC=1, IRQ=0 -> clears EXEC, no IRQ
  (let ((c1 (r32 #x0D030000))
        (f1 (r32 #x0D000030)))
    (w32 #x0D830000 #xC0000000)           ; EXEC=1, IRQ=1 via mirror -> raises +hw-irq-sha+
    (let ((c2 (r32 #x0D030000))
          (f2 (r32 #x0D000030))
          (p2 (r32 #x0C003000)))
      (w32 #x0D000030 +hw-irq-sha+)
      (w32 #x0C003000 #xFFFFFFFF)
      (format t "sha-irq: pre ~X/~X no-irq ~8,'0X/~X fire ~8,'0X/~X/~X post ~X/~X~%"
              f0 p0 c1 f1 c2 f2 p2 (r32 #x0D000030) (r32 #x0C003000)))))
(format t "sha-regs: src ~8,'0X h ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (r32 #x0D830004) (r32 #x0D030008) (r32 #x0D03000C)
        (r32 #x0D030010) (r32 #x0D030014) (r32 #x0D030018))
(format t "hw-crypto-dma-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
