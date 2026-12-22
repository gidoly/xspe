;;;; starlet_lle_batch57.lisp - Wii LLE Batch 57: Starlet ARM926EJ-S ARM<->Thumb
;;;; BX interworking with Thumb IRQ entry/return (SUBS PC, LR, #4), Hollywood
;;;; AES-128-CBC & SHA-1 hardware DMA engines on Starlet SRAM (with IRQ latch &
;;;; IOS context preservation), and /dev/sha SHA_FINAL wrapping digest pointer guard.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Starlet ARM<->Thumb BX interworking + Thumb-mode IRQ entry/return (SUBS PC, LR, #4).
;; UNVERIFIED against live Starlet ARM926EJ-S pipeline/exception timing.
(gc-reset)
(starlet-reset)
;; Disable boot0 ROM and select low SRAM bank (SRNPROT bit 5 = 1) for FFFF0000h mirror.
(starlet-mmio-write32 #x0D80018C #x1000)
(starlet-mmio-write32 #x0D800060 #x20)
;; Vectors and ARM entry/exit stubs at FFFF0000h.
(starlet-phys-write32 #xFFFF0000 #xEA000006) ; B 0xFFFF0020
(starlet-phys-write32 #xFFFF0018 #xEA000018) ; IRQ vector: B 0xFFFF0080
(starlet-phys-write32 #xFFFF0020 #xE59F0010) ; LDR R0, [PC, #16] -> 0xFFFF0101 (Thumb)
(starlet-phys-write32 #xFFFF0024 #xE59F3010) ; LDR R3, [PC, #16] -> 0xFFFF0040 (ARM)
(starlet-phys-write32 #xFFFF0028 #xE12FFF10) ; BX R0
(starlet-phys-write32 #xFFFF0038 #xFFFF0101) ; Thumb target address
(starlet-phys-write32 #xFFFF003C #xFFFF0040) ; ARM return target address
(starlet-phys-write32 #xFFFF0040 #xEAFFFFFE) ; B .
;; IRQ handler at FFFF0080h: capture SPSR_irq, tag R6, W1C HW_ARMIRQFLAG.TIMER, return.
(starlet-phys-write32 #xFFFF0080 #xE14F5000) ; MRS R5, SPSR
(starlet-phys-write32 #xFFFF0084 #xE3A06077) ; MOV R6, #0x77
(starlet-phys-write32 #xFFFF0088 #xE5889000) ; STR R9, [R8] (W1C HW_ARMIRQFLAG bit 0)
(starlet-phys-write32 #xFFFF008C #xE25EF004) ; SUBS PC, LR, #4
;; Thumb sequence at FFFF0100h (packed LE halfwords):
;;   0x100: 2233  MOV R2, #0x33
;;   0x102: 3211  ADD R2, #0x11
;;   0x104: 0112  LSL R2, R2, #4   -> 0x440
;;   0x106: 4718  BX R3            -> ARM 0xFFFF0040
(starlet-phys-write32 #xFFFF0100 #x32112233)
(starlet-phys-write32 #xFFFF0104 #x47180112)
(setf (arm-cpsr *starlet*) #x5F ; System mode, I=0, F=1, T=0
      (arm-pc *starlet*) #xFFFF0000
      (arm-npc *starlet*) #xFFFF0004
      (aref (arm-r *starlet*) 8) #x0D800038
      (aref (arm-r *starlet*) 9) sys.gc::+hw-irq-timer+)
(starlet-step 4)
(let ((enter-pc (arm-pc *starlet*))
      (enter-t (if (/= (logand (arm-cpsr *starlet*) #x20) 0) 1 0)))
  ;; Enable HW_ARMIRQMASK.TIMER and latch HW_ARMIRQFLAG.TIMER before Thumb execution.
  (starlet-mmio-write32 #x0D80003C sys.gc::+hw-irq-timer+)
  (setq sys.gc::*hw-arm-irq-flag*
        (logior sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-timer+))
  (dotimes (i 20)
    (when (/= (arm-pc *starlet*) #xFFFF0040)
      (starlet-step 1)))
  (format t "thumb-irq: enter ~X/~D pc ~X r2 ~X spsr ~X r6 ~X cpsr ~X clr ~D~%"
          enter-pc enter-t
          (arm-pc *starlet*)
          (aref (arm-r *starlet*) 2)
          (logand (aref (arm-r *starlet*) 5) #xFF)
          (aref (arm-r *starlet*) 6)
          (logand (arm-cpsr *starlet*) #xFF)
          (if (= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-timer+) 0) 1 0)))

;; 2. Hollywood AES-128-CBC hardware DMA engine on Starlet SRAM (0D020000h window).
;; UNVERIFIED against live Hollywood AES DMA register timing/IRQ semantics.
(gc-reset)
(starlet-reset)
;; Seed sentinel IOS AES key/IV to verify HW AES MMIO preserves IOS state.
(setf (aref sys.gc::*ios-aes-key* 0) #xA5
      (aref sys.gc::*ios-aes-iv* 0) #x5A)
;; Write 32 bytes of plaintext into Starlet SRAM at 0D402000h.
(dotimes (i 32)
  (starlet-phys-write8 (+ #x0D402000 i) (logand (+ #x10 i) #xFF)))
;; Plain DMA copy (bit 28 = 0): 1 block (16 bytes) 0D402000h -> 0D402100h.
(starlet-mmio-write32 #x0D020004 #x0D402000)
(starlet-mmio-write32 #x0D020008 #x0D402100)
(starlet-mmio-write32 #x0D020000 #x80000000)
(let ((dma-src (starlet-mmio-read32 #x0D020004))
      (dma-dst (starlet-mmio-read32 #x0D020008))
      (dma-ok 1))
  (dotimes (i 16)
    (when (/= (starlet-phys-read8 (+ #x0D402100 i)) (logand (+ #x10 i) #xFF))
      (setq dma-ok 0)))
  ;; Push 128-bit key and IV into big-endian FIFOs.
  (starlet-mmio-write32 #x0D02000C #x00010203)
  (starlet-mmio-write32 #x0D02000C #x04050607)
  (starlet-mmio-write32 #x0D02000C #x08090A0B)
  (starlet-mmio-write32 #x0D02000C #x0C0D0E0F)
  (starlet-mmio-write32 #x0D020010 #x10111213)
  (starlet-mmio-write32 #x0D020010 #x14151617)
  (starlet-mmio-write32 #x0D020010 #x18191A1B)
  (starlet-mmio-write32 #x0D020010 #x1C1D1E1F)
  ;; AES-128-CBC encrypt 2 blocks (32 bytes): EXEC|IRQ|AES_EN|ENC, count=1.
  (starlet-mmio-write32 #x0D020004 #x0D402000)
  (starlet-mmio-write32 #x0D020008 #x0D402200)
  (starlet-mmio-write32 #x0D020000 #xD0000001)
  (let ((enc-src (starlet-mmio-read32 #x0D020004))
        (enc-dst (starlet-mmio-read32 #x0D020008))
        (arm-irq (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-aes+) 0) 1 0))
        (ppc-irq (if (/= (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-aes+) 0) 1 0))
        (diff 0)
        (rt-ok 1)
        (chain-ok 1))
    (dotimes (i 32)
      (when (/= (starlet-phys-read8 (+ #x0D402200 i)) (starlet-phys-read8 (+ #x0D402000 i)))
        (setq diff 1)))
    ;; AES-128-CBC decrypt 2 blocks: EXEC|AES_EN|DECRYPT, count=1.
    (starlet-mmio-write32 #x0D020004 #x0D402200)
    (starlet-mmio-write32 #x0D020008 #x0D402300)
    (starlet-mmio-write32 #x0D020000 #x98000001)
    (dotimes (i 32)
      (when (/= (starlet-phys-read8 (+ #x0D402300 i)) (starlet-phys-read8 (+ #x0D402000 i)))
        (setq rt-ok 0)))
    ;; Chained encrypt: block 0 (fresh IV), then block 1 (bit 26 = chain IV).
    (starlet-mmio-write32 #x0D020004 #x0D402000)
    (starlet-mmio-write32 #x0D020008 #x0D402400)
    (starlet-mmio-write32 #x0D020000 #x90000000)
    (starlet-mmio-write32 #x0D020000 #x94000000)
    (dotimes (i 16)
      (when (/= (starlet-phys-read8 (+ #x0D402410 i)) (starlet-phys-read8 (+ #x0D402210 i)))
        (setq chain-ok 0)))
    (format t "hw-aes: dma ~X/~X/~D enc ~X/~X irq ~D/~D diff ~D rt ~D chain ~D ios ~X/~X~%"
            dma-src dma-dst dma-ok enc-src enc-dst arm-irq ppc-irq diff rt-ok chain-ok
            (aref sys.gc::*ios-aes-key* 0) (aref sys.gc::*ios-aes-iv* 0))))

;; 3. Hollywood SHA-1 hardware DMA engine on Starlet SRAM (0D030000h window).
;; UNVERIFIED against live Hollywood SHA DMA register timing/IRQ semantics.
(gc-reset)
(starlet-reset)
(setf (aref sys.gc::*ios-sha-h* 0) #xDEADBEEF)
;; Padded empty-message 64-byte block at 0D403000h (0x80 followed by 63 zero bytes).
(dotimes (i 64)
  (starlet-phys-write8 (+ #x0D403000 i) 0))
(starlet-phys-write8 #x0D403000 #x80)
;; Load standard SHA-1 initial state into 0D030008h..0D030018h.
(starlet-mmio-write32 #x0D030008 #x67452301)
(starlet-mmio-write32 #x0D03000C #xEFCDAB89)
(starlet-mmio-write32 #x0D030010 #x98BADCFE)
(starlet-mmio-write32 #x0D030014 #x10325476)
(starlet-mmio-write32 #x0D030018 #xC3D2E1F0)
(starlet-mmio-write32 #x0D030004 #x0D403000)
(starlet-mmio-write32 #x0D030000 #xC0000000) ; EXEC|IRQ, 1 block (64 bytes)
(format t "hw-sha: src ~X irq ~D/~D h ~X ~X ~X ~X ~X ios ~X~%"
        (starlet-mmio-read32 #x0D030004)
        (if (/= (logand (starlet-mmio-read32 #x0D800038) sys.gc::+hw-irq-sha+) 0) 1 0)
        (if (/= (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-sha+) 0) 1 0)
        (starlet-mmio-read32 #x0D030008)
        (starlet-mmio-read32 #x0D03000C)
        (starlet-mmio-read32 #x0D030010)
        (starlet-mmio-read32 #x0D030014)
        (starlet-mmio-read32 #x0D030018)
        (aref sys.gc::*ios-sha-h* 0))

;; 4. /dev/sha SHA_FINAL wrapping dig-pa guard (must fail without mutating ctx-pa)
;;    + valid empty-message digest + /dev/aes wrapping src-pa guard.
;; UNVERIFIED exact hardware error code for u32-wrapping SHA_FINAL/AES IPC pointers.
(gc-reset)
(starlet-reset)
(let ((vec #x10030000)
      (ctx #x10030100)
      (dig #x10030200)
      (key #x10030300)
      (iv  #x10030340))
  ;; SHA_INIT
  (sys.gc::gc-write32 vec ctx)
  (sys.gc::gc-write32 (+ vec 4) 28)
  (let ((r-init (sys.gc::ios-sha-ioctlv #x00 0 1 vec))
        (h0-init (sys.gc::gc-read32 ctx)))
    ;; SHA_FINAL with wrapping dig-pa (FFFFFFFEh, len 20)
    (sys.gc::gc-write32 vec 0)
    (sys.gc::gc-write32 (+ vec 4) 0)
    (sys.gc::gc-write32 (+ vec 8) ctx)
    (sys.gc::gc-write32 (+ vec 12) 28)
    (sys.gc::gc-write32 (+ vec 16) #xFFFFFFFE)
    (sys.gc::gc-write32 (+ vec 20) 20)
    (let ((r-wrp (sys.gc::ios-sha-ioctlv #x02 1 2 vec))
          (h0-after (sys.gc::gc-read32 ctx)))
      ;; SHA_FINAL with valid dig-pa
      (sys.gc::gc-write32 (+ vec 16) dig)
      (sys.gc::gc-write32 (+ vec 20) 20)
      (let ((r-fin (sys.gc::ios-sha-ioctlv #x02 1 2 vec))
            (d0 (sys.gc::gc-read32 dig))
            (d4 (sys.gc::gc-read32 (+ dig 16))))
        ;; /dev/aes encrypt with wrapping src-pa (FFFFFFF8h, len 16)
        (sys.gc::gc-write32 vec #xFFFFFFF8)
        (sys.gc::gc-write32 (+ vec 4) 16)
        (sys.gc::gc-write32 (+ vec 8) key)
        (sys.gc::gc-write32 (+ vec 12) 16)
        (sys.gc::gc-write32 (+ vec 16) dig)
        (sys.gc::gc-write32 (+ vec 20) 16)
        (sys.gc::gc-write32 (+ vec 24) iv)
        (sys.gc::gc-write32 (+ vec 28) 16)
        (let ((r-aes (sys.gc::ios-aes-ioctlv #x02 2 2 vec)))
          (format t "ios-crypto: init ~D/~X wrp ~X/~X fin ~D/~X/~X aes-wrp ~X~%"
                  r-init h0-init r-wrp h0-after r-fin d0 d4 r-aes))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)
