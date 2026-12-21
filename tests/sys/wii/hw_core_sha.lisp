;;;; hw_core_sha.lisp - Wii LLE Slice 1 tests: Hollywood protection/IRQ/sys regs and SHA-1 DMA execution.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w8 (pa v) (gc-write8 pa v))

(gc-reset)
(dol-boot)

;; 1. HW_SRNPROT (060h) vs HW_AHBPROT (064h, reset FFFFFFFFh) independence
(let ((srn0 (r32 #x0D000060))
      (ahb0 (r32 #x0D000064)))
  (w32 #x0D000060 #x12345678)
  (let ((srn1 (r32 #x0D800060))
        (ahb1 (r32 #x0D800064)))
    (w32 #x0D000064 #x0000A55A)
    (let ((srn2 (r32 #x0D000060))
          (ahb2 (r32 #x0D000064)))
      (hw-reset)
      (format t "prot: def ~8,'0X/~8,'0X w1 ~8,'0X/~8,'0X w2 ~8,'0X/~8,'0X rst ~8,'0X/~8,'0X~%"
              srn0 ahb0 srn1 ahb1 srn2 ahb2
              (r32 #x0D000060) (r32 #x0D000064)))))

;; 2. HW_ARMFIQMASK (040h), HW_IOPINTSTS (044h), HW_USBFRCRST (088h), HW_DIFLAGS (184h), HW_SPARE1 (188h)
(w32 #x0D000040 #x11112222)
(w32 #x0D000044 #x33334444)
(w32 #x0D000088 #x55556666)
(w32 #x0D000184 #x77778888)
(w32 #x0D000188 #x9999AAAA)
(let ((fiq (r32 #x0D800040))
      (iop (r32 #x0D800044))
      (ufr (r32 #x0D800088))
      (dif (r32 #x0D800184))
      (sp1 (r32 #x0D800188)))
  (hw-reset)
  (format t "sys: w ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X rst ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          fiq iop ufr dif sp1
          (r32 #x0D000040) (r32 #x0D000044) (r32 #x0D000088)
          (r32 #x0D000184) (r32 #x0D000188)))

;; 3. Hardware SHA-1 DMA execution on NIST FIPS 180-4 padded "abc" (64 bytes)
(w32 #x0C003000 #xFFFFFFFF)
(w32 #x0D000038 #xFFFFFFFF)
(w32 #x0D000034 +hw-irq-sha+)
(let ((src #x10004000))
  (dotimes (i 64)
    (w8 (+ src i) 0))
  (w8 (+ src 0) #x61)
  (w8 (+ src 1) #x62)
  (w8 (+ src 2) #x63)
  (w8 (+ src 3) #x80)
  (w8 (+ src 63) #x18)
  (w32 #x0D030004 src)
  (w32 #x0D030008 #x67452301)
  (w32 #x0D03000C #xEFCDAB89)
  (w32 #x0D030010 #x98BADCFE)
  (w32 #x0D030014 #x10325476)
  (w32 #x0D030018 #xC3D2E1F0)
  (w32 #x0D030000 #xD0000000)             ; EXEC=1, IRQ=1, ENABLE=1, 1 block (count-1=0)
  (format t "sha-dma: ctrl ~8,'0X src ~8,'0X h ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X irq ~X/~X~%"
          (r32 #x0D030000) (r32 #x0D030004)
          (r32 #x0D030008) (r32 #x0D03000C) (r32 #x0D030010)
          (r32 #x0D030014) (r32 #x0D030018)
          (r32 #x0D000030) (r32 #x0D000038))
  (w32 #x0D000030 +hw-irq-sha+)
  (w32 #x0D000038 +hw-irq-sha+)
  (w32 #x0C003000 #xFFFFFFFF))

;; 4. ARM IRQ mirroring for Timer (bit 0), AES (bit 2), SD0 (bit 7), GPIO (bit 10)
(w32 #x0D000030 #xFFFFFFFF)
(w32 #x0D000038 #xFFFFFFFF)
(w32 #x0D020000 #xC0000000)               ; AES EXEC|IRQ, ENABLE=0 -> IRQ only
(let ((af-aes (r32 #x0D000038)))
  (w32 #x0D000030 #xFFFFFFFF)
  (w32 #x0D000038 #xFFFFFFFF)
  (setq *now* 0)
  (w32 #x0D000010 #x00000100)
  (w32 #x0D000014 #x00000101)
  (setq *now* 384)
  (r32 #x0D000030)
  (let ((af-tmr (r32 #x0D000038)))
    (w32 #x0D000030 #xFFFFFFFF)
    (w32 #x0D000038 #xFFFFFFFF)
    (w32 #x0D070034 #x00000001)         ; SDHC0 INT_STATUS_EN
    (w32 #x0D070038 #x00000001)         ; SDHC0 INT_SIGNAL_EN
    (setf (aref *hw-sdhc* 11) #x00000001)
    (hw-sdhc-update-irq 0)
    (let ((af-sd0 (r32 #x0D000038)))
      (w32 #x0D000030 #xFFFFFFFF)
      (w32 #x0D000038 #xFFFFFFFF)
      (w32 #x0D0000D4 #x00000001)       ; GPIOB INTMASK
      (setf (aref *hw-gpio* 4) #x00000001)
      (hw-gpiob-update-irq)
      (let ((af-gpio (r32 #x0D000038)))
        (format t "arm-irq: aes ~X tmr ~X sd0 ~X gpio ~X~%"
                af-aes af-tmr af-sd0 af-gpio)))))

(format t "hw-core-sha-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
