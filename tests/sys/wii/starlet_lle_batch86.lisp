;;;; starlet_lle_batch86.lisp - Wii LLE Batch 86: Hollywood HW_AHBPROT/HW_AIPPROT/HW_SRNPROT,
;;;; HW_GPIOB_OWNER per-pin enforcement, Starlet HW_GPIO IRQ/re-assert, and HW_COMPAT/HW_DIFLAGS/HW_VERSION.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers:
;;;;   1. Reset defaults and unlocked Broadway access to HW_AHBPROT, HW_AIPPROT, HW_SRNPROT,
;;;;      HW_COMPAT, HW_DIFLAGS, HW_VERSION (RO 00000021h), HW_MEM_DDR, and HW_GPIO.
;;;;   2. Starlet ARM926EJ-S program locking HW_AHBPROT=0, setting HW_GPIOB_OWNER=5,
;;;;      HW_GPIOB_OUT=1, HW_GPIO_OUT=AAh, HW_MEM_DDR[0]=CAFE1234h, and writing done marker.
;;;;      Verifies Broadway is blocked from protected writes/reads while Starlet stays privileged.
;;;;   3. HW_GPIOB_OWNER per-pin write masking on Broadway writes to HW_GPIOB_OUT while
;;;;      preserving Starlet-owned pins (0 and 2) and allowing PPC-owned pins (1 and 3).
;;;;   4. Starlet HW_GPIO (0E0h-0FCh) external pin drive, +hw-irq-arm-gpio+ (bit 11) assert,
;;;;      W1C re-assert while INTFLAG & INTMASK /= 0, and clear on HW_GPIO_INTFLAG W1C.
;;;;   5. Selective Starlet re-enable of HW_AHBPROT bits for MEM_DDR and GPIO while keeping
;;;;      HW_AHBPROT itself write-protected from Broadway (bit 31 = 0).
;;;;
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

;; ---- Part 1: Reset defaults & unlocked Broadway R/W ----
(gc-reset)
(starlet-reset)
(sys.gc::hw-write32-raw #x18C #x00001000) ; HW_BOOT0: map low SRAM at FFFF0000h

(sys.gc::gc-write32 #x0D800198 #x00000042) ; HW_COMPAT
(sys.gc::gc-write32 #x0D800184 #x00000013) ; HW_DIFLAGS
(sys.gc::gc-write32 #x0D800214 #xDEADBEEF) ; HW_VERSION (RO, ignored)
(format t "regs-def: ahb ~8,'0X aip ~8,'0X srn ~8,'0X ver ~8,'0X compat ~8,'0X difl ~8,'0X~%"
        (sys.gc::gc-read32 #x0D800064)
        (sys.gc::gc-read32 #x0D800070)
        (sys.gc::gc-read32 #x0D800060)
        (sys.gc::gc-read32 #x0D800214)
        (sys.gc::gc-read32 #x0D800198)
        (sys.gc::gc-read32 #x0D800184))

;; ---- Part 2: Starlet ARM926EJ-S locks HW_AHBPROT=0 and configures ownership/DDR/GPIO ----
(starlet-sram-write32 #x00 #xE59F0038) ; LDR R0, [PC, #0x38] -> 0x40 (HW_BASE)
(starlet-sram-write32 #x04 #xE59F2038) ; LDR R2, [PC, #0x38] -> 0x44 (DDR_BASE)
(starlet-sram-write32 #x08 #xE59F3038) ; LDR R3, [PC, #0x38] -> 0x48 (LOG_BASE)
(starlet-sram-write32 #x0C #xE59F1038) ; LDR R1, [PC, #0x38] -> 0x4C (0x00000005)
(starlet-sram-write32 #x10 #xE58010DC) ; STR R1, [R0, #0x0DC] (HW_GPIOB_OWNER = 5)
(starlet-sram-write32 #x14 #xE59F1034) ; LDR R1, [PC, #0x34] -> 0x50 (0x00000001)
(starlet-sram-write32 #x18 #xE58010C0) ; STR R1, [R0, #0x0C0] (HW_GPIOB_OUT = 1)
(starlet-sram-write32 #x1C #xE59F1030) ; LDR R1, [PC, #0x30] -> 0x54 (0x000000AA)
(starlet-sram-write32 #x20 #xE58010E0) ; STR R1, [R0, #0x0E0] (HW_GPIO_OUT = 0xAA)
(starlet-sram-write32 #x24 #xE59F102C) ; LDR R1, [PC, #0x2C] -> 0x58 (0xCAFE1234)
(starlet-sram-write32 #x28 #xE5821000) ; STR R1, [R2, #0x000] (HW_MEM_DDR[0] = 0xCAFE1234)
(starlet-sram-write32 #x2C #xE59F1028) ; LDR R1, [PC, #0x28] -> 0x5C (0x00000000)
(starlet-sram-write32 #x30 #xE5801064) ; STR R1, [R0, #0x064] (HW_AHBPROT = 0)
(starlet-sram-write32 #x34 #xE59F1024) ; LDR R1, [PC, #0x24] -> 0x60 (0x8600D09E)
(starlet-sram-write32 #x38 #xE5831000) ; STR R1, [R3, #0x000] (done marker)
(starlet-sram-write32 #x3C #xEAFFFFFE) ; B .
(starlet-sram-write32 #x40 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x44 #x0D8B4000) ; DDR_BASE
(starlet-sram-write32 #x48 #x00100000) ; LOG_BASE
(starlet-sram-write32 #x4C #x00000005) ; GPIOB_OWNER
(starlet-sram-write32 #x50 #x00000001) ; GPIOB_OUT
(starlet-sram-write32 #x54 #x000000AA) ; GPIO_OUT
(starlet-sram-write32 #x58 #xCAFE1234) ; DDR_VAL
(starlet-sram-write32 #x5C #x00000000) ; AHBPROT_LOCK
(starlet-sram-write32 #x60 #x8600D09E) ; DONE_MARK

(starlet-step 20)

;; Broadway attempts to bypass AHBPROT=0 (must all be denied/ignored).
(sys.gc::gc-write32 #x0D800064 #xFFFFFFFF) ; HW_AHBPROT unlock attempt
(sys.gc::gc-write32 #x0D800060 #x00000000) ; HW_SRNPROT overwrite attempt
(sys.gc::gc-write32 #x0D800070 #x12345678) ; HW_AIPPROT overwrite attempt
(sys.gc::gc-write32 #x0D8000E0 #x000000FF) ; HW_GPIO_OUT overwrite attempt
(sys.gc::gc-write32 #x0D8000DC #x00000000) ; HW_GPIOB_OWNER clear attempt
(sys.gc::gc-write32 #x0D8000C0 #x0000000E) ; HW_GPIOB_OUT: try clr 0, set 1/2/3 -> keeps 0=1,2=0

(let ((done      (arm-bus-read32 #x00100000))
      (ppc-ahb   (sys.gc::gc-read32 #x0D800064))
      (ppc-srn   (sys.gc::gc-read32 #x0D800060))
      (ppc-aip   (sys.gc::gc-read32 #x0D800070))
      (ppc-ddr   (sys.gc::hw-read32 #xB4000))
      (ppc-gpio  (sys.gc::gc-read32 #x0D8000E0))
      (ppc-own   (sys.gc::gc-read32 #x0D8000DC))
      (ppc-gbout (sys.gc::gc-read32 #x0D8000C0))
      (arm-ddr   (starlet-mmio-read32 #x0D8B4000))
      (arm-gpio  (starlet-mmio-read32 #x0D8000E0)))
  (declare (type u32 done ppc-ahb ppc-srn ppc-aip ppc-ddr ppc-gpio ppc-own ppc-gbout arm-ddr arm-gpio))
  (format t "lock: done ~8,'0X ppc ~8,'0X/~8,'0X/~8,'0X ddr ~8,'0X/~8,'0X gpio ~8,'0X/~8,'0X own ~8,'0X gbout ~8,'0X~%"
          done ppc-ahb ppc-srn ppc-aip ppc-ddr arm-ddr ppc-gpio arm-gpio ppc-own ppc-gbout))

;; ---- Part 4: Starlet HW_GPIO (0E0h-0FCh) IRQ + level re-assert ----
(starlet-mmio-write32 #x0D8000E4 #x00000000) ; HW_GPIO_DIR: all inputs
(starlet-mmio-write32 #x0D8000EC #x00000010) ; HW_GPIO_INTLVL: pin 4 active high
(starlet-mmio-write32 #x0D8000F4 #x00000010) ; HW_GPIO_INTMASK: enable pin 4
(starlet-mmio-write32 #x0D800038 #xFFFFFFFF) ; clear HW_ARMIRQFLAG
(sys.gc::hw-gpio-drive #x00000010 #x00000010)
(let ((f-assert (starlet-mmio-read32 #x0D800038)))
  (declare (type u32 f-assert))
  (starlet-mmio-write32 #x0D800038 sys.gc::+hw-irq-arm-gpio+)
  (let ((f-reassert (starlet-mmio-read32 #x0D800038)))
    (declare (type u32 f-reassert))
    (starlet-mmio-write32 #x0D8000F0 #x00000010) ; W1C HW_GPIO_INTFLAG
    (let ((f-clear (starlet-mmio-read32 #x0D800038)))
      (declare (type u32 f-clear))
      (format t "arm-gpio-irq: assert ~8,'0X reassert ~8,'0X clear ~8,'0X~%"
              f-assert f-reassert f-clear))))

;; ---- Part 5: Selective Starlet re-enable of MEM_DDR + GPIO ----
(starlet-mmio-write32 #x0D800064 (logior sys.gc::+hw-ahbprot-mem+ sys.gc::+hw-ahbprot-gpio+))
(sys.gc::gc-write32 #x0D800064 #xFFFFFFFF) ; still denied (bit 31 = 0)
(format t "partial: ahb ~8,'0X ddr ~8,'0X gpio ~8,'0X unknown ~D unmapped ~D~%"
        (sys.gc::gc-read32 #x0D800064)
        (sys.gc::hw-read32 #xB4000)
        (sys.gc::gc-read32 #x0D8000E0)
        sys.gc::*io-unknown-count*
        *starlet-unmapped*)
