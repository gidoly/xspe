;;;; starlet_lle.lisp - Wii LLE Slice 3: Starlet ARM926EJ-S boot0 window, SRAM, MEM1, and IPC IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. Populate boot0 ROM word 0 and Starlet SRAM program at offset 0 (FFFF0000h when boot0 disabled).
(starlet-boot0-write32 0 #xB0070001)
;;   FFFF0000: LDR R0, [PC, #0x20]   ; -> 00001000h (MEM1 addr)
;;   FFFF0004: LDR R1, [PC, #0x20]   ; -> CAFEBABEh (magic payload)
;;   FFFF0008: STR R1, [R0, #0]      ; MEM1[1000h] = CAFEBABEh (LE)
;;   FFFF000C: LDR R2, [PC, #0x1C]   ; -> 0D800000h (Hollywood MMIO base)
;;   FFFF0010: STR R0, [R2, #8]      ; HW_IPC_ARMMSG = 00001000h
;;   FFFF0014: MOV R3, #0x04         ; Y1 (bit 2)
;;   FFFF0018: STR R3, [R2, #0x0C]   ; HW_IPC_ARMCTRL = Y1 -> raises PPC IPC IRQ
;;   FFFF001C: B .
(starlet-sram-write32 #x00 #xE59F0020)
(starlet-sram-write32 #x04 #xE59F1020)
(starlet-sram-write32 #x08 #xE5801000)
(starlet-sram-write32 #x0C #xE59F201C)
(starlet-sram-write32 #x10 #xE5820008)
(starlet-sram-write32 #x14 #xE3A03004)
(starlet-sram-write32 #x18 #xE582300C)
(starlet-sram-write32 #x1C #xEAFFFFFE)
(starlet-sram-write32 #x28 #x00001000)
(starlet-sram-write32 #x2C #xCAFEBABE)
(starlet-sram-write32 #x30 #x0D800000)

;; 2. Verify boot0 ROM window is active while HW_BOOT0 bit 12 is clear, and read-only.
(let ((before (arm-bus-read32 #xFFFF0000)))
  (arm-bus-write32 #xFFFF0000 #xDEADBEEF)
  (format t "boot0-active: before ~8,'0X after-write ~8,'0X~%"
          before (arm-bus-read32 #xFFFF0000)))

;; 3. Set HW_BOOT0 bit 12 to disable boot0 ROM and expose Starlet SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)
(format t "boot0-disabled: ffff0000 ~8,'0X sram0 ~8,'0X~%"
        (arm-bus-read32 #xFFFF0000) (arm-bus-read32 #x0D400000))

;; 4. Clear pending PI causes and enable Broadway IPC IRQ (IY1 in HW_IPC_PPCCTRL, +hw-irq-ipc+ in HW_PPCIRQMASK).
(gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::hw-write32 #x034 sys.gc::+hw-irq-ipc+)
(sys.gc::hw-write32 #x004 #x10)

;; 5. Step Starlet through the SRAM program.
(starlet-step 8)
(format t "starlet-run: insns ~D mem1-le ~8,'0X mem1-be ~8,'0X armmsg ~8,'0X ppcctrl ~2,'0X irqflag ~8,'0X pi ~8,'0X~%"
        *starlet-insns*
        (mem-read 32 #x00001000 :le)
        (gc-read32 #x00001000)
        (sys.gc::hw-read32 #x008)
        (sys.gc::hw-read32 #x004)
        (sys.gc::hw-read32 #x030)
        (gc-read32 #x0C003000))

;; 6. Verify Starlet IRQ line reflects (HW_ARMIRQFLAG & HW_ARMIRQMASK).
(arm-bus-write32 #x0D80003C sys.gc::+hw-irq-ipc+)
(setq sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-ipc+)
(starlet-update-irqs)
(let ((raised (arm-irq-line *starlet*)))
  (arm-bus-write32 #x0D800038 sys.gc::+hw-irq-ipc+)
  (format t "starlet-irq: raised ~D cleared ~D unmapped ~D~%"
          raised (arm-irq-line *starlet*) *starlet-unmapped*))
