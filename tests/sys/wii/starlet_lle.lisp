;;;; starlet_lle.lisp - Wii LLE Slice 3: Starlet ARM926EJ-S boot0 window, SRAM, MEM1, and IPC IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 0. Verify CP15 SCTLR HIVECS (bit 13, #x2000) is set after starlet-reset.
(format t "starlet-hivecs: ~D~%"
        (if (/= (logand (aref (arm-cp15 *starlet*) +cp15-control+) #x2000) 0) 1 0))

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

;; 7. Verify HW_SRNPROT bit 5 (#x20) toggles high SRAM mirror between offset 0 and #x10000.
(starlet-sram-write32 #x10000 #xAABBCCDD)
(sys.gc::hw-write32 #x060 #x20)
(let ((with-bit5 (arm-bus-read32 #xFFFF0000)))
  (sys.gc::hw-write32 #x060 #x00)
  (let ((without-bit5 (arm-bus-read32 #xFFFF0000)))
    (sys.gc::hw-write32 #x060 #x20)
    (format t "srnprot-mirror: set ~8,'0X clr ~8,'0X restored ~8,'0X~%"
            with-bit5 without-bit5 (arm-bus-read32 #xFFFF0000))))

;; 8. Verify Starlet bus endianness honors CP15 SCTLR bit 7 (B=0 LE, B=1 BE).
(arm-bus-write32 #x00002000 #x11223344)
(let ((le32 (arm-bus-read32 #x00002000))
      (le16 (arm-bus-read16 #x00002000)))
  (setf (aref (arm-cp15 *starlet*) +cp15-control+)
        (logior (aref (arm-cp15 *starlet*) +cp15-control+) #x80))
  (let ((be32 (arm-bus-read32 #x00002000))
        (be16 (arm-bus-read16 #x00002000)))
    (arm-bus-write32 #x00002004 #x55667788)
    (arm-bus-write16 #x0D400100 #x99AA)
    (let ((be-mem1 (mem-read 32 #x00002004 :be))
          (sram-be (arm-bus-read16 #x0D400100)))
      (setf (aref (arm-cp15 *starlet*) +cp15-control+)
            (logandc2 (aref (arm-cp15 *starlet*) +cp15-control+) #x80))
      (format t "starlet-endian: le32 ~8,'0X le16 ~4,'0X be32 ~8,'0X be16 ~4,'0X be-mem1 ~8,'0X sram-be ~4,'0X sram-le ~4,'0X~%"
              le32 le16 be32 be16 be-mem1 sram-be (arm-bus-read16 #x0D400100)))))

;; 9. Verify 8-bit and 16-bit Hollywood MMIO writes roundtrip without incrementing unmapped.
(arm-bus-write32 #x0D800008 #x00000000)
(arm-bus-write8 #x0D800008 #x34)
(arm-bus-write8 #x0D800009 #x12)
(arm-bus-write16 #x0D80000A #xABCD)
(format t "mmio-subword: val ~8,'0X unmapped ~D~%"
        (arm-bus-read32 #x0D800008) *starlet-unmapped*)

;; 10. Verify HW_ARMFIQMASK (#x040) asserts/clears Starlet FIQ line.
(arm-bus-write32 #x0D800040 sys.gc::+hw-irq-ipc+)
(setq sys.gc::*hw-arm-irq-flag* sys.gc::+hw-irq-ipc+)
(starlet-update-irqs)
(let ((raised (arm-fiq-line *starlet*)))
  (arm-bus-write32 #x0D800038 sys.gc::+hw-irq-ipc+)
  (format t "starlet-fiq: raised ~D cleared ~D unmapped ~D~%"
          raised (arm-fiq-line *starlet*) *starlet-unmapped*))
