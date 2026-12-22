;;;; starlet_lle_batch92.lisp - Wii LLE Batch 92: Concurrent Hollywood Bus-Master DMA &
;;;; Level/Pulse Interrupt Routing (HW_EHCI, HW_OHCI0, HW_OHCI1, HW_SDHC0, HW_SDHC1, HW_NAND)
;;;; serviced by a live Starlet ARM926EJ-S IRQ handler with MMU + HIVECS enabled.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun read-le32-mem2 (pa)
  (declare (type u32 pa))
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (wrap 32 (+ pa 1))) 8)
          (ash (sys.gc::gc-read8 (wrap 32 (+ pa 2))) 16)
          (ash (sys.gc::gc-read8 (wrap 32 (+ pa 3))) 24)))

(gc-reset)
(starlet-reset)

;; Disable boot0 ROM so FFFF0000h exposes Starlet internal SRAM offset 0.
(sys.gc::hw-write32 #x18C #x1000)

;; Starlet runs little-endian (CP15 SCTLR.B = 0) with MMU enabled (SCTLR.M = 1, HIVECS on).
;; L1 translation table in MEM2 at 10000000h (16 KiB aligned):
;;   L1[0x0D0]: VA 0D000000h -> PA 0D000000h (1 MiB section, dom 0, NAND/EHCI/OHCI/SDHC MMIO)
;;   L1[0x0D8]: VA 0D800000h -> PA 0D800000h (1 MiB section, dom 0, Hollywood IRQ control MMIO)
;;   L1[0x100]: VA 10000000h -> PA 10000000h (1 MiB section, dom 0, MEM2 DMA buffers + handler)
;;   L1[0xFFF]: VA FFF00000h -> PA FFF00000h (1 MiB section, dom 0, Starlet SRAM high vectors)
(mem-write 32 #x10000340 #x0D000C02 :le)
(mem-write 32 #x10000360 #x0D800C02 :le)
(mem-write 32 #x10000400 #x10000C02 :le)
(mem-write 32 #x10003FFC #xFFF00C02 :le)

;; Zero Starlet IRQ handler state block at 10005000h (20 LE words).
(dotimes (i 20)
  (mem-write 32 (+ #x10005000 (ash i 2)) 0 :le))

;; Clear MEM2 DMA destination buffers:
;;   10010000h: SDHC0 read buffer (512B)
;;   10010400h: SDHC1 read buffer (512B)
;;   10011000h: NAND page data buffer (2048B)
;;   10011900h: NAND spare/ECC buffer (64B)
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10010000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10010400 (ash i 2)) 0))
(dotimes (i 512)
  (sys.gc::gc-write32 (+ #x10011000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x10011900 (ash i 2)) 0))

;; Seed SDHC0 sector 2 (offset 1024, 512B): first word 53443030h, last word 11223302h.
(starlet-sdhc-poke8 0 1024 #x53)
(starlet-sdhc-poke8 0 1025 #x44)
(starlet-sdhc-poke8 0 1026 #x30)
(starlet-sdhc-poke8 0 1027 #x30)
(starlet-sdhc-poke8 0 1532 #x11)
(starlet-sdhc-poke8 0 1533 #x22)
(starlet-sdhc-poke8 0 1534 #x33)
(starlet-sdhc-poke8 0 1535 #x02)

;; Seed SDHC1 sector 4 (offset 2048, 512B): first word 53443131h, last word 44556604h.
(starlet-sdhc-poke8 1 2048 #x53)
(starlet-sdhc-poke8 1 2049 #x44)
(starlet-sdhc-poke8 1 2050 #x31)
(starlet-sdhc-poke8 1 2051 #x31)
(starlet-sdhc-poke8 1 2556 #x44)
(starlet-sdhc-poke8 1 2557 #x55)
(starlet-sdhc-poke8 1 2558 #x66)
(starlet-sdhc-poke8 1 2559 #x04)

;; Seed NAND page 3 (2048B data + 64B spare):
;;   data[0..3] = 4E414E44h, data[2044..2047] = CAFE0003h, spare[0..3] = ECC00003h.
(starlet-nand-poke8 3 0 #x4E)
(starlet-nand-poke8 3 1 #x41)
(starlet-nand-poke8 3 2 #x4E)
(starlet-nand-poke8 3 3 #x44)
(starlet-nand-poke8 3 2044 #xCA)
(starlet-nand-poke8 3 2045 #xFE)
(starlet-nand-poke8 3 2046 #x00)
(starlet-nand-poke8 3 2047 #x03)
(setf (aref sys.gc::*hw-nand-spare* 192) #xEC
      (aref sys.gc::*hw-nand-spare* 193) #xC0
      (aref sys.gc::*hw-nand-spare* 194) #x00
      (aref sys.gc::*hw-nand-spare* 195) #x03)

;; Pre-latch USB host controller interrupt status bits (level-sensitive; UNVERIFIED live).
;; Starlet code enables USBINTR / HcInterruptEnable while CPSR.I = 1 to trigger all 6 IRQs together.
(setq sys.gc::*hw-ehci-sts* #x05)                   ; USBINT | PCD
(setf (aref sys.gc::*hw-ohci-intsts* 0) #x02)       ; WDH
(setf (aref sys.gc::*hw-ohci-intsts* 1) #x40)       ; RHSC

;; High vector table + IRQ trampoline at FFFF0000h (Starlet SRAM offset 0).
(starlet-sram-write32 #x00 #xEA00000E) ; Reset -> FFFF0040h
(starlet-sram-write32 #x04 #xEAFFFFFE) ; UND -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE) ; SVC -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE) ; DABT -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE) ; RSVD -> B .
(starlet-sram-write32 #x18 #xEA000000) ; IRQ -> FFFF0020h
(starlet-sram-write32 #x1C #xEAFFFFFE) ; FIQ -> B .
(starlet-sram-write32 #x20 #xE59F0000) ; LDR R0, =10004000h
(starlet-sram-write32 #x24 #xE12FFF10) ; BX R0
(starlet-sram-write32 #x28 #x10004000) ; MEM2 IRQ handler entry

;; Reset/MMU init + concurrent peripheral DMA & IRQ trigger + WFI loop.
(starlet-sram-write32 #x040 #xE59F00F8) ; LDR R0, =L1_TABLE
(starlet-sram-write32 #x044 #xEE020F10) ; MCR p15,0,R0,c2,c0,0 (TTBR0)
(starlet-sram-write32 #x048 #xE3A00003) ; MOV R0, #3 (dom0 manager)
(starlet-sram-write32 #x04C #xEE030F10) ; MCR p15,0,R0,c3,c0,0 (DACR)
(starlet-sram-write32 #x050 #xEE110F10) ; MRC p15,0,R0,c1,c0,0 (SCTLR)
(starlet-sram-write32 #x054 #xE3800001) ; ORR R0, R0, #1 (SCTLR.M=1)
(starlet-sram-write32 #x058 #xEE010F10) ; MCR p15,0,R0,c1,c0,0 (enable MMU)
(starlet-sram-write32 #x05C #xE59FA0E0) ; LDR R10, =HW_BASE
(starlet-sram-write32 #x060 #xE59F0120) ; LDR R0, =FFFFFFFFh
(starlet-sram-write32 #x064 #xE58A0038) ; STR R0, [R10, #0x38] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x068 #xE59F00F0) ; LDR R0, =000001F2h
(starlet-sram-write32 #x06C #xE58A003C) ; STR R0, [R10, #0x3C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x070 #xE59F90E0) ; LDR R9, =SD0_BASE
(starlet-sram-write32 #x074 #xE3A00003) ; MOV R0, #3 (CMD|XFER)
(starlet-sram-write32 #x078 #xE5890034) ; STR R0, [R9, #0x34] (INT_STATUS_EN)
(starlet-sram-write32 #x07C #xE5890038) ; STR R0, [R9, #0x38] (INT_SIGNAL_EN)
(starlet-sram-write32 #x080 #xE59F00DC) ; LDR R0, =SD0_BUF
(starlet-sram-write32 #x084 #xE5890000) ; STR R0, [R9, #0x00] (SDMA_SYSADDR)
(starlet-sram-write32 #x088 #xE59F00E4) ; LDR R0, =00010200h (1x512)
(starlet-sram-write32 #x08C #xE5890004) ; STR R0, [R9, #0x04] (BLKSIZE_BLKCNT)
(starlet-sram-write32 #x090 #xE3A00002) ; MOV R0, #2 (sector 2)
(starlet-sram-write32 #x094 #xE5890008) ; STR R0, [R9, #0x08] (ARGUMENT)
(starlet-sram-write32 #x098 #xE59F00D8) ; LDR R0, =11200013h (CMD17 DMA READ)
(starlet-sram-write32 #x09C #xE589000C) ; STR R0, [R9, #0x0C] (COMMAND)
(starlet-sram-write32 #x0A0 #xE59F90B4) ; LDR R9, =SD1_BASE
(starlet-sram-write32 #x0A4 #xE3A00003) ; MOV R0, #3 (CMD|XFER)
(starlet-sram-write32 #x0A8 #xE5890034) ; STR R0, [R9, #0x34] (INT_STATUS_EN)
(starlet-sram-write32 #x0AC #xE5890038) ; STR R0, [R9, #0x38] (INT_SIGNAL_EN)
(starlet-sram-write32 #x0B0 #xE59F00B0) ; LDR R0, =SD1_BUF
(starlet-sram-write32 #x0B4 #xE5890000) ; STR R0, [R9, #0x00] (SDMA_SYSADDR)
(starlet-sram-write32 #x0B8 #xE59F00B4) ; LDR R0, =00010200h (1x512)
(starlet-sram-write32 #x0BC #xE5890004) ; STR R0, [R9, #0x04] (BLKSIZE_BLKCNT)
(starlet-sram-write32 #x0C0 #xE3A00004) ; MOV R0, #4 (sector 4)
(starlet-sram-write32 #x0C4 #xE5890008) ; STR R0, [R9, #0x08] (ARGUMENT)
(starlet-sram-write32 #x0C8 #xE59F00A8) ; LDR R0, =11200013h (CMD17 DMA READ)
(starlet-sram-write32 #x0CC #xE589000C) ; STR R0, [R9, #0x0C] (COMMAND)
(starlet-sram-write32 #x0D0 #xE59F9070) ; LDR R9, =NAND_BASE
(starlet-sram-write32 #x0D4 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x0D8 #xE5890008) ; STR R0, [R9, #0x08] (NAND_ADDR0)
(starlet-sram-write32 #x0DC #xE3A00003) ; MOV R0, #3 (page 3)
(starlet-sram-write32 #x0E0 #xE589000C) ; STR R0, [R9, #0x0C] (NAND_ADDR1)
(starlet-sram-write32 #x0E4 #xE59F0080) ; LDR R0, =NAND_DATABUF
(starlet-sram-write32 #x0E8 #xE5890010) ; STR R0, [R9, #0x10] (NAND_DATABUF)
(starlet-sram-write32 #x0EC #xE59F007C) ; LDR R0, =NAND_ECCBUF
(starlet-sram-write32 #x0F0 #xE5890014) ; STR R0, [R9, #0x14] (NAND_ECCBUF)
(starlet-sram-write32 #x0F4 #xE59F0080) ; LDR R0, =F0300840h (EXEC|IRQ|ECC|RD|CMD30|2112)
(starlet-sram-write32 #x0F8 #xE5890000) ; STR R0, [R9, #0x00] (NAND_CTRL)
(starlet-sram-write32 #x0FC #xE59F9048) ; LDR R9, =EHCI_BASE
(starlet-sram-write32 #x100 #xE3A00005) ; MOV R0, #5 (USBINT|PCD)
(starlet-sram-write32 #x104 #xE5890018) ; STR R0, [R9, #0x18] (USBINTR)
(starlet-sram-write32 #x108 #xE59F9040) ; LDR R9, =OHCI0_BASE
(starlet-sram-write32 #x10C #xE59F006C) ; LDR R0, =80000002h (MIE|WDH)
(starlet-sram-write32 #x110 #xE5890010) ; STR R0, [R9, #0x10] (HcInterruptEnable)
(starlet-sram-write32 #x114 #xE59F9038) ; LDR R9, =OHCI1_BASE
(starlet-sram-write32 #x118 #xE59F0064) ; LDR R0, =80000040h (MIE|RHSC)
(starlet-sram-write32 #x11C #xE5890010) ; STR R0, [R9, #0x10] (HcInterruptEnable)
(starlet-sram-write32 #x120 #xE321F053) ; MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(starlet-sram-write32 #x124 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x128 #xEE070F90) ; MCR p15,0,R0,c7,c0,4 (WFI)
(starlet-sram-write32 #x12C #xEAFFFFFD) ; B WFI

;; Literal pool at FFFF0140h.
(starlet-sram-write32 #x140 #x10000000) ; L1_TABLE
(starlet-sram-write32 #x144 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x148 #x0D010000) ; NAND_BASE
(starlet-sram-write32 #x14C #x0D040000) ; EHCI_BASE
(starlet-sram-write32 #x150 #x0D050000) ; OHCI0_BASE
(starlet-sram-write32 #x154 #x0D060000) ; OHCI1_BASE
(starlet-sram-write32 #x158 #x0D070000) ; SD0_BASE
(starlet-sram-write32 #x15C #x0D080000) ; SD1_BASE
(starlet-sram-write32 #x160 #x000001F2) ; IRQ_MASK (NAND|EHCI|OHCI0|OHCI1|SD0|SD1)
(starlet-sram-write32 #x164 #x10010000) ; SD0_BUF
(starlet-sram-write32 #x168 #x10010400) ; SD1_BUF
(starlet-sram-write32 #x16C #x10011000) ; NAND_DATABUF
(starlet-sram-write32 #x170 #x10011900) ; NAND_ECCBUF
(starlet-sram-write32 #x174 #x00010200) ; BLK_1X512
(starlet-sram-write32 #x178 #x11200013) ; SDHC_CMD17_DMA_READ
(starlet-sram-write32 #x17C #xF0300840) ; NAND_CMD30_RD_ECC_IRQ_2112B
(starlet-sram-write32 #x180 #x80000002) ; OHCI0_INTENA (MIE|WDH)
(starlet-sram-write32 #x184 #x80000040) ; OHCI1_INTENA (MIE|RHSC)
(starlet-sram-write32 #x188 #xFFFFFFFF) ; ALL_ONES

;; Live Starlet IRQ handler in MEM2 at 10004000h (services all 6 peripherals).
(mem-write 32 #x10004000 #xE59F01F8 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10004004 #xE59F11F8 :le) ; LDR R1, =STATE_BASE
(mem-write 32 #x10004008 #xE5902038 :le) ; LDR R2, [R0, #0x38] (HW_ARMIRQFLAG)
(mem-write 32 #x1000400C #xE5812000 :le) ; STR R2, [R1, #0x00] (initial snapshot)
(mem-write 32 #x10004010 #xE5913008 :le) ; LDR R3, [R1, #0x08]
(mem-write 32 #x10004014 #xE2833001 :le) ; ADD R3, R3, #1
(mem-write 32 #x10004018 #xE5813008 :le) ; STR R3, [R1, #0x08] (irq_entries++)
(mem-write 32 #x1000401C #xE59F31F8 :le) ; LDR R3, =000001F2h
(mem-write 32 #x10004020 #xE5803038 :le) ; STR R3, [R0, #0x38] (premature W1C)
(mem-write 32 #x10004024 #xE5903038 :le) ; LDR R3, [R0, #0x38] (reassert snapshot)
(mem-write 32 #x10004028 #xE5813004 :le) ; STR R3, [R1, #0x04]
(mem-write 32 #x1000402C #xE3120002 :le) ; TST R2, #0x02 (+hw-irq-nand+)
(mem-write 32 #x10004030 #x15914010 :le) ; LDRNE R4, [R1, #0x10]
(mem-write 32 #x10004034 #x12844001 :le) ; ADDNE R4, R4, #1
(mem-write 32 #x10004038 #x15814010 :le) ; STRNE R4, [R1, #0x10]
(mem-write 32 #x1000403C #xE3120010 :le) ; TST R2, #0x10 (+hw-irq-ehci+)
(mem-write 32 #x10004040 #x159F51C0 :le) ; LDRNE R5, =EHCI_BASE
(mem-write 32 #x10004044 #x15954014 :le) ; LDRNE R4, [R5, #0x14] (USBSTS)
(mem-write 32 #x10004048 #x15814030 :le) ; STRNE R4, [R1, #0x30]
(mem-write 32 #x1000404C #x13A0403F :le) ; MOVNE R4, #0x3F
(mem-write 32 #x10004050 #x15854014 :le) ; STRNE R4, [R5, #0x14] (USBSTS W1C)
(mem-write 32 #x10004054 #x15914014 :le) ; LDRNE R4, [R1, #0x14]
(mem-write 32 #x10004058 #x12844001 :le) ; ADDNE R4, R4, #1
(mem-write 32 #x1000405C #x15814014 :le) ; STRNE R4, [R1, #0x14]
(mem-write 32 #x10004060 #xE3120020 :le) ; TST R2, #0x20 (+hw-irq-ohci0+)
(mem-write 32 #x10004064 #x159F51A0 :le) ; LDRNE R5, =OHCI0_BASE
(mem-write 32 #x10004068 #x1595400C :le) ; LDRNE R4, [R5, #0x0C] (HcInterruptStatus)
(mem-write 32 #x1000406C #x15814034 :le) ; STRNE R4, [R1, #0x34]
(mem-write 32 #x10004070 #x1585400C :le) ; STRNE R4, [R5, #0x0C] (W1C)
(mem-write 32 #x10004074 #x15914018 :le) ; LDRNE R4, [R1, #0x18]
(mem-write 32 #x10004078 #x12844001 :le) ; ADDNE R4, R4, #1
(mem-write 32 #x1000407C #x15814018 :le) ; STRNE R4, [R1, #0x18]
(mem-write 32 #x10004080 #xE3120040 :le) ; TST R2, #0x40 (+hw-irq-ohci1+)
(mem-write 32 #x10004084 #x159F5184 :le) ; LDRNE R5, =OHCI1_BASE
(mem-write 32 #x10004088 #x1595400C :le) ; LDRNE R4, [R5, #0x0C] (HcInterruptStatus)
(mem-write 32 #x1000408C #x15814038 :le) ; STRNE R4, [R1, #0x38]
(mem-write 32 #x10004090 #x1585400C :le) ; STRNE R4, [R5, #0x0C] (W1C)
(mem-write 32 #x10004094 #x1591401C :le) ; LDRNE R4, [R1, #0x1C]
(mem-write 32 #x10004098 #x12844001 :le) ; ADDNE R4, R4, #1
(mem-write 32 #x1000409C #x1581401C :le) ; STRNE R4, [R1, #0x1C]
(mem-write 32 #x100040A0 #xE3120080 :le) ; TST R2, #0x80 (+hw-irq-sd0+)
(mem-write 32 #x100040A4 #x159F5168 :le) ; LDRNE R5, =SD0_BASE
(mem-write 32 #x100040A8 #x15954030 :le) ; LDRNE R4, [R5, #0x30] (INT_STATUS)
(mem-write 32 #x100040AC #x1581403C :le) ; STRNE R4, [R1, #0x3C]
(mem-write 32 #x100040B0 #x15854030 :le) ; STRNE R4, [R5, #0x30] (W1C)
(mem-write 32 #x100040B4 #x15914020 :le) ; LDRNE R4, [R1, #0x20]
(mem-write 32 #x100040B8 #x12844001 :le) ; ADDNE R4, R4, #1
(mem-write 32 #x100040BC #x15814020 :le) ; STRNE R4, [R1, #0x20]
(mem-write 32 #x100040C0 #xE3120C01 :le) ; TST R2, #0x100 (+hw-irq-sd1+)
(mem-write 32 #x100040C4 #x159F514C :le) ; LDRNE R5, =SD1_BASE
(mem-write 32 #x100040C8 #x15954030 :le) ; LDRNE R4, [R5, #0x30] (INT_STATUS)
(mem-write 32 #x100040CC #x15814040 :le) ; STRNE R4, [R1, #0x40]
(mem-write 32 #x100040D0 #x15854030 :le) ; STRNE R4, [R5, #0x30] (W1C)
(mem-write 32 #x100040D4 #x15914024 :le) ; LDRNE R4, [R1, #0x24]
(mem-write 32 #x100040D8 #x12844001 :le) ; ADDNE R4, R4, #1
(mem-write 32 #x100040DC #x15814024 :le) ; STRNE R4, [R1, #0x24]
(mem-write 32 #x100040E0 #xE25EF004 :le) ; SUBS PC, LR, #4 (return from IRQ)

;; IRQ handler literal pool at 10004200h.
(mem-write 32 #x10004200 #x0D800000 :le) ; HW_BASE
(mem-write 32 #x10004204 #x10005000 :le) ; STATE_BASE
(mem-write 32 #x10004208 #x0D040000 :le) ; EHCI_BASE
(mem-write 32 #x1000420C #x0D050000 :le) ; OHCI0_BASE
(mem-write 32 #x10004210 #x0D060000 :le) ; OHCI1_BASE
(mem-write 32 #x10004214 #x0D070000 :le) ; SD0_BASE
(mem-write 32 #x10004218 #x0D080000 :le) ; SD1_BASE
(mem-write 32 #x1000421C #x000001F2 :le) ; IRQ_MASK

(starlet-step 256)

(let ((sctlr (aref (arm-cp15 *starlet*) +cp15-control+)))
  (declare (type u32 sctlr))
  (format t "starlet-init: mmu=~D be=~D faults=~D entries=~D~%"
          (logand sctlr 1)
          (if (/= (logand sctlr #x80) 0) 1 0)
          *starlet-mmu-faults*
          (read-le32-mem2 #x10005008))
  (format t "irq-storm: initial=~8,'0X reassert=~8,'0X armirq=~8,'0X ppcirq=~8,'0X~%"
          (read-le32-mem2 #x10005000)
          (read-le32-mem2 #x10005004)
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030))
  (format t "irq-counts: nand=~D ehci=~D ohci0=~D ohci1=~D sd0=~D sd1=~D~%"
          (read-le32-mem2 #x10005010)
          (read-le32-mem2 #x10005014)
          (read-le32-mem2 #x10005018)
          (read-le32-mem2 #x1000501C)
          (read-le32-mem2 #x10005020)
          (read-le32-mem2 #x10005024))
  (format t "periph-sts: ehci=~8,'0X ohci0=~8,'0X ohci1=~8,'0X sd0=~8,'0X sd1=~8,'0X~%"
          (read-le32-mem2 #x10005030)
          (read-le32-mem2 #x10005034)
          (read-le32-mem2 #x10005038)
          (read-le32-mem2 #x1000503C)
          (read-le32-mem2 #x10005040))
  (format t "nand-dma: data=~8,'0X/~8,'0X ecc=~8,'0X~%"
          (sys.gc::gc-read32 #x10011000)
          (sys.gc::gc-read32 #x100117FC)
          (sys.gc::gc-read32 #x10011900))
  (format t "sdhc-dma: sd0=~8,'0X/~8,'0X sys0=~8,'0X blk0=~8,'0X sd1=~8,'0X/~8,'0X sys1=~8,'0X blk1=~8,'0X~%"
          (sys.gc::gc-read32 #x10010000)
          (sys.gc::gc-read32 #x100101FC)
          (sys.gc::hw-read32 #x70000)
          (sys.gc::hw-read32 #x70004)
          (sys.gc::gc-read32 #x10010400)
          (sys.gc::gc-read32 #x100105FC)
          (sys.gc::hw-read32 #x80000)
          (sys.gc::hw-read32 #x80004))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
