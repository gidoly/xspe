;;;; starlet_lle_batch87.lisp - Wii LLE Batch 87: Starlet ARM926EJ-S Banked Modes,
;;;; MRS/MSR SPSR_fsxc, Exception Priorities (FIQ > IRQ), and 3-Deep Nested
;;;; USR -> SWI (SVC) -> IRQ -> FIQ Recovery with MMU + HIVECS.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers:
;;;;   1. All 7 ARMv5TEJ processor modes (USR/SYS/FIQ/IRQ/SVC/ABT/UND): banked SP/LR,
;;;;      FIQ banked R8 vs non-FIQ R8, MRS/MSR SPSR_fsxc and partial SPSR_f writes,
;;;;      and USR sharing SYS SP/LR and non-FIQ R8.
;;;;   2. MMU + HIVECS (FFFF0000h): UND (UDF), PABT (BKPT), and simultaneous
;;;;      FIQ (IPC bit 30) + IRQ (GPIO bit 11) priority ordering (FIQ taken first,
;;;;      masks I+F; IRQ taken second, masks I while keeping F=0).
;;;;   3. Full 3-deep nested exception recovery under MMU + HIVECS:
;;;;      USR -> SWI (SVC) -> IRQ (GPIO) -> FIQ (IPC) -> IRQ -> SVC -> USR,
;;;;      verifying exact entry/exit sequence (1..6), CPSR/SPSR, banked SP/LR/R8.
;;;;
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

;; ---- Part 1: All 7 ARMv5TEJ modes, banked SP/LR/R8 & MRS/MSR SPSR_fsxc ----
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32-raw #x18C #x00001000) ; HW_BOOT0: map low SRAM at FFFF0000h

(starlet-sram-write32 #x000 #xE59F7178) ; LDR R7, log
(starlet-sram-write32 #x004 #xE59F8178) ; LDR R8, r8n (non-FIQ)
(starlet-sram-write32 #x008 #xE59FD194) ; LDR SP, sp_s (SVC)
(starlet-sram-write32 #x00C #xE59FE194) ; LDR LR, lr_s (SVC)
(starlet-sram-write32 #x010 #xE59F01B0) ; LDR R0, spsr_s
(starlet-sram-write32 #x014 #xE16FF000) ; MSR SPSR_fsxc, R0 (SVC)
(starlet-sram-write32 #x018 #xE321F0DF) ; MSR CPSR_c, #0xDF (SYS)
(starlet-sram-write32 #x01C #xE59FD168) ; LDR SP, sp_u (SYS)
(starlet-sram-write32 #x020 #xE59FE168) ; LDR LR, lr_u (SYS)
(starlet-sram-write32 #x024 #xE321F0D1) ; MSR CPSR_c, #0xD1 (FIQ)
(starlet-sram-write32 #x028 #xE59F8158) ; LDR R8, r8f (FIQ)
(starlet-sram-write32 #x02C #xE59FD160) ; LDR SP, sp_f (FIQ)
(starlet-sram-write32 #x030 #xE59FE160) ; LDR LR, lr_f (FIQ)
(starlet-sram-write32 #x034 #xE59F0180) ; LDR R0, spsr_f1
(starlet-sram-write32 #x038 #xE16FF000) ; MSR SPSR_fsxc, R0 (FIQ)
(starlet-sram-write32 #x03C #xE59F017C) ; LDR R0, spsr_f2
(starlet-sram-write32 #x040 #xE168F000) ; MSR SPSR_f, R0 (only f-byte -> 50000010h)
(starlet-sram-write32 #x044 #xE14F1000) ; MRS R1, SPSR (FIQ)
(starlet-sram-write32 #x048 #xE5871000) ; STR R1, [R7, #0x00] (spsr_fiq)
(starlet-sram-write32 #x04C #xE5878004) ; STR R8, [R7, #0x04] (r8_fiq)
(starlet-sram-write32 #x050 #xE321F0D2) ; MSR CPSR_c, #0xD2 (IRQ)
(starlet-sram-write32 #x054 #xE59FD140) ; LDR SP, sp_i (IRQ)
(starlet-sram-write32 #x058 #xE59FE140) ; LDR LR, lr_i (IRQ)
(starlet-sram-write32 #x05C #xE59F0160) ; LDR R0, spsr_i
(starlet-sram-write32 #x060 #xE16FF000) ; MSR SPSR_fsxc, R0 (IRQ)
(starlet-sram-write32 #x064 #xE321F0D7) ; MSR CPSR_c, #0xD7 (ABT)
(starlet-sram-write32 #x068 #xE59FD13C) ; LDR SP, sp_a (ABT)
(starlet-sram-write32 #x06C #xE59FE13C) ; LDR LR, lr_a (ABT)
(starlet-sram-write32 #x070 #xE59F0154) ; LDR R0, spsr_a
(starlet-sram-write32 #x074 #xE16FF000) ; MSR SPSR_fsxc, R0 (ABT)
(starlet-sram-write32 #x078 #xE321F0DB) ; MSR CPSR_c, #0xDB (UND)
(starlet-sram-write32 #x07C #xE59FD130) ; LDR SP, sp_n (UND)
(starlet-sram-write32 #x080 #xE59FE130) ; LDR LR, lr_n (UND)
(starlet-sram-write32 #x084 #xE59F0144) ; LDR R0, spsr_n
(starlet-sram-write32 #x088 #xE16FF000) ; MSR SPSR_fsxc, R0 (UND)
(starlet-sram-write32 #x08C #xE587D028) ; STR SP_und, [R7, #0x28]
(starlet-sram-write32 #x090 #xE587E02C) ; STR LR_und, [R7, #0x2C]
(starlet-sram-write32 #x094 #xE14F1000) ; MRS R1, SPSR (UND)
(starlet-sram-write32 #x098 #xE5871030) ; STR SPSR_und, [R7, #0x30]
(starlet-sram-write32 #x09C #xE321F0D7) ; MSR CPSR_c, #0xD7 (ABT)
(starlet-sram-write32 #x0A0 #xE587D020) ; STR SP_abt, [R7, #0x20]
(starlet-sram-write32 #x0A4 #xE587E024) ; STR LR_abt, [R7, #0x24]
(starlet-sram-write32 #x0A8 #xE14F1000) ; MRS R1, SPSR (ABT)
(starlet-sram-write32 #x0AC #xE5871034) ; STR SPSR_abt, [R7, #0x34]
(starlet-sram-write32 #x0B0 #xE321F0D2) ; MSR CPSR_c, #0xD2 (IRQ)
(starlet-sram-write32 #x0B4 #xE587D010) ; STR SP_irq, [R7, #0x10]
(starlet-sram-write32 #x0B8 #xE587E014) ; STR LR_irq, [R7, #0x14]
(starlet-sram-write32 #x0BC #xE14F1000) ; MRS R1, SPSR (IRQ)
(starlet-sram-write32 #x0C0 #xE5871038) ; STR SPSR_irq, [R7, #0x38]
(starlet-sram-write32 #x0C4 #xE321F0D3) ; MSR CPSR_c, #0xD3 (SVC)
(starlet-sram-write32 #x0C8 #xE587D018) ; STR SP_svc, [R7, #0x18]
(starlet-sram-write32 #x0CC #xE587E01C) ; STR LR_svc, [R7, #0x1C]
(starlet-sram-write32 #x0D0 #xE14F1000) ; MRS R1, SPSR (SVC)
(starlet-sram-write32 #x0D4 #xE587103C) ; STR SPSR_svc, [R7, #0x3C]
(starlet-sram-write32 #x0D8 #xE321F0D1) ; MSR CPSR_c, #0xD1 (FIQ)
(starlet-sram-write32 #x0DC #xE587D008) ; STR SP_fiq, [R7, #0x08]
(starlet-sram-write32 #x0E0 #xE587E00C) ; STR LR_fiq, [R7, #0x0C]
(starlet-sram-write32 #x0E4 #xE321F0D0) ; MSR CPSR_c, #0xD0 (USR)
(starlet-sram-write32 #x0E8 #xE587D040) ; STR SP_usr, [R7, #0x40]
(starlet-sram-write32 #x0EC #xE587E044) ; STR LR_usr, [R7, #0x44]
(starlet-sram-write32 #x0F0 #xE5878048) ; STR R8_usr, [R7, #0x48]
(starlet-sram-write32 #x0F4 #xE10F1000) ; MRS R1, CPSR (USR)
(starlet-sram-write32 #x0F8 #xE587104C) ; STR CPSR_usr, [R7, #0x4C]
(starlet-sram-write32 #x0FC #xE59F00D0) ; LDR R0, done
(starlet-sram-write32 #x100 #xE5870050) ; STR done, [R7, #0x50]
(starlet-sram-write32 #x104 #xEAFFFFFE) ; B .
(starlet-sram-write32 #x180 #x00100000) ; LOG_BASE
(starlet-sram-write32 #x184 #x80000008) ; R8 non-FIQ
(starlet-sram-write32 #x188 #xF0000008) ; R8 FIQ
(starlet-sram-write32 #x18C #x00100100) ; SP USR/SYS
(starlet-sram-write32 #x190 #x0010010E) ; LR USR/SYS
(starlet-sram-write32 #x194 #x00100200) ; SP FIQ
(starlet-sram-write32 #x198 #x0010020E) ; LR FIQ
(starlet-sram-write32 #x19C #x00100300) ; SP IRQ
(starlet-sram-write32 #x1A0 #x0010030E) ; LR IRQ
(starlet-sram-write32 #x1A4 #x00100400) ; SP SVC
(starlet-sram-write32 #x1A8 #x0010040E) ; LR SVC
(starlet-sram-write32 #x1AC #x00100500) ; SP ABT
(starlet-sram-write32 #x1B0 #x0010050E) ; LR ABT
(starlet-sram-write32 #x1B4 #x00100600) ; SP UND
(starlet-sram-write32 #x1B8 #x0010060E) ; LR UND
(starlet-sram-write32 #x1BC #xA0000010) ; SPSR_fiq initial (NZ=10, USR)
(starlet-sram-write32 #x1C0 #x50000000) ; SPSR_fiq f-mask update (ZC=11)
(starlet-sram-write32 #x1C4 #x20000013) ; SPSR_irq (SVC)
(starlet-sram-write32 #x1C8 #x40000010) ; SPSR_svc (USR)
(starlet-sram-write32 #x1CC #x8000001F) ; SPSR_abt (SYS)
(starlet-sram-write32 #x1D0 #x60000012) ; SPSR_und (IRQ)
(starlet-sram-write32 #x1D4 #x87000001) ; PART1_DONE

(starlet-step 100)

(format t "modes: sf ~8,'0X r8f ~8,'0X fiq ~8,'0X/~8,'0X irq ~8,'0X/~8,'0X svc ~8,'0X/~8,'0X abt ~8,'0X/~8,'0X und ~8,'0X/~8,'0X~%"
        (arm-bus-read32 #x00100000)
        (arm-bus-read32 #x00100004)
        (arm-bus-read32 #x00100008)
        (arm-bus-read32 #x0010000C)
        (arm-bus-read32 #x00100010)
        (arm-bus-read32 #x00100014)
        (arm-bus-read32 #x00100018)
        (arm-bus-read32 #x0010001C)
        (arm-bus-read32 #x00100020)
        (arm-bus-read32 #x00100024)
        (arm-bus-read32 #x00100028)
        (arm-bus-read32 #x0010002C))
(format t "spsr-usr: u ~8,'0X a ~8,'0X i ~8,'0X s ~8,'0X usr ~8,'0X/~8,'0X r8u ~8,'0X cpsr ~8,'0X done ~8,'0X~%"
        (arm-bus-read32 #x00100030)
        (arm-bus-read32 #x00100034)
        (arm-bus-read32 #x00100038)
        (arm-bus-read32 #x0010003C)
        (arm-bus-read32 #x00100040)
        (arm-bus-read32 #x00100044)
        (arm-bus-read32 #x00100048)
        (arm-bus-read32 #x0010004C)
        (arm-bus-read32 #x00100050))

;; ---- Part 2: MMU + HIVECS UND, PABT (BKPT), and FIQ > IRQ Priority ----
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32-raw #x18C #x00001000) ; HW_BOOT0: map low SRAM at FFFF0000h

;; L1 table at 00004000h (1 MiB sections, domain 0, AP=3 RW)
(arm-bus-write32 #x00004000 #x00000C02) ; VA 00000000h -> PA 00000000h
(arm-bus-write32 #x00004004 #x00100C02) ; VA 00100000h -> PA 00100000h
(arm-bus-write32 #x00004360 #x0D800C02) ; VA 0D800000h -> PA 0D800000h
(arm-bus-write32 #x00007FFC #xFFF00C02) ; VA FFF00000h -> PA FFF00000h

;; Pre-latch GPIO pin 4 (IRQ bit 11) and IPC X1+IY1 (FIQ bit 30)
(starlet-mmio-write32 #x0D8000E4 #x00000000) ; HW_GPIO_DIR: all inputs
(starlet-mmio-write32 #x0D8000EC #x00000010) ; HW_GPIO_INTLVL: pin 4 active high
(starlet-mmio-write32 #x0D8000F4 #x00000010) ; HW_GPIO_INTMASK: enable pin 4
(sys.gc::hw-gpio-drive #x00000010 #x00000010)
(starlet-mmio-write32 #x0D80000C #x00000010) ; Starlet sets IX1 first
(sys.gc::gc-write32 #x0D000004 #x00000001)   ; Broadway sets IPC X1 -> latches IPC bit 30

(starlet-sram-write32 #x000 #xEA000006) ; B reset_entry (0x020)
(starlet-sram-write32 #x004 #xEA000019) ; B und_handler (0x070)
(starlet-sram-write32 #x008 #xEAFFFFFE) ; B . (unused SVC)
(starlet-sram-write32 #x00C #xEA00001F) ; B pabt_handler (0x090)
(starlet-sram-write32 #x010 #xEAFFFFFE) ; B . (unused DABT)
(starlet-sram-write32 #x014 #xEAFFFFFE) ; B . (reserved)
(starlet-sram-write32 #x018 #xEA000024) ; B irq_handler (0x0B0)
(starlet-sram-write32 #x01C #xEA000031) ; B fiq_handler (0x0E8)
(starlet-sram-write32 #x020 #xE59F7118) ; LDR R7, log
(starlet-sram-write32 #x024 #xE59F6118) ; LDR R6, hw_base
(starlet-sram-write32 #x028 #xE59F011C) ; LDR R0, ttbr
(starlet-sram-write32 #x02C #xEE020F10) ; MCR p15,0,R0,c2,c0,0 (TTBR0)
(starlet-sram-write32 #x030 #xE59F0118) ; LDR R0, dacr
(starlet-sram-write32 #x034 #xEE030F10) ; MCR p15,0,R0,c3,c0,0 (DACR)
(starlet-sram-write32 #x038 #xE59F0108) ; LDR R0, sctlr
(starlet-sram-write32 #x03C #xEE010F10) ; MCR p15,0,R0,c1,c0,0 (SCTLR M=1, V=1)
(starlet-sram-write32 #x040 #xE3A05000) ; MOV R10, #0 (seq counter)
(starlet-sram-write32 #x044 #xE7F000F0) ; UDF (enters FFFF0004h UND)
(starlet-sram-write32 #x048 #xE1200172) ; BKPT #0x12 (enters FFFF000Ch ABT)
(starlet-sram-write32 #x04C #xE59F0100) ; LDR R0, irq_gpio
(starlet-sram-write32 #x050 #xE586003C) ; STR R0, [R6, #0x3C] (HW_ARMIRQMASK = GPIO)
(starlet-sram-write32 #x054 #xE59F00FC) ; LDR R0, irq_ipc
(starlet-sram-write32 #x058 #xE5860040) ; STR R0, [R6, #0x40] (HW_ARMFIQMASK = IPC)
(starlet-sram-write32 #x05C #xE321F013) ; MSR CPSR_c, #0x13 (SVC, I=0, F=0 -> FIQ then IRQ!)
(starlet-sram-write32 #x060 #xE59F00F4) ; LDR R0, done
(starlet-sram-write32 #x064 #xE587003C) ; STR done, [R7, #0x3C]
(starlet-sram-write32 #x068 #xEAFFFFFE) ; B .
(starlet-sram-write32 #x070 #xE10F0000) ; MRS R0, CPSR (UND)
(starlet-sram-write32 #x074 #xE5870000) ; STR CPSR_und, [R7, #0x00]
(starlet-sram-write32 #x078 #xE14F0000) ; MRS R0, SPSR (UND)
(starlet-sram-write32 #x07C #xE5870004) ; STR SPSR_und, [R7, #0x04]
(starlet-sram-write32 #x080 #xE587E008) ; STR LR_und, [R7, #0x08]
(starlet-sram-write32 #x084 #xE1B0F00E) ; MOVS PC, LR
(starlet-sram-write32 #x090 #xE10F0000) ; MRS R0, CPSR (ABT)
(starlet-sram-write32 #x094 #xE587000C) ; STR CPSR_abt, [R7, #0x0C]
(starlet-sram-write32 #x098 #xE14F0000) ; MRS R0, SPSR (ABT)
(starlet-sram-write32 #x09C #xE5870010) ; STR SPSR_abt, [R7, #0x10]
(starlet-sram-write32 #x0A0 #xE587E014) ; STR LR_abt, [R7, #0x14]
(starlet-sram-write32 #x0A4 #xE25EF000) ; SUBS PC, LR, #0 (skip BKPT)
(starlet-sram-write32 #x0B0 #xE2855001) ; ADD R10, R10, #1
(starlet-sram-write32 #x0B4 #xE587502C) ; STR seq, [R7, #0x2C] (irq seq = 2)
(starlet-sram-write32 #x0B8 #xE10F0000) ; MRS R0, CPSR (IRQ)
(starlet-sram-write32 #x0BC #xE5870030) ; STR CPSR_irq, [R7, #0x30]
(starlet-sram-write32 #x0C0 #xE587E034) ; STR LR_irq, [R7, #0x34]
(starlet-sram-write32 #x0C4 #xE3A00010) ; MOV R0, #0x10
(starlet-sram-write32 #x0C8 #xE58600F0) ; STR R0, [R6, #0xF0] (W1C HW_GPIO_INTFLAG)
(starlet-sram-write32 #x0CC #xE59F0080) ; LDR R0, irq_gpio
(starlet-sram-write32 #x0D0 #xE5860038) ; STR R0, [R6, #0x38] (W1C HW_ARMIRQFLAG GPIO)
(starlet-sram-write32 #x0D4 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x0D8 #xE586003C) ; STR R0, [R6, #0x3C] (mask IRQ)
(starlet-sram-write32 #x0DC #xE25EF004) ; SUBS PC, LR, #4
(starlet-sram-write32 #x0E8 #xE2855001) ; ADD R10, R10, #1
(starlet-sram-write32 #x0EC #xE5875018) ; STR seq, [R7, #0x18] (fiq seq = 1)
(starlet-sram-write32 #x0F0 #xE10F0000) ; MRS R0, CPSR (FIQ)
(starlet-sram-write32 #x0F4 #xE587001C) ; STR CPSR_fiq, [R7, #0x1C]
(starlet-sram-write32 #x0F8 #xE14F0000) ; MRS R0, SPSR (FIQ)
(starlet-sram-write32 #x0FC #xE5870020) ; STR SPSR_fiq, [R7, #0x20]
(starlet-sram-write32 #x100 #xE587E024) ; STR LR_fiq, [R7, #0x24]
(starlet-sram-write32 #x104 #xE3A00001) ; MOV R0, #0x01 (W1C X1)
(starlet-sram-write32 #x108 #xE586000C) ; STR R0, [R6, #0x0C] (HW_IPC_ARMCTRL clear X1)
(starlet-sram-write32 #x10C #xE59F0044) ; LDR R0, irq_ipc
(starlet-sram-write32 #x110 #xE5860038) ; STR R0, [R6, #0x38] (W1C HW_ARMIRQFLAG IPC)
(starlet-sram-write32 #x114 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x118 #xE5860040) ; STR R0, [R6, #0x40] (mask FIQ)
(starlet-sram-write32 #x11C #xE25EF004) ; SUBS PC, LR, #4
(starlet-sram-write32 #x140 #x00100000) ; LOG_BASE
(starlet-sram-write32 #x144 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x148 #x00002001) ; SCTLR: HIVECS=1, MMU=1
(starlet-sram-write32 #x14C #x00004000) ; TTBR0: L1 table
(starlet-sram-write32 #x150 #x00000001) ; DACR: domain 0 client
(starlet-sram-write32 #x154 #x00000800) ; +hw-irq-arm-gpio+ (bit 11)
(starlet-sram-write32 #x158 #x40000000) ; +hw-irq-ipc+ (bit 30)
(starlet-sram-write32 #x15C #x87000002) ; PART2_DONE

(starlet-step 80)

(format t "exc: und ~8,'0X/~8,'0X/~8,'0X pabt ~8,'0X/~8,'0X/~8,'0X fiq ~D/~8,'0X/~8,'0X/~8,'0X irq ~D/~8,'0X/~8,'0X done ~8,'0X~%"
        (arm-bus-read32 #x00100000)
        (arm-bus-read32 #x00100004)
        (arm-bus-read32 #x00100008)
        (arm-bus-read32 #x0010000C)
        (arm-bus-read32 #x00100010)
        (arm-bus-read32 #x00100014)
        (arm-bus-read32 #x00100018)
        (arm-bus-read32 #x0010001C)
        (arm-bus-read32 #x00100020)
        (arm-bus-read32 #x00100024)
        (arm-bus-read32 #x0010002C)
        (arm-bus-read32 #x00100030)
        (arm-bus-read32 #x00100034)
        (arm-bus-read32 #x0010003C))

;; ---- Part 3: Full 3-Deep Nested USR -> SWI (SVC) -> IRQ -> FIQ -> IRQ -> SVC -> USR ----
(gc-reset)
(starlet-reset)
(starlet-set-ipc-lle 1)
(sys.gc::hw-write32-raw #x18C #x00001000) ; HW_BOOT0: map low SRAM at FFFF0000h

;; L1 table at 00004000h (1 MiB sections, domain 0, AP=3 RW)
(arm-bus-write32 #x00004000 #x00000C02) ; VA 00000000h -> PA 00000000h
(arm-bus-write32 #x00004004 #x00100C02) ; VA 00100000h -> PA 00100000h
(arm-bus-write32 #x00004360 #x0D800C02) ; VA 0D800000h -> PA 0D800000h
(arm-bus-write32 #x00007FFC #xFFF00C02) ; VA FFF00000h -> PA FFF00000h

;; Pre-latch GPIO pin 4 (IRQ bit 11) and Broadway IPC X1 (FIQ triggered inside IRQ when IY1 enabled)
(starlet-mmio-write32 #x0D8000E4 #x00000000) ; HW_GPIO_DIR: all inputs
(starlet-mmio-write32 #x0D8000EC #x00000010) ; HW_GPIO_INTLVL: pin 4 active high
(starlet-mmio-write32 #x0D8000F4 #x00000010) ; HW_GPIO_INTMASK: enable pin 4
(sys.gc::hw-gpio-drive #x00000010 #x00000010)
(starlet-mmio-write32 #x0D80000C #x00000010) ; Starlet sets IX1 first
(sys.gc::gc-write32 #x0D000004 #x00000001)   ; Broadway sets IPC X1 -> latches bit 30 (masked until IRQ unmasks FIQ)

(starlet-sram-write32 #x000 #xEA000006) ; B reset_entry (0x020)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; B .
(starlet-sram-write32 #x008 #xEA000024) ; B svc_handler (0x0A0)
(starlet-sram-write32 #x00C #xEAFFFFFE) ; B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; B .
(starlet-sram-write32 #x018 #xEA000034) ; B irq_handler (0x0F0)
(starlet-sram-write32 #x01C #xEA000047) ; B fiq_handler (0x140)
(starlet-sram-write32 #x020 #xE59F7178) ; LDR R7, log
(starlet-sram-write32 #x024 #xE59F6178) ; LDR R6, hw_base
(starlet-sram-write32 #x028 #xE59F81A0) ; LDR R8, r8_usr
(starlet-sram-write32 #x02C #xE59FD190) ; LDR SP_svc
(starlet-sram-write32 #x030 #xE321F0D2) ; MSR CPSR_c, #0xD2 (IRQ)
(starlet-sram-write32 #x034 #xE59FD18C) ; LDR SP_irq
(starlet-sram-write32 #x038 #xE321F0D1) ; MSR CPSR_c, #0xD1 (FIQ)
(starlet-sram-write32 #x03C #xE59FD188) ; LDR SP_fiq
(starlet-sram-write32 #x040 #xE59F818C) ; LDR R8, r8_fiq
(starlet-sram-write32 #x044 #xE321F0D3) ; MSR CPSR_c, #0xD3 (SVC)
(starlet-sram-write32 #x048 #xE59F015C) ; LDR R0, ttbr
(starlet-sram-write32 #x04C #xEE020F10) ; MCR p15,0,R0,c2,c0,0 (TTBR0)
(starlet-sram-write32 #x050 #xE59F0158) ; LDR R0, dacr
(starlet-sram-write32 #x054 #xEE030F10) ; MCR p15,0,R0,c3,c0,0 (DACR)
(starlet-sram-write32 #x058 #xE59F0148) ; LDR R0, sctlr
(starlet-sram-write32 #x05C #xEE010F10) ; MCR p15,0,R0,c1,c0,0 (SCTLR M=1, V=1)
(starlet-sram-write32 #x060 #xE3A05000) ; MOV R10, #0 (trace seq)
(starlet-sram-write32 #x064 #xE321F010) ; MSR CPSR_c, #0x10 (USR, I=0, F=0)
(starlet-sram-write32 #x068 #xE59FD14C) ; LDR SP_usr
(starlet-sram-write32 #x06C #xE59FE14C) ; LDR LR_usr
(starlet-sram-write32 #x070 #xEF000042) ; SWI #0x42 (USR -> SVC)
(starlet-sram-write32 #x074 #xE2855001) ; ADD R10, R10, #1 (seq=6: USR resume)
(starlet-sram-write32 #x078 #xE10F0000) ; MRS R0, CPSR (USR restored)
(starlet-sram-write32 #x07C #xE5870028) ; STR CPSR_usr, [R7, #0x28]
(starlet-sram-write32 #x080 #xE587D02C) ; STR SP_usr, [R7, #0x2C]
(starlet-sram-write32 #x084 #xE587E030) ; STR LR_usr, [R7, #0x30]
(starlet-sram-write32 #x088 #xE5878034) ; STR R8_usr, [R7, #0x34]
(starlet-sram-write32 #x08C #xE5875038) ; STR trace_seq, [R7, #0x38] (expect 6)
(starlet-sram-write32 #x090 #xE59F0140) ; LDR R0, done
(starlet-sram-write32 #x094 #xE587003C) ; STR done, [R7, #0x3C]
(starlet-sram-write32 #x098 #xEAFFFFFE) ; B .
(starlet-sram-write32 #x0A0 #xE2855001) ; ADD R10, R10, #1 (seq=1: SVC enter)
(starlet-sram-write32 #x0A4 #xE5875000) ; STR seq, [R7, #0x00]
(starlet-sram-write32 #x0A8 #xE10F0000) ; MRS R0, CPSR (SVC)
(starlet-sram-write32 #x0AC #xE5870004) ; STR CPSR_svc, [R7, #0x04]
(starlet-sram-write32 #x0B0 #xE14F0000) ; MRS R0, SPSR (SVC)
(starlet-sram-write32 #x0B4 #xE5870008) ; STR SPSR_svc, [R7, #0x08]
(starlet-sram-write32 #x0B8 #xE59F00F4) ; LDR R0, irq_gpio
(starlet-sram-write32 #x0BC #xE586003C) ; STR R0, [R6, #0x3C] (unmask GPIO IRQ)
(starlet-sram-write32 #x0C0 #xE321F013) ; MSR CPSR_c, #0x13 (SVC, enable IRQ -> preempts!)
(starlet-sram-write32 #x0C4 #xE2855001) ; ADD R10, R10, #1 (seq=5: SVC exit)
(starlet-sram-write32 #x0C8 #xE5875020) ; STR seq, [R7, #0x20]
(starlet-sram-write32 #x0CC #xE587D024) ; STR SP_svc_after, [R7, #0x24]
(starlet-sram-write32 #x0D0 #xE1B0F00E) ; MOVS PC, LR (SVC -> USR)
(starlet-sram-write32 #x0F0 #xE2855001) ; ADD R10, R10, #1 (seq=2: IRQ enter)
(starlet-sram-write32 #x0F4 #xE587500C) ; STR seq, [R7, #0x0C]
(starlet-sram-write32 #x0F8 #xE10F0000) ; MRS R0, CPSR (IRQ: I=1, F=0)
(starlet-sram-write32 #x0FC #xE5870010) ; STR CPSR_irq, [R7, #0x10]
(starlet-sram-write32 #x100 #xE3A00010) ; MOV R0, #0x10 (IY1)
(starlet-sram-write32 #x104 #xE586000C) ; STR R0, [R6, #0x0C] (HW_IPC_ARMCTRL IY1=1)
(starlet-sram-write32 #x108 #xE59F00A8) ; LDR R0, irq_ipc
(starlet-sram-write32 #x10C #xE5860040) ; STR R0, [R6, #0x40] (HW_ARMFIQMASK = IPC -> FIQ preempts!)
(starlet-sram-write32 #x110 #xE2855001) ; ADD R10, R10, #1 (seq=4: IRQ exit)
(starlet-sram-write32 #x114 #xE587501C) ; STR seq, [R7, #0x1C]
(starlet-sram-write32 #x118 #xE3A00010) ; MOV R0, #0x10
(starlet-sram-write32 #x11C #xE58600F0) ; STR R0, [R6, #0xF0] (W1C HW_GPIO_INTFLAG)
(starlet-sram-write32 #x120 #xE59F008C) ; LDR R0, irq_gpio
(starlet-sram-write32 #x124 #xE5860038) ; STR R0, [R6, #0x38] (W1C HW_ARMIRQFLAG GPIO)
(starlet-sram-write32 #x128 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x12C #xE586003C) ; STR R0, [R6, #0x3C] (mask IRQ)
(starlet-sram-write32 #x130 #xE25EF004) ; SUBS PC, LR, #4 (IRQ -> SVC)
(starlet-sram-write32 #x140 #xE2855001) ; ADD R10, R10, #1 (seq=3: FIQ enter)
(starlet-sram-write32 #x144 #xE5875014) ; STR seq, [R7, #0x14]
(starlet-sram-write32 #x148 #xE10F0000) ; MRS R0, CPSR (FIQ: I=1, F=1)
(starlet-sram-write32 #x14C #xE5870018) ; STR CPSR_fiq, [R7, #0x18]
(starlet-sram-write32 #x150 #xE3A00001) ; MOV R0, #0x01 (W1C X1)
(starlet-sram-write32 #x154 #xE586000C) ; STR R0, [R6, #0x0C] (HW_IPC_ARMCTRL clear X1)
(starlet-sram-write32 #x158 #xE59F0058) ; LDR R0, irq_ipc
(starlet-sram-write32 #x15C #xE5860038) ; STR R0, [R6, #0x38] (W1C HW_ARMIRQFLAG IPC)
(starlet-sram-write32 #x160 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x164 #xE5860040) ; STR R0, [R6, #0x40] (mask FIQ)
(starlet-sram-write32 #x168 #xE25EF004) ; SUBS PC, LR, #4 (FIQ -> IRQ)
(starlet-sram-write32 #x1A0 #x00100000) ; LOG_BASE
(starlet-sram-write32 #x1A4 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x1A8 #x00002001) ; SCTLR: HIVECS=1, MMU=1
(starlet-sram-write32 #x1AC #x00004000) ; TTBR0: L1 table
(starlet-sram-write32 #x1B0 #x00000001) ; DACR: domain 0 client
(starlet-sram-write32 #x1B4 #x00000800) ; +hw-irq-arm-gpio+ (bit 11)
(starlet-sram-write32 #x1B8 #x40000000) ; +hw-irq-ipc+ (bit 30)
(starlet-sram-write32 #x1BC #x00100100) ; SP_usr
(starlet-sram-write32 #x1C0 #x0010010E) ; LR_usr
(starlet-sram-write32 #x1C4 #x00100400) ; SP_svc
(starlet-sram-write32 #x1C8 #x00100300) ; SP_irq
(starlet-sram-write32 #x1CC #x00100200) ; SP_fiq
(starlet-sram-write32 #x1D0 #x11110008) ; R8 non-FIQ
(starlet-sram-write32 #x1D4 #x99990008) ; R8 FIQ
(starlet-sram-write32 #x1D8 #x8700D09E) ; PART3_DONE

(starlet-step 100)

(format t "nest: seq ~D/~D/~D/~D/~D cpsr ~8,'0X/~8,'0X/~8,'0X/~8,'0X spsr ~8,'0X sp_s ~8,'0X usr ~8,'0X/~8,'0X/~8,'0X tot ~D done ~8,'0X unmapped ~D unknown ~D~%"
        (arm-bus-read32 #x00100000)
        (arm-bus-read32 #x0010000C)
        (arm-bus-read32 #x00100014)
        (arm-bus-read32 #x0010001C)
        (arm-bus-read32 #x00100020)
        (arm-bus-read32 #x00100004)
        (arm-bus-read32 #x00100010)
        (arm-bus-read32 #x00100018)
        (arm-bus-read32 #x00100028)
        (arm-bus-read32 #x00100008)
        (arm-bus-read32 #x00100024)
        (arm-bus-read32 #x0010002C)
        (arm-bus-read32 #x00100030)
        (arm-bus-read32 #x00100034)
        (arm-bus-read32 #x00100038)
        (arm-bus-read32 #x0010003C)
        *starlet-unmapped*
        sys.gc::*io-unknown-count*)
