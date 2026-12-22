;;;; starlet_lle_batch135.lisp - Wii LLE Batch 135: Coupled Live Starlet USR Mode
;;;; + HW_TIMER IRQ Preemption (IRQ Vector 0xFFFF0018) + SWI Context Yield
;;;; + CP15 MMU + Broadway IPC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet disables HW_BOOT0, initializes banked
;; SPs (SVC/IRQ/USR), builds L1 + Coarse L2 (4 KiB User-RW page), enables
;; CP15 MMU + IY1, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM2 mailbox (10004000h) and staging buffer (10005000h).
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005000 (ash i 2)) 0))

;; Clear Starlet 16 KiB L1 (10008000h) and 1 KiB Coarse L2 (1000C000h).
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))
(dotimes (i 256)
  (mem-write 32 (+ #x1000C000 (ash i 2)) 0 :le))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs and start with MSR.EE|IR|DR = 0x8030 at VA 0x80003100.
(let ((cpu sys.gc::*cpu*))
  (setf (aref (sys.gc::ppu-spr cpu) 528) #x80001FFF  ; IBAT0U
        (aref (sys.gc::ppu-spr cpu) 529) #x00000002  ; IBAT0L
        (aref (sys.gc::ppu-spr cpu) 536) #x80001FFF  ; DBAT0U
        (aref (sys.gc::ppu-spr cpu) 537) #x00000002  ; DBAT0L
        (aref (sys.gc::ppu-spr cpu) 538) #x90001FFF  ; DBAT1U
        (aref (sys.gc::ppu-spr cpu) 539) #x10000002  ; DBAT1L
        (aref (sys.gc::ppu-spr cpu) 540) #xCD0001FF  ; DBAT2U
        (aref (sys.gc::ppu-spr cpu) 541) #x0D00002A  ; DBAT2L
        (aref (sys.gc::ppu-spr cpu) 542) #xCC0001FF  ; DBAT3U
        (aref (sys.gc::ppu-spr cpu) 543) #x0C00002A  ; DBAT3L
        (sys.gc::ppu-msr cpu) #x00008030             ; EE | IR | DR
        (sys.gc::ppu-pc cpu)  #x80003100))

;; === Broadway real-mode exception vector 0x500: IPC External IRQ handler ===
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (MBOX)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x812C0044) ; lwz r9, 0x44(r12) (total_irqs)
(sys.gc::gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000051C #x912C0044) ; stw r9, 0x44(r12)
(sys.gc::gc-write32 #x00000520 #x71694000) ; andi. r9, r11, 0x4000 (PI ACR/IPC)
(sys.gc::gc-write32 #x00000524 #x4182002C) ; beq done_irq
(sys.gc::gc-write32 #x00000528 #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO)
(sys.gc::gc-write32 #x0000052C #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000530 #x912C0004) ; stw r9, 0x04(r12) (last_armmsg)
(sys.gc::gc-write32 #x00000534 #x39200016) ; li r9, 0x0016 (IY1|Y1_W1C|Y2_W1C)
(sys.gc::gc-write32 #x00000538 #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x0000053C #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00000540 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x00000544 #x812C0000) ; lwz r9, 0x00(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00000548 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000054C #x912C0000) ; stw r9, 0x00(r12)
(sys.gc::gc-write32 #x00000550 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000554 #x4C000064) ; rfi

;; === Broadway main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MBOX)
(sys.gc::gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(sys.gc::gc-write32 #x0000310C #x61EF5000) ; ori r15, r15, 0x5000 (payload base)
(sys.gc::gc-write32 #x00003110 #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003118 #x3A404000) ; li r18, 0x4000 (PI ACR/IPC)
(sys.gc::gc-write32 #x0000311C #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x00003120 #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003124 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003128 #x3E601000) ; lis r19, 0x1000
(sys.gc::gc-write32 #x0000312C #x62735000) ; ori r19, r19, 0x5000 (PA 0x10005000)
(sys.gc::gc-write32 #x00003130 #x3E401350) ; lis r18, 0x1350
(sys.gc::gc-write32 #x00003134 #x6252CAFE) ; ori r18, r18, 0xCAFE
(sys.gc::gc-write32 #x00003138 #x924F0000) ; stw r18, 0x0000(r15) (seed 0x1350CAFE)
(sys.gc::gc-write32 #x0000313C #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG = PA 0x10005000)
(sys.gc::gc-write32 #x00003140 #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003144 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003148 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000314C #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x00003150 #x4182FFF8) ; beq wait_ipc (0x3148)
(sys.gc::gc-write32 #x00003154 #x824E0004) ; lwz r18, 0x04(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003158 #x3E601000) ; lis r19, 0x1000
(sys.gc::gc-write32 #x0000315C #x62736101) ; ori r19, r19, 0x6101
(sys.gc::gc-write32 #x00003160 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003164 #x408200B8) ; bne fail (0x321C)
(sys.gc::gc-write32 #x00003168 #x3E60490A) ; lis r19, 0x490A (0x1350CAFE ^ 0x5A5A5A5A)
(sys.gc::gc-write32 #x0000316C #x627390A4) ; ori r19, r19, 0x90A4
(sys.gc::gc-write32 #x00003170 #x824F0020) ; lwz r18, 0x20(r15) (USR RW page result)
(sys.gc::gc-write32 #x00003174 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003178 #x408200A4) ; bne fail (0x321C)
(sys.gc::gc-write32 #x0000317C #x3A80000C) ; li r20, 0x0C (usr_irq_cnt)
(sys.gc::gc-write32 #x00003180 #x7E4EA42C) ; lwbrx r18, r14, r20
(sys.gc::gc-write32 #x00003184 #x2C120001) ; cmpwi r18, 1
(sys.gc::gc-write32 #x00003188 #x40820094) ; bne fail (0x321C)
(sys.gc::gc-write32 #x0000318C #x3A800010) ; li r20, 0x10 (irq_spsr)
(sys.gc::gc-write32 #x00003190 #x7E4EA42C) ; lwbrx r18, r14, r20
(sys.gc::gc-write32 #x00003194 #x725200C0) ; andi. r18, r18, 0x00C0 (I=0, F=0 unmasked)
(sys.gc::gc-write32 #x00003198 #x40820084) ; bne fail (0x321C)
(sys.gc::gc-write32 #x0000319C #x3A800014) ; li r20, 0x14 (irq_spsr_m)
(sys.gc::gc-write32 #x000031A0 #x7E4EA42C) ; lwbrx r18, r14, r20
(sys.gc::gc-write32 #x000031A4 #x2C120010) ; cmpwi r18, 0x10 (USR)
(sys.gc::gc-write32 #x000031A8 #x40820074) ; bne fail (0x321C)
(sys.gc::gc-write32 #x000031AC #x3A800018) ; li r20, 0x18 (irq_flag_pre)
(sys.gc::gc-write32 #x000031B0 #x7E4EA42C) ; lwbrx r18, r14, r20
(sys.gc::gc-write32 #x000031B4 #x72520001) ; andi. r18, r18, 1 (HW_IRQ_TIMER bit 0 set)
(sys.gc::gc-write32 #x000031B8 #x41820064) ; beq fail (0x321C)
(sys.gc::gc-write32 #x000031BC #x3A80001C) ; li r20, 0x1C (swi_cnt)
(sys.gc::gc-write32 #x000031C0 #x7E4EA42C) ; lwbrx r18, r14, r20
(sys.gc::gc-write32 #x000031C4 #x2C120001) ; cmpwi r18, 1
(sys.gc::gc-write32 #x000031C8 #x40820054) ; bne fail (0x321C)
(sys.gc::gc-write32 #x000031CC #x3A800020) ; li r20, 0x20 (swi_imm)
(sys.gc::gc-write32 #x000031D0 #x7E4EA42C) ; lwbrx r18, r14, r20
(sys.gc::gc-write32 #x000031D4 #x2C120035) ; cmpwi r18, 0x35
(sys.gc::gc-write32 #x000031D8 #x40820044) ; bne fail (0x321C)
(sys.gc::gc-write32 #x000031DC #x3A800024) ; li r20, 0x24 (swi_spsr_m)
(sys.gc::gc-write32 #x000031E0 #x7E4EA42C) ; lwbrx r18, r14, r20
(sys.gc::gc-write32 #x000031E4 #x2C120010) ; cmpwi r18, 0x10 (USR)
(sys.gc::gc-write32 #x000031E8 #x40820034) ; bne fail (0x321C)
(sys.gc::gc-write32 #x000031EC #x3A800028) ; li r20, 0x28 (l2_rw_pte)
(sys.gc::gc-write32 #x000031F0 #x7E4EA42C) ; lwbrx r18, r14, r20
(sys.gc::gc-write32 #x000031F4 #x3E601000) ; lis r19, 0x1000
(sys.gc::gc-write32 #x000031F8 #x62735FFE) ; ori r19, r19, 0x5FFE
(sys.gc::gc-write32 #x000031FC #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003200 #x4082001C) ; bne fail (0x321C)
(sys.gc::gc-write32 #x00003204 #x3A400001) ; li r18, 1 (verify_match=1)
(sys.gc::gc-write32 #x00003208 #x924E0040) ; stw r18, 0x40(r14)
(sys.gc::gc-write32 #x0000320C #x3E40B135) ; lis r18, 0xB135
(sys.gc::gc-write32 #x00003210 #x6252D00E) ; ori r18, r18, 0xD00E (0xB135D00E)
(sys.gc::gc-write32 #x00003214 #x924E0048) ; stw r18, 0x48(r14) (done marker LAST)
(sys.gc::gc-write32 #x00003218 #x48000000) ; b . (done)
(sys.gc::gc-write32 #x0000321C #x3A400000) ; li r18, 0 (fail: verify_match=0)
(sys.gc::gc-write32 #x00003220 #x924E0040) ; stw r18, 0x40(r14)
(sys.gc::gc-write32 #x00003224 #x3E40B135) ; lis r18, 0xB135
(sys.gc::gc-write32 #x00003228 #x6252FA11) ; ori r18, r18, 0xFA11 (0xB135FA11)
(sys.gc::gc-write32 #x0000322C #x924E0048) ; stw r18, 0x48(r14) (fail marker)
(sys.gc::gc-write32 #x00003230 #x48000000) ; b . (fail)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet SRAM exception vectors (0D400000h, remapped to FFFF0000h on HW_BOOT0 disable) ===
(starlet-sram-write32 #x0008 #xE59FF018) ; SWI: LDR PC, [PC, #0x18] -> +0x28
(starlet-sram-write32 #x0018 #xE59FF018) ; IRQ: LDR PC, [PC, #0x18] -> +0x38
(starlet-sram-write32 #x0028 #x0D400200) ; SVC_HANDLER
(starlet-sram-write32 #x0038 #x0D400280) ; IRQ_HANDLER

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0138) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F5138) ; LDR R5, =MBOX (0x10004000)
(starlet-sram-write32 #x0048 #xE59F1138) ; LDR R1, =BOOT0 (0x00001000)
(starlet-sram-write32 #x004C #xE580118C) ; STR R1, [R0, #0x18C] (disable HW_BOOT0 -> SRAM @ FFFF0000)
(starlet-sram-write32 #x0050 #xE321F0D3) ; MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(starlet-sram-write32 #x0054 #xE59FD130) ; LDR SP, =SP_SVC (0x0D400F00)
(starlet-sram-write32 #x0058 #xE321F0D2) ; MSR CPSR_c, #0xD2 (IRQ, I=1, F=1)
(starlet-sram-write32 #x005C #xE59FD12C) ; LDR SP, =SP_IRQ (0x0D400E80)
(starlet-sram-write32 #x0060 #xE321F0DF) ; MSR CPSR_c, #0xDF (SYS, I=1, F=1)
(starlet-sram-write32 #x0064 #xE59FD128) ; LDR SP, =SP_USR (0x0D400E00)
(starlet-sram-write32 #x0068 #xE321F0D3) ; MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(starlet-sram-write32 #x006C #xE59F4124) ; LDR R4, =L1_TBL (0x10008000)
(starlet-sram-write32 #x0070 #xE59F1124) ; LDR R1, =SEC_0D0 (0x0D000C12)
(starlet-sram-write32 #x0074 #xE5841340) ; STR R1, [R4, #0x340] (0x0D0 -> 0x0D000000)
(starlet-sram-write32 #x0078 #xE59F1120) ; LDR R1, =SEC_0D4 (0x0D400C12)
(starlet-sram-write32 #x007C #xE5841350) ; STR R1, [R4, #0x350] (0x0D4 -> 0x0D400000 SRAM)
(starlet-sram-write32 #x0080 #xE59F111C) ; LDR R1, =SEC_0D8 (0x0D800C12)
(starlet-sram-write32 #x0084 #xE5841360) ; STR R1, [R4, #0x360] (0x0D8 -> 0x0D800000 MMIO)
(starlet-sram-write32 #x0088 #xE59F1118) ; LDR R1, =SEC_100 (0x10000C12)
(starlet-sram-write32 #x008C #xE5841400) ; STR R1, [R4, #0x400] (0x100 -> 0x10000000 MEM2)
(starlet-sram-write32 #x0090 #xE59F1114) ; LDR R1, =L1_C200 (0x1000C011 Coarse L2)
(starlet-sram-write32 #x0094 #xE5841800) ; STR R1, [R4, #0x800] (0x200 -> Coarse L2)
(starlet-sram-write32 #x0098 #xE59F1110) ; LDR R1, =SEC_FFF (0xFFF00C12)
(starlet-sram-write32 #x009C #xE2842DFF) ; ADD R2, R4, #0x3FC0
(starlet-sram-write32 #x00A0 #xE582103C) ; STR R1, [R2, #0x3C] (0xFFF -> 0xFFF00000 HIVECS)
(starlet-sram-write32 #x00A4 #xE59F6108) ; LDR R6, =L2_COARSE (0x1000C000)
(starlet-sram-write32 #x00A8 #xE59F1108) ; LDR R1, =L2_RW (0x10005FFE: 4 KiB Sup RW, User RW)
(starlet-sram-write32 #x00AC #xE5861014) ; STR R1, [R6, #0x14] (L2[5]: VA 0x20005000 -> PA 0x10005000)
(starlet-sram-write32 #x00B0 #xE5851028) ; STR R1, [R5, #0x28] (l2_rw_pte LE)
(starlet-sram-write32 #x00B4 #xE3A01001) ; MOV R1, #0x01 (Dom0=Client)
(starlet-sram-write32 #x00B8 #xEE031F10) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(starlet-sram-write32 #x00BC #xE59F10F8) ; LDR R1, =SCTLR (0x00002079: V|SBO|M)
(starlet-sram-write32 #x00C0 #xEE024F10) ; MCR p15, 0, R4, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x00C4 #xEE011F10) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x00C8 #xEE111F10) ; MRC p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x00CC #xE5851058) ; STR R1, [R5, #0x58] (arm_sctlr LE)
(starlet-sram-write32 #x00D0 #xEE121F10) ; MRC p15, 0, R1, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x00D4 #xE585105C) ; STR R1, [R5, #0x5C] (arm_ttbr LE)
(starlet-sram-write32 #x00D8 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x00DC #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00E0 #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x00E4 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
;; Wait for Broadway TX1 (X1 bit in HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00E8 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00EC #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x00F0 #x0AFFFFFC) ; BEQ poll_x1 (0x00E8)
(starlet-sram-write32 #x00F4 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG = PA 0x10005000)
(starlet-sram-write32 #x00F8 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00FC #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
;; Arm HW_TIMER = 0x2000, HW_ALARM = 0x2001, HW_ARMIRQMASK = 0x1 (HW_IRQ_TIMER)
(starlet-sram-write32 #x0100 #xE3A01A02) ; MOV R1, #0x2000
(starlet-sram-write32 #x0104 #xE5801010) ; STR R1, [R0, #0x010] (HW_TIMER)
(starlet-sram-write32 #x0108 #xE2811001) ; ADD R1, R1, #1 (0x2001)
(starlet-sram-write32 #x010C #xE5801014) ; STR R1, [R0, #0x014] (HW_ALARM)
(starlet-sram-write32 #x0110 #xE3A01001) ; MOV R1, #0x01 (HW_IRQ_TIMER)
(starlet-sram-write32 #x0114 #xE580103C) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x0118 #xE59F80A0) ; LDR R8, =XOR_MASK (0x5A5A5A5A)
(starlet-sram-write32 #x011C #xE2839201) ; ADD R9, R3, #0x10000000 (VA 0x20005000, User RW)
;; Drop to unprivileged User mode (USR 0x10, I=0, F=0 -> IRQ unmasked)
(starlet-sram-write32 #x0120 #xE321F010) ; MSR CPSR_c, #0x10
(starlet-sram-write32 #x0124 #xE5992000) ; LDR R2, [R9, #0] (read Broadway seed via VA 0x20005000)
;; Spin until HW_TIMER IRQ preempts USR mode and sets usr_irq_cnt != 0
(starlet-sram-write32 #x0128 #xE595100C) ; usr_wait: LDR R1, [R5, #0x0C] (usr_irq_cnt)
(starlet-sram-write32 #x012C #xE3510000) ; CMP R1, #0
(starlet-sram-write32 #x0130 #x0AFFFFFC) ; BEQ usr_wait (0x0128)
(starlet-sram-write32 #x0134 #xE0222008) ; EOR R2, R2, R8 (endian-independent XOR)
(starlet-sram-write32 #x0138 #xE5892020) ; STR R2, [R9, #0x20] (USR write via VA 0x20005020)
(starlet-sram-write32 #x013C #xEF000035) ; SWI #0x35 (escalate USR 0x10 -> SVC 0x13)
(starlet-sram-write32 #x0140 #xEAFFFFFE) ; B . (fallback halt)

;; Literal pool for INIT (0x0180..0x01C0)
(starlet-sram-write32 #x0180 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x0184 #x10004000) ; MBOX
(starlet-sram-write32 #x0188 #x00001000) ; BOOT0
(starlet-sram-write32 #x018C #x0D400F00) ; SP_SVC
(starlet-sram-write32 #x0190 #x0D400E80) ; SP_IRQ
(starlet-sram-write32 #x0194 #x0D400E00) ; SP_USR
(starlet-sram-write32 #x0198 #x10008000) ; L1_TBL
(starlet-sram-write32 #x019C #x0D000C12) ; SEC_0D0
(starlet-sram-write32 #x01A0 #x0D400C12) ; SEC_0D4
(starlet-sram-write32 #x01A4 #x0D800C12) ; SEC_0D8
(starlet-sram-write32 #x01A8 #x10000C12) ; SEC_100
(starlet-sram-write32 #x01AC #x1000C011) ; L1_C200
(starlet-sram-write32 #x01B0 #xFFF00C12) ; SEC_FFF
(starlet-sram-write32 #x01B4 #x1000C000) ; L2_COARSE
(starlet-sram-write32 #x01B8 #x10005FFE) ; L2_RW (4 KiB Small, AP=11)
(starlet-sram-write32 #x01BC #x00002079) ; SCTLR
(starlet-sram-write32 #x01C0 #x5A5A5A5A) ; XOR_MASK

;; === SVC_HANDLER (0x0D400200): handles SWI #0x35 from USR mode ===
(starlet-sram-write32 #x0200 #xE59F0048) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0204 #xE59F5048) ; LDR R5, =MBOX (0x10004000)
(starlet-sram-write32 #x0208 #xE14F1000) ; MRS R1, SPSR
(starlet-sram-write32 #x020C #xE201101F) ; AND R1, R1, #0x1F
(starlet-sram-write32 #x0210 #xE5851024) ; STR R1, [R5, #0x24] (swi_spsr_m)
(starlet-sram-write32 #x0214 #xE3510010) ; CMP R1, #0x10 (must be USR)
(starlet-sram-write32 #x0218 #x1A00000B) ; BNE svc_halt (0x024C)
(starlet-sram-write32 #x021C #xE51E1004) ; LDR R1, [LR, #-4] (SWI instruction)
(starlet-sram-write32 #x0220 #xE3C114FF) ; BIC R1, R1, #0xFF000000 (SWI imm)
(starlet-sram-write32 #x0224 #xE5851020) ; STR R1, [R5, #0x20] (swi_imm)
(starlet-sram-write32 #x0228 #xE595101C) ; LDR R1, [R5, #0x1C] (swi_cnt)
(starlet-sram-write32 #x022C #xE2811001) ; ADD R1, R1, #1
(starlet-sram-write32 #x0230 #xE585101C) ; STR R1, [R5, #0x1C]
(starlet-sram-write32 #x0234 #xE59F201C) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x0238 #xE5852064) ; STR R2, [R5, #0x64] (arm_done LE)
(starlet-sram-write32 #x023C #xE59F7018) ; LDR R7, =ARM_REPLY (0x10006101)
(starlet-sram-write32 #x0240 #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x0244 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0248 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x024C #xEAFFFFFE) ; svc_halt: B .
;; SVC literal pool (0x0250..0x025C)
(starlet-sram-write32 #x0250 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x0254 #x10004000) ; MBOX
(starlet-sram-write32 #x0258 #xCAFEBABE) ; ARM_DONE
(starlet-sram-write32 #x025C #x10006101) ; ARM_REPLY

;; === IRQ_HANDLER (0x0D400280): preempts USR on HW_TIMER, W1Cs flag, returns via SUBS PC, LR, #4 ===
(starlet-sram-write32 #x0280 #xE92D0023) ; STMFD SP!, {R0, R1, R5}
(starlet-sram-write32 #x0284 #xE59F0040) ; LDR R0, =HW_BASE (0x0D800000 -> pool at 0x02CC)
(starlet-sram-write32 #x0288 #xE59F5040) ; LDR R5, =MBOX (0x10004000 -> pool at 0x02D0)
(starlet-sram-write32 #x028C #xE5901038) ; LDR R1, [R0, #0x38] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x0290 #xE5851018) ; STR R1, [R5, #0x18] (irq_flag_pre)
(starlet-sram-write32 #x0294 #xE3A01001) ; MOV R1, #1
(starlet-sram-write32 #x0298 #xE5801038) ; STR R1, [R0, #0x38] (W1C HW_ARMIRQFLAG.TIMER)
(starlet-sram-write32 #x029C #xE3A01000) ; MOV R1, #0
(starlet-sram-write32 #x02A0 #xE580103C) ; STR R1, [R0, #0x3C] (disable HW_ARMIRQMASK)
(starlet-sram-write32 #x02A4 #xE5801014) ; STR R1, [R0, #0x14] (disarm HW_ALARM)
(starlet-sram-write32 #x02A8 #xE14F1000) ; MRS R1, SPSR
(starlet-sram-write32 #x02AC #xE5851010) ; STR R1, [R5, #0x10] (irq_spsr)
(starlet-sram-write32 #x02B0 #xE201101F) ; AND R1, R1, #0x1F
(starlet-sram-write32 #x02B4 #xE5851014) ; STR R1, [R5, #0x14] (irq_spsr_m)
(starlet-sram-write32 #x02B8 #xE595100C) ; LDR R1, [R5, #0x0C] (usr_irq_cnt)
(starlet-sram-write32 #x02BC #xE2811001) ; ADD R1, R1, #1
(starlet-sram-write32 #x02C0 #xE585100C) ; STR R1, [R5, #0x0C]
(starlet-sram-write32 #x02C4 #xE8BD0023) ; LDMFD SP!, {R0, R1, R5}
(starlet-sram-write32 #x02C8 #xE25EF004) ; SUBS PC, LR, #4 (return to USR)
(starlet-sram-write32 #x02CC #x0D800000) ; HW_BASE
(starlet-sram-write32 #x02D0 #x10004000) ; MBOX

;; Capture initial Broadway reset state before Starlet Boot0/SRAM runs.
(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  ;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB135D00E.
  (loop while (and (< steps 2000)
                   (/= (sys.gc::gc-read32 #x10004048) #xB135D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "usr-irq: cnt=~D spsr=~8,'0X spsr-m=~2,'0X flag=~8,'0X l2-rw=~8,'0X sctlr=~8,'0X ttbr=~8,'0X~%"
          (mem-read 32 #x1000400C :le)
          (mem-read 32 #x10004010 :le)
          (mem-read 32 #x10004014 :le)
          (mem-read 32 #x10004018 :le)
          (mem-read 32 #x10004028 :le)
          (mem-read 32 #x10004058 :le)
          (mem-read 32 #x1000405C :le))
  (format t "usr-swi: cnt=~D imm=~8,'0X spsr-m=~2,'0X boot0=~8,'0X~%"
          (mem-read 32 #x1000401C :le)
          (mem-read 32 #x10004020 :le)
          (mem-read 32 #x10004024 :le)
          (sys.gc::hw-read32-raw #x18C))
  (format t "ipc: irq-cnt=~D armmsg=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X match=~D total-irqs=~D~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          rst-before
          (if (sys.gc::hw-ppc-in-reset-p) 1 0)
          (mem-read 32 #x10004064 :le)
          (sys.gc::gc-read32 #x10004048)
          (sys.gc::gc-read32 #x10004040)
          (sys.gc::gc-read32 #x10004044))
  (format t "mem-sync: ppc-seed=~8,'0X usr-rw=~8,'0X mmu-faults=~D~%"
          (sys.gc::gc-read32 #x10005000)
          (sys.gc::gc-read32 #x10005020)
          *starlet-mmu-faults*)
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch135: done~%"))
