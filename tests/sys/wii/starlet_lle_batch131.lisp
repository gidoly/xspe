;;;; starlet_lle_batch131.lisp - Wii LLE Batch 131: Live Starlet ARM926EJ-S
;;;; CP15 MMU Data Abort (0xFFFF0010 / DFSR / FAR) Fault Recovery (Section
;;;; Translation Fault + Section Domain Fault) + Coupled Broadway IPC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet disables HW_BOOT0, installs Data Abort
;; vector, configures CP15 MMU + DACR, enables IY1, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM2 mailbox (10004000h) and staging buffer (10005000h).
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005000 (ash i 2)) 0))

;; Clear Starlet 16 KiB L1 section page table at PA 10008000h.
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))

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
(sys.gc::gc-write32 #x00003130 #x3E401310) ; lis r18, 0x1310
(sys.gc::gc-write32 #x00003134 #x6252CAFE) ; ori r18, r18, 0xCAFE
(sys.gc::gc-write32 #x00003138 #x924F0000) ; stw r18, 0x0000(r15) (seed 0x1310CAFE)
(sys.gc::gc-write32 #x0000313C #x92710000) ; stw r19, 0x0000(r17) (HW_IPC_PPCMSG = PA 0x10005000)
(sys.gc::gc-write32 #x00003140 #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003144 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003148 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000314C #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x00003150 #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x00003154 #x824E0004) ; lwz r18, 0x04(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003158 #x3E601000) ; lis r19, 0x1000
(sys.gc::gc-write32 #x0000315C #x62736101) ; ori r19, r19, 0x6101
(sys.gc::gc-write32 #x00003160 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003164 #x408200E8) ; bne fail
(sys.gc::gc-write32 #x00003168 #x3E601310) ; lis r19, 0x1310
(sys.gc::gc-write32 #x0000316C #x6273CAFE) ; ori r19, r19, 0xCAFE
(sys.gc::gc-write32 #x00003170 #x824F0020) ; lwz r18, 0x20(r15) (val1)
(sys.gc::gc-write32 #x00003174 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003178 #x408200D4) ; bne fail
(sys.gc::gc-write32 #x0000317C #x824F0024) ; lwz r18, 0x24(r15) (val2)
(sys.gc::gc-write32 #x00003180 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003184 #x408200C8) ; bne fail
(sys.gc::gc-write32 #x00003188 #x3A800008) ; li r20, 0x08
(sys.gc::gc-write32 #x0000318C #x7E4EA42C) ; lwbrx r18, r14, r20 (dabt_trans_cnt == 1)
(sys.gc::gc-write32 #x00003190 #x3A600001) ; li r19, 0x1
(sys.gc::gc-write32 #x00003194 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003198 #x408200B4) ; bne fail
(sys.gc::gc-write32 #x0000319C #x3A80000C) ; li r20, 0x0C
(sys.gc::gc-write32 #x000031A0 #x7E4EA42C) ; lwbrx r18, r14, r20 (dabt_dom_cnt == 1)
(sys.gc::gc-write32 #x000031A4 #x3A600001) ; li r19, 0x1
(sys.gc::gc-write32 #x000031A8 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x000031AC #x408200A0) ; bne fail
(sys.gc::gc-write32 #x000031B0 #x3A800010) ; li r20, 0x10
(sys.gc::gc-write32 #x000031B4 #x7E4EA42C) ; lwbrx r18, r14, r20 (dfsr1 == 0x00000005)
(sys.gc::gc-write32 #x000031B8 #x3A600005) ; li r19, 0x5
(sys.gc::gc-write32 #x000031BC #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x000031C0 #x4082008C) ; bne fail
(sys.gc::gc-write32 #x000031C4 #x3A800014) ; li r20, 0x14
(sys.gc::gc-write32 #x000031C8 #x7E4EA42C) ; lwbrx r18, r14, r20 (far1 == 0x20005000)
(sys.gc::gc-write32 #x000031CC #x3E602000) ; lis r19, 0x2000
(sys.gc::gc-write32 #x000031D0 #x62735000) ; ori r19, r19, 0x5000
(sys.gc::gc-write32 #x000031D4 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x000031D8 #x40820074) ; bne fail
(sys.gc::gc-write32 #x000031DC #x3A800018) ; li r20, 0x18
(sys.gc::gc-write32 #x000031E0 #x7E4EA42C) ; lwbrx r18, r14, r20 (dfsr2 == 0x00000019)
(sys.gc::gc-write32 #x000031E4 #x3A600019) ; li r19, 0x19
(sys.gc::gc-write32 #x000031E8 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x000031EC #x40820060) ; bne fail
(sys.gc::gc-write32 #x000031F0 #x3A80001C) ; li r20, 0x1C
(sys.gc::gc-write32 #x000031F4 #x7E4EA42C) ; lwbrx r18, r14, r20 (far2 == 0x20105000)
(sys.gc::gc-write32 #x000031F8 #x3E602010) ; lis r19, 0x2010
(sys.gc::gc-write32 #x000031FC #x62735000) ; ori r19, r19, 0x5000
(sys.gc::gc-write32 #x00003200 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003204 #x40820048) ; bne fail
(sys.gc::gc-write32 #x00003208 #x3A800060) ; li r20, 0x60
(sys.gc::gc-write32 #x0000320C #x7E4EA42C) ; lwbrx r18, r14, r20 (arm_dacr_final == 0x00000005)
(sys.gc::gc-write32 #x00003210 #x3A600005) ; li r19, 0x5
(sys.gc::gc-write32 #x00003214 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003218 #x40820034) ; bne fail
(sys.gc::gc-write32 #x0000321C #x3A800064) ; li r20, 0x64
(sys.gc::gc-write32 #x00003220 #x7E4EA42C) ; lwbrx r18, r14, r20 (arm_done == 0xCAFEBABE)
(sys.gc::gc-write32 #x00003224 #x3E60CAFE) ; lis r19, 0xCAFE
(sys.gc::gc-write32 #x00003228 #x6273BABE) ; ori r19, r19, 0xBABE
(sys.gc::gc-write32 #x0000322C #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003230 #x4082001C) ; bne fail
(sys.gc::gc-write32 #x00003234 #x3A400001) ; li r18, 1 (verify_match=1)
(sys.gc::gc-write32 #x00003238 #x924E0040) ; stw r18, 0x40(r14)
(sys.gc::gc-write32 #x0000323C #x3E40B131) ; lis r18, 0xB131
(sys.gc::gc-write32 #x00003240 #x6252D00E) ; ori r18, r18, 0xD00E (0xB131D00E)
(sys.gc::gc-write32 #x00003244 #x924E0048) ; stw r18, 0x48(r14) (done marker LAST)
(sys.gc::gc-write32 #x00003248 #x48000000) ; b . (done)
(sys.gc::gc-write32 #x0000324C #x3A400000) ; li r18, 0 (verify_match=0)
(sys.gc::gc-write32 #x00003250 #x924E0040) ; stw r18, 0x40(r14)
(sys.gc::gc-write32 #x00003254 #x3E40B131) ; lis r18, 0xB131
(sys.gc::gc-write32 #x00003258 #x6252FA11) ; ori r18, r18, 0xFA11 (0xB131FA11)
(sys.gc::gc-write32 #x0000325C #x924E0048) ; stw r18, 0x48(r14) (fail marker)
(sys.gc::gc-write32 #x00003260 #x48000000) ; b . (fail)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet SRAM Data Abort vector (0D400010h, mirrored at FFFF0010h once HW_BOOT0=0) ===
(starlet-sram-write32 #x0010 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x30
(starlet-sram-write32 #x0030 #x0D400200) ; jump to Data Abort handler

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0138) ; LDR R0, =HW_BASE
(starlet-sram-write32 #x0044 #xE59F5138) ; LDR R5, =MBOX_BASE
(starlet-sram-write32 #x0048 #xE59F1138) ; LDR R1, =BOOT0_LOCK (0x1000)
(starlet-sram-write32 #x004C #xE580118C) ; STR R1, [R0, #0x18C] (disable HW_BOOT0 -> SRAM @ FFFF0000)
(starlet-sram-write32 #x0050 #xE321F0D7) ; MSR CPSR_c, #0xD7 (Abort mode, I=1, F=1)
(starlet-sram-write32 #x0054 #xE59FD130) ; LDR SP, =0x0D403F00 (SP_abt)
(starlet-sram-write32 #x0058 #xE321F0D3) ; MSR CPSR_c, #0xD3 (Supervisor mode, I=1, F=1)
(starlet-sram-write32 #x005C #xE59F412C) ; LDR R4, =L1_TABLE (0x10008000)
(starlet-sram-write32 #x0060 #xE59F112C) ; LDR R1, =SEC_0D0
(starlet-sram-write32 #x0064 #xE5841340) ; STR R1, [R4, #0x340] (0x0D0 -> 0x0D000000)
(starlet-sram-write32 #x0068 #xE59F1128) ; LDR R1, =SEC_0D4
(starlet-sram-write32 #x006C #xE5841350) ; STR R1, [R4, #0x350] (0x0D4 -> 0x0D400000)
(starlet-sram-write32 #x0070 #xE59F1124) ; LDR R1, =SEC_0D8
(starlet-sram-write32 #x0074 #xE5841360) ; STR R1, [R4, #0x360] (0x0D8 -> 0x0D800000)
(starlet-sram-write32 #x0078 #xE59F1120) ; LDR R1, =SEC_100
(starlet-sram-write32 #x007C #xE5841400) ; STR R1, [R4, #0x400] (0x100 -> 0x10000000)
(starlet-sram-write32 #x0080 #xE59F111C) ; LDR R1, =SEC_201_D1
(starlet-sram-write32 #x0084 #xE5841804) ; STR R1, [R4, #0x804] (0x201 -> 0x10000000 Dom 1)
(starlet-sram-write32 #x0088 #xE59F1118) ; LDR R1, =SEC_FFF
(starlet-sram-write32 #x008C #xE2842DFF) ; ADD R2, R4, #0x3FC0
(starlet-sram-write32 #x0090 #xE582103C) ; STR R1, [R2, #0x3C] (0xFFF -> 0xFFF00000 HIVECS)
(starlet-sram-write32 #x0094 #xE3A01001) ; MOV R1, #0x01 (Dom0=Client, Dom1=NoAccess)
(starlet-sram-write32 #x0098 #xEE031F10) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(starlet-sram-write32 #x009C #xEE024F10) ; MCR p15, 0, R4, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x00A0 #xE59F1104) ; LDR R1, =SCTLR_VAL (0x2079)
(starlet-sram-write32 #x00A4 #xEE011F10) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x00A8 #xEE111F10) ; MRC p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x00AC #xE5851058) ; STR R1, [R5, #0x58] (arm_sctlr LE)
(starlet-sram-write32 #x00B0 #xEE121F10) ; MRC p15, 0, R1, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x00B4 #xE585105C) ; STR R1, [R5, #0x5C] (arm_ttbr LE)
(starlet-sram-write32 #x00B8 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x00BC #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00C0 #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x00C4 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x00C8 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00CC #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x00D0 #x0AFFFFFC) ; BEQ poll_x1
(starlet-sram-write32 #x00D4 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG = 0x10005000)
(starlet-sram-write32 #x00D8 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00DC #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x00E0 #xE2839410) ; ADD R9, R3, #0x10000000 (VA 0x20005000)
(starlet-sram-write32 #x00E4 #xE5992000) ; LDR R2, [R9, #0] (Translation Fault -> recover -> retry)
(starlet-sram-write32 #x00E8 #xE5832020) ; STR R2, [R3, #0x20] (PA 0x10005020)
(starlet-sram-write32 #x00EC #xE289A601) ; ADD R10, R9, #0x00100000 (VA 0x20105000)
(starlet-sram-write32 #x00F0 #xE59A2000) ; LDR R2, [R10, #0] (Domain Fault -> recover -> retry)
(starlet-sram-write32 #x00F4 #xE5832024) ; STR R2, [R3, #0x24] (PA 0x10005024)
(starlet-sram-write32 #x00F8 #xEE131F10) ; MRC p15, 0, R1, c3, c0, 0 (final DACR)
(starlet-sram-write32 #x00FC #xE5851060) ; STR R1, [R5, #0x60] (arm_dacr_final LE)
(starlet-sram-write32 #x0100 #xE59F20AC) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x0104 #xE5852064) ; STR R2, [R5, #0x64] (arm_done LE)
(starlet-sram-write32 #x0108 #xE59F60A0) ; LDR R6, =ARM_REPLY (0x10006101)
(starlet-sram-write32 #x010C #xE5806008) ; STR R6, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x0110 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0114 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0118 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x0180 #x0D800000) ; .word 0x0D800000 ; HW_BASE
(starlet-sram-write32 #x0184 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x0188 #x00001000) ; .word 0x00001000 ; BOOT0_LOCK
(starlet-sram-write32 #x018C #x0D403F00) ; .word 0x0D403F00 ; SP_ABT
(starlet-sram-write32 #x0190 #x10008000) ; .word 0x10008000 ; L1_TABLE
(starlet-sram-write32 #x0194 #x0D000C12) ; .word 0x0D000C12 ; SEC_0D0
(starlet-sram-write32 #x0198 #x0D400C12) ; .word 0x0D400C12 ; SEC_0D4
(starlet-sram-write32 #x019C #x0D800C12) ; .word 0x0D800C12 ; SEC_0D8
(starlet-sram-write32 #x01A0 #x10000C12) ; .word 0x10000C12 ; SEC_100
(starlet-sram-write32 #x01A4 #x10000C32) ; .word 0x10000C32 ; SEC_201_D1
(starlet-sram-write32 #x01A8 #xFFF00C12) ; .word 0xFFF00C12 ; SEC_FFF
(starlet-sram-write32 #x01AC #x00002079) ; .word 0x00002079 ; SCTLR_VAL
(starlet-sram-write32 #x01B0 #x10006101) ; .word 0x10006101 ; ARM_REPLY
(starlet-sram-write32 #x01B4 #xCAFEBABE) ; .word 0xCAFEBABE ; ARM_DONE

;; === Starlet ARM926EJ-S Data Abort handler in internal SRAM (0D400200h) ===
(starlet-sram-write32 #x0200 #xE92D000F) ; STMDB SP!, {R0-R3}
(starlet-sram-write32 #x0204 #xEE150F10) ; MRC p15, 0, R0, c5, c0, 0 (DFSR)
(starlet-sram-write32 #x0208 #xEE161F10) ; MRC p15, 0, R1, c6, c0, 0 (FAR)
(starlet-sram-write32 #x020C #xE59F208C) ; LDR R2, =MBOX_BASE
(starlet-sram-write32 #x0210 #xE200300F) ; AND R3, R0, #0x0F (DFSR[3:0])
(starlet-sram-write32 #x0214 #xE3530005) ; CMP R3, #0x05 (Section Translation Fault)
(starlet-sram-write32 #x0218 #x1A00000A) ; BNE check_dom
(starlet-sram-write32 #x021C #xE5820010) ; STR R0, [R2, #0x10] (dfsr1)
(starlet-sram-write32 #x0220 #xE5821014) ; STR R1, [R2, #0x14] (far1)
(starlet-sram-write32 #x0224 #xE5923008) ; LDR R3, [R2, #0x08] (dabt_trans_cnt)
(starlet-sram-write32 #x0228 #xE2833001) ; ADD R3, R3, #1
(starlet-sram-write32 #x022C #xE5823008) ; STR R3, [R2, #0x08]
(starlet-sram-write32 #x0230 #xE59F306C) ; LDR R3, =L1_TABLE
(starlet-sram-write32 #x0234 #xE59F006C) ; LDR R0, =SEC_100
(starlet-sram-write32 #x0238 #xE5830800) ; STR R0, [R3, #0x800] (map 0x200 -> PA 0x10000000)
(starlet-sram-write32 #x023C #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x0240 #xEE080F17) ; MCR p15, 0, R0, c8, c7, 0 (TLB invalidate all)
(starlet-sram-write32 #x0244 #xEA000008) ; B dabt_done
(starlet-sram-write32 #x0248 #xE3530009) ; CMP R3, #0x09 (Section Domain Fault)
(starlet-sram-write32 #x024C #x1A000006) ; BNE dabt_done
(starlet-sram-write32 #x0250 #xE5820018) ; STR R0, [R2, #0x18] (dfsr2)
(starlet-sram-write32 #x0254 #xE582101C) ; STR R1, [R2, #0x1C] (far2)
(starlet-sram-write32 #x0258 #xE592300C) ; LDR R3, [R2, #0x0C] (dabt_dom_cnt)
(starlet-sram-write32 #x025C #xE2833001) ; ADD R3, R3, #1
(starlet-sram-write32 #x0260 #xE582300C) ; STR R3, [R2, #0x0C]
(starlet-sram-write32 #x0264 #xE3A00005) ; MOV R0, #0x05 (Dom0=Client, Dom1=Client)
(starlet-sram-write32 #x0268 #xEE030F10) ; MCR p15, 0, R0, c3, c0, 0 (DACR)
(starlet-sram-write32 #x026C #xE8BD000F) ; LDMIA SP!, {R0-R3}
(starlet-sram-write32 #x0270 #xE25EF008) ; SUBS PC, LR, #8 (retry faulting instruction)
(starlet-sram-write32 #x02A0 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x02A4 #x10008000) ; .word 0x10008000 ; L1_TABLE
(starlet-sram-write32 #x02A8 #x10000C12) ; .word 0x10000C12 ; SEC_100

;; Capture initial Broadway reset state before Starlet Boot0/SRAM runs.
(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  ;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB131D00E.
  (loop while (and (< steps 2000)
                   (/= (sys.gc::gc-read32 #x10004048) #xB131D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "dabt-trans: cnt=~D dfsr=~8,'0X far=~8,'0X sctlr=~8,'0X ttbr=~8,'0X~%"
          (mem-read 32 #x10004008 :le)
          (mem-read 32 #x10004010 :le)
          (mem-read 32 #x10004014 :le)
          (mem-read 32 #x10004058 :le)
          (mem-read 32 #x1000405C :le))
  (format t "dabt-dom: cnt=~D dfsr=~8,'0X far=~8,'0X dacr=~8,'0X boot0=~8,'0X~%"
          (mem-read 32 #x1000400C :le)
          (mem-read 32 #x10004018 :le)
          (mem-read 32 #x1000401C :le)
          (mem-read 32 #x10004060 :le)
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
  (format t "mem-sync: ppc-seed=~8,'0X va200=~8,'0X va201=~8,'0X mmu-faults=~D~%"
          (sys.gc::gc-read32 #x10005000)
          (sys.gc::gc-read32 #x10005020)
          (sys.gc::gc-read32 #x10005024)
          *starlet-mmu-faults*)
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch131: done~%"))
