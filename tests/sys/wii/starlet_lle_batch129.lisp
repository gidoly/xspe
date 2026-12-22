;;;; starlet_lle_batch129.lisp - Wii LLE Batch 129: Coupled Live Broadway PPC32
;;;; (0xC00 SC + 0x500 IPC) + Starlet ARM926EJ-S (CP15 MMU 1 MiB Section
;;;; Translation + Remapped MEM2 Alias + HW_IPC) Dual-CPU Integration.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet enables CP15 MMU, HW_IPC_ARMCTRL.IY1,
;; and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM1 mailbox (00004000h..000040FFh) and MEM2 mailbox/payload
;; (10004000h..100040FFh, 10005000h..100050FFh).
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0)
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

;; === Broadway real-mode 0x500 IPC IRQ handler ===
;; Uses r8..r13 strictly disjoint from main routine r14..r22.
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x39A04000) ; li r13, 0x4000 (MEM1 mailbox PA)
(sys.gc::gc-write32 #x0000050C #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000510 #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00000514 #x4182002C) ; beq done_irq
(sys.gc::gc-write32 #x00000518 #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x0000051C #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000520 #x912D0004) ; stw r9, 0x04(r13) (last_armmsg)
(sys.gc::gc-write32 #x00000524 #x39200016) ; li r9, 0x0016 (IY1|Y1_W1C|Y2_W1C)
(sys.gc::gc-write32 #x00000528 #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x0000052C #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00000530 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x00000534 #x812D0000) ; lwz r9, 0x00(r13) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00000538 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000053C #x912D0000) ; stw r9, 0x00(r13)
(sys.gc::gc-write32 #x00000540 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000544 #x4C000064) ; rfi

;; === Broadway real-mode 0xC00 System Call (sc) handler ===
;; Saves SRR0/SRR1, bumps sc_cnt, transforms r3 ^= 0x12900000, returns via rfi.
(sys.gc::gc-write32 #x00000C00 #x7D5A02A6) ; mfspr r10, SRR0
(sys.gc::gc-write32 #x00000C04 #x7D7B02A6) ; mfspr r11, SRR1
(sys.gc::gc-write32 #x00000C08 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(sys.gc::gc-write32 #x00000C0C #x914C000C) ; stw r10, 0x0C(r12) (sc_srr0)
(sys.gc::gc-write32 #x00000C10 #x916C0010) ; stw r11, 0x10(r12) (sc_srr1)
(sys.gc::gc-write32 #x00000C14 #x812C0008) ; lwz r9, 0x08(r12) (sc_cnt)
(sys.gc::gc-write32 #x00000C18 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000C1C #x912C0008) ; stw r9, 0x08(r12)
(sys.gc::gc-write32 #x00000C20 #x6C631290) ; xoris r3, r3, 0x1290
(sys.gc::gc-write32 #x00000C24 #x4C000064) ; rfi

;; === Broadway main routine at VA 0x80003100 (PA 0x00003100) ===
;; Uses r14..r22 strictly disjoint from 0x500/0xC00 handlers.
(sys.gc::gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000 (MEM1 mailbox VA)
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000
(sys.gc::gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000 (MEM2 mailbox VA)
(sys.gc::gc-write32 #x0000310C #x61EF4000) ; ori r15, r15, 0x4000
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3E40CC00) ; lis r18, 0xCC00 (PI MMIO VA)
(sys.gc::gc-write32 #x00003118 #x62523000) ; ori r18, r18, 0x3000
(sys.gc::gc-write32 #x0000311C #x3E609000) ; lis r19, 0x9000 (MEM2 payload VA)
(sys.gc::gc-write32 #x00003120 #x62735000) ; ori r19, r19, 0x5000
(sys.gc::gc-write32 #x00003124 #x3AA04000) ; li r21, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00003128 #x92B20004) ; stw r21, 0x04(r18) (PI_INTMR)
(sys.gc::gc-write32 #x0000312C #x3EA04000) ; lis r21, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003130 #x92B10034) ; stw r21, 0x34(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003134 #x38605678) ; li r3, 0x5678
(sys.gc::gc-write32 #x00003138 #x44000002) ; sc (0xC00 -> r3=0x12905678, srr0=8000313C)
(sys.gc::gc-write32 #x0000313C #x90730000) ; stw r3, 0x00(r19) (MEM2 10005000h BE)
(sys.gc::gc-write32 #x00003140 #x906F0014) ; stw r3, 0x14(r15) (ppc_sc_r3)
(sys.gc::gc-write32 #x00003144 #x3EA01000) ; lis r21, 0x1000 (TX1 = 0x10005000)
(sys.gc::gc-write32 #x00003148 #x62B55000) ; ori r21, r21, 0x5000
(sys.gc::gc-write32 #x0000314C #x92B10000) ; stw r21, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003150 #x3AA00011) ; li r21, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003154 #x92B10004) ; stw r21, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003158 #x82AE0000) ; lwz r21, 0x00(r14) (wait_tx1: ipc_irq_cnt)
(sys.gc::gc-write32 #x0000315C #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x00003160 #x4082FFF8) ; bne wait_tx1
(sys.gc::gc-write32 #x00003164 #x82AE0000) ; lwz r21, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003168 #x92AF0000) ; stw r21, 0x00(r15) (ppc_ipc_irq_cnt)
(sys.gc::gc-write32 #x0000316C #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x00003170 #x4082006C) ; bne fail (0x31DC)
(sys.gc::gc-write32 #x00003174 #x82AE0004) ; lwz r21, 0x04(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003178 #x92AF0004) ; stw r21, 0x04(r15) (ppc_msg1)
(sys.gc::gc-write32 #x0000317C #x3EC01000) ; lis r22, 0x1000 (reply 0x10005010)
(sys.gc::gc-write32 #x00003180 #x62D65010) ; ori r22, r22, 0x5010
(sys.gc::gc-write32 #x00003184 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x00003188 #x40820054) ; bne fail (0x31DC)
(sys.gc::gc-write32 #x0000318C #x82AE0008) ; lwz r21, 0x08(r14) (sc_cnt)
(sys.gc::gc-write32 #x00003190 #x92AF0008) ; stw r21, 0x08(r15) (ppc_sc_cnt)
(sys.gc::gc-write32 #x00003194 #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x00003198 #x40820044) ; bne fail (0x31DC)
(sys.gc::gc-write32 #x0000319C #x82AE000C) ; lwz r21, 0x0C(r14) (sc_srr0)
(sys.gc::gc-write32 #x000031A0 #x92AF000C) ; stw r21, 0x0C(r15) (ppc_sc_srr0)
(sys.gc::gc-write32 #x000031A4 #x82AE0010) ; lwz r21, 0x10(r14) (sc_srr1)
(sys.gc::gc-write32 #x000031A8 #x92AF0010) ; stw r21, 0x10(r15) (ppc_sc_srr1)
(sys.gc::gc-write32 #x000031AC #x82B30010) ; lwz r21, 0x10(r19) (MEM2 10005010h BE)
(sys.gc::gc-write32 #x000031B0 #x92AF0018) ; stw r21, 0x18(r15) (ppc_seen_out)
(sys.gc::gc-write32 #x000031B4 #x3EC048CA) ; lis r22, 0x48CA (expected 0x12905678 ^ 0x5A5A5A5A)
(sys.gc::gc-write32 #x000031B8 #x62D60C22) ; ori r22, r22, 0x0C22
(sys.gc::gc-write32 #x000031BC #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x000031C0 #x4082001C) ; bne fail (0x31DC)
(sys.gc::gc-write32 #x000031C4 #x3AA00001) ; li r21, 1 (match)
(sys.gc::gc-write32 #x000031C8 #x92AF0040) ; stw r21, 0x40(r15) (match)
(sys.gc::gc-write32 #x000031CC #x3EA0B129) ; lis r21, 0xB129 (done marker)
(sys.gc::gc-write32 #x000031D0 #x62B5D00E) ; ori r21, r21, 0xD00E
(sys.gc::gc-write32 #x000031D4 #x92AF0048) ; stw r21, 0x48(r15) (done marker LAST)
(sys.gc::gc-write32 #x000031D8 #x48000000) ; b . (done)
(sys.gc::gc-write32 #x000031DC #x3AA00000) ; li r21, 0 (match fail)
(sys.gc::gc-write32 #x000031E0 #x92AF0040) ; stw r21, 0x40(r15)
(sys.gc::gc-write32 #x000031E4 #x3EA0B129) ; lis r21, 0xB129 (fail marker)
(sys.gc::gc-write32 #x000031E8 #x62B5FA11) ; ori r21, r21, 0xFA11
(sys.gc::gc-write32 #x000031EC #x92AF0048) ; stw r21, 0x48(r15)
(sys.gc::gc-write32 #x000031F0 #x48000000) ; b . (fail)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM INIT (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM INIT

;; === Starlet ARM INIT (0x0D400040..0x0D40011C, pool at 0x0D400140) ===
(starlet-sram-write32 #x0040 #xE59F00F8) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F50F8) ; LDR R5, =MBOX_BASE (0x10004000)
(starlet-sram-write32 #x0048 #xE59F10F8) ; LDR R1, =HW_BOOT0_DISABLE (0x00001000)
(starlet-sram-write32 #x004C #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0 disable)
;; Build 1 MiB L1 section page table at PA 0x10008000.
(starlet-sram-write32 #x0050 #xE59F40F4) ; LDR R4, =L1_TABLE (0x10008000)
(starlet-sram-write32 #x0054 #xE59F10F4) ; LDR R1, =0x0D000C12
(starlet-sram-write32 #x0058 #xE5841340) ; STR R1, [R4, #0x340] (0x0D0 -> 0x0D000000 MMIO)
(starlet-sram-write32 #x005C #xE59F10F0) ; LDR R1, =0x0D400C12
(starlet-sram-write32 #x0060 #xE5841350) ; STR R1, [R4, #0x350] (0x0D4 -> 0x0D400000 SRAM)
(starlet-sram-write32 #x0064 #xE59F10EC) ; LDR R1, =0x0D800C12
(starlet-sram-write32 #x0068 #xE5841360) ; STR R1, [R4, #0x360] (0x0D8 -> 0x0D800000 HW MMIO)
(starlet-sram-write32 #x006C #xE59F10E8) ; LDR R1, =0x10000C12
(starlet-sram-write32 #x0070 #xE5841400) ; STR R1, [R4, #0x400] (0x100 -> 0x10000000 MEM2)
(starlet-sram-write32 #x0074 #xE5841800) ; STR R1, [R4, #0x800] (0x200 -> 0x10000000 alias)
(starlet-sram-write32 #x0078 #xE59F10E0) ; LDR R1, =0xFFF00C12
(starlet-sram-write32 #x007C #xE2842DFF) ; ADD R2, R4, #0x3FC0
(starlet-sram-write32 #x0080 #xE582103C) ; STR R1, [R2, #0x3C] (0xFFF -> 0xFFF00000 HIVECS)
;; Enable ARM926EJ-S CP15 MMU (DACR=0xFFFFFFFF, TTBR0=0x10008000, SCTLR=0x00002079).
(starlet-sram-write32 #x0084 #xE3E01000) ; MVN R1, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x0088 #xEE031F10) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(starlet-sram-write32 #x008C #xEE024F10) ; MCR p15, 0, R4, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x0090 #xE59F10CC) ; LDR R1, =0x00002079 (HIVECS | SBO 6:3 | M)
(starlet-sram-write32 #x0094 #xEE011F10) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
;; Read back CP15 MMU state under active translation.
(starlet-sram-write32 #x0098 #xEE111F10) ; MRC p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x009C #xE585105C) ; STR R1, [R5, #0x5C] (arm_sctlr LE)
(starlet-sram-write32 #x00A0 #xEE121F10) ; MRC p15, 0, R1, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x00A4 #xE5851060) ; STR R1, [R5, #0x60] (arm_ttbr LE)
(starlet-sram-write32 #x00A8 #xEE131F10) ; MRC p15, 0, R1, c3, c0, 0 (DACR)
(starlet-sram-write32 #x00AC #xE5851064) ; STR R1, [R5, #0x64] (arm_dacr LE)
;; Enable HW_IPC_ARMCTRL.IY1 and release Broadway from reset.
(starlet-sram-write32 #x00B0 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x00B4 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00B8 #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x00BC #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
;; Poll for Broadway TX1 doorbell.
(starlet-sram-write32 #x00C0 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00C4 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x00C8 #x0AFFFFFC) ; BEQ poll_tx1 (0x00C0)
(starlet-sram-write32 #x00CC #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x00D0 #xE5853050) ; STR R3, [R5, #0x50] (arm_tx1_recv LE)
(starlet-sram-write32 #x00D4 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00D8 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x00DC #xE59F4084) ; LDR R4, =TX1_REQ (0x10005000)
(starlet-sram-write32 #x00E0 #xE1530004) ; CMP R3, R4
(starlet-sram-write32 #x00E4 #x1A00000C) ; BNE fail_arm (0x011C)
;; Read Broadway MEM2 payload through remapped VA 0x20005000, XOR with 0x5A5A5A5A,
;; and write transformed word back through remapped VA 0x20005010.
(starlet-sram-write32 #x00E8 #xE59F607C) ; LDR R6, =MEM2_VA_ALIAS (0x20005000)
(starlet-sram-write32 #x00EC #xE5961000) ; LDR R1, [R6, #0x00] (VA 0x20005000 -> PA 0x10005000)
(starlet-sram-write32 #x00F0 #xE59F2078) ; LDR R2, =XOR_KEY (0x5A5A5A5A)
(starlet-sram-write32 #x00F4 #xE0211002) ; EOR R1, R1, R2
(starlet-sram-write32 #x00F8 #xE5861010) ; STR R1, [R6, #0x10] (VA 0x20005010 -> PA 0x10005010)
(starlet-sram-write32 #x00FC #xE5851058) ; STR R1, [R5, #0x58] (arm_va_out LE)
;; Reply via HW_IPC_ARMMSG = 0x10005010 + Y1.
(starlet-sram-write32 #x0100 #xE59F206C) ; LDR R2, =TX1_REPLY (0x10005010)
(starlet-sram-write32 #x0104 #xE5802008) ; STR R2, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x0108 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x010C #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0110 #xE59F2060) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x0114 #xE5852074) ; STR R2, [R5, #0x74] (arm_done LE)
(starlet-sram-write32 #x0118 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x011C #xEAFFFFFE) ; B . (fail_arm)
;; Literal pool (0x0D400140..0x0D400178)
(starlet-sram-write32 #x0140 #x0D800000) ; .word 0x0D800000 ; HW_BASE
(starlet-sram-write32 #x0144 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x0148 #x00001000) ; .word 0x00001000 ; HW_BOOT0_DISABLE
(starlet-sram-write32 #x014C #x10008000) ; .word 0x10008000 ; L1_TABLE
(starlet-sram-write32 #x0150 #x0D000C12) ; .word 0x0D000C12 ; NAND/AES/SHA/SDHC0 MMIO
(starlet-sram-write32 #x0154 #x0D400C12) ; .word 0x0D400C12 ; SRAM
(starlet-sram-write32 #x0158 #x0D800C12) ; .word 0x0D800C12 ; Hollywood MMIO
(starlet-sram-write32 #x015C #x10000C12) ; .word 0x10000C12 ; MEM2
(starlet-sram-write32 #x0160 #xFFF00C12) ; .word 0xFFF00C12 ; HIVECS
(starlet-sram-write32 #x0164 #x00002079) ; .word 0x00002079 ; SCTLR (HIVECS | SBO 6:3 | M)
(starlet-sram-write32 #x0168 #x10005000) ; .word 0x10005000 ; TX1_REQ
(starlet-sram-write32 #x016C #x20005000) ; .word 0x20005000 ; MEM2_VA_ALIAS
(starlet-sram-write32 #x0170 #x5A5A5A5A) ; .word 0x5A5A5A5A ; XOR_KEY
(starlet-sram-write32 #x0174 #x10005010) ; .word 0x10005010 ; TX1_REPLY
(starlet-sram-write32 #x0178 #xCAFEBABE) ; .word 0xCAFEBABE ; ARM_DONE

(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  ;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB129D00E.
  (loop while (and (< steps 1600)
                   (/= (sys.gc::gc-read32 #x10004048) #xB129D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "sc: cnt=~D srr0=~8,'0X srr1=~8,'0X r3=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014))
  (format t "starlet-mmu: sctlr=~8,'0X ttbr=~8,'0X dacr=~8,'0X va-out=~8,'0X~%"
          (mem-read 32 #x1000405C :le)
          (mem-read 32 #x10004060 :le)
          (mem-read 32 #x10004064 :le)
          (mem-read 32 #x10004058 :le))
  (format t "ipc: irq-cnt=~D msg1=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X match=~D~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          rst-before
          (if (sys.gc::hw-ppc-in-reset-p) 1 0)
          (mem-read 32 #x10004074 :le)
          (sys.gc::gc-read32 #x10004048)
          (sys.gc::gc-read32 #x10004040))
  (format t "mem-sync: tx1=~8,'0X arm-out=~8,'0X ppc-out=~8,'0X~%"
          (mem-read 32 #x10004050 :le)
          (mem-read 32 #x10004058 :le)
          (sys.gc::gc-read32 #x10004018))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch129: done~%"))
