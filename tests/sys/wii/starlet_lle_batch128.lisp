;;;; starlet_lle_batch128.lisp - Wii LLE Batch 128: Coupled Live Broadway PPC32
;;;; (Paired-Singles + Lazy 0x800 FPU + 0x500 IPC) + Starlet ARM926EJ-S
;;;; (ARM + Thumb BX/SWI Mode Switch) Dual-CPU Integration.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet enables HW_IPC_ARMCTRL.IY1 and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM1 (00004000h..000040FFh, 00005000h..000050FFh) and
;; MEM2 (10004000h..100040FFh, 10005000h..100050FFh).
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005000 (ash i 2)) 0))

;; Seed IEEE-754 single-precision float inputs at MEM1 0x00005000:
;; 1.5f, 2.5f, 3.0f, 4.0f.
(sys.gc::gc-write32 #x00005000 #x3FC00000)
(sys.gc::gc-write32 #x00005004 #x40200000)
(sys.gc::gc-write32 #x00005008 #x40400000)
(sys.gc::gc-write32 #x0000500C #x40800000)

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs and start with MSR.EE|IR|DR = 0x8030 (MSR.FP=0) at VA 0x80003100.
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
        (sys.gc::ppu-msr cpu) #x00008030             ; EE | IR | DR (FP=0)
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

;; === Broadway real-mode 0x800 FP Unavailable handler ===
;; Lazily enables MSR.FP in SRR1 and retries the faulting paired-singles instruction.
(sys.gc::gc-write32 #x00000800 #x7D5A02A6) ; mfspr r10, SRR0
(sys.gc::gc-write32 #x00000804 #x7D7B02A6) ; mfspr r11, SRR1
(sys.gc::gc-write32 #x00000808 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(sys.gc::gc-write32 #x0000080C #x914C0010) ; stw r10, 0x10(r12) (fpunavail_srr0)
(sys.gc::gc-write32 #x00000810 #x916C0014) ; stw r11, 0x14(r12) (fpunavail_srr1)
(sys.gc::gc-write32 #x00000814 #x812C000C) ; lwz r9, 0x0C(r12) (fpunavail_cnt)
(sys.gc::gc-write32 #x00000818 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000081C #x912C000C) ; stw r9, 0x0C(r12)
(sys.gc::gc-write32 #x00000820 #x616B2000) ; ori r11, r11, 0x2000 (enable MSR.FP)
(sys.gc::gc-write32 #x00000824 #x7D7B03A6) ; mtspr SRR1, r11 (retry insn)
(sys.gc::gc-write32 #x00000828 #x4C000064) ; rfi

;; === Broadway main routine at VA 0x80003100 (PA 0x00003100) ===
;; Uses r14..r22 strictly disjoint from 0x500/0x800 handlers.
(sys.gc::gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000 (MEM1 mailbox VA)
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000
(sys.gc::gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000 (MEM2 mailbox VA)
(sys.gc::gc-write32 #x0000310C #x61EF4000) ; ori r15, r15, 0x4000
(sys.gc::gc-write32 #x00003110 #x3E008000) ; lis r16, 0x8000 (MEM1 FP input VA)
(sys.gc::gc-write32 #x00003114 #x62105000) ; ori r16, r16, 0x5000
(sys.gc::gc-write32 #x00003118 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x0000311C #x3E40CC00) ; lis r18, 0xCC00 (PI MMIO VA)
(sys.gc::gc-write32 #x00003120 #x62523000) ; ori r18, r18, 0x3000
(sys.gc::gc-write32 #x00003124 #x3E609000) ; lis r19, 0x9000 (MEM2 PS output VA)
(sys.gc::gc-write32 #x00003128 #x62735000) ; ori r19, r19, 0x5000
(sys.gc::gc-write32 #x0000312C #x3AA04000) ; li r21, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00003130 #x92B20004) ; stw r21, 0x04(r18) (PI_INTMR)
(sys.gc::gc-write32 #x00003134 #x3EA04000) ; lis r21, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003138 #x92B10034) ; stw r21, 0x34(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x0000313C #x3EA0A000) ; lis r21, 0xA000 (HID2.LSQE|PSE)
(sys.gc::gc-write32 #x00003140 #x7EB8E3A6) ; mtspr HID2 (920), r21
(sys.gc::gc-write32 #x00003144 #xE0900000) ; psq_l f4, 0(r16), 0, 0 (1.5f, 2.5f) [triggers 0x800]
(sys.gc::gc-write32 #x00003148 #xE0B00008) ; psq_l f5, 8(r16), 0, 0 (3.0f, 4.0f)
(sys.gc::gc-write32 #x0000314C #x10C4282A) ; ps_add f6, f4, f5 (4.5f, 6.5f)
(sys.gc::gc-write32 #x00003150 #x10E40172) ; ps_mul f7, f4, f5 (4.5f, 10.0f)
(sys.gc::gc-write32 #x00003154 #xF0D30000) ; psq_st f6, 0x00(r19), 0, 0 (MEM2 10005000h)
(sys.gc::gc-write32 #x00003158 #xF0F30008) ; psq_st f7, 0x08(r19), 0, 0 (MEM2 10005008h)
(sys.gc::gc-write32 #x0000315C #x3EA01000) ; lis r21, 0x1000 (TX1 = 0x10005000)
(sys.gc::gc-write32 #x00003160 #x62B55000) ; ori r21, r21, 0x5000
(sys.gc::gc-write32 #x00003164 #x92B10000) ; stw r21, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003168 #x3AA00011) ; li r21, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x0000316C #x92B10004) ; stw r21, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003170 #x82AE0000) ; lwz r21, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003174 #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x00003178 #x4082FFF8) ; bne wait_tx1
(sys.gc::gc-write32 #x0000317C #x82AE0000) ; lwz r21, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003180 #x92AF0000) ; stw r21, 0x00(r15)
(sys.gc::gc-write32 #x00003184 #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x00003188 #x408200DC) ; bne fail
(sys.gc::gc-write32 #x0000318C #x82AE0004) ; lwz r21, 0x04(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003190 #x92AF0004) ; stw r21, 0x04(r15)
(sys.gc::gc-write32 #x00003194 #x3EC01000) ; lis r22, 0x1000 (TX1_ACK 0x10006101)
(sys.gc::gc-write32 #x00003198 #x62D66101) ; ori r22, r22, 0x6101
(sys.gc::gc-write32 #x0000319C #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x000031A0 #x408200C4) ; bne fail
(sys.gc::gc-write32 #x000031A4 #x82AE000C) ; lwz r21, 0x0C(r14) (fpunavail_cnt)
(sys.gc::gc-write32 #x000031A8 #x92AF0008) ; stw r21, 0x08(r15)
(sys.gc::gc-write32 #x000031AC #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x000031B0 #x408200B4) ; bne fail
(sys.gc::gc-write32 #x000031B4 #x82AE0010) ; lwz r21, 0x10(r14) (fpunavail_srr0)
(sys.gc::gc-write32 #x000031B8 #x92AF000C) ; stw r21, 0x0C(r15)
(sys.gc::gc-write32 #x000031BC #x82AE0014) ; lwz r21, 0x14(r14) (fpunavail_srr1)
(sys.gc::gc-write32 #x000031C0 #x92AF0010) ; stw r21, 0x10(r15)
(sys.gc::gc-write32 #x000031C4 #x82B30000) ; lwz r21, 0x00(r19) (ps_add[0] 4.5f)
(sys.gc::gc-write32 #x000031C8 #x92AF0014) ; stw r21, 0x14(r15)
(sys.gc::gc-write32 #x000031CC #x3EC04090) ; lis r22, 0x4090
(sys.gc::gc-write32 #x000031D0 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x000031D4 #x40820090) ; bne fail
(sys.gc::gc-write32 #x000031D8 #x82B30004) ; lwz r21, 0x04(r19) (ps_add[1] 6.5f)
(sys.gc::gc-write32 #x000031DC #x92AF0018) ; stw r21, 0x18(r15)
(sys.gc::gc-write32 #x000031E0 #x3EC040D0) ; lis r22, 0x40D0
(sys.gc::gc-write32 #x000031E4 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x000031E8 #x4082007C) ; bne fail
(sys.gc::gc-write32 #x000031EC #x82B30008) ; lwz r21, 0x08(r19) (ps_mul[0] 4.5f)
(sys.gc::gc-write32 #x000031F0 #x92AF001C) ; stw r21, 0x1C(r15)
(sys.gc::gc-write32 #x000031F4 #x3EC04090) ; lis r22, 0x4090
(sys.gc::gc-write32 #x000031F8 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x000031FC #x40820068) ; bne fail
(sys.gc::gc-write32 #x00003200 #x82B3000C) ; lwz r21, 0x0C(r19) (ps_mul[1] 10.0f)
(sys.gc::gc-write32 #x00003204 #x92AF0020) ; stw r21, 0x20(r15)
(sys.gc::gc-write32 #x00003208 #x3EC04120) ; lis r22, 0x4120
(sys.gc::gc-write32 #x0000320C #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x00003210 #x40820054) ; bne fail
(sys.gc::gc-write32 #x00003214 #x82AF0050) ; lwz r21, 0x50(r15) (arm_cksum BE)
(sys.gc::gc-write32 #x00003218 #x92AF0024) ; stw r21, 0x24(r15) (ppc_seen_cksum)
(sys.gc::gc-write32 #x0000321C #x3EC00002) ; lis r22, 0x0002 (expected 0x00021101)
(sys.gc::gc-write32 #x00003220 #x62D61101) ; ori r22, r22, 0x1101
(sys.gc::gc-write32 #x00003224 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x00003228 #x4082003C) ; bne fail
(sys.gc::gc-write32 #x0000322C #x82AF0054) ; lwz r21, 0x54(r15) (arm_swi_cnt BE)
(sys.gc::gc-write32 #x00003230 #x92AF0028) ; stw r21, 0x28(r15) (ppc_seen_swi_cnt)
(sys.gc::gc-write32 #x00003234 #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x00003238 #x4082002C) ; bne fail
(sys.gc::gc-write32 #x0000323C #x82AF0058) ; lwz r21, 0x58(r15) (arm_swi_imm BE)
(sys.gc::gc-write32 #x00003240 #x92AF002C) ; stw r21, 0x2C(r15) (ppc_seen_swi_imm)
(sys.gc::gc-write32 #x00003244 #x2C150028) ; cmpwi r21, 0x28
(sys.gc::gc-write32 #x00003248 #x4082001C) ; bne fail
(sys.gc::gc-write32 #x0000324C #x3AA00001) ; li r21, 1 (match)
(sys.gc::gc-write32 #x00003250 #x92AF0040) ; stw r21, 0x40(r15) (match)
(sys.gc::gc-write32 #x00003254 #x3EA0B128) ; lis r21, 0xB128 (done marker)
(sys.gc::gc-write32 #x00003258 #x62B5D00E) ; ori r21, r21, 0xD00E
(sys.gc::gc-write32 #x0000325C #x92AF0048) ; stw r21, 0x48(r15) (done marker LAST)
(sys.gc::gc-write32 #x00003260 #x48000000) ; b . (done)
(sys.gc::gc-write32 #x00003264 #x3AA00000) ; li r21, 0 (match fail)
(sys.gc::gc-write32 #x00003268 #x92AF0040) ; stw r21, 0x40(r15)
(sys.gc::gc-write32 #x0000326C #x3EA0B128) ; lis r21, 0xB128 (fail marker)
(sys.gc::gc-write32 #x00003270 #x62B5FA11) ; ori r21, r21, 0xFA11
(sys.gc::gc-write32 #x00003274 #x92AF0048) ; stw r21, 0x48(r15)
(sys.gc::gc-write32 #x00003278 #x48000000) ; b . (fail)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM INIT (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM INIT

;; === Starlet SRAM vector table (0D400000h, remapped to FFFF0000h on HW_BOOT0 disable) ===
(starlet-sram-write32 #x0008 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x28
(starlet-sram-write32 #x0028 #x0D400200) ; SVC_HANDLER

;; === Starlet ARM INIT (0x0D400040..0x0D4000DC, ret_from_thumb=0x0D4000A4) ===
(starlet-sram-write32 #x0040 #xE59F00D8) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F50D8) ; LDR R5, =MBOX_BASE (0x10004000)
(starlet-sram-write32 #x0048 #xE59F10D8) ; LDR R1, =0x00001000
(starlet-sram-write32 #x004C #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0 disable -> SRAM vectors)
(starlet-sram-write32 #x0050 #xE321F0D3) ; MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(starlet-sram-write32 #x0054 #xE59FD0D0) ; LDR SP, =SP_SVC (0x0D400F00)
(starlet-sram-write32 #x0058 #xE321F0DF) ; MSR CPSR_c, #0xDF (SYS, I=1, F=1)
(starlet-sram-write32 #x005C #xE59FD0CC) ; LDR SP, =SP_SYS (0x0D400E00)
(starlet-sram-write32 #x0060 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0064 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0068 #xE59F20C4) ; LDR R2, =HW_RESETS_REL (0xFFFFFFFF)
(starlet-sram-write32 #x006C #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0070 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0074 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0078 #x0AFFFFFC) ; BEQ poll_tx1
(starlet-sram-write32 #x007C #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0080 #xE5853068) ; STR R3, [R5, #0x68] (arm_tx1_recv LE)
(starlet-sram-write32 #x0084 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0088 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x008C #xE59F40A4) ; LDR R4, =TX1_REQ (0x10005000)
(starlet-sram-write32 #x0090 #xE1530004) ; CMP R3, R4
(starlet-sram-write32 #x0094 #x1A00000F) ; BNE fail_arm
(starlet-sram-write32 #x0098 #xE59F109C) ; LDR R1, =THUMB_ENTRY (0x0D400181)
(starlet-sram-write32 #x009C #xE1A0E00F) ; MOV LR, PC (LR = ret_from_thumb)
(starlet-sram-write32 #x00A0 #xE12FFF11) ; BX R1 (enter Thumb mode)
(starlet-sram-write32 #x00A4 #xE1A02004) ; MOV R2, R4 (Thumb-computed LE checksum)
(starlet-sram-write32 #x00A8 #xE022C862) ; EOR R12, R2, R2, ROR #16 (bswap)
(starlet-sram-write32 #x00AC #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000 (bswap)
(starlet-sram-write32 #x00B0 #xE1A02462) ; MOV R2, R2, ROR #8 (bswap)
(starlet-sram-write32 #x00B4 #xE022242C) ; EOR R2, R2, R12, LSR #8 (bswap)
(starlet-sram-write32 #x00B8 #xE5852050) ; STR R2, [R5, #0x50] (arm_cksum BE)
(starlet-sram-write32 #x00BC #xE59F207C) ; LDR R2, =TX1_ACK (0x10006101)
(starlet-sram-write32 #x00C0 #xE5802008) ; STR R2, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x00C4 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x00C8 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00CC #xE59F2070) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x00D0 #xE5852074) ; STR R2, [R5, #0x74] (arm_done LE)
(starlet-sram-write32 #x00D4 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x00D8 #xEAFFFFFE) ; B . (fail)
(starlet-sram-write32 #x0120 #x0D800000) ; .word 0x0D800000 ; HW_BASE
(starlet-sram-write32 #x0124 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x0128 #x00001000) ; .word 0x00001000 ; HW_BOOT0_DISABLE
(starlet-sram-write32 #x012C #x0D400F00) ; .word 0x0D400F00 ; SP_SVC
(starlet-sram-write32 #x0130 #x0D400E00) ; .word 0x0D400E00 ; SP_SYS
(starlet-sram-write32 #x0134 #xFFFFFFFF) ; .word 0xFFFFFFFF ; HW_RESETS_REL
(starlet-sram-write32 #x0138 #x10005000) ; .word 0x10005000 ; TX1_REQ
(starlet-sram-write32 #x013C #x0D400181) ; .word 0x0D400181 ; THUMB_ENTRY (bit0=1)
(starlet-sram-write32 #x0140 #x10006101) ; .word 0x10006101 ; TX1_ACK
(starlet-sram-write32 #x0144 #xCAFEBABE) ; .word 0xCAFEBABE ; ARM_DONE

;; === Starlet Thumb routine (0x0D400180, checksum + SWI #0x28 + BX LR) ===
(starlet-sram-write32 #x0180 #x68192400) ; MOV R4, #0 (checksum acc) | LDR R1, [R3, #0] (ps_add[0] LE)
(starlet-sram-write32 #x0184 #x68591864) ; ADD R4, R4, R1 | LDR R1, [R3, #4] (ps_add[1] LE)
(starlet-sram-write32 #x0188 #x68991864) ; ADD R4, R4, R1 | LDR R1, [R3, #8] (ps_mul[0] LE)
(starlet-sram-write32 #x018C #x68D91864) ; ADD R4, R4, R1 | LDR R1, [R3, #12] (ps_mul[1] LE)
(starlet-sram-write32 #x0190 #xDF281864) ; ADD R4, R4, R1 | SWI #0x28 (Thumb syscall -> ARM SVC handler)
(starlet-sram-write32 #x0194 #x46C04770) ; BX LR (back to ARM mode) | NOP

;; === Starlet ARM SVC_HANDLER (0x0D400200..0x0D400254) ===
(starlet-sram-write32 #x0200 #xE92D500F) ; STMFD SP!, {R0-R3, R12, LR}
(starlet-sram-write32 #x0204 #xE59F1074) ; LDR R1, =MBOX_BASE (0x10004000)
(starlet-sram-write32 #x0208 #xE581E060) ; STR LR, [R1, #0x60] (arm_svc_lr LE)
(starlet-sram-write32 #x020C #xE14F2000) ; MRS R2, SPSR
(starlet-sram-write32 #x0210 #xE5812064) ; STR R2, [R1, #0x64] (arm_svc_spsr LE)
(starlet-sram-write32 #x0214 #xE55E2002) ; LDRB R2, [LR, #-2] (Thumb SWI imm)
(starlet-sram-write32 #x0218 #xE022C862) ; EOR R12, R2, R2, ROR #16 (bswap)
(starlet-sram-write32 #x021C #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000 (bswap)
(starlet-sram-write32 #x0220 #xE1A02462) ; MOV R2, R2, ROR #8 (bswap)
(starlet-sram-write32 #x0224 #xE022242C) ; EOR R2, R2, R12, LSR #8 (bswap)
(starlet-sram-write32 #x0228 #xE5812058) ; STR R2, [R1, #0x58] (arm_swi_imm BE)
(starlet-sram-write32 #x022C #xE591206C) ; LDR R2, [R1, #0x6C] (swi_cnt LE)
(starlet-sram-write32 #x0230 #xE2822001) ; ADD R2, R2, #1
(starlet-sram-write32 #x0234 #xE581206C) ; STR R2, [R1, #0x6C]
(starlet-sram-write32 #x0238 #xE022C862) ; EOR R12, R2, R2, ROR #16 (bswap)
(starlet-sram-write32 #x023C #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000 (bswap)
(starlet-sram-write32 #x0240 #xE1A02462) ; MOV R2, R2, ROR #8 (bswap)
(starlet-sram-write32 #x0244 #xE022242C) ; EOR R2, R2, R12, LSR #8 (bswap)
(starlet-sram-write32 #x0248 #xE5812054) ; STR R2, [R1, #0x54] (arm_swi_cnt BE)
(starlet-sram-write32 #x024C #xE8BD500F) ; LDMFD SP!, {R0-R3, R12, LR}
(starlet-sram-write32 #x0250 #xE1B0F00E) ; MOVS PC, LR (back to Thumb mode)
(starlet-sram-write32 #x0280 #x10004000) ; .word 0x10004000 ; MBOX_BASE

(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  ;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB128D00E.
  (loop while (and (< steps 1600)
                   (/= (sys.gc::gc-read32 #x10004048) #xB128D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (let ((svc-spsr (mem-read 32 #x10004064 :le)))
    (declare (type u32 svc-spsr))
    (format t "fp-ps: fpu-cnt=~D srr0=~8,'0X srr1=~8,'0X msr-end=~8,'0X ps-add=~8,'0X/~8,'0X ps-mul=~8,'0X/~8,'0X~%"
            (sys.gc::gc-read32 #x10004008)
            (sys.gc::gc-read32 #x1000400C)
            (sys.gc::gc-read32 #x10004010)
            (sys.gc::ppu-msr sys.gc::*cpu*)
            (sys.gc::gc-read32 #x10004014)
            (sys.gc::gc-read32 #x10004018)
            (sys.gc::gc-read32 #x1000401C)
            (sys.gc::gc-read32 #x10004020))
    (format t "starlet-thumb: tx1=~8,'0X swi-cnt=~D swi-imm=~2,'0X svc-lr=~8,'0X svc-spsr=~8,'0X t-bit=~D~%"
            (mem-read 32 #x10004068 :le)
            (sys.gc::gc-read32 #x10004054)
            (sys.gc::gc-read32 #x10004058)
            (mem-read 32 #x10004060 :le)
            svc-spsr
            (if (/= (logand svc-spsr #x20) 0) 1 0))
    (format t "ipc: irq-cnt=~D msg1=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X match=~D~%"
            (sys.gc::gc-read32 #x10004000)
            (sys.gc::gc-read32 #x10004004)
            rst-before
            (if (sys.gc::hw-ppc-in-reset-p) 1 0)
            (mem-read 32 #x10004074 :le)
            (sys.gc::gc-read32 #x10004048)
            (sys.gc::gc-read32 #x10004040))
    (format t "mem-sync: arm-cksum=~8,'0X ppc-cksum=~8,'0X arm-swi=~D ppc-swi=~D arm-imm=~2,'0X ppc-imm=~2,'0X~%"
            (sys.gc::gc-read32 #x10004050)
            (sys.gc::gc-read32 #x10004024)
            (sys.gc::gc-read32 #x10004054)
            (sys.gc::gc-read32 #x10004028)
            (sys.gc::gc-read32 #x10004058)
            (sys.gc::gc-read32 #x1000402C))
    (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)
    (format t "lle-batch128: done~%")))
