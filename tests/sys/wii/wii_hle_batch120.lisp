;;;; wii_hle_batch120.lisp - Wii HLE/MLE/LLE Batch 120: Live Broadway PPC32
;;;; Full game-frame integration: Lazy FPU (0x800) + Paired-Singles (GQR/psq_l/ps_add/psq_st),
;;;; Hollywood IPC (/dev/es ES_GetDeviceId), GX WGP/PE Token & DrawDone, VI MEM2 XFB + DI0,
;;;; and Decrementer (0x900) tick.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 mailbox/cmd (00004000h..000041FFh), PS input buffer (00005000h..000050FFh),
;; and MEM2 mailbox/out (10004000h..100041FFh).
(dotimes (i 64)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x00004100 (ash i 2)) 0)
  (gc-write32 (+ #x00005000 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0)
  (gc-write32 (+ #x10004100 (ash i 2)) 0))

;; Seed quantized paired-single inputs at MEM1 0x00005000:
;; 0x5000: u8 pairs [10, 20] and [3, 4] -> with GQR1 (u8, scale 0): (10.0, 20.0), (3.0, 4.0)
;; 0x5008: s16 pair [-8, 12]            -> with GQR2 (s16, scale 1): (-4.0, 6.0)
;; 0x500C: s16 pair [10, -6]            -> with GQR2 (s16, scale 1): (5.0, -3.0)
(gc-write32 #x00005000 #x0A140304)
(gc-write32 #x00005008 #xFFF8000C)
(gc-write32 #x0000500C #x000AFFFA)

;; Write NUL-terminated IOS device path "/dev/es" at MEM1 0x00004200.
(gc-write32 #x00004200 #x2F646576) ; "/dev"
(gc-write32 #x00004204 #x2F657300) ; "/es\0"

;; IOS_Ioctlv vector for ES_GetDeviceId (0 in, 1 out -> MEM2 0x10004100, len 4).
(gc-write32 #x00004300 #x10004100)
(gc-write32 #x00004304 #x00000004)

;; Clear initial PI_INTSR causes (keep +rsw-up+ = 00010000h) and mask all IRQs.
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write32 #x0C003004 0)

;; === Exception vector 0x500: Unified External IRQ dispatcher (real mode) ===
;; Handles PE_TOKEN (0x0200), PE_FINISH (0x0400), VI (0x0100), and Hollywood IPC (0x4000).
(gc-write32 #x00000500 #x7D000026) ; mfcr r8
(gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(gc-write32 #x00000508 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000050C #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(gc-write32 #x00000510 #x916C0038) ; stw r11, 0x38(r12) (save last PI_INTSR)
(gc-write32 #x00000514 #x812C0034) ; lwz r9, 0x34(r12) (total_irqs)
(gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(gc-write32 #x0000051C #x912C0034) ; stw r9, 0x34(r12)
(gc-write32 #x00000520 #x71690200) ; andi. r9, r11, 0x0200 (PE_TOKEN)
(gc-write32 #x00000524 #x41820020) ; beq skip_tok
(gc-write32 #x00000528 #xA12A100E) ; lhz r9, 0x100E(r10) (PE_TOKEN)
(gc-write32 #x0000052C #x912C0028) ; stw r9, 0x28(r12) (save pe_tok_val)
(gc-write32 #x00000530 #x39200007) ; li r9, 0x0007 (TOK_EN|FIN_EN|TOK_W1C)
(gc-write32 #x00000534 #xB12A100A) ; sth r9, 0x100A(r10) (W1C PE_SR TOKEN)
(gc-write32 #x00000538 #x812C0020) ; lwz r9, 0x20(r12) (pe_tok_cnt)
(gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000540 #x912C0020) ; stw r9, 0x20(r12)
(gc-write32 #x00000544 #x71690400) ; andi. r9, r11, 0x0400 (PE_FINISH)
(gc-write32 #x00000548 #x41820018) ; beq skip_fin
(gc-write32 #x0000054C #x3920000B) ; li r9, 0x000B (TOK_EN|FIN_EN|FIN_W1C)
(gc-write32 #x00000550 #xB12A100A) ; sth r9, 0x100A(r10) (W1C PE_SR FINISH)
(gc-write32 #x00000554 #x812C0024) ; lwz r9, 0x24(r12) (pe_fin_cnt)
(gc-write32 #x00000558 #x39290001) ; addi r9, r9, 1
(gc-write32 #x0000055C #x912C0024) ; stw r9, 0x24(r12)
(gc-write32 #x00000560 #x71690100) ; andi. r9, r11, 0x0100 (VI)
(gc-write32 #x00000564 #x41820018) ; beq skip_vi
(gc-write32 #x00000568 #x39201001) ; li r9, 0x1001 (IR_INT=0, IR_MASK=1, VCT=1)
(gc-write32 #x0000056C #xB12A2030) ; sth r9, 0x2030(r10) (clear VI DI0 IR_INT)
(gc-write32 #x00000570 #x812C002C) ; lwz r9, 0x2C(r12) (vi_cnt)
(gc-write32 #x00000574 #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000578 #x912C002C) ; stw r9, 0x2C(r12)
(gc-write32 #x0000057C #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(gc-write32 #x00000580 #x4182002C) ; beq done_irq
(gc-write32 #x00000584 #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(gc-write32 #x00000588 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(gc-write32 #x0000058C #x912C001C) ; stw r9, 0x1C(r12) (save last_armmsg)
(gc-write32 #x00000590 #x39200016) ; li r9, 0x0016 (IY1|Y1_W1C|Y2_W1C)
(gc-write32 #x00000594 #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(gc-write32 #x00000598 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(gc-write32 #x0000059C #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(gc-write32 #x000005A0 #x812C000C) ; lwz r9, 0x0C(r12) (ipc_irq_cnt)
(gc-write32 #x000005A4 #x39290001) ; addi r9, r9, 1
(gc-write32 #x000005A8 #x912C000C) ; stw r9, 0x0C(r12)
(gc-write32 #x000005AC #x7D0FF120) ; mtcrf 0xFF, r8
(gc-write32 #x000005B0 #x4C000064) ; rfi

;; === Exception vector 0x800: FP Unavailable (real mode) ===
;; Enables MSR.FP (0x2000) in SRR1 and retries the faulting instruction.
(gc-write32 #x00000800 #x7D5A02A6) ; mfspr r10, SRR0
(gc-write32 #x00000804 #x7D7B02A6) ; mfspr r11, SRR1
(gc-write32 #x00000808 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000080C #x914C0004) ; stw r10, 0x04(r12) (save fp_srr0)
(gc-write32 #x00000810 #x916C0008) ; stw r11, 0x08(r12) (save fp_srr1)
(gc-write32 #x00000814 #x616B2000) ; ori r11, r11, 0x2000 (enable MSR.FP in SRR1)
(gc-write32 #x00000818 #x7D7B03A6) ; mtspr SRR1, r11
(gc-write32 #x0000081C #x812C0000) ; lwz r9, 0x00(r12) (fpunavail_cnt)
(gc-write32 #x00000820 #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000824 #x912C0000) ; stw r9, 0x00(r12)
(gc-write32 #x00000828 #x4C000064) ; rfi (retry faulting instruction with MSR.FP=1)

;; === Exception vector 0x900: Decrementer (real mode) ===
;; Resets DEC to 0x7FFFFFFF, increments dec_cnt, returns via rfi.
(gc-write32 #x00000900 #x3D207FFF) ; lis r9, 0x7FFF
(gc-write32 #x00000904 #x6129FFFF) ; ori r9, r9, 0xFFFF
(gc-write32 #x00000908 #x7D3603A6) ; mtdec r9 (reset DEC to 0x7FFFFFFF)
(gc-write32 #x0000090C #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x00000910 #x812C0030) ; lwz r9, 0x30(r12) (dec_cnt)
(gc-write32 #x00000914 #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000918 #x912C0030) ; stw r9, 0x30(r12)
(gc-write32 #x0000091C #x4C000064) ; rfi

;; === Main Broadway PPC32 routine at VA 0x80003100 (PA 0x00003100, MSR=0x8030, FP=0) ===
(gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000
(gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MEM1 mailbox VA)
(gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(gc-write32 #x0000310C #x61EF4000) ; ori r15, r15, 0x4000 (MEM2 mailbox VA)
(gc-write32 #x00003110 #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA via DBAT1)
(gc-write32 #x00003114 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(gc-write32 #x00003118 #x3E408000) ; lis r18, 0x8000
(gc-write32 #x0000311C #x62524100) ; ori r18, r18, 0x4100 (IPC cmd block VA)
(gc-write32 #x00003120 #x3A600000) ; li r19, 0 (expected ipc_irq_cnt)
(gc-write32 #x00003124 #x3EA08000) ; lis r21, 0x8000
(gc-write32 #x00003128 #x62B55000) ; ori r21, r21, 0x5000 (PS input buffer VA)
(gc-write32 #x0000312C #x3D20A000) ; lis r9, 0xA000 (HID2.LSQE|HID2.PSE)
(gc-write32 #x00003130 #x7D38E3A6) ; mtspr HID2 (920), r9
(gc-write32 #x00003134 #x3D200004) ; lis r9, 0x0004
(gc-write32 #x00003138 #x61290004) ; ori r9, r9, 0x0004 (GQR1: u8 scale 0)
(gc-write32 #x0000313C #x7D31E3A6) ; mtspr GQR1 (913), r9
(gc-write32 #x00003140 #x3D200107) ; lis r9, 0x0107
(gc-write32 #x00003144 #x61290107) ; ori r9, r9, 0x0107 (GQR2: s16 scale 1)
(gc-write32 #x00003148 #x7D32E3A6) ; mtspr GQR2 (914), r9
(gc-write32 #x0000314C #xE0351000) ; psq_l f1, 0(r21), 0, 1 (10.0, 20.0) [0x800]
(gc-write32 #x00003150 #xE0551002) ; psq_l f2, 2(r21), 0, 1 (3.0, 4.0)
(gc-write32 #x00003154 #x1061102A) ; ps_add f3, f1, f2 (13.0, 24.0)
(gc-write32 #x00003158 #xF06F1020) ; psq_st f3, 0x20(r15), 0, 1 (0D180000h)
(gc-write32 #x0000315C #xE0952008) ; psq_l f4, 8(r21), 0, 2 (-4.0, 6.0)
(gc-write32 #x00003160 #xE0B5200C) ; psq_l f5, 12(r21), 0, 2 (5.0, -3.0)
(gc-write32 #x00003164 #x10C4282A) ; ps_add f6, f4, f5 (1.0, 3.0)
(gc-write32 #x00003168 #xF0CF2024) ; psq_st f6, 0x24(r15), 0, 2 (00020006h)
(gc-write32 #x0000316C #x39200003) ; li r9, 0x0003 (PE TOK_EN|FIN_EN)
(gc-write32 #x00003170 #xB130100A) ; sth r9, 0x100A(r16) (PE_SR)
(gc-write32 #x00003174 #x39204700) ; li r9, 0x4700 (IPC|PE_FIN|PE_TOK|VI)
(gc-write32 #x00003178 #x91303004) ; stw r9, 0x3004(r16) (PI_INTMR)
(gc-write32 #x0000317C #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(gc-write32 #x00003180 #x91310034) ; stw r9, 0x0034(r17) (HW_PPCIRQMASK)
(gc-write32 #x00003184 #x39200010) ; li r9, 0x0010 (IY1)
(gc-write32 #x00003188 #x91310004) ; stw r9, 0x0004(r17) (HW_IPC_PPCCTRL)
(gc-write32 #x0000318C #x39200001) ; li r9, 1 (IOS_Open)
(gc-write32 #x00003190 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x00003194 #x39204200) ; li r9, 0x4200 (PA /dev/es)
(gc-write32 #x00003198 #x9132000C) ; stw r9, 0x0C(r18) (arg0=path_pa)
(gc-write32 #x0000319C #x39200000) ; li r9, 0 (mode=0)
(gc-write32 #x000031A0 #x91320010) ; stw r9, 0x10(r18) (arg1=mode)
(gc-write32 #x000031A4 #x4800015D) ; bl ipc_call (Open /dev/es)
(gc-write32 #x000031A8 #x61340000) ; mr r20, r9 (es_fd)
(gc-write32 #x000031AC #x928E0010) ; stw r20, 0x10(r14) (MEM1 es_fd)
(gc-write32 #x000031B0 #x39200007) ; li r9, 7 (IOS_Ioctlv)
(gc-write32 #x000031B4 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031B8 #x92920008) ; stw r20, 0x08(r18) (fd=es_fd)
(gc-write32 #x000031BC #x39200007) ; li r9, 7 (ES_GETDEVICEID)
(gc-write32 #x000031C0 #x9132000C) ; stw r9, 0x0C(r18) (arg0=ioctl)
(gc-write32 #x000031C4 #x39200000) ; li r9, 0 (in_cnt=0)
(gc-write32 #x000031C8 #x91320010) ; stw r9, 0x10(r18) (arg1=in_cnt)
(gc-write32 #x000031CC #x39200001) ; li r9, 1 (out_cnt=1)
(gc-write32 #x000031D0 #x91320014) ; stw r9, 0x14(r18) (arg2=out_cnt)
(gc-write32 #x000031D4 #x39204300) ; li r9, 0x4300 (vec_pa)
(gc-write32 #x000031D8 #x91320018) ; stw r9, 0x18(r18) (arg3=vec_pa)
(gc-write32 #x000031DC #x48000125) ; bl ipc_call (ES_GetDeviceId)
(gc-write32 #x000031E0 #x912E0014) ; stw r9, 0x14(r14) (MEM1 es_ioctlv_res)
(gc-write32 #x000031E4 #x39200002) ; li r9, 2 (IOS_Close)
(gc-write32 #x000031E8 #x91320000) ; stw r9, 0x00(r18)
(gc-write32 #x000031EC #x92920008) ; stw r20, 0x08(r18) (fd=es_fd)
(gc-write32 #x000031F0 #x48000111) ; bl ipc_call (Close es_fd)
(gc-write32 #x000031F4 #x912E0018) ; stw r9, 0x18(r14) (MEM1 es_close_res)
(gc-write32 #x000031F8 #x62168000) ; ori r22, r16, 0x8000 (WGP VA 0xCC008000)
(gc-write32 #x000031FC #x39200061) ; li r9, 0x61 (GX BP opcode)
(gc-write32 #x00003200 #x99360000) ; stb r9, 0(r22)
(gc-write32 #x00003204 #x3D204800) ; lis r9, 0x4800
(gc-write32 #x00003208 #x61290120) ; ori r9, r9, 0x0120 (BP 0x48 token 0x0120)
(gc-write32 #x0000320C #x91360000) ; stw r9, 0(r22)
(gc-write32 #x00003210 #x39200061) ; li r9, 0x61 (GX BP opcode)
(gc-write32 #x00003214 #x99360000) ; stb r9, 0(r22)
(gc-write32 #x00003218 #x3D204500) ; lis r9, 0x4500
(gc-write32 #x0000321C #x61290002) ; ori r9, r9, 0x0002 (BP 0x45 DrawDone)
(gc-write32 #x00003220 #x91360000) ; stw r9, 0(r22)
(gc-write32 #x00003224 #x812E0020) ; poll_tok: lwz r9, 0x20(r14)
(gc-write32 #x00003228 #x2C090000) ; cmpwi r9, 0
(gc-write32 #x0000322C #x4182FFF8) ; beq poll_tok
(gc-write32 #x00003230 #x812E0024) ; poll_fin: lwz r9, 0x24(r14)
(gc-write32 #x00003234 #x2C090000) ; cmpwi r9, 0
(gc-write32 #x00003238 #x4182FFF8) ; beq poll_fin
(gc-write32 #x0000323C #x39201080) ; li r9, 0x1080
(gc-write32 #x00003240 #xB130201C) ; sth r9, 0x201C(r16) (VI_TFBL hi)
(gc-write32 #x00003244 #x60098000) ; ori r9, r0, 0x8000
(gc-write32 #x00003248 #xB130201E) ; sth r9, 0x201E(r16) (VI_TFBL lo)
(gc-write32 #x0000324C #x39200001) ; li r9, 0x0001
(gc-write32 #x00003250 #xB1302032) ; sth r9, 0x2032(r16) (VI_DI0 lo)
(gc-write32 #x00003254 #x60099001) ; ori r9, r0, 0x9001 (IR_INT|IR_MASK|VCT=1)
(gc-write32 #x00003258 #xB1302030) ; sth r9, 0x2030(r16) (VI_DI0 hi -> PI VI IRQ)
(gc-write32 #x0000325C #x812E002C) ; poll_vi: lwz r9, 0x2C(r14)
(gc-write32 #x00003260 #x2C090000) ; cmpwi r9, 0
(gc-write32 #x00003264 #x4182FFF8) ; beq poll_vi
(gc-write32 #x00003268 #x39200001) ; li r9, 1
(gc-write32 #x0000326C #x7D3603A6) ; mtdec r9 (short DEC)
(gc-write32 #x00003270 #x812E0030) ; poll_dec: lwz r9, 0x30(r14)
(gc-write32 #x00003274 #x2C090000) ; cmpwi r9, 0
(gc-write32 #x00003278 #x4182FFF8) ; beq poll_dec
(gc-write32 #x0000327C #x812E0000) ; lwz r9, 0x00(r14) (fpunavail_cnt)
(gc-write32 #x00003280 #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x00003284 #x812E000C) ; lwz r9, 0x0C(r14) (ipc_irq_cnt)
(gc-write32 #x00003288 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x0000328C #x812E0020) ; lwz r9, 0x20(r14) (pe_tok_cnt)
(gc-write32 #x00003290 #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x00003294 #x812E0024) ; lwz r9, 0x24(r14) (pe_fin_cnt)
(gc-write32 #x00003298 #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x0000329C #x812E002C) ; lwz r9, 0x2C(r14) (vi_cnt)
(gc-write32 #x000032A0 #x912F0010) ; stw r9, 0x10(r15)
(gc-write32 #x000032A4 #x812E0030) ; lwz r9, 0x30(r14) (dec_cnt)
(gc-write32 #x000032A8 #x912F0014) ; stw r9, 0x14(r15)
(gc-write32 #x000032AC #x812E0034) ; lwz r9, 0x34(r14) (total_irqs)
(gc-write32 #x000032B0 #x912F0018) ; stw r9, 0x18(r15)
(gc-write32 #x000032B4 #x3D20B120) ; lis r9, 0xB120
(gc-write32 #x000032B8 #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x000032BC #x912E003C) ; stw r9, 0x3C(r14) (MEM1 done)
(gc-write32 #x000032C0 #x912F001C) ; stw r9, 0x1C(r15) (MEM2 done - LAST)
(gc-write32 #x000032C4 #x48000000) ; b .

;; === ipc_call helper at VA 0x80003300 (PA 0x00003300) ===
(gc-write32 #x00003300 #x3A730001) ; addi r19, r19, 1 (expected ipc_irq_cnt)
(gc-write32 #x00003304 #x39204100) ; li r9, 0x4100 (IPC cmd block PA)
(gc-write32 #x00003308 #x91310000) ; stw r9, 0x0000(r17) (HW_IPC_PPCMSG)
(gc-write32 #x0000330C #x39200011) ; li r9, 0x0011 (IY1 | X1)
(gc-write32 #x00003310 #x91310004) ; stw r9, 0x0004(r17) (HW_IPC_PPCCTRL)
(gc-write32 #x00003314 #x812E000C) ; poll_ipc: lwz r9, 0x0C(r14) (ipc_irq_cnt)
(gc-write32 #x00003318 #x7C099800) ; cmpw r9, r19
(gc-write32 #x0000331C #x4180FFF8) ; blt poll_ipc
(gc-write32 #x00003320 #x81320004) ; lwz r9, 0x04(r18) (reply result)
(gc-write32 #x00003324 #x4E800020) ; blr

;; Execute Broadway PPC32 starting with MSR.EE|IR|DR = 0x8030 (FP=0) until MEM2 done marker appears.
(let ((cpu *cpu*))
  (setf (ppu-pc cpu) #x80003100
        (ppu-npc cpu) #x80003100
        (ppu-msr cpu) #x00008030
        (aref (ppu-spr cpu) 920) 0
        (aref (ppu-gpr cpu) 0) 0)
  (dotimes (i 1500)
    (when (/= (gc-read32 #x1000401C) #xB120D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((fp-cnt    (gc-read32 #x00004000))
        (fp-srr0   (gc-read32 #x00004004))
        (fp-srr1   (gc-read32 #x00004008))
        (ipc-cnt   (gc-read32 #x0000400C))
        (es-fd     (gc-read32 #x00004010))
        (es-res    (gc-read32 #x00004014))
        (es-cls    (gc-read32 #x00004018))
        (arm-msg   (gc-read32 #x0000401C))
        (tok-cnt   (gc-read32 #x00004020))
        (fin-cnt   (gc-read32 #x00004024))
        (tok-val   (gc-read32 #x00004028))
        (vi-cnt    (gc-read32 #x0000402C))
        (dec-cnt   (gc-read32 #x00004030))
        (tot-irqs  (gc-read32 #x00004034))
        (last-pi   (gc-read32 #x00004038))
        (m1-done   (gc-read32 #x0000403C))
        (m2-fp     (gc-read32 #x10004000))
        (m2-ipc    (gc-read32 #x10004004))
        (m2-tok    (gc-read32 #x10004008))
        (m2-fin    (gc-read32 #x1000400C))
        (m2-vi     (gc-read32 #x10004010))
        (m2-dec    (gc-read32 #x10004014))
        (m2-tot    (gc-read32 #x10004018))
        (m2-done   (gc-read32 #x1000401C))
        (ps-u8     (gc-read32 #x10004020))
        (ps-s16    (gc-read32 #x10004024))
        (dev-id    (gc-read32 #x10004100))
        (pe-tok    (gc-read16 #x0C00100E))
        (xfb-pa    (vi-xfb-address 0))
        (pi-end    (gc-read32 #x0C003000))
        (pend      (if (pi-pending-p) 1 0)))
    (declare (type u32 fp-cnt fp-srr0 fp-srr1 ipc-cnt es-fd es-res es-cls arm-msg
                   tok-cnt fin-cnt tok-val vi-cnt dec-cnt tot-irqs last-pi m1-done
                   m2-fp m2-ipc m2-tok m2-fin m2-vi m2-dec m2-tot m2-done
                   ps-u8 ps-s16 dev-id xfb-pa pi-end pend)
             (type u16 pe-tok))
    (format t "fp-ps: cnt ~D srr0 ~8,'0X srr1 ~8,'0X u8 ~8,'0X s16 ~8,'0X~%"
            fp-cnt fp-srr0 fp-srr1 ps-u8 ps-s16)
    (format t "ipc: cnt ~D fd ~D res ~D close ~D dev-id ~8,'0X msg ~8,'0X~%"
            ipc-cnt es-fd es-res es-cls dev-id arm-msg)
    (format t "pe-vi: tok ~D fin ~D val ~4,'0X reg ~4,'0X vi ~D xfb ~8,'0X~%"
            tok-cnt fin-cnt tok-val pe-tok vi-cnt xfb-pa)
    (format t "dec: cnt ~D~%" dec-cnt)
    (format t "pi-end: total ~D last ~8,'0X sr ~8,'0X pend ~D~%"
            tot-irqs last-pi pi-end pend)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~D/~D/~D/~D/~D/~D/~8,'0X~%"
            m1-done m2-fp m2-ipc m2-tok m2-fin m2-vi m2-dec m2-tot m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch120: done~%")
