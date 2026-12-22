;;;; wii_lle_live_quarter_millennium_grand_milestone_batch250.lisp - Wii LLE Batch 250:
;;;; Quarter-Millennium Grand Milestone (Unified Live Dual-CPU Test, Batches 246-249):
;;;; Starlet CP15 ID/Cache + Thumb-1 + UND + Multi-SWI (#0x10/#0x11/#0x12) + FIQ Banked
;;;; R8_fiq..R12_fiq Isolation + Broadway Advanced Paired-Singles + 4-Round Hollywood
;;;; IPC Ping-Pong & Full On-CPU Verification via starlet-step-dual.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem1-read32-le (pa)
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (+ pa 1)) 8)
          (ash (sys.gc::gc-read8 (+ pa 2)) 16)
          (ash (sys.gc::gc-read8 (+ pa 3)) 24)))

;;; Shared MEM1 IPC mailbox (PA 00004000h, Starlet 00004000h, Broadway EA 80004000h):
;;;   +00h: cmd        (LE, Broadway -> Starlet: 1..4)
;;;   +04h: payload    (LE, Broadway -> Starlet: 11110250h..44440250h)
;;;   +08h: reply      (LE, Starlet -> Broadway: payload ^ A5A50000h)
;;;   +0Ch: round_cnt  (LE, Starlet increments: 1..4)
;;;   +10h: round_done (LE, cleared by Broadway before send, set to 1 by 0x500 IRQ)
;;;   +14h: last_cmd   (LE, Starlet echoes cmd)
;;;
;;; Shared Result Table (PA 00005000h, Starlet 00005000h, Broadway EA 80005000h):
;;;   +00h (5000h): cp15_midr     (LE, 41069265h)
;;;   +04h (5004h): cp15_ctr      (LE, 1D112152h)
;;;   +08h (5008h): cp15_sctlr    (LE, 00002078h)
;;;   +0Ch (500Ch): thumb_res     (LE, 000124C0h)
;;;   +10h (5010h): thumb_lr      (LE, FFFF0258h)
;;;   +14h (5014h): und_cnt       (LE, 00000001h)
;;;   +18h (5018h): und_spsr      (LE, 000000D3h)
;;;   +1Ch (501Ch): und_lr        (LE, FFFF0264h)
;;;   +20h (5020h): swi10_res     (LE, 10002250h)
;;;   +24h (5024h): swi11_res     (LE, AAAA0250h)
;;;   +28h (5028h): swi_cnt       (LE, 00000003h)
;;;   +2Ch (502Ch): swi_last_num  (LE, 00000012h)
;;;   +30h (5030h): usr_cpsr      (LE, 000000D0h)
;;;   +34h (5034h): svc_cpsr_post (LE, 600000D3h)
;;;   +38h (5038h): fiq_cnt       (LE, 00000001h)
;;;   +3Ch (503Ch): fiq_r8        (LE, F8F80250h)
;;;   +40h (5040h): fiq_r12       (LE, FCFC0250h)
;;;   +44h (5044h): fiq_spsr      (LE, 00000093h)
;;;   +48h (5048h): svc_r8        (LE, 11110250h)
;;;   +4Ch (504Ch): svc_r9        (LE, 22220250h)
;;;   +50h (5050h): svc_r10       (LE, 33330250h)
;;;   +54h (5054h): svc_r11       (LE, 44440250h)
;;;   +58h (5058h): svc_r12       (LE, 55550250h)
;;;   +60h (5060h): reply_1       (LE, B4B40250h)
;;;   +64h (5064h): reply_2       (LE, 87870250h)
;;;   +68h (5068h): reply_3       (LE, 96960250h)
;;;   +6Ch (506Ch): reply_4       (LE, E1E10250h)
;;;   +70h (5070h): verify        (BE, 600D0250h on pass, DEAD0250h on fail)
;;;
;;; Broadway Advanced Paired-Singles buffer (PA 00006000h, Broadway EA 80006000h):
;;;   +00h..+07h: f1 = (-1.5f, 2.5f)  = BFC00000 40200000
;;;   +08h..+0Fh: f2 = ( 3.0f, -4.0f) = 40400000 C0800000
;;;   +10h..+17h: f3 = (10.0f, 20.0f) = 41200000 41A00000
;;;   +20h..+27h: ps_sel f1, f3, f2   = ( 3.0f,  20.0f) = 40400000 41A00000
;;;   +28h..+2Fh: ps_msub f1, f2, f3  = (-14.5f, -30.0f) = C1680000 C1F00000
;;;   +30h..+37h: ps_nmadd f1, f2, f3 = (-5.5f,  -10.0f) = C0B00000 C1200000
;;;   +38h..+3Fh: ps_muls0 f1, f2     = (-4.5f,    7.5f) = C0900000 40F00000
;;;   +40h..+47h: ps_sum1 f1, f3, f2  = (10.0f,  -5.5f) = 41200000 C0B00000
;;;   +48h..+4Bh: mfcr after ps_cmpu0 0,f1,f2 & ps_cmpu1 1,f1,f2 = 84000000

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 IPC mailbox (00004000h), result table (00005000h), and PS buffer (00006000h).
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x00006000 (* i 4)) 0))

;; Seed Paired-Singles float32 inputs in MEM1 (big-endian).
(write-ppc-words #x00006000
                 '(#xBFC00000 #x40200000   ; f1 = (-1.5f, 2.5f)
                   #x40400000 #xC0800000   ; f2 = ( 3.0f, -4.0f)
                   #x41200000 #x41A00000)) ; f3 = (10.0f, 20.0f)

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet finishes setup.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM image: vectors, UND, Multi-SWI, straight-line IRQ/FIQ, Thumb-1, main.
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEA00000D) ; 004: UND -> und (040h)
(starlet-sram-write32 #x008 #xEA000014) ; 008: SVC -> svc (060h)
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000028) ; 018: IRQ -> irq (0C0h)
(starlet-sram-write32 #x01C #xEA00003B) ; 01C: FIQ -> fiq (110h)
(starlet-sram-write32 #x040 #xE14F2000) ; 040: MRS R2, SPSR
(starlet-sram-write32 #x044 #xE5892018) ; 044: STR R2, [R9, #0x18] ; und_spsr
(starlet-sram-write32 #x048 #xE589E01C) ; 048: STR LR, [R9, #0x1C] ; und_lr
(starlet-sram-write32 #x04C #xE5992014) ; 04C: LDR R2, [R9, #0x14] ; und_cnt
(starlet-sram-write32 #x050 #xE2822001) ; 050: ADD R2, R2, #1
(starlet-sram-write32 #x054 #xE5892014) ; 054: STR R2, [R9, #0x14] ; und_cnt++
(starlet-sram-write32 #x058 #xE1B0F00E) ; 058: MOVS PC, LR
(starlet-sram-write32 #x060 #xE51E4004) ; 060: LDR R4, [LR, #-4] ; SWI insn
(starlet-sram-write32 #x064 #xE3C444FF) ; 064: BIC R4, R4, #0xFF000000
(starlet-sram-write32 #x068 #xE589402C) ; 068: STR R4, [R9, #0x2C] ; swi_last_num
(starlet-sram-write32 #x06C #xE5993028) ; 06C: LDR R3, [R9, #0x28] ; swi_cnt
(starlet-sram-write32 #x070 #xE2833001) ; 070: ADD R3, R3, #1
(starlet-sram-write32 #x074 #xE5893028) ; 074: STR R3, [R9, #0x28] ; swi_cnt++
(starlet-sram-write32 #x078 #xE3540010) ; 078: CMP R4, #0x10
(starlet-sram-write32 #x07C #x0A000004) ; 07C: BEQ swi_10 (094h)
(starlet-sram-write32 #x080 #xE3540011) ; 080: CMP R4, #0x11
(starlet-sram-write32 #x084 #x0A000004) ; 084: BEQ swi_11 (09Ch)
(starlet-sram-write32 #x088 #xE3540012) ; 088: CMP R4, #0x12
(starlet-sram-write32 #x08C #x0A000004) ; 08C: BEQ swi_12 (0A4h)
(starlet-sram-write32 #x090 #xE1B0F00E) ; 090: MOVS PC, LR
(starlet-sram-write32 #x094 #xE0800001) ; 094: swi_10: ADD R0, R0, R1
(starlet-sram-write32 #x098 #xE1B0F00E) ; 098: MOVS PC, LR
(starlet-sram-write32 #x09C #xE0200001) ; 09C: swi_11: EOR R0, R0, R1
(starlet-sram-write32 #x0A0 #xE1B0F00E) ; 0A0: MOVS PC, LR
(starlet-sram-write32 #x0A4 #xE1A0F00E) ; 0A4: swi_12: MOV PC, LR (elevate to SVC)
(starlet-sram-write32 #x0C0 #xE59FA03C) ; 0C0: LDR R10, =0D800000h (104h)
(starlet-sram-write32 #x0C4 #xE59A8000) ; 0C4: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x0C8 #xE5982000) ; 0C8: LDR R2, [R8, #0x00] ; cmd
(starlet-sram-write32 #x0CC #xE5882014) ; 0CC: STR R2, [R8, #0x14] ; last_cmd
(starlet-sram-write32 #x0D0 #xE5982004) ; 0D0: LDR R2, [R8, #0x04] ; payload
(starlet-sram-write32 #x0D4 #xE59F302C) ; 0D4: LDR R3, =A5A50000h (108h)
(starlet-sram-write32 #x0D8 #xE0222003) ; 0D8: EOR R2, R2, R3 ; reply = payload ^ A5A50000h
(starlet-sram-write32 #x0DC #xE5882008) ; 0DC: STR R2, [R8, #0x08] ; reply
(starlet-sram-write32 #x0E0 #xE598200C) ; 0E0: LDR R2, [R8, #0x0C] ; round_cnt
(starlet-sram-write32 #x0E4 #xE2822001) ; 0E4: ADD R2, R2, #1
(starlet-sram-write32 #x0E8 #xE588200C) ; 0E8: STR R2, [R8, #0x0C] ; save round_cnt
(starlet-sram-write32 #x0EC #xE58A8008) ; 0EC: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x0F0 #xE3A04015) ; 0F0: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x0F4 #xE58A400C) ; 0F4: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x0F8 #xE3A04101) ; 0F8: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0FC #xE58A4038) ; 0FC: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x100 #xE25EF004) ; 100: SUBS PC, LR, #4
(starlet-sram-write32 #x104 #x0D800000) ; 104: LIT hw_base
(starlet-sram-write32 #x108 #xA5A50000) ; 108: LIT xor_mask
(starlet-sram-write32 #x110 #xE59F0048) ; 110: LDR R0, =0D800000h (160h)
(starlet-sram-write32 #x114 #xE59F1048) ; 114: LDR R1, =00005000h (164h)
(starlet-sram-write32 #x118 #xE59F8048) ; 118: LDR R8, =F8F80250h (168h)
(starlet-sram-write32 #x11C #xE59F9048) ; 11C: LDR R9, =F9F90250h (16Ch)
(starlet-sram-write32 #x120 #xE59FA048) ; 120: LDR R10, =FAFA0250h (170h)
(starlet-sram-write32 #x124 #xE59FB048) ; 124: LDR R11, =FBFB0250h (174h)
(starlet-sram-write32 #x128 #xE59FC048) ; 128: LDR R12, =FCFC0250h (178h)
(starlet-sram-write32 #x12C #xE581803C) ; 12C: STR R8, [R1, #0x3C] ; fiq_r8
(starlet-sram-write32 #x130 #xE581C040) ; 130: STR R12, [R1, #0x40] ; fiq_r12
(starlet-sram-write32 #x134 #xE14F2000) ; 134: MRS R2, SPSR
(starlet-sram-write32 #x138 #xE5812044) ; 138: STR R2, [R1, #0x44] ; fiq_spsr
(starlet-sram-write32 #x13C #xE3A02001) ; 13C: MOV R2, #1
(starlet-sram-write32 #x140 #xE5812038) ; 140: STR R2, [R1, #0x38] ; fiq_cnt = 1
(starlet-sram-write32 #x144 #xE3A04001) ; 144: MOV R4, #1 ; +hw-irq-timer+
(starlet-sram-write32 #x148 #xE5804038) ; 148: STR R4, [R0, #0x38] ; W1C HW_ARMIRQFLAG.TIMER
(starlet-sram-write32 #x14C #xE3A04000) ; 14C: MOV R4, #0
(starlet-sram-write32 #x150 #xE5804014) ; 150: STR R4, [R0, #0x14] ; HW_ALARM = 0
(starlet-sram-write32 #x154 #xE5804040) ; 154: STR R4, [R0, #0x40] ; HW_ARMFIQMASK = 0
(starlet-sram-write32 #x158 #xE25EF004) ; 158: SUBS PC, LR, #4
(starlet-sram-write32 #x15C #xE1A00000) ; 15C: NOP
(starlet-sram-write32 #x160 #x0D800000) ; 160: LIT hw_base
(starlet-sram-write32 #x164 #x00005000) ; 164: LIT res_pa
(starlet-sram-write32 #x168 #xF8F80250) ; 168: LIT fiq_r8_val
(starlet-sram-write32 #x16C #xF9F90250) ; 16C: LIT fiq_r9_val
(starlet-sram-write32 #x170 #xFAFA0250) ; 170: LIT fiq_r10_val
(starlet-sram-write32 #x174 #xFBFB0250) ; 174: LIT fiq_r11_val
(starlet-sram-write32 #x178 #xFCFC0250) ; 178: LIT fiq_r12_val
(starlet-sram-write32 #x180 #x0104B510) ; 180: PUSH {R4, LR}; LSLS R4, R0, #4
(starlet-sram-write32 #x184 #x40481860) ; 184: ADDS R0, R4, R1; EORS R0, R1
(starlet-sram-write32 #x188 #x46C0BD10) ; 188: POP {R4, PC}; NOP
(starlet-sram-write32 #x200 #xE59F0138) ; 200: LDR R0, =0D800000h
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE321F0D2) ; 20C: MSR CPSR_c, #0xD2 (IRQ mode, I=1, F=1)
(starlet-sram-write32 #x210 #xE59FD12C) ; 210: LDR SP, =FFFF0C00h ; SP_irq
(starlet-sram-write32 #x214 #xE321F0D3) ; 214: MSR CPSR_c, #0xD3 (SVC mode, I=1, F=1)
(starlet-sram-write32 #x218 #xE59FD128) ; 218: LDR SP, =FFFF0E00h ; SP_svc
(starlet-sram-write32 #x21C #xE59F9128) ; 21C: LDR R9, =00005000h ; res_pa
(starlet-sram-write32 #x220 #xEE101F10) ; 220: MRC p15, 0, R1, c0, c0, 0 ; MIDR
(starlet-sram-write32 #x224 #xE5891000) ; 224: STR R1, [R9, #0x00] ; cp15_midr
(starlet-sram-write32 #x228 #xEE102F30) ; 228: MRC p15, 0, R2, c0, c0, 1 ; CTR
(starlet-sram-write32 #x22C #xE5892004) ; 22C: STR R2, [R9, #0x04] ; cp15_ctr
(starlet-sram-write32 #x230 #xEE113F10) ; 230: MRC p15, 0, R3, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x234 #xE5893008) ; 234: STR R3, [R9, #0x08] ; cp15_sctlr
(starlet-sram-write32 #x238 #xE3A04000) ; 238: MOV R4, #0
(starlet-sram-write32 #x23C #xEE074F15) ; 23C: MCR p15, 0, R4, c7, c5, 0 ; ICIALLU
(starlet-sram-write32 #x240 #xEE074F16) ; 240: MCR p15, 0, R4, c7, c6, 0 ; DCIALL
(starlet-sram-write32 #x244 #xEE074F9A) ; 244: MCR p15, 0, R4, c7, c10, 4 ; DWB
(starlet-sram-write32 #x248 #xE59F0100) ; 248: LDR R0, =00001234h
(starlet-sram-write32 #x24C #xE3A010FF) ; 24C: MOV R1, #0xFF
(starlet-sram-write32 #x250 #xE59F40FC) ; 250: LDR R4, =0D400181h ; thumb_sub
(starlet-sram-write32 #x254 #xE12FFF34) ; 254: BLX R4 (LR = FFFF0258h)
(starlet-sram-write32 #x258 #xE589000C) ; 258: STR R0, [R9, #0x0C] ; thumb_res
(starlet-sram-write32 #x25C #xE589E010) ; 25C: STR LR, [R9, #0x10] ; thumb_lr
(starlet-sram-write32 #x260 #xE7F000F0) ; 260: UND #0 (LR_und = FFFF0264h)
(starlet-sram-write32 #x264 #xE321F0D0) ; 264: MSR CPSR_c, #0xD0 (User mode)
(starlet-sram-write32 #x268 #xE59F00E8) ; 268: LDR R0, =10002000h
(starlet-sram-write32 #x26C #xE59F10E8) ; 26C: LDR R1, =00000250h
(starlet-sram-write32 #x270 #xEF000010) ; 270: SWI #0x10 (R0 = 10002250h)
(starlet-sram-write32 #x274 #xE5890020) ; 274: STR R0, [R9, #0x20] ; swi10_res
(starlet-sram-write32 #x278 #xE59F00E0) ; 278: LDR R0, =A5A50000h
(starlet-sram-write32 #x27C #xE59F10E0) ; 27C: LDR R1, =0F0F0250h
(starlet-sram-write32 #x280 #xEF000011) ; 280: SWI #0x11 (R0 = AAAA0250h)
(starlet-sram-write32 #x284 #xE5890024) ; 284: STR R0, [R9, #0x24] ; swi11_res
(starlet-sram-write32 #x288 #xE10F2000) ; 288: MRS R2, CPSR (usr_cpsr = D0h)
(starlet-sram-write32 #x28C #xE5892030) ; 28C: STR R2, [R9, #0x30] ; usr_cpsr
(starlet-sram-write32 #x290 #xEF000012) ; 290: SWI #0x12 (elevate to SVC via MOV PC, LR)
(starlet-sram-write32 #x294 #xE10F2000) ; 294: MRS R2, CPSR (svc_cpsr_post = 600000D3h)
(starlet-sram-write32 #x298 #xE5892034) ; 298: STR R2, [R9, #0x34] ; svc_cpsr_post
(starlet-sram-write32 #x29C #xE59F009C) ; 29C: LDR R0, =0D800000h
(starlet-sram-write32 #x2A0 #xE59F10A4) ; 2A0: LDR R1, =00005000h
(starlet-sram-write32 #x2A4 #xE59F80BC) ; 2A4: LDR R8, =11110250h
(starlet-sram-write32 #x2A8 #xE59F90BC) ; 2A8: LDR R9, =22220250h
(starlet-sram-write32 #x2AC #xE59FA0BC) ; 2AC: LDR R10, =33330250h
(starlet-sram-write32 #x2B0 #xE59FB0BC) ; 2B0: LDR R11, =44440250h
(starlet-sram-write32 #x2B4 #xE59FC0BC) ; 2B4: LDR R12, =55550250h
(starlet-sram-write32 #x2B8 #xE3A02C01) ; 2B8: MOV R2, #0x100
(starlet-sram-write32 #x2BC #xE5802010) ; 2BC: STR R2, [R0, #0x10] ; HW_TIMER = 0x100
(starlet-sram-write32 #x2C0 #xE5902010) ; 2C0: LDR R2, [R0, #0x10] ; read HW_TIMER
(starlet-sram-write32 #x2C4 #xE2822002) ; 2C4: ADD R2, R2, #2 ; alarm = HW_TIMER + 2
(starlet-sram-write32 #x2C8 #xE5802014) ; 2C8: STR R2, [R0, #0x14] ; HW_ALARM
(starlet-sram-write32 #x2CC #xE3A02001) ; 2CC: MOV R2, #1 ; +hw-irq-timer+
(starlet-sram-write32 #x2D0 #xE5802040) ; 2D0: STR R2, [R0, #0x40] ; HW_ARMFIQMASK = TIMER
(starlet-sram-write32 #x2D4 #xE328F000) ; 2D4: MSR CPSR_f, #0 ; clear NZCV
(starlet-sram-write32 #x2D8 #xE321F093) ; 2D8: MSR CPSR_c, #0x93 (SVC, I=1, F=0)
(starlet-sram-write32 #x2DC #xE5912038) ; 2DC: wait_fiq: LDR R2, [R1, #0x38] ; fiq_cnt
(starlet-sram-write32 #x2E0 #xE3520000) ; 2E0: CMP R2, #0
(starlet-sram-write32 #x2E4 #x0AFFFFFC) ; 2E4: BEQ wait_fiq (2DCh)
(starlet-sram-write32 #x2E8 #xE321F0D3) ; 2E8: MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(starlet-sram-write32 #x2EC #xE5818048) ; 2EC: STR R8, [R1, #0x48] ; svc_r8
(starlet-sram-write32 #x2F0 #xE581904C) ; 2F0: STR R9, [R1, #0x4C] ; svc_r9
(starlet-sram-write32 #x2F4 #xE581A050) ; 2F4: STR R10, [R1, #0x50] ; svc_r10
(starlet-sram-write32 #x2F8 #xE581B054) ; 2F8: STR R11, [R1, #0x54] ; svc_r11
(starlet-sram-write32 #x2FC #xE581C058) ; 2FC: STR R12, [R1, #0x58] ; svc_r12
(starlet-sram-write32 #x300 #xE3A02010) ; 300: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x304 #xE580200C) ; 304: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x308 #xE3A02101) ; 308: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x30C #xE580203C) ; 30C: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x310 #xE3E02000) ; 310: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x314 #xE5802194) ; 314: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x318 #xE321F053) ; 318: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(starlet-sram-write32 #x31C #xE3A02000) ; 31C: MOV R2, #0
(starlet-sram-write32 #x320 #xEE072F90) ; 320: wfi_loop: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x324 #xEAFFFFFD) ; 324: B wfi_loop (320h)
(starlet-sram-write32 #x340 #x0D800000) ; 340: LIT hw_base
(starlet-sram-write32 #x344 #xFFFF0C00) ; 344: LIT sp_irq
(starlet-sram-write32 #x348 #xFFFF0E00) ; 348: LIT sp_svc
(starlet-sram-write32 #x34C #x00005000) ; 34C: LIT res_pa
(starlet-sram-write32 #x350 #x00001234) ; 350: LIT thumb_in_r0
(starlet-sram-write32 #x354 #x0D400181) ; 354: LIT thumb_sub (bit 0 = 1)
(starlet-sram-write32 #x358 #x10002000) ; 358: LIT swi10_r0
(starlet-sram-write32 #x35C #x00000250) ; 35C: LIT swi10_r1
(starlet-sram-write32 #x360 #xA5A50000) ; 360: LIT swi11_r0
(starlet-sram-write32 #x364 #x0F0F0250) ; 364: LIT swi11_r1
(starlet-sram-write32 #x368 #x11110250) ; 368: LIT svc_r8_val
(starlet-sram-write32 #x36C #x22220250) ; 36C: LIT svc_r9_val
(starlet-sram-write32 #x370 #x33330250) ; 370: LIT svc_r10_val
(starlet-sram-write32 #x374 #x44440250) ; 374: LIT svc_r11_val
(starlet-sram-write32 #x378 #x55550250) ; 378: LIT svc_r12_val

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
;; Uses only r8..r13 so main loop state in r3..r7 / r14..r16 is never clobbered.
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x08)
    (lwbrx 13 11 8)                      ; reply = payload ^ A5A50000h (LE->BE)
    (li 8 #x0C)
    (lwbrx 12 11 8)                      ; round_cnt (1..4)
    (addi 8 12 -1)                       ; idx = round_cnt - 1
    (add 8 8 8)                          ; idx * 2
    (add 8 8 8)                          ; idx * 4
    (addi 8 8 #x60)                      ; offset 0x60..0x6C
    (li 12 #x5000)                       ; PA 00005000h (real mode)
    (stwbrx 13 12 8)                     ; result[0x60 + idx*4] = reply (LE)
    (li 9 1)
    (li 8 #x10)
    (stwbrx 9 11 8)                      ; mailbox[0x10] = round_done = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (W1C Y1, keep IY1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at physical 00010000h (EA 80010000h):
;; Runs Advanced Paired-Singles, executes 4-round IPC ping-pong, and verifies everything on-CPU.
(let ((prog
       '(;; Enable MSR.FP (0x2000) before Paired-Singles
         (mfmsr 4) (ori 4 4 #x2000) (mtmsr 4)
         ;; Enable HID2.LSQE | HID2.PSE = 0xA0000000, GQR0 = 0 (float32)
         (lis 4 #xA000) (mtspr 920 4)
         (li 4 0) (mtspr 912 4)
         ;; r12 = PS buffer EA (80006000h)
         (lis 12 #x8000) (ori 12 12 #x6000)
         (psq_l 1 #x00 12 0 0)               ; f1 = (-1.5f, 2.5f)
         (psq_l 2 #x08 12 0 0)               ; f2 = ( 3.0f, -4.0f)
         (psq_l 3 #x10 12 0 0)               ; f3 = (10.0f, 20.0f)
         (ps_sel 4 1 3 2)                    ; (3.0f, 20.0f)
         (psq_st 4 #x20 12 0 0)
         (ps_msub 5 1 2 3)                   ; (-14.5f, -30.0f)
         (psq_st 5 #x28 12 0 0)
         (ps_nmadd 6 1 2 3)                  ; (-5.5f, -10.0f)
         (psq_st 6 #x30 12 0 0)
         (ps_muls0 7 1 2)                    ; (-4.5f, 7.5f)
         (psq_st 7 #x38 12 0 0)
         (ps_sum1 8 1 3 2)                   ; (10.0f, -5.5f)
         (psq_st 8 #x40 12 0 0)
         (li 4 0) (mtcrf #xFF 4)
         (ps_cmpu0 0 1 2)                    ; CR0 = LT (8)
         (ps_cmpu1 1 1 2)                    ; CR1 = GT (4)
         (mfcr 4) (stw 4 #x48 12)            ; 84000000h
         ;; Set up PI & Hollywood IPC interrupts and enable MSR.EE (0x8000)
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
         ;; 4-round bidirectional Hollywood IPC ping-pong
         (lis 5 #x8000) (ori 5 5 #x4000)     ; r5 = MB_EA (80004000h)
         (lis 14 #x8000) (ori 14 14 #x5000)  ; r14 = RES_EA (80005000h)
         (li 15 1)                           ; r15 = cmd (1..4)
         (lis 16 #x1111) (ori 16 16 #x0250)  ; r16 = payload (11110250h..44440250h)
         round_loop
         (li 4 0) (li 6 #x10)
         (stwbrx 4 5 6)                      ; round_done = 0
         (li 6 #x00) (stwbrx 15 5 6)         ; mailbox.cmd = r15
         (li 6 #x04) (stwbrx 16 5 6)         ; mailbox.payload = r16
         (lis 6 #x0000) (ori 6 6 #x4000)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 00004000h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         wait_round
         (li 6 #x10) (lwbrx 7 5 6)
         (cmpwi 7 0)
         (beq wait_round)
         (addi 15 15 1)                      ; cmd++
         (lis 4 #x1111) (add 16 16 4)        ; payload += 11110000h
         (cmpwi 15 5)
         (blt round_loop)
         ;; Verify Starlet CP15 (MIDR, CTR, SCTLR)
         (li 6 #x00) (lwbrx 7 14 6)
         (lis 4 #x4106) (ori 4 4 #x9265)
         (cmpw 7 4) (bne fail)
         (li 6 #x04) (lwbrx 7 14 6)
         (lis 4 #x1D11) (ori 4 4 #x2152)
         (cmpw 7 4) (bne fail)
         (li 6 #x08) (lwbrx 7 14 6)
         (lis 4 #x0000) (ori 4 4 #x2078)
         (cmpw 7 4) (bne fail)
         ;; Verify Thumb-1 output and LR
         (li 6 #x0C) (lwbrx 7 14 6)
         (lis 4 #x0001) (ori 4 4 #x24C0)
         (cmpw 7 4) (bne fail)
         (li 6 #x10) (lwbrx 7 14 6)
         (lis 4 #xFFFF) (ori 4 4 #x0258)
         (cmpw 7 4) (bne fail)
         ;; Verify UND count, SPSR, LR
         (li 6 #x14) (lwbrx 7 14 6)
         (cmpwi 7 1) (bne fail)
         (li 6 #x18) (lwbrx 7 14 6)
         (cmpwi 7 #xD3) (bne fail)
         (li 6 #x1C) (lwbrx 7 14 6)
         (lis 4 #xFFFF) (ori 4 4 #x0264)
         (cmpw 7 4) (bne fail)
         ;; Verify Multi-SWI (#0x10, #0x11, #0x12) and User->SVC transition
         (li 6 #x20) (lwbrx 7 14 6)
         (lis 4 #x1000) (ori 4 4 #x2250)
         (cmpw 7 4) (bne fail)
         (li 6 #x24) (lwbrx 7 14 6)
         (lis 4 #xAAAA) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x28) (lwbrx 7 14 6)
         (cmpwi 7 3) (bne fail)
         (li 6 #x2C) (lwbrx 7 14 6)
         (cmpwi 7 #x12) (bne fail)
         (li 6 #x30) (lwbrx 7 14 6)
         (cmpwi 7 #xD0) (bne fail)
         (li 6 #x34) (lwbrx 7 14 6)
         (andi. 7 7 #xFF)
         (cmpwi 7 #xD3) (bne fail)
         ;; Verify FIQ banked R8_fiq..R12_fiq isolation & preserved SVC R8..R12
         (li 6 #x38) (lwbrx 7 14 6)
         (cmpwi 7 1) (bne fail)
         (li 6 #x3C) (lwbrx 7 14 6)
         (lis 4 #xF8F8) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x40) (lwbrx 7 14 6)
         (lis 4 #xFCFC) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x44) (lwbrx 7 14 6)
         (andi. 7 7 #xFF)
         (cmpwi 7 #x93) (bne fail)
         (li 6 #x48) (lwbrx 7 14 6)
         (lis 4 #x1111) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x4C) (lwbrx 7 14 6)
         (lis 4 #x2222) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x50) (lwbrx 7 14 6)
         (lis 4 #x3333) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x54) (lwbrx 7 14 6)
         (lis 4 #x4444) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x58) (lwbrx 7 14 6)
         (lis 4 #x5555) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         ;; Verify 4-round IPC ping-pong replies
         (li 6 #x0C) (lwbrx 7 5 6)
         (cmpwi 7 4) (bne fail)
         (li 6 #x14) (lwbrx 7 5 6)
         (cmpwi 7 4) (bne fail)
         (li 6 #x60) (lwbrx 7 14 6)
         (lis 4 #xB4B4) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x64) (lwbrx 7 14 6)
         (lis 4 #x8787) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x68) (lwbrx 7 14 6)
         (lis 4 #x9696) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         (li 6 #x6C) (lwbrx 7 14 6)
         (lis 4 #xE1E1) (ori 4 4 #x0250)
         (cmpw 7 4) (bne fail)
         ;; Verify Broadway Advanced Paired-Singles outputs & CR
         (lis 12 #x8000) (ori 12 12 #x6000)
         (lwz 7 #x20 12) (lis 4 #x4040) (cmpw 7 4) (bne fail)
         (lwz 7 #x24 12) (lis 4 #x41A0) (cmpw 7 4) (bne fail)
         (lwz 7 #x28 12) (lis 4 #xC168) (cmpw 7 4) (bne fail)
         (lwz 7 #x34 12) (lis 4 #xC120) (cmpw 7 4) (bne fail)
         (lwz 7 #x38 12) (lis 4 #xC090) (cmpw 7 4) (bne fail)
         (lwz 7 #x44 12) (lis 4 #xC0B0) (cmpw 7 4) (bne fail)
         (lwz 7 #x48 12) (lis 4 #x8400) (cmpw 7 4) (bne fail)
         (lis 4 #x600D) (ori 4 4 #x0250)
         (stw 4 #x70 14)
         (b spin)
         fail
         (lis 4 #xDEAD) (ori 4 4 #x0250)
         (stw 4 #x70 14)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 4096 4)

(format t "cp15: midr ~8,'0X ctr ~8,'0X sctlr ~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008))
(format t "thumb-und: res ~8,'0X lr ~8,'0X und ~D spsr ~8,'0X ulr ~8,'0X~%"
        (mem1-read32-le #x0000500C)
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x0000501C))
(format t "swi: r10 ~8,'0X r11 ~8,'0X cnt ~D last ~8,'0X usr ~8,'0X svc-post ~8,'0X~%"
        (mem1-read32-le #x00005020)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (mem1-read32-le #x00005034))
(format t "fiq: cnt ~D r8 ~8,'0X r12 ~8,'0X spsr ~8,'0X fiqmask ~8,'0X~%"
        (mem1-read32-le #x00005038)
        (mem1-read32-le #x0000503C)
        (mem1-read32-le #x00005040)
        (logand (mem1-read32-le #x00005044) #xFF)
        (sys.gc::hw-read32 #x040))
(format t "svc: r8 ~8,'0X r9 ~8,'0X r10 ~8,'0X r11 ~8,'0X r12 ~8,'0X~%"
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00005054)
        (mem1-read32-le #x00005058))
(format t "ps: sel ~8,'0X:~8,'0X msub ~8,'0X:~8,'0X nmadd ~8,'0X:~8,'0X muls0 ~8,'0X:~8,'0X sum1 ~8,'0X:~8,'0X cr ~8,'0X~%"
        (sys.gc::gc-read32 #x00006020)
        (sys.gc::gc-read32 #x00006024)
        (sys.gc::gc-read32 #x00006028)
        (sys.gc::gc-read32 #x0000602C)
        (sys.gc::gc-read32 #x00006030)
        (sys.gc::gc-read32 #x00006034)
        (sys.gc::gc-read32 #x00006038)
        (sys.gc::gc-read32 #x0000603C)
        (sys.gc::gc-read32 #x00006040)
        (sys.gc::gc-read32 #x00006044)
        (sys.gc::gc-read32 #x00006048))
(format t "ipc-rounds: cnt ~D last-cmd ~D r1 ~8,'0X r2 ~8,'0X r3 ~8,'0X r4 ~8,'0X~%"
        (mem1-read32-le #x0000400C)
        (mem1-read32-le #x00004014)
        (mem1-read32-le #x00005060)
        (mem1-read32-le #x00005064)
        (mem1-read32-le #x00005068)
        (mem1-read32-le #x0000506C))
(format t "verify: ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (sys.gc::gc-read32 #x00005070)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
