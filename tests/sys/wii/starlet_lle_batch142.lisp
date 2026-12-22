;;;; starlet_lle_batch142.lisp - Wii LLE Milestone Batch 142: Coupled Dual-CPU
;;;; Starlet HW_OTP (NG-ID / Common Key / NAND Key) + HW_GPIOB (DIR/OUT/IN/OWNER
;;;; + pin-10 edge IRQ/ack) + Broadway multi-source PI_INTSR dispatch (VI DI0 +
;;;; PE Token + PE Finish + ACR/IPC) over shared MEM2.
;;;;   Starlet (ARM926EJ-S): Boot0 -> SRAM, locks HW_BOOT0, releases Broadway,
;;;;     reads seeded HW_OTP slots 9/5/12, configures HW_GPIOB DIR/OUT/OWNER,
;;;;     verifies HW_GPIOB_IN & pin-10 INTFLAG -> HW_ARMIRQFLAG -> W1C ack,
;;;;     writes summary to MEM2 10050000h, notifies Broadway via HW_IPC_ARMMSG.
;;;;   Broadway (PPC32): enables PI_INTMR=0x4700, fires VI DI0 + PE Token (BP 48h)
;;;;     + PE Finish (BP 45h) + IPC doorbell, dispatches all 4 IRQ sources in 0x500,
;;;;     verifies Starlet's 6-word MEM2 buffer, sends X1 ACK (0xB142AC00), halts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Seed OTP slots 5 (Common Key word) and 12 (NAND Key word); slot 9 is default NG-ID 04030201h.
(starlet-set-otp-word 5 #xC0FFE142)
(starlet-set-otp-word 12 #x12345678)

;; Hold Broadway in reset until Starlet locks HW_BOOT0, enables IY1, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM2 telemetry blocks (10004000h-100041FFh) and shared buffer (10050000h-100500FFh).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Arm HW_GPIOB pin 10 active-high edge latch with INTMASK=0 so Starlet latches HW_ARMIRQFLAG
;; deterministically when it enables HW_GPIOB_INTMASK.
(sys.gc::hw-write32-raw #x0CC #x00000400) ; HW_GPIOB_INTLVL = bit 10 high
(sys.gc::hw-write32-raw #x0D4 #x00000000) ; HW_GPIOB_INTMASK = 0 (masked until Starlet enables)
(sys.gc::hw-gpiob-drive #x0400 #x0400)    ; rising edge on external input pin 10

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs; MSR = EE | IR | DR (0x8030).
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

;; === Broadway real-mode exception vector 0x500: multi-source PI External IRQ handler ===
;; Dispatches VI (0x0100), PE_TOKEN (0x0200), PE_FINISH (0x0400), and ACR/IPC (0x4000).
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x812C0040) ; lwz r9, 0x40(r12) (total_irqs)
(sys.gc::gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000051C #x912C0040) ; stw r9, 0x40(r12)
(sys.gc::gc-write32 #x00000520 #x812C0044) ; lwz r9, 0x44(r12) (pi_seen)
(sys.gc::gc-write32 #x00000524 #x716D4700) ; andi. r13, r11, 0x4700
(sys.gc::gc-write32 #x00000528 #x7D296B78) ; or r9, r9, r13
(sys.gc::gc-write32 #x0000052C #x912C0044) ; stw r9, 0x44(r12)
(sys.gc::gc-write32 #x00000530 #x71690100) ; andi. r9, r11, 0x0100 (VI)
(sys.gc::gc-write32 #x00000534 #x41820018) ; beq 0x54C
(sys.gc::gc-write32 #x00000538 #x39201000) ; li r9, 0x1000 (clear DI0 IR_STAT)
(sys.gc::gc-write32 #x0000053C #xB12A2030) ; sth r9, 0x2030(r10) (VI_DI0)
(sys.gc::gc-write32 #x00000540 #x812C0008) ; lwz r9, 0x08(r12) (vi_irq_cnt)
(sys.gc::gc-write32 #x00000544 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000548 #x912C0008) ; stw r9, 0x08(r12)
(sys.gc::gc-write32 #x0000054C #x71690200) ; andi. r9, r11, 0x0200 (PE_TOKEN)
(sys.gc::gc-write32 #x00000550 #x41820020) ; beq 0x570
(sys.gc::gc-write32 #x00000554 #xA12A100E) ; lhz r9, 0x100E(r10) (PE_TOKEN)
(sys.gc::gc-write32 #x00000558 #x912C0014) ; stw r9, 0x14(r12) (pe_token_val)
(sys.gc::gc-write32 #x0000055C #x39200007) ; li r9, 0x0007 (W1C TOKEN_INT)
(sys.gc::gc-write32 #x00000560 #xB12A100A) ; sth r9, 0x100A(r10) (PE_INTR)
(sys.gc::gc-write32 #x00000564 #x812C000C) ; lwz r9, 0x0C(r12) (pe_tok_irq_cnt)
(sys.gc::gc-write32 #x00000568 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000056C #x912C000C) ; stw r9, 0x0C(r12)
(sys.gc::gc-write32 #x00000570 #x71690400) ; andi. r9, r11, 0x0400 (PE_FINISH)
(sys.gc::gc-write32 #x00000574 #x41820018) ; beq 0x58C
(sys.gc::gc-write32 #x00000578 #x3920000B) ; li r9, 0x000B (W1C FINISH_INT)
(sys.gc::gc-write32 #x0000057C #xB12A100A) ; sth r9, 0x100A(r10) (PE_INTR)
(sys.gc::gc-write32 #x00000580 #x812C0010) ; lwz r9, 0x10(r12) (pe_fin_irq_cnt)
(sys.gc::gc-write32 #x00000584 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000588 #x912C0010) ; stw r9, 0x10(r12)
(sys.gc::gc-write32 #x0000058C #x71694000) ; andi. r9, r11, 0x4000 (ACR/IPC)
(sys.gc::gc-write32 #x00000590 #x4182002C) ; beq 0x5BC
(sys.gc::gc-write32 #x00000594 #x3D400D00) ; lis r10, 0x0D00
(sys.gc::gc-write32 #x00000598 #x812A0008) ; lwz r9, 0x08(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x0000059C #x912C0004) ; stw r9, 0x04(r12)
(sys.gc::gc-write32 #x000005A0 #x39200016) ; li r9, 0x0016 (IY1 | Y1_W1C)
(sys.gc::gc-write32 #x000005A4 #x912A0004) ; stw r9, 0x04(r10) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000005A8 #x3D204000) ; lis r9, 0x4000
(sys.gc::gc-write32 #x000005AC #x912A0030) ; stw r9, 0x30(r10) (HW_PPCIRQFLAG W1C)
(sys.gc::gc-write32 #x000005B0 #x812C0000) ; lwz r9, 0x00(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000005B4 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x000005B8 #x912C0000) ; stw r9, 0x00(r12)
(sys.gc::gc-write32 #x000005BC #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x000005C0 #x4C000064) ; rfi

;; === Broadway main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (telemetry)
(sys.gc::gc-write32 #x00003108 #x3DE09005) ; lis r15, 0x9005 (shared MEM2 buf)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO)
(sys.gc::gc-write32 #x00003114 #x3E40CC00) ; lis r18, 0xCC00
(sys.gc::gc-write32 #x00003118 #x62528000) ; ori r18, r18, 0x8000 (WGP 0xCC008000)
(sys.gc::gc-write32 #x0000311C #x3A604700) ; li r19, 0x4700
(sys.gc::gc-write32 #x00003120 #x92703004) ; stw r19, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x00003124 #x3E604000) ; lis r19, 0x4000
(sys.gc::gc-write32 #x00003128 #x92710034) ; stw r19, 0x34(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x0000312C #x3A600003) ; li r19, 0x0003
(sys.gc::gc-write32 #x00003130 #xB270100A) ; sth r19, 0x100A(r16) (PE_INTR)
(sys.gc::gc-write32 #x00003134 #x3A609001) ; li r19, 0xFFFF9001 (low16=9001h)
(sys.gc::gc-write32 #x00003138 #xB2702030) ; sth r19, 0x2030(r16) (VI_DI0 fire)
(sys.gc::gc-write32 #x0000313C #x3A600061) ; li r19, 0x61 (LOAD_BP_REG)
(sys.gc::gc-write32 #x00003140 #x9A720000) ; stb r19, 0(r18) (WGP)
(sys.gc::gc-write32 #x00003144 #x3E604800) ; lis r19, 0x4800
(sys.gc::gc-write32 #x00003148 #x62735678) ; ori r19, r19, 0x5678
(sys.gc::gc-write32 #x0000314C #x92720000) ; stw r19, 0(r18) (WGP BP 48h TokenInt)
(sys.gc::gc-write32 #x00003150 #x3A600061) ; li r19, 0x61 (LOAD_BP_REG)
(sys.gc::gc-write32 #x00003154 #x9A720000) ; stb r19, 0(r18) (WGP)
(sys.gc::gc-write32 #x00003158 #x3E604500) ; lis r19, 0x4500
(sys.gc::gc-write32 #x0000315C #x62730002) ; ori r19, r19, 0x0002
(sys.gc::gc-write32 #x00003160 #x92720000) ; stw r19, 0(r18) (WGP BP 45h DrawDone)
(sys.gc::gc-write32 #x00003164 #x3E60B142) ; lis r19, 0xB142
(sys.gc::gc-write32 #x00003168 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000316C #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003170 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003174 #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003178 #x826E0000) ; lwz r19, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000317C #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x00003180 #x4182FFF8) ; beq poll_ipc
(sys.gc::gc-write32 #x00003184 #x828F0000) ; lwz r20, 0x00(r15)
(sys.gc::gc-write32 #x00003188 #x928E0018) ; stw r20, 0x18(r14)
(sys.gc::gc-write32 #x0000318C #x82AF0004) ; lwz r21, 0x04(r15)
(sys.gc::gc-write32 #x00003190 #x92AE001C) ; stw r21, 0x1C(r14)
(sys.gc::gc-write32 #x00003194 #x82CF0008) ; lwz r22, 0x08(r15)
(sys.gc::gc-write32 #x00003198 #x92CE0020) ; stw r22, 0x20(r14)
(sys.gc::gc-write32 #x0000319C #x82EF000C) ; lwz r23, 0x0C(r15)
(sys.gc::gc-write32 #x000031A0 #x92EE0024) ; stw r23, 0x24(r14)
(sys.gc::gc-write32 #x000031A4 #x830F0010) ; lwz r24, 0x10(r15)
(sys.gc::gc-write32 #x000031A8 #x930E0028) ; stw r24, 0x28(r14)
(sys.gc::gc-write32 #x000031AC #x832F0014) ; lwz r25, 0x14(r15)
(sys.gc::gc-write32 #x000031B0 #x932E002C) ; stw r25, 0x2C(r14)
(sys.gc::gc-write32 #x000031B4 #x3E600102) ; lis r19, 0x0102
(sys.gc::gc-write32 #x000031B8 #x62730304) ; ori r19, r19, 0x0304
(sys.gc::gc-write32 #x000031BC #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031C0 #x4082005C) ; bne send_ack (0x321C)
(sys.gc::gc-write32 #x000031C4 #x3E6042E1) ; lis r19, 0x42E1
(sys.gc::gc-write32 #x000031C8 #x6273FFC0) ; ori r19, r19, 0xFFC0
(sys.gc::gc-write32 #x000031CC #x7C159800) ; cmpw r21, r19
(sys.gc::gc-write32 #x000031D0 #x4082004C) ; bne send_ack (0x321C)
(sys.gc::gc-write32 #x000031D4 #x3E607856) ; lis r19, 0x7856
(sys.gc::gc-write32 #x000031D8 #x62733412) ; ori r19, r19, 0x3412
(sys.gc::gc-write32 #x000031DC #x7C169800) ; cmpw r22, r19
(sys.gc::gc-write32 #x000031E0 #x4082003C) ; bne send_ack (0x321C)
(sys.gc::gc-write32 #x000031E4 #x3E602005) ; lis r19, 0x2005
(sys.gc::gc-write32 #x000031E8 #x62730000) ; ori r19, r19, 0x0000
(sys.gc::gc-write32 #x000031EC #x7C179800) ; cmpw r23, r19
(sys.gc::gc-write32 #x000031F0 #x4082002C) ; bne send_ack (0x321C)
(sys.gc::gc-write32 #x000031F4 #x3E603000) ; lis r19, 0x3000
(sys.gc::gc-write32 #x000031F8 #x62730000) ; ori r19, r19, 0x0000
(sys.gc::gc-write32 #x000031FC #x7C189800) ; cmpw r24, r19
(sys.gc::gc-write32 #x00003200 #x4082001C) ; bne send_ack (0x321C)
(sys.gc::gc-write32 #x00003204 #x3E600004) ; lis r19, 0x0004
(sys.gc::gc-write32 #x00003208 #x62730000) ; ori r19, r19, 0x0000
(sys.gc::gc-write32 #x0000320C #x7C199800) ; cmpw r25, r19
(sys.gc::gc-write32 #x00003210 #x4082000C) ; bne send_ack (0x321C)
(sys.gc::gc-write32 #x00003214 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x00003218 #x926E0030) ; stw r19, 0x30(r14) (ppc_match=1)
(sys.gc::gc-write32 #x0000321C #x3E60B142) ; lis r19, 0xB142
(sys.gc::gc-write32 #x00003220 #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x00003224 #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003228 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x0000322C #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003230 #x3E60B142) ; lis r19, 0xB142
(sys.gc::gc-write32 #x00003234 #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x00003238 #x926E003C) ; stw r19, 0x3C(r14) (ppc_done)
(sys.gc::gc-write32 #x0000323C #x48000000) ; b . (halt)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0138) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F5138) ; LDR R5, =MBOX_BASE (0x10004100)
(starlet-sram-write32 #x0048 #xE59F3138) ; LDR R3, =MEM2_BUF (0x10050000)
(starlet-sram-write32 #x004C #xE59F1138) ; LDR R1, =BOOT0_LOCK (0x1000)
(starlet-sram-write32 #x0050 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0054 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0058 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x005C #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x0060 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0064 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x0068 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x006C #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0070 #xE5908000) ; LDR R8, [R0, #0x000] (start msg from Broadway)
(starlet-sram-write32 #x0074 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0078 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x007C #xE59F110C) ; LDR R1, =FFFFFFFFh
(starlet-sram-write32 #x0080 #xE5801038) ; STR R1, [R0, #0x038] (W1C HW_ARMIRQFLAG)
(starlet-sram-write32 #x0084 #xE3A01B01) ; MOV R1, #0x0400 (+hw-irq-gpio+)
(starlet-sram-write32 #x0088 #xE580103C) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x008C #xE59F1100) ; LDR R1, =80000009h (OTP slot 9)
(starlet-sram-write32 #x0090 #xE58011EC) ; STR R1, [R0, #0x1EC] (HW_OTPCMD)
(starlet-sram-write32 #x0094 #xE59011F0) ; LDR R1, [R0, #0x1F0] (HW_OTPDATA -> NG-ID)
(starlet-sram-write32 #x0098 #xE5851000) ; STR R1, [R5, #0x00] (otp_ng_id LE)
(starlet-sram-write32 #x009C #xE5831000) ; STR R1, [R3, #0x00] (MEM2+00)
(starlet-sram-write32 #x00A0 #xE59F10F0) ; LDR R1, =80000005h (OTP slot 5)
(starlet-sram-write32 #x00A4 #xE58011EC) ; STR R1, [R0, #0x1EC] (HW_OTPCMD)
(starlet-sram-write32 #x00A8 #xE59011F0) ; LDR R1, [R0, #0x1F0] (HW_OTPDATA -> Common Key)
(starlet-sram-write32 #x00AC #xE5851004) ; STR R1, [R5, #0x04] (otp_common_key LE)
(starlet-sram-write32 #x00B0 #xE5831004) ; STR R1, [R3, #0x04] (MEM2+04)
(starlet-sram-write32 #x00B4 #xE59F10E0) ; LDR R1, =8000000Ch (OTP slot 12)
(starlet-sram-write32 #x00B8 #xE58011EC) ; STR R1, [R0, #0x1EC] (HW_OTPCMD)
(starlet-sram-write32 #x00BC #xE59011F0) ; LDR R1, [R0, #0x1F0] (HW_OTPDATA -> NAND Key)
(starlet-sram-write32 #x00C0 #xE5851008) ; STR R1, [R5, #0x08] (otp_nand_key LE)
(starlet-sram-write32 #x00C4 #xE5831008) ; STR R1, [R3, #0x08] (MEM2+08)
(starlet-sram-write32 #x00C8 #xE59F10D0) ; LDR R1, =00000120h (LED|SENSOR)
(starlet-sram-write32 #x00CC #xE58010C4) ; STR R1, [R0, #0x0C4] (HW_GPIOB_DIR)
(starlet-sram-write32 #x00D0 #xE58010C0) ; STR R1, [R0, #0x0C0] (HW_GPIOB_OUT)
(starlet-sram-write32 #x00D4 #xE585100C) ; STR R1, [R5, #0x0C] (gpiob_dir LE)
(starlet-sram-write32 #x00D8 #xE5851010) ; STR R1, [R5, #0x10] (gpiob_out LE)
(starlet-sram-write32 #x00DC #xE59010C8) ; LDR R1, [R0, #0x0C8] (HW_GPIOB_IN -> 0x520)
(starlet-sram-write32 #x00E0 #xE5851014) ; STR R1, [R5, #0x14] (gpiob_in LE)
(starlet-sram-write32 #x00E4 #xE583100C) ; STR R1, [R3, #0x0C] (MEM2+0C)
(starlet-sram-write32 #x00E8 #xE3A01030) ; MOV R1, #0x30 (HW_GPIOB_OWNER)
(starlet-sram-write32 #x00EC #xE58010DC) ; STR R1, [R0, #0x0DC] (HW_GPIOB_OWNER)
(starlet-sram-write32 #x00F0 #xE5851018) ; STR R1, [R5, #0x18] (gpio_owner LE)
(starlet-sram-write32 #x00F4 #xE5831010) ; STR R1, [R3, #0x10] (MEM2+10)
(starlet-sram-write32 #x00F8 #xE3A01B01) ; MOV R1, #0x0400 (pin 10)
(starlet-sram-write32 #x00FC #xE58010D4) ; STR R1, [R0, #0x0D4] (HW_GPIOB_INTMASK)
(starlet-sram-write32 #x0100 #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG -> 0x400)
(starlet-sram-write32 #x0104 #xE585101C) ; STR R1, [R5, #0x1C] (gpiob_irq_flag LE)
(starlet-sram-write32 #x0108 #xE5831014) ; STR R1, [R3, #0x14] (MEM2+14)
(starlet-sram-write32 #x010C #xE3A01B01) ; MOV R1, #0x0400 (W1C pin 10)
(starlet-sram-write32 #x0110 #xE58010D0) ; STR R1, [R0, #0x0D0] (HW_GPIOB_INTFLAG ack)
(starlet-sram-write32 #x0114 #xE5801038) ; STR R1, [R0, #0x038] (HW_ARMIRQFLAG ack)
(starlet-sram-write32 #x0118 #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG -> 0)
(starlet-sram-write32 #x011C #xE5851020) ; STR R1, [R5, #0x20] (gpiob_irq_ack LE)
(starlet-sram-write32 #x0120 #xE5803008) ; STR R3, [R0, #0x008] (HW_IPC_ARMMSG = 0x10050000)
(starlet-sram-write32 #x0124 #xE3A01014) ; MOV R1, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0128 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x012C #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1 ack)
(starlet-sram-write32 #x0130 #xE3110001) ; TST R1, #1
(starlet-sram-write32 #x0134 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x0138 #xE5909000) ; LDR R9, [R0, #0x000] (HW_IPC_PPCMSG = ppc_ack)
(starlet-sram-write32 #x013C #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0140 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0144 #xE59F2058) ; LDR R2, =CAFEBABEh
(starlet-sram-write32 #x0148 #xE5852044) ; STR R2, [R5, #0x44] (arm_done LE)
(starlet-sram-write32 #x014C #xE5859048) ; STR R9, [R5, #0x48] (ppc_ack LE)
(starlet-sram-write32 #x0150 #xEAFFFFFE) ; B . (halt)
;; Literal pool
(starlet-sram-write32 #x0180 #x0D800000) ; .word HW_BASE
(starlet-sram-write32 #x0184 #x10004100) ; .word MBOX_BASE
(starlet-sram-write32 #x0188 #x10050000) ; .word MEM2_BUF
(starlet-sram-write32 #x018C #x00001000) ; .word BOOT0_LOCK
(starlet-sram-write32 #x0190 #xFFFFFFFF) ; .word ALL_ONES
(starlet-sram-write32 #x0194 #x80000009) ; .word OTP_NG_ID
(starlet-sram-write32 #x0198 #x80000005) ; .word OTP_COMMON_KEY
(starlet-sram-write32 #x019C #x8000000C) ; .word OTP_NAND_KEY
(starlet-sram-write32 #x01A0 #x00000120) ; .word GPIOB_LED_SENSOR
(starlet-sram-write32 #x01A4 #xCAFEBABE) ; .word ARM_DONE

(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  (loop while (and (< steps 4000)
                   (or (/= (sys.gc::gc-read32 #x1000403C) #xB142D00E)
                       (/= (mem-read 32 #x10004144 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "otp: ng=~8,'0X common=~8,'0X nand=~8,'0X~%"
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le))
  (format t "gpio: dir=~8,'0X out=~8,'0X in=~8,'0X owner=~8,'0X irq=~8,'0X ack=~8,'0X~%"
          (mem-read 32 #x1000410C :le)
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004114 :le)
          (mem-read 32 #x10004118 :le)
          (mem-read 32 #x1000411C :le)
          (mem-read 32 #x10004120 :le))
  (format t "ppc-irq: vi=~D pe-tok=~D pe-fin=~D tok-val=~4,'0X ipc=~D total=~D seen=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004040)
          (sys.gc::gc-read32 #x10004044))
  (format t "mem2-buf: ng=~8,'0X common=~8,'0X nand=~8,'0X in=~8,'0X owner=~8,'0X irq=~8,'0X match=~D~%"
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004030))
  (format t "ipc: armmsg=~8,'0X ppc-ack=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X~%"
          (sys.gc::gc-read32 #x10004004)
          (mem-read 32 #x10004148 :le)
          rst-before
          (if (sys.gc::hw-ppc-in-reset-p) 1 0)
          (mem-read 32 #x10004144 :le)
          (sys.gc::gc-read32 #x1000403C))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch142: done~%"))
