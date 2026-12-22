;;;; starlet_lle_batch145.lisp - Wii LLE Milestone Batch 145: Coupled Live Dual-CPU
;;;; Starlet HW_SDHC0 (0D070000h) multi-block SD read DMA (CMD18, 2x512B) into
;;;; MEM2 (10050000h) -> HW_SHA-1 (0D030000h) integrity digest (10050400h) paired
;;;; with Broadway CP/WGP GX FIFO command stream (PE Token 1450h + PE Finish +
;;;; VI DI0), DEC 0x900 periodic ticks (2), and HW_IPC round-trip.
;;;;   Starlet (ARM926EJ-S, telemetry 10004100h LE): Boot0 -> SRAM, locks
;;;;     HW_BOOT0, releases Broadway, handles start X1, executes HW_SDHC0 CMD18
;;;;     multi-block DMA read (2x512B from sector 1 -> 10050000h), W1C acks SD0
;;;;     IRQ, computes HW_SHA-1 over the first 64B block into 10050400h (BE),
;;;;     notifies Broadway via HW_IPC_ARMMSG, waits for final X1 ACK, and halts.
;;;;   Broadway (PPC32, telemetry 10004000h BE): arms DEC 0x900 (2 ticks) +
;;;;     PI_INTMR (VI | PE_TOKEN | PE_FINISH | ACR/IPC), fires VI DI0 and submits
;;;;     live CP/WGP GX stream (0CC008000h via lis/ori) with PE Token 1450h and
;;;;     PE Finish, dispatches all IRQs cleanly, verifies Starlet's SDHC0 data +
;;;;     SHA-1 digest in MEM2 (90050000h/90050400h), sends X1 ACK (B145AC00h),
;;;;     writes ppc_done = B145D00Eh, and halts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet locks HW_BOOT0, enables IY1, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear non-overlapping MEM2 telemetry blocks (Broadway 10004000h-100040FFh,
;; Starlet 10004100h-100041FFh) and shared SDHC0/SHA-1 buffers (10050000h-100504FFh).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Seed SDHC0 sectors 1 and 2 (offset 512..1535, 1024 bytes) with deterministic pattern.
(dotimes (i 1024)
  (starlet-sdhc-poke8 0 (+ 512 i) (logand (+ #x41 i) #xFF)))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs; MSR = EE | IR | DR (0x8030) at VA 0x80003100.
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
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (telemetry PA 10004000h)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x812C0048) ; lwz r9, 0x48(r12) (total_irqs)
(sys.gc::gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000051C #x912C0048) ; stw r9, 0x48(r12)
(sys.gc::gc-write32 #x00000520 #x812C004C) ; lwz r9, 0x4C(r12) (pi_seen)
(sys.gc::gc-write32 #x00000524 #x716D4700) ; andi. r13, r11, 0x4700
(sys.gc::gc-write32 #x00000528 #x7D296B78) ; or r9, r9, r13
(sys.gc::gc-write32 #x0000052C #x912C004C) ; stw r9, 0x4C(r12)
(sys.gc::gc-write32 #x00000530 #x71690100) ; andi. r9, r11, 0x0100 (VI)
(sys.gc::gc-write32 #x00000534 #x41820018) ; beq chk_pe_tok
(sys.gc::gc-write32 #x00000538 #x39201000) ; li r9, 0x1000 (clear DI0 IR_STAT)
(sys.gc::gc-write32 #x0000053C #xB12A2030) ; sth r9, 0x2030(r10) (VI_DI0)
(sys.gc::gc-write32 #x00000540 #x812C0008) ; lwz r9, 0x08(r12) (vi_irq_cnt)
(sys.gc::gc-write32 #x00000544 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000548 #x912C0008) ; stw r9, 0x08(r12)
(sys.gc::gc-write32 #x0000054C #x71690200) ; andi. r9, r11, 0x0200 (PE_TOKEN)
(sys.gc::gc-write32 #x00000550 #x41820020) ; beq chk_pe_fin
(sys.gc::gc-write32 #x00000554 #xA12A100E) ; lhz r9, 0x100E(r10) (PE_TOKEN)
(sys.gc::gc-write32 #x00000558 #x912C0014) ; stw r9, 0x14(r12) (pe_token_val)
(sys.gc::gc-write32 #x0000055C #x39200007) ; li r9, 0x0007 (W1C TOKEN_INT)
(sys.gc::gc-write32 #x00000560 #xB12A100A) ; sth r9, 0x100A(r10) (PE_INTR)
(sys.gc::gc-write32 #x00000564 #x812C000C) ; lwz r9, 0x0C(r12) (pe_tok_irq_cnt)
(sys.gc::gc-write32 #x00000568 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000056C #x912C000C) ; stw r9, 0x0C(r12)
(sys.gc::gc-write32 #x00000570 #x71690400) ; andi. r9, r11, 0x0400 (PE_FINISH)
(sys.gc::gc-write32 #x00000574 #x41820018) ; beq chk_ipc
(sys.gc::gc-write32 #x00000578 #x3920000B) ; li r9, 0x000B (W1C FINISH_INT)
(sys.gc::gc-write32 #x0000057C #xB12A100A) ; sth r9, 0x100A(r10) (PE_INTR)
(sys.gc::gc-write32 #x00000580 #x812C0010) ; lwz r9, 0x10(r12) (pe_fin_irq_cnt)
(sys.gc::gc-write32 #x00000584 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000588 #x912C0010) ; stw r9, 0x10(r12)
(sys.gc::gc-write32 #x0000058C #x71694000) ; andi. r9, r11, 0x4000 (ACR/IPC)
(sys.gc::gc-write32 #x00000590 #x4182002C) ; beq done
(sys.gc::gc-write32 #x00000594 #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x00000598 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x0000059C #x912C0018) ; stw r9, 0x18(r12) (last_armmsg)
(sys.gc::gc-write32 #x000005A0 #x39200016) ; li r9, 0x0016 (IY1 | Y1_W1C | Y2_W1C)
(sys.gc::gc-write32 #x000005A4 #x912A0004) ; stw r9, 0x0004(r10) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000005A8 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x000005AC #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x000005B0 #x812C0000) ; lwz r9, 0x00(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000005B4 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x000005B8 #x912C0000) ; stw r9, 0x00(r12)
(sys.gc::gc-write32 #x000005BC #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x000005C0 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x900: periodic Decrementer (DEC) handler ===
(sys.gc::gc-write32 #x00000900 #x7D600026) ; mfcr r11
(sys.gc::gc-write32 #x00000904 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000908 #x618C4000) ; ori r12, r12, 0x4000 (telemetry PA 10004000h)
(sys.gc::gc-write32 #x0000090C #x812C0004) ; lwz r9, 0x04(r12) (dec_cnt)
(sys.gc::gc-write32 #x00000910 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000914 #x912C0004) ; stw r9, 0x04(r12)
(sys.gc::gc-write32 #x00000918 #x2C090001) ; cmpwi r9, 1
(sys.gc::gc-write32 #x0000091C #x40820018) ; bne tick2
(sys.gc::gc-write32 #x00000920 #x7D2C42E6) ; mftb r9 (tick 1)
(sys.gc::gc-write32 #x00000924 #x912C001C) ; stw r9, 0x1C(r12) (tb_tick1)
(sys.gc::gc-write32 #x00000928 #x39200001) ; li r9, 1 (reload DEC)
(sys.gc::gc-write32 #x0000092C #x7D3603A6) ; mtdec r9
(sys.gc::gc-write32 #x00000930 #x48000020) ; b dec_done
(sys.gc::gc-write32 #x00000934 #x2C090002) ; cmpwi r9, 2
(sys.gc::gc-write32 #x00000938 #x4082000C) ; bne dec_stop
(sys.gc::gc-write32 #x0000093C #x7D2C42E6) ; mftb r9 (tick 2)
(sys.gc::gc-write32 #x00000940 #x912C0020) ; stw r9, 0x20(r12) (tb_tick2)
(sys.gc::gc-write32 #x00000944 #x3D207FFF) ; lis r9, 0x7FFF
(sys.gc::gc-write32 #x00000948 #x6129FFFF) ; ori r9, r9, 0xFFFF (0x7FFFFFFF)
(sys.gc::gc-write32 #x0000094C #x7D3603A6) ; mtdec r9 (disarm DEC)
(sys.gc::gc-write32 #x00000950 #x7D6FF120) ; mtcrf 0xFF, r11
(sys.gc::gc-write32 #x00000954 #x4C000064) ; rfi

;; === Broadway PPC32 main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (telemetry VA 90004000h)
(sys.gc::gc-write32 #x00003108 #x3DE09005) ; lis r15, 0x9005 (shared MEM2 VA 90050000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3E40CC00) ; lis r18, 0xCC00
(sys.gc::gc-write32 #x00003118 #x62528000) ; ori r18, r18, 0x8000 (CP/WGP 0xCC008000)
(sys.gc::gc-write32 #x0000311C #x3A604700) ; li r19, 0x4700 (VI | PE_TOK | PE_FIN | ACR/IPC)
(sys.gc::gc-write32 #x00003120 #x92703004) ; stw r19, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x00003124 #x3E604000) ; lis r19, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003128 #x92710034) ; stw r19, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x0000312C #x3A600003) ; li r19, 0x0003
(sys.gc::gc-write32 #x00003130 #xB270100A) ; sth r19, 0x100A(r16) (PE_INTR enable TOKEN|FINISH)
(sys.gc::gc-write32 #x00003134 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x00003138 #x7E7603A6) ; mtdec r19 (arm DEC for 2 periodic ticks)
(sys.gc::gc-write32 #x0000313C #x3A609001) ; li r19, 0xFFFF9001 (low16=9001h VI_DI0)
(sys.gc::gc-write32 #x00003140 #xB2702030) ; sth r19, 0x2030(r16) (VI_DI0 fire)
(sys.gc::gc-write32 #x00003144 #x3A600061) ; li r19, 0x61 (LOAD_BP_REG)
(sys.gc::gc-write32 #x00003148 #x9A720000) ; stb r19, 0(r18) (WGP)
(sys.gc::gc-write32 #x0000314C #x3E604800) ; lis r19, 0x4800
(sys.gc::gc-write32 #x00003150 #x62731450) ; ori r19, r19, 0x1450
(sys.gc::gc-write32 #x00003154 #x92720000) ; stw r19, 0(r18) (WGP BP 48h TokenInt=1450h)
(sys.gc::gc-write32 #x00003158 #x3A600061) ; li r19, 0x61 (LOAD_BP_REG)
(sys.gc::gc-write32 #x0000315C #x9A720000) ; stb r19, 0(r18) (WGP)
(sys.gc::gc-write32 #x00003160 #x3E604500) ; lis r19, 0x4500
(sys.gc::gc-write32 #x00003164 #x62730002) ; ori r19, r19, 0x0002
(sys.gc::gc-write32 #x00003168 #x92720000) ; stw r19, 0(r18) (WGP BP 45h DrawDone)
(sys.gc::gc-write32 #x0000316C #x3E60B145) ; lis r19, 0xB145
(sys.gc::gc-write32 #x00003170 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x00003174 #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003178 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x0000317C #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003180 #x826E0000) ; lwz r19, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003184 #x2C130001) ; cmpwi r19, 1
(sys.gc::gc-write32 #x00003188 #x4082FFF8) ; bne wait_ipc
(sys.gc::gc-write32 #x0000318C #x826E0004) ; lwz r19, 0x04(r14) (dec_cnt)
(sys.gc::gc-write32 #x00003190 #x2C130002) ; cmpwi r19, 2
(sys.gc::gc-write32 #x00003194 #x4180FFF8) ; blt wait_dec
(sys.gc::gc-write32 #x00003198 #x826E001C) ; lwz r19, 0x1C(r14) (tb_tick1)
(sys.gc::gc-write32 #x0000319C #x28130000) ; cmplwi r19, 0
(sys.gc::gc-write32 #x000031A0 #x41820018) ; beq tb_done
(sys.gc::gc-write32 #x000031A4 #x828E0020) ; lwz r20, 0x20(r14) (tb_tick2)
(sys.gc::gc-write32 #x000031A8 #x7C149840) ; cmplw r20, r19
(sys.gc::gc-write32 #x000031AC #x4081000C) ; ble tb_done
(sys.gc::gc-write32 #x000031B0 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x000031B4 #x926E0024) ; stw r19, 0x24(r14) (tb_mono=1)
(sys.gc::gc-write32 #x000031B8 #x828F0000) ; lwz r20, 0x0000(r15) (sd_w0)
(sys.gc::gc-write32 #x000031BC #x928E0028) ; stw r20, 0x28(r14)
(sys.gc::gc-write32 #x000031C0 #x82AF03FC) ; lwz r21, 0x03FC(r15) (sd_w1)
(sys.gc::gc-write32 #x000031C4 #x92AE002C) ; stw r21, 0x2C(r14)
(sys.gc::gc-write32 #x000031C8 #x82CF0400) ; lwz r22, 0x0400(r15) (sha_w0)
(sys.gc::gc-write32 #x000031CC #x92CE0030) ; stw r22, 0x30(r14)
(sys.gc::gc-write32 #x000031D0 #x82EF0404) ; lwz r23, 0x0404(r15) (sha_w1)
(sys.gc::gc-write32 #x000031D4 #x92EE0034) ; stw r23, 0x34(r14)
(sys.gc::gc-write32 #x000031D8 #x830F0408) ; lwz r24, 0x0408(r15) (sha_w2)
(sys.gc::gc-write32 #x000031DC #x930E0038) ; stw r24, 0x38(r14)
(sys.gc::gc-write32 #x000031E0 #x832F040C) ; lwz r25, 0x040C(r15) (sha_w3)
(sys.gc::gc-write32 #x000031E4 #x932E003C) ; stw r25, 0x3C(r14)
(sys.gc::gc-write32 #x000031E8 #x834F0410) ; lwz r26, 0x0410(r15) (sha_w4)
(sys.gc::gc-write32 #x000031EC #x934E0040) ; stw r26, 0x40(r14)
(sys.gc::gc-write32 #x000031F0 #x3E604142) ; lis r19, 0x4142
(sys.gc::gc-write32 #x000031F4 #x62734344) ; ori r19, r19, 0x4344
(sys.gc::gc-write32 #x000031F8 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031FC #x40820084) ; bne send_ack
(sys.gc::gc-write32 #x00003200 #x3E603D3E) ; lis r19, 0x3D3E
(sys.gc::gc-write32 #x00003204 #x62733F40) ; ori r19, r19, 0x3F40
(sys.gc::gc-write32 #x00003208 #x7C159800) ; cmpw r21, r19
(sys.gc::gc-write32 #x0000320C #x40820074) ; bne send_ack
(sys.gc::gc-write32 #x00003210 #x3E600FFD) ; lis r19, 0x0FFD
(sys.gc::gc-write32 #x00003214 #x627335DB) ; ori r19, r19, 0x35DB
(sys.gc::gc-write32 #x00003218 #x7C169800) ; cmpw r22, r19
(sys.gc::gc-write32 #x0000321C #x40820064) ; bne send_ack
(sys.gc::gc-write32 #x00003220 #x3E609227) ; lis r19, 0x9227
(sys.gc::gc-write32 #x00003224 #x62738843) ; ori r19, r19, 0x8843
(sys.gc::gc-write32 #x00003228 #x7C179800) ; cmpw r23, r19
(sys.gc::gc-write32 #x0000322C #x40820054) ; bne send_ack
(sys.gc::gc-write32 #x00003230 #x3E6018CC) ; lis r19, 0x18CC
(sys.gc::gc-write32 #x00003234 #x6273A75A) ; ori r19, r19, 0xA75A
(sys.gc::gc-write32 #x00003238 #x7C189800) ; cmpw r24, r19
(sys.gc::gc-write32 #x0000323C #x40820044) ; bne send_ack
(sys.gc::gc-write32 #x00003240 #x3E6068E4) ; lis r19, 0x68E4
(sys.gc::gc-write32 #x00003244 #x62731CA0) ; ori r19, r19, 0x1CA0
(sys.gc::gc-write32 #x00003248 #x7C199800) ; cmpw r25, r19
(sys.gc::gc-write32 #x0000324C #x40820034) ; bne send_ack
(sys.gc::gc-write32 #x00003250 #x3E60408C) ; lis r19, 0x408C
(sys.gc::gc-write32 #x00003254 #x627368FE) ; ori r19, r19, 0x68FE
(sys.gc::gc-write32 #x00003258 #x7C1A9800) ; cmpw r26, r19
(sys.gc::gc-write32 #x0000325C #x40820024) ; bne send_ack
(sys.gc::gc-write32 #x00003260 #x826E0014) ; lwz r19, 0x14(r14) (pe_token_val)
(sys.gc::gc-write32 #x00003264 #x28131450) ; cmplwi r19, 0x1450
(sys.gc::gc-write32 #x00003268 #x40820018) ; bne send_ack
(sys.gc::gc-write32 #x0000326C #x826E0024) ; lwz r19, 0x24(r14) (tb_mono)
(sys.gc::gc-write32 #x00003270 #x2C130001) ; cmpwi r19, 1
(sys.gc::gc-write32 #x00003274 #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x00003278 #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x0000327C #x926E0044) ; stw r19, 0x44(r14) (all_match=1)
(sys.gc::gc-write32 #x00003280 #x3E60B145) ; lis r19, 0xB145
(sys.gc::gc-write32 #x00003284 #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x00003288 #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000328C #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003290 #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003294 #x3E60B145) ; lis r19, 0xB145
(sys.gc::gc-write32 #x00003298 #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x0000329C #x926E0050) ; stw r19, 0x50(r14) (ppc_done LAST)
(sys.gc::gc-write32 #x000032A0 #x48000000) ; b . (halt)

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F01A8) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F81A8) ; LDR R8, =ARM_STATS (0x10004100)
(starlet-sram-write32 #x0048 #xE59F91A8) ; LDR R9, =SD0_BASE (0x0D070000)
(starlet-sram-write32 #x004C #xE59FA1A8) ; LDR R10, =SHA_BASE (0x0D030000)
(starlet-sram-write32 #x0050 #xE59F61A8) ; LDR R6, =SD_DST (0x10050000)
(starlet-sram-write32 #x0054 #xE59F71A8) ; LDR R7, =SHA_DST (0x10050400)
(starlet-sram-write32 #x0058 #xE59F11A8) ; LDR R1, =BOOT0_LOCK (0x00001000)
(starlet-sram-write32 #x005C #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0060 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0064 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0068 #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x006C #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0070 #xE590100C) ; LDR R1, [R0, #0x00C]
(starlet-sram-write32 #x0074 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0078 #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x007C #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0080 #xE5883000) ; STR R3, [R8, #0x000] (arm_start_ppcmsg)
(starlet-sram-write32 #x0084 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0088 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x008C #xE5802038) ; STR R2, [R0, #0x038] (clear HW_ARMIRQFLAG)
(starlet-sram-write32 #x0090 #xE3A01080) ; MOV R1, #0x80 (+hw-irq-sd0+)
(starlet-sram-write32 #x0094 #xE580103C) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x0098 #xE59F116C) ; LDR R1, =SD0_CLK_EN (0x000E0101)
(starlet-sram-write32 #x009C #xE589102C) ; STR R1, [R9, #0x02C] (CLOCK_CONTROL)
(starlet-sram-write32 #x00A0 #xE599102C) ; LDR R1, [R9, #0x02C] (CLK -> 000E0103)
(starlet-sram-write32 #x00A4 #xE5881004) ; STR R1, [R8, #0x004] (sd0_clk)
(starlet-sram-write32 #x00A8 #xE3A01003) ; MOV R1, #0x03 (CMD | XFER_COMPLETE)
(starlet-sram-write32 #x00AC #xE5891034) ; STR R1, [R9, #0x034] (INT_STATUS_EN)
(starlet-sram-write32 #x00B0 #xE5891038) ; STR R1, [R9, #0x038] (INT_SIGNAL_EN)
(starlet-sram-write32 #x00B4 #xE5896000) ; STR R6, [R9, #0x000] (SDMA_SYSADDR=10050000h)
(starlet-sram-write32 #x00B8 #xE59F1150) ; LDR R1, =BLK_2X512 (0x00020200)
(starlet-sram-write32 #x00BC #xE5891004) ; STR R1, [R9, #0x004] (BLKSIZE_BLKCNT)
(starlet-sram-write32 #x00C0 #xE3A01001) ; MOV R1, #1 (sector 1)
(starlet-sram-write32 #x00C4 #xE5891008) ; STR R1, [R9, #0x008] (ARGUMENT)
(starlet-sram-write32 #x00C8 #xE59F1144) ; LDR R1, =CMD18_MULTI_READ (0x12200033)
(starlet-sram-write32 #x00CC #xE589100C) ; STR R1, [R9, #0x00C] (COMMAND)
(starlet-sram-write32 #x00D0 #xE5991030) ; LDR R1, [R9, #0x030] (INT_STATUS)
(starlet-sram-write32 #x00D4 #xE5881008) ; STR R1, [R8, #0x008] (sd0_int_status)
(starlet-sram-write32 #x00D8 #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x00DC #xE588100C) ; STR R1, [R8, #0x00C] (sd0_irq_flag)
(starlet-sram-write32 #x00E0 #xE5991000) ; LDR R1, [R9, #0x000] (SDMA_SYSADDR after)
(starlet-sram-write32 #x00E4 #xE5881014) ; STR R1, [R8, #0x014] (sd0_sysaddr_after)
(starlet-sram-write32 #x00E8 #xE5991004) ; LDR R1, [R9, #0x004] (BLKSIZE_BLKCNT after)
(starlet-sram-write32 #x00EC #xE5881018) ; STR R1, [R8, #0x018] (sd0_blk_after)
(starlet-sram-write32 #x00F0 #xE3A01003) ; MOV R1, #0x03
(starlet-sram-write32 #x00F4 #xE5891030) ; STR R1, [R9, #0x030] (INT_STATUS W1C)
(starlet-sram-write32 #x00F8 #xE3A01080) ; MOV R1, #0x80
(starlet-sram-write32 #x00FC #xE5801038) ; STR R1, [R0, #0x038] (HW_ARMIRQFLAG W1C)
(starlet-sram-write32 #x0100 #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG after W1C)
(starlet-sram-write32 #x0104 #xE5881010) ; STR R1, [R8, #0x010] (sd0_irq_ack)
(starlet-sram-write32 #x0108 #xE59F2108) ; LDR R2, =SHA_H0 (0x67452301)
(starlet-sram-write32 #x010C #xE58A2008) ; STR R2, [R10, #0x08] (SHA H0)
(starlet-sram-write32 #x0110 #xE59F2104) ; LDR R2, =SHA_H1 (0xEFCDAB89)
(starlet-sram-write32 #x0114 #xE58A200C) ; STR R2, [R10, #0x0C] (SHA H1)
(starlet-sram-write32 #x0118 #xE59F2100) ; LDR R2, =SHA_H2 (0x98BADCFE)
(starlet-sram-write32 #x011C #xE58A2010) ; STR R2, [R10, #0x10] (SHA H2)
(starlet-sram-write32 #x0120 #xE59F20FC) ; LDR R2, =SHA_H3 (0x10325476)
(starlet-sram-write32 #x0124 #xE58A2014) ; STR R2, [R10, #0x14] (SHA H3)
(starlet-sram-write32 #x0128 #xE59F20F8) ; LDR R2, =SHA_H4 (0xC3D2E1F0)
(starlet-sram-write32 #x012C #xE58A2018) ; STR R2, [R10, #0x18] (SHA H4)
(starlet-sram-write32 #x0130 #xE58A6004) ; STR R6, [R10, #0x04] (HW_SHA_SRC=10050000h)
(starlet-sram-write32 #x0134 #xE59F20F0) ; LDR R2, =SHA_CTRL_EXEC (0x80000000)
(starlet-sram-write32 #x0138 #xE58A2000) ; STR R2, [R10, #0x00] (HW_SHA_CTRL)
(starlet-sram-write32 #x013C #xE59A2004) ; LDR R2, [R10, #0x04] (HW_SHA_SRC after)
(starlet-sram-write32 #x0140 #xE588201C) ; STR R2, [R8, #0x01C] (sha_src_after)
(starlet-sram-write32 #x0144 #xE59A2008) ; LDR R2, [R10, #0x08] (H0)
(starlet-sram-write32 #x0148 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x014C #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0150 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0154 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0158 #xE5872000) ; STR R2, [R7, #0x00] (H0 BE)
(starlet-sram-write32 #x015C #xE59A200C) ; LDR R2, [R10, #0x0C] (H1)
(starlet-sram-write32 #x0160 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0164 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0168 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x016C #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0170 #xE5872004) ; STR R2, [R7, #0x04] (H1 BE)
(starlet-sram-write32 #x0174 #xE59A2010) ; LDR R2, [R10, #0x10] (H2)
(starlet-sram-write32 #x0178 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x017C #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0180 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0184 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0188 #xE5872008) ; STR R2, [R7, #0x08] (H2 BE)
(starlet-sram-write32 #x018C #xE59A2014) ; LDR R2, [R10, #0x14] (H3)
(starlet-sram-write32 #x0190 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0194 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0198 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x019C #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x01A0 #xE587200C) ; STR R2, [R7, #0x0C] (H3 BE)
(starlet-sram-write32 #x01A4 #xE59A2018) ; LDR R2, [R10, #0x18] (H4)
(starlet-sram-write32 #x01A8 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x01AC #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x01B0 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x01B4 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x01B8 #xE5872010) ; STR R2, [R7, #0x10] (H4 BE)
(starlet-sram-write32 #x01BC #xE5806008) ; STR R6, [R0, #0x008] (HW_IPC_ARMMSG=10050000h)
(starlet-sram-write32 #x01C0 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x01C4 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x01C8 #xE590100C) ; LDR R1, [R0, #0x00C]
(starlet-sram-write32 #x01CC #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x01D0 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x01D4 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x01D8 #xE5883020) ; STR R3, [R8, #0x020] (arm_ack_ppcmsg)
(starlet-sram-write32 #x01DC #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x01E0 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x01E4 #xE59F2044) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x01E8 #xE5882024) ; STR R2, [R8, #0x024] (arm_done LE)
(starlet-sram-write32 #x01EC #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x01F0 #x0D800000) ; .word HW_BASE (0x0D800000)
(starlet-sram-write32 #x01F4 #x10004100) ; .word ARM_STATS (0x10004100)
(starlet-sram-write32 #x01F8 #x0D070000) ; .word SD0_BASE (0x0D070000)
(starlet-sram-write32 #x01FC #x0D030000) ; .word SHA_BASE (0x0D030000)
(starlet-sram-write32 #x0200 #x10050000) ; .word SD_DST (0x10050000)
(starlet-sram-write32 #x0204 #x10050400) ; .word SHA_DST (0x10050400)
(starlet-sram-write32 #x0208 #x00001000) ; .word BOOT0_LOCK (0x00001000)
(starlet-sram-write32 #x020C #x000E0101) ; .word SD0_CLK_EN (0x000E0101)
(starlet-sram-write32 #x0210 #x00020200) ; .word BLK_2X512 (0x00020200)
(starlet-sram-write32 #x0214 #x12200033) ; .word CMD18_MULTI_READ (0x12200033)
(starlet-sram-write32 #x0218 #x67452301) ; .word SHA_H0 (0x67452301)
(starlet-sram-write32 #x021C #xEFCDAB89) ; .word SHA_H1 (0xEFCDAB89)
(starlet-sram-write32 #x0220 #x98BADCFE) ; .word SHA_H2 (0x98BADCFE)
(starlet-sram-write32 #x0224 #x10325476) ; .word SHA_H3 (0x10325476)
(starlet-sram-write32 #x0228 #xC3D2E1F0) ; .word SHA_H4 (0xC3D2E1F0)
(starlet-sram-write32 #x022C #x80000000) ; .word SHA_CTRL_EXEC (0x80000000)
(starlet-sram-write32 #x0230 #xCAFEBABE) ; .word ARM_DONE (0xCAFEBABE)

;; Bounded coupled dual-CPU execution until both CPUs write done markers.
(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  (loop while (and (< steps 6000)
                   (or (/= (sys.gc::gc-read32 #x10004050) #xB145D00E)
                       (/= (mem-read 32 #x10004124 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (let ((tb1 (sys.gc::gc-read32 #x1000401C))
        (tb2 (sys.gc::gc-read32 #x10004020)))
    (declare (type u32 tb1 tb2))
    (format t "ipc: irq-cnt=~D armmsg=~8,'0X start=~8,'0X ack=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X~%"
            (sys.gc::gc-read32 #x10004000)
            (sys.gc::gc-read32 #x10004018)
            (mem-read 32 #x10004100 :le)
            (mem-read 32 #x10004120 :le)
            rst-before
            (if (sys.gc::hw-ppc-in-reset-p) 1 0)
            (mem-read 32 #x10004124 :le)
            (sys.gc::gc-read32 #x10004050))
    (format t "sdhc0: clk=~8,'0X sts=~8,'0X irq=~8,'0X ack=~8,'0X sysaddr=~8,'0X blk=~8,'0X w0=~8,'0X w1=~8,'0X~%"
            (mem-read 32 #x10004104 :le)
            (mem-read 32 #x10004108 :le)
            (mem-read 32 #x1000410C :le)
            (mem-read 32 #x10004110 :le)
            (mem-read 32 #x10004114 :le)
            (mem-read 32 #x10004118 :le)
            (sys.gc::gc-read32 #x10004028)
            (sys.gc::gc-read32 #x1000402C))
    (format t "sha1: src=~8,'0X h=~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X match=~D~%"
            (mem-read 32 #x1000411C :le)
            (sys.gc::gc-read32 #x10004030)
            (sys.gc::gc-read32 #x10004034)
            (sys.gc::gc-read32 #x10004038)
            (sys.gc::gc-read32 #x1000403C)
            (sys.gc::gc-read32 #x10004040)
            (sys.gc::gc-read32 #x10004044))
    (format t "gx-irqs: vi=~D pe-tok=~D pe-fin=~D tok=~4,'0X pi-seen=~4,'0X total=~D~%"
            (sys.gc::gc-read32 #x10004008)
            (sys.gc::gc-read32 #x1000400C)
            (sys.gc::gc-read32 #x10004010)
            (sys.gc::gc-read32 #x10004014)
            (sys.gc::gc-read32 #x1000404C)
            (sys.gc::gc-read32 #x10004048))
    (format t "dec: cnt=~D tb-mono=~D tb-adv=~D~%"
            (sys.gc::gc-read32 #x10004004)
            (sys.gc::gc-read32 #x10004024)
            (if (and (> tb1 0) (> tb2 tb1)) 1 0))
    (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)
    (format t "lle-batch145: done~%")))
