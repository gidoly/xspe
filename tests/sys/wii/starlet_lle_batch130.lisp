;;;; starlet_lle_batch130.lisp - Wii LLE Milestone Batch 130: Coupled Live
;;;; Starlet ARM926EJ-S (CP15 MMU + HW_MEM_PROT + HW_AES + HW_SHA-1) +
;;;; Broadway PPC32 (Paired-Singles + 0x800 FP + GX/PE Token/Finish + VI XFB
;;;; + DEC 0x900 + 0x500 IPC) Full System Milestone.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet locks HW_BOOT0, enables HW_MEM_PROT,
;; enables CP15 MMU, enables HW_IPC_ARMCTRL.IY1, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM2 mailbox (10004000h) and staging buffers (10005000h..100052FFh).
;; Pre-seed protected IOS MEM2 word at PA 13F00000h with 0xDEADBEEF.
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005100 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005200 (ash i 2)) 0))
(sys.gc::gc-write32 #x13F00000 #xDEADBEEF)

;; Clear Starlet 16 KiB L1 section page table at PA 10008000h.
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Seed AES-128 key & IV @ MEM2 10005100h (LE u32 words matching BE HW_AES FIFO push order).
(mem-write 32 #x10005100 #x2B7E1516 :le) ; key[0]
(mem-write 32 #x10005104 #x28AED2A6 :le) ; key[1]
(mem-write 32 #x10005108 #xABF71588 :le) ; key[2]
(mem-write 32 #x1000510C #x09CF4F3C :le) ; key[3]
(mem-write 32 #x10005110 #x00010203 :le) ; iv[0]
(mem-write 32 #x10005114 #x04050607 :le) ; iv[1]
(mem-write 32 #x10005118 #x08090A0B :le) ; iv[2]
(mem-write 32 #x1000511C #x0C0D0E0F :le) ; iv[3]

;; Seed Paired-Singles float32 inputs @ MEM2 10005200h (BE).
;; A = (1.0f, 2.0f), B = (3.0f, 4.0f) -> ps_add = (4.0f, 6.0f), + A = (5.0f, 8.0f).
(sys.gc::gc-write32 #x10005200 #x3F800000) ; 1.0f
(sys.gc::gc-write32 #x10005204 #x40000000) ; 2.0f
(sys.gc::gc-write32 #x10005208 #x40400000) ; 3.0f
(sys.gc::gc-write32 #x1000520C #x40800000) ; 4.0f

;; Configure Broadway BATs and start with MSR.EE|IR|DR = 0x8030 (FP=0) at VA 0x80003100.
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

;; === Broadway real-mode exception vector 0x500: Unified External IRQ handler ===
;; Handles PE_TOKEN (0x0200), PE_FINISH (0x0400), VI (0x0100), and Hollywood IPC (0x4000).
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (MEM2 mailbox PA 10004000h)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x812C0044) ; lwz r9, 0x44(r12) (total_irqs)
(sys.gc::gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000051C #x912C0044) ; stw r9, 0x44(r12)
(sys.gc::gc-write32 #x00000520 #x71690200) ; andi. r9, r11, 0x0200 (PE_TOKEN)
(sys.gc::gc-write32 #x00000524 #x41820020) ; beq skip_tok
(sys.gc::gc-write32 #x00000528 #xA12A100E) ; lhz r9, 0x100E(r10) (PE_TOKEN)
(sys.gc::gc-write32 #x0000052C #x912C0034) ; stw r9, 0x34(r12) (pe_tok_val)
(sys.gc::gc-write32 #x00000530 #x39200007) ; li r9, 0x0007 (TOK_EN|FIN_EN|TOK_W1C)
(sys.gc::gc-write32 #x00000534 #xB12A100A) ; sth r9, 0x100A(r10) (W1C PE_SR TOKEN)
(sys.gc::gc-write32 #x00000538 #x812C002C) ; lwz r9, 0x2C(r12) (pe_tok_cnt)
(sys.gc::gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000540 #x912C002C) ; stw r9, 0x2C(r12)
(sys.gc::gc-write32 #x00000544 #x71690400) ; andi. r9, r11, 0x0400 (PE_FINISH)
(sys.gc::gc-write32 #x00000548 #x41820018) ; beq skip_fin
(sys.gc::gc-write32 #x0000054C #x3920000B) ; li r9, 0x000B (TOK_EN|FIN_EN|FIN_W1C)
(sys.gc::gc-write32 #x00000550 #xB12A100A) ; sth r9, 0x100A(r10) (W1C PE_SR FINISH)
(sys.gc::gc-write32 #x00000554 #x812C0030) ; lwz r9, 0x30(r12) (pe_fin_cnt)
(sys.gc::gc-write32 #x00000558 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000055C #x912C0030) ; stw r9, 0x30(r12)
(sys.gc::gc-write32 #x00000560 #x71690100) ; andi. r9, r11, 0x0100 (VI)
(sys.gc::gc-write32 #x00000564 #x41820018) ; beq skip_vi
(sys.gc::gc-write32 #x00000568 #x39201001) ; li r9, 0x1001 (IR_INT=0, IR_MASK=1, VCT=1)
(sys.gc::gc-write32 #x0000056C #xB12A2030) ; sth r9, 0x2030(r10) (clear VI DI0 IR_INT)
(sys.gc::gc-write32 #x00000570 #x812C0038) ; lwz r9, 0x38(r12) (vi_cnt)
(sys.gc::gc-write32 #x00000574 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000578 #x912C0038) ; stw r9, 0x38(r12)
(sys.gc::gc-write32 #x0000057C #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00000580 #x4182002C) ; beq done_irq
(sys.gc::gc-write32 #x00000584 #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x00000588 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x0000058C #x912C0004) ; stw r9, 0x04(r12) (last_armmsg)
(sys.gc::gc-write32 #x00000590 #x39200016) ; li r9, 0x0016 (IY1|Y1_W1C|Y2_W1C)
(sys.gc::gc-write32 #x00000594 #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000598 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x0000059C #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x000005A0 #x812C0000) ; lwz r9, 0x00(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000005A4 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x000005A8 #x912C0000) ; stw r9, 0x00(r12)
(sys.gc::gc-write32 #x000005AC #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x000005B0 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x800: FP Unavailable handler ===
(sys.gc::gc-write32 #x00000800 #x7D5A02A6) ; mfspr r10, SRR0
(sys.gc::gc-write32 #x00000804 #x7D7B02A6) ; mfspr r11, SRR1
(sys.gc::gc-write32 #x00000808 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000080C #x618C4000) ; ori r12, r12, 0x4000 (MEM2 mailbox PA 10004000h)
(sys.gc::gc-write32 #x00000810 #x914C0050) ; stw r10, 0x50(r12) (fp_srr0)
(sys.gc::gc-write32 #x00000814 #x812C004C) ; lwz r9, 0x4C(r12) (fp_cnt)
(sys.gc::gc-write32 #x00000818 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000081C #x912C004C) ; stw r9, 0x4C(r12)
(sys.gc::gc-write32 #x00000820 #x616B2000) ; ori r11, r11, 0x2000 (lazy enable MSR.FP)
(sys.gc::gc-write32 #x00000824 #x7D7B03A6) ; mtspr SRR1, r11
(sys.gc::gc-write32 #x00000828 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x900: Decrementer (DEC) handler ===
(sys.gc::gc-write32 #x00000900 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000904 #x618C4000) ; ori r12, r12, 0x4000 (MEM2 mailbox PA 10004000h)
(sys.gc::gc-write32 #x00000908 #x812C0054) ; lwz r9, 0x54(r12) (dec_cnt)
(sys.gc::gc-write32 #x0000090C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000910 #x912C0054) ; stw r9, 0x54(r12)
(sys.gc::gc-write32 #x00000914 #x3D207FFF) ; lis r9, 0x7FFF (disarm DEC without MSB 0->1)
(sys.gc::gc-write32 #x00000918 #x6129FFFF) ; ori r9, r9, 0xFFFF
(sys.gc::gc-write32 #x0000091C #x7D3603A6) ; mtspr DEC, r9
(sys.gc::gc-write32 #x00000920 #x4C000064) ; rfi

;; === Broadway PPC32 main routine at VA 0x80003100 (PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MEM2 mailbox VA 90004000h)
(sys.gc::gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(sys.gc::gc-write32 #x0000310C #x61EF5000) ; ori r15, r15, 0x5000 (MEM2 PS/IPC req VA 90005000h)
(sys.gc::gc-write32 #x00003110 #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA via DBAT3)
(sys.gc::gc-write32 #x00003114 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA via DBAT2)
(sys.gc::gc-write32 #x00003118 #x3E609000) ; lis r19, 0x9000
(sys.gc::gc-write32 #x0000311C #x62735200) ; ori r19, r19, 0x5200 (MEM2 PS input VA 90005200h)
(sys.gc::gc-write32 #x00003120 #x3EA093F0) ; lis r21, 0x93F0 (protected IOS MEM2 VA -> PA 13F00000h)
(sys.gc::gc-write32 #x00003124 #x82550000) ; lwz r18, 0(r21) (blocked read -> 0)
(sys.gc::gc-write32 #x00003128 #x924E003C) ; stw r18, 0x3C(r14) (lock_read)
(sys.gc::gc-write32 #x0000312C #x3E40A000) ; lis r18, 0xA000 (HID2 LSQE|PSE)
(sys.gc::gc-write32 #x00003130 #x7E58E3A6) ; mtspr HID2, r18
(sys.gc::gc-write32 #x00003134 #xE0330000) ; psq_l f1, 0(r19), 0, 0 (1.0f, 2.0f -> triggers 0x800)
(sys.gc::gc-write32 #x00003138 #xE0530008) ; psq_l f2, 8(r19), 0, 0 (3.0f, 4.0f)
(sys.gc::gc-write32 #x0000313C #x1061102A) ; ps_add f3, f1, f2 (4.0f, 6.0f)
(sys.gc::gc-write32 #x00003140 #x1083082A) ; ps_add f4, f3, f1 (5.0f, 8.0f)
(sys.gc::gc-write32 #x00003144 #xF06F0000) ; psq_st f3, 0(r15), 0, 0 (MEM2 10005000h)
(sys.gc::gc-write32 #x00003148 #xF08F0008) ; psq_st f4, 8(r15), 0, 0 (MEM2 10005008h)
(sys.gc::gc-write32 #x0000314C #x824F0000) ; lwz r18, 0(r15) (ps_out[0])
(sys.gc::gc-write32 #x00003150 #x924E0068) ; stw r18, 0x68(r14)
(sys.gc::gc-write32 #x00003154 #x824F0004) ; lwz r18, 4(r15) (ps_out[1])
(sys.gc::gc-write32 #x00003158 #x924E006C) ; stw r18, 0x6C(r14)
(sys.gc::gc-write32 #x0000315C #x824F0008) ; lwz r18, 8(r15) (ps_out[2])
(sys.gc::gc-write32 #x00003160 #x924E0070) ; stw r18, 0x70(r14)
(sys.gc::gc-write32 #x00003164 #x824F000C) ; lwz r18, 12(r15) (ps_out[3])
(sys.gc::gc-write32 #x00003168 #x924E0074) ; stw r18, 0x74(r14)
(sys.gc::gc-write32 #x0000316C #x3A400003) ; li r18, 0x0003 (PE TOK_EN|FIN_EN)
(sys.gc::gc-write32 #x00003170 #xB250100A) ; sth r18, 0x100A(r16) (PE_SR)
(sys.gc::gc-write32 #x00003174 #x3A404700) ; li r18, 0x4700 (IPC|PE_FIN|PE_TOK|VI)
(sys.gc::gc-write32 #x00003178 #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000317C #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003180 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003184 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x00003188 #x62525000) ; ori r18, r18, 0x5000 (TX1 = 10005000h)
(sys.gc::gc-write32 #x0000318C #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003190 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003194 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003198 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000319C #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x000031A0 #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x000031A4 #x826E0004) ; lwz r19, 0x04(r14) (last_armmsg PA)
(sys.gc::gc-write32 #x000031A8 #x3E808000) ; lis r20, 0x8000 (cached VA offset)
(sys.gc::gc-write32 #x000031AC #x7E73A214) ; add r19, r19, r20 (reply VA 90005040h)
(sys.gc::gc-write32 #x000031B0 #x82530000) ; lwz r18, 0x00(r19) (ct[0])
(sys.gc::gc-write32 #x000031B4 #x924E0008) ; stw r18, 0x08(r14)
(sys.gc::gc-write32 #x000031B8 #x82530004) ; lwz r18, 0x04(r19) (ct[1])
(sys.gc::gc-write32 #x000031BC #x924E000C) ; stw r18, 0x0C(r14)
(sys.gc::gc-write32 #x000031C0 #x82530008) ; lwz r18, 0x08(r19) (ct[2])
(sys.gc::gc-write32 #x000031C4 #x924E0010) ; stw r18, 0x10(r14)
(sys.gc::gc-write32 #x000031C8 #x8253000C) ; lwz r18, 0x0C(r19) (ct[3])
(sys.gc::gc-write32 #x000031CC #x924E0014) ; stw r18, 0x14(r14)
(sys.gc::gc-write32 #x000031D0 #x82530010) ; lwz r18, 0x10(r19) (sha h[0])
(sys.gc::gc-write32 #x000031D4 #x924E0018) ; stw r18, 0x18(r14)
(sys.gc::gc-write32 #x000031D8 #x82530014) ; lwz r18, 0x14(r19) (sha h[1])
(sys.gc::gc-write32 #x000031DC #x924E001C) ; stw r18, 0x1C(r14)
(sys.gc::gc-write32 #x000031E0 #x82530018) ; lwz r18, 0x18(r19) (sha h[2])
(sys.gc::gc-write32 #x000031E4 #x924E0020) ; stw r18, 0x20(r14)
(sys.gc::gc-write32 #x000031E8 #x8253001C) ; lwz r18, 0x1C(r19) (sha h[3])
(sys.gc::gc-write32 #x000031EC #x924E0024) ; stw r18, 0x24(r14)
(sys.gc::gc-write32 #x000031F0 #x82530020) ; lwz r18, 0x20(r19) (sha h[4])
(sys.gc::gc-write32 #x000031F4 #x924E0028) ; stw r18, 0x28(r14)
(sys.gc::gc-write32 #x000031F8 #x824E0008) ; lwz r18, 0x08(r14) (ct[0])
(sys.gc::gc-write32 #x000031FC #x3E803BD3) ; lis r20, 0x3BD3
(sys.gc::gc-write32 #x00003200 #x6294A80F) ; ori r20, r20, 0xA80F
(sys.gc::gc-write32 #x00003204 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003208 #x40820148) ; bne crypto_fail
(sys.gc::gc-write32 #x0000320C #x824E000C) ; lwz r18, 0x0C(r14) (ct[1])
(sys.gc::gc-write32 #x00003210 #x3E805F3C) ; lis r20, 0x5F3C
(sys.gc::gc-write32 #x00003214 #x6294A4EC) ; ori r20, r20, 0xA4EC
(sys.gc::gc-write32 #x00003218 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x0000321C #x40820134) ; bne crypto_fail
(sys.gc::gc-write32 #x00003220 #x824E0010) ; lwz r18, 0x10(r14) (ct[2])
(sys.gc::gc-write32 #x00003224 #x3E80BE07) ; lis r20, 0xBE07
(sys.gc::gc-write32 #x00003228 #x62948610) ; ori r20, r20, 0x8610
(sys.gc::gc-write32 #x0000322C #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003230 #x40820120) ; bne crypto_fail
(sys.gc::gc-write32 #x00003234 #x824E0014) ; lwz r18, 0x14(r14) (ct[3])
(sys.gc::gc-write32 #x00003238 #x3E804BF8) ; lis r20, 0x4BF8
(sys.gc::gc-write32 #x0000323C #x629443A5) ; ori r20, r20, 0x43A5
(sys.gc::gc-write32 #x00003240 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003244 #x4082010C) ; bne crypto_fail
(sys.gc::gc-write32 #x00003248 #x824E0018) ; lwz r18, 0x18(r14) (h[0])
(sys.gc::gc-write32 #x0000324C #x3E8038E3) ; lis r20, 0x38E3
(sys.gc::gc-write32 #x00003250 #x629433AD) ; ori r20, r20, 0x33AD
(sys.gc::gc-write32 #x00003254 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003258 #x408200F8) ; bne crypto_fail
(sys.gc::gc-write32 #x0000325C #x824E001C) ; lwz r18, 0x1C(r14) (h[1])
(sys.gc::gc-write32 #x00003260 #x3E80F456) ; lis r20, 0xF456
(sys.gc::gc-write32 #x00003264 #x62941CEE) ; ori r20, r20, 0x1CEE
(sys.gc::gc-write32 #x00003268 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x0000326C #x408200E4) ; bne crypto_fail
(sys.gc::gc-write32 #x00003270 #x824E0020) ; lwz r18, 0x20(r14) (h[2])
(sys.gc::gc-write32 #x00003274 #x3E806B87) ; lis r20, 0x6B87
(sys.gc::gc-write32 #x00003278 #x6294F155) ; ori r20, r20, 0xF155
(sys.gc::gc-write32 #x0000327C #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003280 #x408200D0) ; bne crypto_fail
(sys.gc::gc-write32 #x00003284 #x824E0024) ; lwz r18, 0x24(r14) (h[3])
(sys.gc::gc-write32 #x00003288 #x3E80F1CA) ; lis r20, 0xF1CA
(sys.gc::gc-write32 #x0000328C #x6294F830) ; ori r20, r20, 0xF830
(sys.gc::gc-write32 #x00003290 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x00003294 #x408200BC) ; bne crypto_fail
(sys.gc::gc-write32 #x00003298 #x824E0028) ; lwz r18, 0x28(r14) (h[4])
(sys.gc::gc-write32 #x0000329C #x3E802398) ; lis r20, 0x2398
(sys.gc::gc-write32 #x000032A0 #x62944854) ; ori r20, r20, 0x4854
(sys.gc::gc-write32 #x000032A4 #x7C12A000) ; cmpw r18, r20
(sys.gc::gc-write32 #x000032A8 #x408200A8) ; bne crypto_fail
(sys.gc::gc-write32 #x000032AC #x3A400001) ; li r18, 1 (crypto_match)
(sys.gc::gc-write32 #x000032B0 #x924E0040) ; stw r18, 0x40(r14)
(sys.gc::gc-write32 #x000032B4 #x62168000) ; ori r22, r16, 0x8000 (WGP VA 0xCC008000)
(sys.gc::gc-write32 #x000032B8 #x3A400061) ; li r18, 0x61 (GX BP opcode)
(sys.gc::gc-write32 #x000032BC #x9A560000) ; stb r18, 0(r22)
(sys.gc::gc-write32 #x000032C0 #x3E404800) ; lis r18, 0x4800
(sys.gc::gc-write32 #x000032C4 #x62520130) ; ori r18, r18, 0x0130 (BP 0x48 token 0x0130)
(sys.gc::gc-write32 #x000032C8 #x92560000) ; stw r18, 0(r22)
(sys.gc::gc-write32 #x000032CC #x3A400061) ; li r18, 0x61 (GX BP opcode)
(sys.gc::gc-write32 #x000032D0 #x9A560000) ; stb r18, 0(r22)
(sys.gc::gc-write32 #x000032D4 #x3E404500) ; lis r18, 0x4500
(sys.gc::gc-write32 #x000032D8 #x62520002) ; ori r18, r18, 0x0002 (BP 0x45 DrawDone)
(sys.gc::gc-write32 #x000032DC #x92560000) ; stw r18, 0(r22)
(sys.gc::gc-write32 #x000032E0 #x824E002C) ; lwz r18, 0x2C(r14) (pe_tok_cnt)
(sys.gc::gc-write32 #x000032E4 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x000032E8 #x4182FFF8) ; beq wait_tok
(sys.gc::gc-write32 #x000032EC #x824E0030) ; lwz r18, 0x30(r14) (pe_fin_cnt)
(sys.gc::gc-write32 #x000032F0 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x000032F4 #x4182FFF8) ; beq wait_fin
(sys.gc::gc-write32 #x000032F8 #x3A401080) ; li r18, 0x1080
(sys.gc::gc-write32 #x000032FC #xB250201C) ; sth r18, 0x201C(r16) (VI_TFBL hi)
(sys.gc::gc-write32 #x00003300 #x3A400000) ; li r18, 0
(sys.gc::gc-write32 #x00003304 #x62528000) ; ori r18, r18, 0x8000
(sys.gc::gc-write32 #x00003308 #xB250201E) ; sth r18, 0x201E(r16) (VI_TFBL lo)
(sys.gc::gc-write32 #x0000330C #x3A400001) ; li r18, 0x0001
(sys.gc::gc-write32 #x00003310 #xB2502032) ; sth r18, 0x2032(r16) (VI_DI0 lo)
(sys.gc::gc-write32 #x00003314 #x3A400000) ; li r18, 0
(sys.gc::gc-write32 #x00003318 #x62529001) ; ori r18, r18, 0x9001 (IR_INT|IR_MASK|VCT=1)
(sys.gc::gc-write32 #x0000331C #xB2502030) ; sth r18, 0x2030(r16) (VI_DI0 hi -> PI VI IRQ)
(sys.gc::gc-write32 #x00003320 #x824E0038) ; lwz r18, 0x38(r14) (vi_cnt)
(sys.gc::gc-write32 #x00003324 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x00003328 #x4182FFF8) ; beq wait_vi
(sys.gc::gc-write32 #x0000332C #x3A400001) ; li r18, 1
(sys.gc::gc-write32 #x00003330 #x7E5603A6) ; mtspr DEC, r18
(sys.gc::gc-write32 #x00003334 #x824E0054) ; lwz r18, 0x54(r14) (dec_cnt)
(sys.gc::gc-write32 #x00003338 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x0000333C #x4182FFF8) ; beq wait_dec
(sys.gc::gc-write32 #x00003340 #x3E40B130) ; lis r18, 0xB130
(sys.gc::gc-write32 #x00003344 #x6252D00E) ; ori r18, r18, 0xD00E (0xB130D00E)
(sys.gc::gc-write32 #x00003348 #x924E0048) ; stw r18, 0x48(r14) (done marker LAST)
(sys.gc::gc-write32 #x0000334C #x48000000) ; b . (done)
(sys.gc::gc-write32 #x00003350 #x3A400000) ; li r18, 0 (crypto_match fail)
(sys.gc::gc-write32 #x00003354 #x924E0040) ; stw r18, 0x40(r14)
(sys.gc::gc-write32 #x00003358 #x3E40B130) ; lis r18, 0xB130
(sys.gc::gc-write32 #x0000335C #x6252FA11) ; ori r18, r18, 0xFA11 (0xB130FA11)
(sys.gc::gc-write32 #x00003360 #x924E0048) ; stw r18, 0x48(r14) (fail marker)
(sys.gc::gc-write32 #x00003364 #x48000000) ; b . (fail)

;; === Starlet Boot0 reset vector (FFFF0000h) -> internal SRAM (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM code

;; === Starlet ARM926EJ-S program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0258) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F8258) ; LDR R8, =MEM_DDR_BASE (0x0D8B4200)
(starlet-sram-write32 #x0048 #xE59F5258) ; LDR R5, =MBOX_BASE (0x10004000)
(starlet-sram-write32 #x004C #xE59F1258) ; LDR R1, =BOOT0_LOCK (0x00001000)
(starlet-sram-write32 #x0050 #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0 lock)
(starlet-sram-write32 #x0054 #xE59F2254) ; LDR R2, =MEM_PROT_RANGE (0x13FF13F0)
(starlet-sram-write32 #x0058 #xE588200C) ; STR R2, [R8, #0x0C] (HW_MEM_PROT_START/END)
(starlet-sram-write32 #x005C #xE59F2250) ; LDR R2, =MEM_PROT_ON (0x00010055)
(starlet-sram-write32 #x0060 #xE5882008) ; STR R2, [R8, #0x08] (HW_MEM_PROT enable)
(starlet-sram-write32 #x0064 #xE59F424C) ; LDR R4, =L1_TABLE (0x10008000)
(starlet-sram-write32 #x0068 #xE59F124C) ; LDR R1, =SEC_0D0 (0x0D000C12)
(starlet-sram-write32 #x006C #xE5841340) ; STR R1, [R4, #0x340] (0x0D0 -> 0x0D000000 MMIO)
(starlet-sram-write32 #x0070 #xE59F1248) ; LDR R1, =SEC_0D4 (0x0D400C12)
(starlet-sram-write32 #x0074 #xE5841350) ; STR R1, [R4, #0x350] (0x0D4 -> 0x0D400000 SRAM)
(starlet-sram-write32 #x0078 #xE59F1244) ; LDR R1, =SEC_0D8 (0x0D800C12)
(starlet-sram-write32 #x007C #xE5841360) ; STR R1, [R4, #0x360] (0x0D8 -> 0x0D800000 HW MMIO)
(starlet-sram-write32 #x0080 #xE59F1240) ; LDR R1, =SEC_100 (0x10000C12)
(starlet-sram-write32 #x0084 #xE5841400) ; STR R1, [R4, #0x400] (0x100 -> 0x10000000 MEM2)
(starlet-sram-write32 #x0088 #xE5841800) ; STR R1, [R4, #0x800] (0x200 -> 0x10000000 alias)
(starlet-sram-write32 #x008C #xE59F1238) ; LDR R1, =SEC_FFF (0xFFF00C12)
(starlet-sram-write32 #x0090 #xE2842DFF) ; ADD R2, R4, #0x3FC0
(starlet-sram-write32 #x0094 #xE582103C) ; STR R1, [R2, #0x3C] (0xFFF -> 0xFFF00000 HIVECS)
(starlet-sram-write32 #x0098 #xE3E01000) ; MVN R1, #0 (DACR=0xFFFFFFFF)
(starlet-sram-write32 #x009C #xEE031F10) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(starlet-sram-write32 #x00A0 #xEE024F10) ; MCR p15, 0, R4, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x00A4 #xE59F1224) ; LDR R1, =SCTLR_VAL (0x00002079)
(starlet-sram-write32 #x00A8 #xEE011F10) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x00AC #xEE111F10) ; MRC p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x00B0 #xE5851058) ; STR R1, [R5, #0x58] (arm_sctlr LE)
(starlet-sram-write32 #x00B4 #xEE121F10) ; MRC p15, 0, R1, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x00B8 #xE585105C) ; STR R1, [R5, #0x5C] (arm_ttbr LE)
(starlet-sram-write32 #x00BC #xEE131F10) ; MRC p15, 0, R1, c3, c0, 0 (DACR)
(starlet-sram-write32 #x00C0 #xE5851060) ; STR R1, [R5, #0x60] (arm_dacr LE)
(starlet-sram-write32 #x00C4 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x00C8 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00CC #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x00D0 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x00D4 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00D8 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x00DC #x0AFFFFFC) ; BEQ poll_x1
(starlet-sram-write32 #x00E0 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG = 0x10005000)
(starlet-sram-write32 #x00E4 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00E8 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x00EC #xE2839410) ; ADD R9, R3, #0x10000000 (VA alias 0x20005000)
(starlet-sram-write32 #x00F0 #xE5992000) ; LDR R2, [R9, #0] (via remapped VA 0x20005000)
(starlet-sram-write32 #x00F4 #xE5892020) ; STR R2, [R9, #0x20] (PA 0x10005020)
(starlet-sram-write32 #x00F8 #xE5992004) ; LDR R2, [R9, #4] (via remapped VA 0x20005000)
(starlet-sram-write32 #x00FC #xE5892024) ; STR R2, [R9, #0x24] (PA 0x10005020)
(starlet-sram-write32 #x0100 #xE5992008) ; LDR R2, [R9, #8] (via remapped VA 0x20005000)
(starlet-sram-write32 #x0104 #xE5892028) ; STR R2, [R9, #0x28] (PA 0x10005020)
(starlet-sram-write32 #x0108 #xE599200C) ; LDR R2, [R9, #12] (via remapped VA 0x20005000)
(starlet-sram-write32 #x010C #xE589202C) ; STR R2, [R9, #0x2C] (PA 0x10005020)
(starlet-sram-write32 #x0110 #xE59F41BC) ; LDR R4, =HW_AES_BASE (0x0D020000)
(starlet-sram-write32 #x0114 #xE59FA1BC) ; LDR R10, =KEY_IV_BASE (0x10005100)
(starlet-sram-write32 #x0118 #xE59A2000) ; LDR R2, [R10, #0] (key[0])
(starlet-sram-write32 #x011C #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0120 #xE59A2004) ; LDR R2, [R10, #4] (key[1])
(starlet-sram-write32 #x0124 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0128 #xE59A2008) ; LDR R2, [R10, #8] (key[2])
(starlet-sram-write32 #x012C #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0130 #xE59A200C) ; LDR R2, [R10, #12] (key[3])
(starlet-sram-write32 #x0134 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0138 #xE59A2010) ; LDR R2, [R10, #16] (iv[0])
(starlet-sram-write32 #x013C #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0140 #xE59A2014) ; LDR R2, [R10, #20] (iv[1])
(starlet-sram-write32 #x0144 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0148 #xE59A2018) ; LDR R2, [R10, #24] (iv[2])
(starlet-sram-write32 #x014C #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0150 #xE59A201C) ; LDR R2, [R10, #28] (iv[3])
(starlet-sram-write32 #x0154 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0158 #xE283B020) ; ADD R11, R3, #0x20 (AES SRC = 0x10005020)
(starlet-sram-write32 #x015C #xE2836040) ; ADD R6, R3, #0x40 (AES DST = 0x10005040)
(starlet-sram-write32 #x0160 #xE584B004) ; STR R11, [R4, #0x04] (HW_AES_SRC)
(starlet-sram-write32 #x0164 #xE5846008) ; STR R6, [R4, #0x08] (HW_AES_DST)
(starlet-sram-write32 #x0168 #xE59F216C) ; LDR R2, =AES_CTRL (0x90000000)
(starlet-sram-write32 #x016C #xE5842000) ; STR R2, [R4, #0x00] (HW_AES_CTRL EXEC|AES|ENC|1blk)
(starlet-sram-write32 #x0170 #xE2837080) ; ADD R7, R3, #0x80 (SHA blk = 0x10005080)
(starlet-sram-write32 #x0174 #xE5962000) ; LDR R2, [R6, #0] (ct[0])
(starlet-sram-write32 #x0178 #xE5872000) ; STR R2, [R7, #0]
(starlet-sram-write32 #x017C #xE5962004) ; LDR R2, [R6, #4] (ct[1])
(starlet-sram-write32 #x0180 #xE5872004) ; STR R2, [R7, #4]
(starlet-sram-write32 #x0184 #xE5962008) ; LDR R2, [R6, #8] (ct[2])
(starlet-sram-write32 #x0188 #xE5872008) ; STR R2, [R7, #8]
(starlet-sram-write32 #x018C #xE596200C) ; LDR R2, [R6, #12] (ct[3])
(starlet-sram-write32 #x0190 #xE587200C) ; STR R2, [R7, #12]
(starlet-sram-write32 #x0194 #xE3A02080) ; MOV R2, #0x80 (SHA pad byte)
(starlet-sram-write32 #x0198 #xE5872010) ; STR R2, [R7, #0x10]
(starlet-sram-write32 #x019C #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x01A0 #xE5872014) ; STR R2, [R7, #0x14]
(starlet-sram-write32 #x01A4 #xE5872018) ; STR R2, [R7, #0x18]
(starlet-sram-write32 #x01A8 #xE587201C) ; STR R2, [R7, #0x1C]
(starlet-sram-write32 #x01AC #xE5872020) ; STR R2, [R7, #0x20]
(starlet-sram-write32 #x01B0 #xE5872024) ; STR R2, [R7, #0x24]
(starlet-sram-write32 #x01B4 #xE5872028) ; STR R2, [R7, #0x28]
(starlet-sram-write32 #x01B8 #xE587202C) ; STR R2, [R7, #0x2C]
(starlet-sram-write32 #x01BC #xE5872030) ; STR R2, [R7, #0x30]
(starlet-sram-write32 #x01C0 #xE5872034) ; STR R2, [R7, #0x34]
(starlet-sram-write32 #x01C4 #xE5872038) ; STR R2, [R7, #0x38]
(starlet-sram-write32 #x01C8 #xE59F2110) ; LDR R2, =SHA_LEN_128 (0x80000000)
(starlet-sram-write32 #x01CC #xE587203C) ; STR R2, [R7, #0x3C] (BE 128 bits)
(starlet-sram-write32 #x01D0 #xE59F410C) ; LDR R4, =HW_SHA_BASE (0x0D030000)
(starlet-sram-write32 #x01D4 #xE59F210C) ; LDR R2, =SHA_H0 (0x67452301)
(starlet-sram-write32 #x01D8 #xE5842008) ; STR R2, [R4, #0x08] (SHA_H0)
(starlet-sram-write32 #x01DC #xE59F2108) ; LDR R2, =SHA_H1 (0xEFCDAB89)
(starlet-sram-write32 #x01E0 #xE584200C) ; STR R2, [R4, #0x0C] (SHA_H1)
(starlet-sram-write32 #x01E4 #xE59F2104) ; LDR R2, =SHA_H2 (0x98BADCFE)
(starlet-sram-write32 #x01E8 #xE5842010) ; STR R2, [R4, #0x10] (SHA_H2)
(starlet-sram-write32 #x01EC #xE59F2100) ; LDR R2, =SHA_H3 (0x10325476)
(starlet-sram-write32 #x01F0 #xE5842014) ; STR R2, [R4, #0x14] (SHA_H3)
(starlet-sram-write32 #x01F4 #xE59F20FC) ; LDR R2, =SHA_H4 (0xC3D2E1F0)
(starlet-sram-write32 #x01F8 #xE5842018) ; STR R2, [R4, #0x18] (SHA_H4)
(starlet-sram-write32 #x01FC #xE5847004) ; STR R7, [R4, #0x04] (HW_SHA_SRC)
(starlet-sram-write32 #x0200 #xE59F20F4) ; LDR R2, =SHA_CTRL (0x80000000)
(starlet-sram-write32 #x0204 #xE5842000) ; STR R2, [R4, #0x00] (HW_SHA_CTRL EXEC|1blk)
(starlet-sram-write32 #x0208 #xE5942008) ; LDR R2, [R4, #0x08] (read H0)
(starlet-sram-write32 #x020C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0210 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0214 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0218 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x021C #xE5832050) ; STR R2, [R3, #0x50] (H0 BE)
(starlet-sram-write32 #x0220 #xE594200C) ; LDR R2, [R4, #0x0C] (read H1)
(starlet-sram-write32 #x0224 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0228 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x022C #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0230 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0234 #xE5832054) ; STR R2, [R3, #0x54] (H1 BE)
(starlet-sram-write32 #x0238 #xE5942010) ; LDR R2, [R4, #0x10] (read H2)
(starlet-sram-write32 #x023C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0240 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0244 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0248 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x024C #xE5832058) ; STR R2, [R3, #0x58] (H2 BE)
(starlet-sram-write32 #x0250 #xE5942014) ; LDR R2, [R4, #0x14] (read H3)
(starlet-sram-write32 #x0254 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0258 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x025C #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0260 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0264 #xE583205C) ; STR R2, [R3, #0x5C] (H3 BE)
(starlet-sram-write32 #x0268 #xE5942018) ; LDR R2, [R4, #0x18] (read H4)
(starlet-sram-write32 #x026C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0270 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0274 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0278 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x027C #xE5832060) ; STR R2, [R3, #0x60] (H4 BE)
(starlet-sram-write32 #x0280 #xE59F2078) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x0284 #xE5852064) ; STR R2, [R5, #0x64] (arm_done LE)
(starlet-sram-write32 #x0288 #xE5806008) ; STR R6, [R0, #0x008] (HW_IPC_ARMMSG = 0x10005040)
(starlet-sram-write32 #x028C #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0290 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0294 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x02A0 #x0D800000) ; .word 0x0D800000 ; HW_BASE
(starlet-sram-write32 #x02A4 #x0D8B4200) ; .word 0x0D8B4200 ; MEM_DDR_BASE
(starlet-sram-write32 #x02A8 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x02AC #x00001000) ; .word 0x00001000 ; BOOT0_LOCK
(starlet-sram-write32 #x02B0 #x13FF13F0) ; .word 0x13FF13F0 ; MEM_PROT_RANGE
(starlet-sram-write32 #x02B4 #x00010055) ; .word 0x00010055 ; MEM_PROT_ON
(starlet-sram-write32 #x02B8 #x10008000) ; .word 0x10008000 ; L1_TABLE
(starlet-sram-write32 #x02BC #x0D000C12) ; .word 0x0D000C12 ; SEC_0D0
(starlet-sram-write32 #x02C0 #x0D400C12) ; .word 0x0D400C12 ; SEC_0D4
(starlet-sram-write32 #x02C4 #x0D800C12) ; .word 0x0D800C12 ; SEC_0D8
(starlet-sram-write32 #x02C8 #x10000C12) ; .word 0x10000C12 ; SEC_100
(starlet-sram-write32 #x02CC #xFFF00C12) ; .word 0xFFF00C12 ; SEC_FFF
(starlet-sram-write32 #x02D0 #x00002079) ; .word 0x00002079 ; SCTLR_VAL
(starlet-sram-write32 #x02D4 #x0D020000) ; .word 0x0D020000 ; HW_AES_BASE
(starlet-sram-write32 #x02D8 #x10005100) ; .word 0x10005100 ; KEY_IV_BASE
(starlet-sram-write32 #x02DC #x90000000) ; .word 0x90000000 ; AES_CTRL
(starlet-sram-write32 #x02E0 #x80000000) ; .word 0x80000000 ; SHA_LEN_128
(starlet-sram-write32 #x02E4 #x0D030000) ; .word 0x0D030000 ; HW_SHA_BASE
(starlet-sram-write32 #x02E8 #x67452301) ; .word 0x67452301 ; SHA_H0
(starlet-sram-write32 #x02EC #xEFCDAB89) ; .word 0xEFCDAB89 ; SHA_H1
(starlet-sram-write32 #x02F0 #x98BADCFE) ; .word 0x98BADCFE ; SHA_H2
(starlet-sram-write32 #x02F4 #x10325476) ; .word 0x10325476 ; SHA_H3
(starlet-sram-write32 #x02F8 #xC3D2E1F0) ; .word 0xC3D2E1F0 ; SHA_H4
(starlet-sram-write32 #x02FC #x80000000) ; .word 0x80000000 ; SHA_CTRL
(starlet-sram-write32 #x0300 #xCAFEBABE) ; .word 0xCAFEBABE ; ARM_DONE

;; Capture initial Broadway reset state before Starlet Boot0/SRAM runs.
(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  ;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB130D00E.
  (loop while (and (< steps 2000)
                   (/= (sys.gc::gc-read32 #x10004048) #xB130D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "starlet-mmu: sctlr=~8,'0X ttbr=~8,'0X dacr=~8,'0X boot0=~8,'0X memprot=~8,'0X lock-read=~8,'0X~%"
          (mem-read 32 #x10004058 :le)
          (mem-read 32 #x1000405C :le)
          (mem-read 32 #x10004060 :le)
          (sys.gc::hw-read32-raw #x18C)
          (sys.gc::hw-read32-raw #xB4208)
          (sys.gc::gc-read32 #x1000403C))
  (format t "fp-ps: cnt=~D srr0=~8,'0X out=~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (sys.gc::gc-read32 #x1000404C)
          (sys.gc::gc-read32 #x10004050)
          (sys.gc::gc-read32 #x10004068)
          (sys.gc::gc-read32 #x1000406C)
          (sys.gc::gc-read32 #x10004070)
          (sys.gc::gc-read32 #x10004074))
  (format t "ipc: irq-cnt=~D armmsg=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X match=~D total-irqs=~D~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          rst-before
          (if (sys.gc::hw-ppc-in-reset-p) 1 0)
          (mem-read 32 #x10004064 :le)
          (sys.gc::gc-read32 #x10004048)
          (sys.gc::gc-read32 #x10004040)
          (sys.gc::gc-read32 #x10004044))
  (format t "aes-ct: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014))
  (format t "sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028))
  (format t "pe-vi-dec: tok=~D fin=~D val=~4,'0X reg=~4,'0X vi=~D xfb=~8,'0X dec=~D~%"
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004030)
          (sys.gc::gc-read32 #x10004034)
          (sys.gc::gc-read16 #x0C00100E)
          (sys.gc::gc-read32 #x10004038)
          (sys.gc::vi-xfb-address 0)
          (sys.gc::gc-read32 #x10004054))
  (format t "mem-sync: arm-ct=~8,'0X arm-h0=~8,'0X ppc-ct=~8,'0X ppc-h0=~8,'0X~%"
          (sys.gc::gc-read32 #x10005040)
          (sys.gc::gc-read32 #x10005050)
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x10004018))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch130: done~%"))
