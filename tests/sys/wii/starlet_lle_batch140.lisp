;;;; starlet_lle_batch140.lisp - Wii LLE Milestone Batch 140: Unified Dual-CPU
;;;; End-to-End Test combining both CPUs' full virtual-memory & privilege stacks:
;;;;   Starlet (ARM926EJ-S): Boot0 -> SRAM, CP15 MMU (section + 4 KiB coarse L2),
;;;;     Prefetch Abort (0x0C, IFSR=0x07) -> maps & executes Thumb-1 helper,
;;;;     HW_NAND page 5 read -> HW_AES-128-CBC decrypt -> HW_SHA-1 digest, IPC.
;;;;   Broadway (PPC32): SDR1 + SR[3] hashed page table, ISI 0x400 (Secondary PTEG
;;;;     H=1), User Mode (MSR.PR=1), DSI 0x300 write-protection (DSISR=0x0A000000),
;;;;     verifies decrypted payload + SHA-1 digest via EA 0x30050000, sc 0xC00, ACK.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet disables HW_BOOT0, installs Prefetch
;; Abort vector, configures CP15 MMU (section + coarse L2), enables IY1, and
;; releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM2 mailbox (10004000h-100041FFh), AES key/IV (10005100h), and payload/digest page (10050000h).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10005100 (ash i 2)) 0))
(dotimes (i 512)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Clear 64 KiB Broadway Hashed Page Table (HTABORG = 00100000h, HTABMASK = 0).
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Clear Starlet 16 KiB L1 page table (10008000h) and 1 KiB coarse L2 table (1000C000h).
(dotimes (i 4096)
  (mem-write 32 (+ #x10008000 (ash i 2)) 0 :le))
(dotimes (i 256)
  (mem-write 32 (+ #x1000C000 (ash i 2)) 0 :le))

;; Seed NIST SP 800-38A F.2.2 AES-128-CBC key & IV @ MEM2 10005100h.
(mem-write 32 #x10005100 #x2B7E1516 :le) ; key[0]
(mem-write 32 #x10005104 #x28AED2A6 :le) ; key[1]
(mem-write 32 #x10005108 #xABF71588 :le) ; key[2]
(mem-write 32 #x1000510C #x09CF4F3C :le) ; key[3]
(mem-write 32 #x10005110 #x00010203 :le) ; iv[0]
(mem-write 32 #x10005114 #x04050607 :le) ; iv[1]
(mem-write 32 #x10005118 #x08090A0B :le) ; iv[2]
(mem-write 32 #x1000511C #x0C0D0E0F :le) ; iv[3]

;; Seed Hollywood NAND page 5 with encrypted AES-128-CBC block #1.
;; Decrypts to plaintext: 6BC1BEE2 2E409F96 E93D7E11 7393172A.
(dotimes (i 2048)
  (starlet-nand-poke8 5 i (logand (+ (* i 7) 3) #xFF)))
(let ((ct #(#x76 #x49 #xAB #xAC
            #x81 #x19 #xB2 #x46
            #xCE #xE9 #x8E #x9B
            #x12 #xE9 #x19 #x7D)))
  (dotimes (i 16)
    (starlet-nand-poke8 5 i (aref ct i))))

;; Install Thumb-1 routine at PA 10042000h (reached via coarse L2 VA 20042001h).
;; Kept distinct from Broadway's MEM2 routine at PA 10040000h.
;; With R0 = 0x1400CAFE: helper -> 0x50032C52, caller -> 0x6403F750.
(mem-write 32 #x10042000 #x1C04B510 :le) ; PUSH {R4, LR}  | ADDS R4, R0, #0
(mem-write 32 #x10042004 #xF808F000 :le) ; BL +0x10 (hi)  | BL +0x10 (lo) -> +0x18
(mem-write 32 #x10042008 #xBC101900 :le) ; ADDS R0,R0,R4  | POP {R4}
(mem-write 32 #x1004200C #x4718BC08 :le) ; POP {R3}       | BX R3 (back to ARM)
(mem-write 32 #x10042010 #x46C046C0 :le) ; NOP            | NOP
(mem-write 32 #x10042014 #x46C046C0 :le) ; NOP            | NOP
(mem-write 32 #x10042018 #x305A0080 :le) ; LSLS R0,R0,#2  | ADDS R0, #0x5A
(mem-write 32 #x1004201C #x46C04770 :le) ; BX LR (Thumb)  | NOP

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs (EA 30000000h-3FFFFFFFh intentionally unmapped by BATs).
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

;; === Broadway real-mode exception vector 0x300: DSI write-protection handler ===
(sys.gc::gc-write32 #x00000300 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000304 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000308 #x618C4000) ; ori r12, r12, 0x4000 (MBOX PA)
(sys.gc::gc-write32 #x0000030C #x812C0008) ; lwz r9, 0x08(r12) (dsi_cnt)
(sys.gc::gc-write32 #x00000310 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000314 #x912C0008) ; stw r9, 0x08(r12)
(sys.gc::gc-write32 #x00000318 #x7D3302A6) ; mfspr r9, DAR (19)
(sys.gc::gc-write32 #x0000031C #x912C000C) ; stw r9, 0x0C(r12) (last_dar)
(sys.gc::gc-write32 #x00000320 #x7D5202A6) ; mfspr r10, DSISR (18)
(sys.gc::gc-write32 #x00000324 #x914C0010) ; stw r10, 0x10(r12) (last_dsisr)
(sys.gc::gc-write32 #x00000328 #x3D600010) ; lis r11, 0x0010
(sys.gc::gc-write32 #x0000032C #x616B1940) ; ori r11, r11, 0x1940 (data PTEG1 PA)
(sys.gc::gc-write32 #x00000330 #x3D401005) ; lis r10, 0x1005
(sys.gc::gc-write32 #x00000334 #x614A0002) ; ori r10, r10, 0x0002 (upgrade PP=11->10 RW)
(sys.gc::gc-write32 #x00000338 #x914B0004) ; stw r10, 0x04(r11) (data PTE[0].W1)
(sys.gc::gc-write32 #x0000033C #x914C0020) ; stw r10, 0x20(r12) (saved data_w1_new)
(sys.gc::gc-write32 #x00000340 #x7C004A64) ; tlbie r9
(sys.gc::gc-write32 #x00000344 #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00000348 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x0000034C #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x400: ISI Secondary PTEG (H=1) handler ===
(sys.gc::gc-write32 #x00000400 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000404 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000408 #x618C4000) ; ori r12, r12, 0x4000 (MBOX PA)
(sys.gc::gc-write32 #x0000040C #x812C0050) ; lwz r9, 0x50(r12) (isi_cnt)
(sys.gc::gc-write32 #x00000410 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000414 #x912C0050) ; stw r9, 0x50(r12)
(sys.gc::gc-write32 #x00000418 #x7D3A02A6) ; mfspr r9, SRR0 (26)
(sys.gc::gc-write32 #x0000041C #x912C0054) ; stw r9, 0x54(r12) (isi_srr0)
(sys.gc::gc-write32 #x00000420 #x7D5B02A6) ; mfspr r10, SRR1 (27)
(sys.gc::gc-write32 #x00000424 #x914C0058) ; stw r10, 0x58(r12) (isi_srr1)
(sys.gc::gc-write32 #x00000428 #x3D600010) ; lis r11, 0x0010
(sys.gc::gc-write32 #x0000042C #x616BE280) ; ori r11, r11, 0xE280 (code PTEG2 PA, H=1)
(sys.gc::gc-write32 #x00000430 #x3D408000) ; lis r10, 0x8000
(sys.gc::gc-write32 #x00000434 #x614A1AC0) ; ori r10, r10, 0x1AC0 (V=1|VSID=0x35|H=1|API=0)
(sys.gc::gc-write32 #x00000438 #x914B0000) ; stw r10, 0x00(r11) (code PTE[0].W0)
(sys.gc::gc-write32 #x0000043C #x914C005C) ; stw r10, 0x5C(r12) (saved code pte_w0)
(sys.gc::gc-write32 #x00000440 #x3D401004) ; lis r10, 0x1004
(sys.gc::gc-write32 #x00000444 #x614A0002) ; ori r10, r10, 0x0002 (RPN=0x10040|PP=10 RW)
(sys.gc::gc-write32 #x00000448 #x914B0004) ; stw r10, 0x04(r11) (code PTE[0].W1)
(sys.gc::gc-write32 #x0000044C #x914C0060) ; stw r10, 0x60(r12) (saved code pte_w1_init)
(sys.gc::gc-write32 #x00000450 #x7C004A64) ; tlbie r9
(sys.gc::gc-write32 #x00000454 #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00000458 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x0000045C #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x500: IPC External IRQ handler ===
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (MBOX)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x812C0040) ; lwz r9, 0x40(r12) (total_irqs)
(sys.gc::gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000051C #x912C0040) ; stw r9, 0x40(r12)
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

;; === Broadway real-mode exception vector 0xC00: SC handler ===
(sys.gc::gc-write32 #x00000C00 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000C04 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000C08 #x618C4000) ; ori r12, r12, 0x4000 (MBOX PA)
(sys.gc::gc-write32 #x00000C0C #x812C0064) ; lwz r9, 0x64(r12) (sc_cnt)
(sys.gc::gc-write32 #x00000C10 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000C14 #x912C0064) ; stw r9, 0x64(r12)
(sys.gc::gc-write32 #x00000C18 #x7D5B02A6) ; mfspr r10, SRR1 (27)
(sys.gc::gc-write32 #x00000C1C #x914C0068) ; stw r10, 0x68(r12) (sc_srr1, PR=1 expected)
(sys.gc::gc-write32 #x00000C20 #x600A8030) ; ori r10, r0, 0x8030 (EE|IR|DR, PR=0)
(sys.gc::gc-write32 #x00000C24 #x7D5B03A6) ; mtspr SRR1(27), r10
(sys.gc::gc-write32 #x00000C28 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000C2C #x4C000064) ; rfi

;; === Broadway MEM2 routine (PA 10040000h / EA 30040000h via Secondary PTEG H=1) ===
(sys.gc::gc-write32 #x10040000 #x3E40B140) ; lis r18, 0xB140
(sys.gc::gc-write32 #x10040004 #x6252CAFE) ; ori r18, r18, 0xCAFE
(sys.gc::gc-write32 #x10040008 #x3A604030) ; li r19, 0x4030 (PR|IR|DR)
(sys.gc::gc-write32 #x1004000C #x7E600124) ; mtmsr r19
(sys.gc::gc-write32 #x10040010 #x4C00012C) ; isync
(sys.gc::gc-write32 #x10040014 #x924F0000) ; stw r18, 0x00(r15) (EA 30050000h RO->DSI->RW retry)
(sys.gc::gc-write32 #x10040018 #x44000002) ; sc (return to supervisor via 0xC00)
(sys.gc::gc-write32 #x1004001C #x4E800020) ; blr (return to main)

;; === Broadway main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MBOX VA)
(sys.gc::gc-write32 #x00003108 #x3DE03005) ; lis r15, 0x3005 (data EA 30050000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3E400010) ; lis r18, 0x0010 (HTABORG=00100000h, MASK=0)
(sys.gc::gc-write32 #x00003118 #x7E5903A6) ; mtspr SDR1(25), r18
(sys.gc::gc-write32 #x0000311C #x924E0014) ; stw r18, 0x14(r14) (sdr1_val)
(sys.gc::gc-write32 #x00003120 #x3A400035) ; li r18, 0x0035 (VSID=0x35, Ks=0, Kp=0, N=0)
(sys.gc::gc-write32 #x00003124 #x7E4301A4) ; mtsr 3, r18
(sys.gc::gc-write32 #x00003128 #x924E0018) ; stw r18, 0x18(r14) (sr3_val)
(sys.gc::gc-write32 #x0000312C #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00003130 #x3D608010) ; lis r11, 0x8010
(sys.gc::gc-write32 #x00003134 #x616B1940) ; ori r11, r11, 0x1940 (data PTEG1 VA)
(sys.gc::gc-write32 #x00003138 #x3E408000) ; lis r18, 0x8000
(sys.gc::gc-write32 #x0000313C #x62521A80) ; ori r18, r18, 0x1A80 (V=1|VSID=0x35|H=0|API=0)
(sys.gc::gc-write32 #x00003140 #x924B0000) ; stw r18, 0x00(r11)
(sys.gc::gc-write32 #x00003144 #x3E401005) ; lis r18, 0x1005
(sys.gc::gc-write32 #x00003148 #x62520003) ; ori r18, r18, 0x0003 (RPN=0x10050|PP=11 RO)
(sys.gc::gc-write32 #x0000314C #x924B0004) ; stw r18, 0x04(r11)
(sys.gc::gc-write32 #x00003150 #x924E001C) ; stw r18, 0x1C(r14) (data_w1_init)
(sys.gc::gc-write32 #x00003154 #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00003158 #x3E403004) ; lis r18, 0x3004
(sys.gc::gc-write32 #x0000315C #x7E4803A6) ; mtlr r18
(sys.gc::gc-write32 #x00003160 #x4E800021) ; blrl (call EA 30040000h)
(sys.gc::gc-write32 #x00003164 #x3A404000) ; li r18, 0x4000 (PI ACR/IPC)
(sys.gc::gc-write32 #x00003168 #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000316C #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003170 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003174 #x3A400005) ; li r18, 5 (NAND page 5 request)
(sys.gc::gc-write32 #x00003178 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000317C #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003180 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003184 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003188 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x0000318C #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x00003190 #x828F0000) ; lwz r20, 0x00(r15) (pt_w0)
(sys.gc::gc-write32 #x00003194 #x928E0024) ; stw r20, 0x24(r14)
(sys.gc::gc-write32 #x00003198 #x82AF0004) ; lwz r21, 0x04(r15) (pt_w1)
(sys.gc::gc-write32 #x0000319C #x92AE0028) ; stw r21, 0x28(r14)
(sys.gc::gc-write32 #x000031A0 #x82CF0008) ; lwz r22, 0x08(r15) (pt_w2)
(sys.gc::gc-write32 #x000031A4 #x92CE002C) ; stw r22, 0x2C(r14)
(sys.gc::gc-write32 #x000031A8 #x82EF000C) ; lwz r23, 0x0C(r15) (pt_w3)
(sys.gc::gc-write32 #x000031AC #x92EE0030) ; stw r23, 0x30(r14)
(sys.gc::gc-write32 #x000031B0 #x830F0080) ; lwz r24, 0x80(r15) (sha_w0)
(sys.gc::gc-write32 #x000031B4 #x930E0070) ; stw r24, 0x70(r14)
(sys.gc::gc-write32 #x000031B8 #x832F0084) ; lwz r25, 0x84(r15) (sha_w1)
(sys.gc::gc-write32 #x000031BC #x932E0074) ; stw r25, 0x74(r14)
(sys.gc::gc-write32 #x000031C0 #x834F0088) ; lwz r26, 0x88(r15) (sha_w2)
(sys.gc::gc-write32 #x000031C4 #x934E0078) ; stw r26, 0x78(r14)
(sys.gc::gc-write32 #x000031C8 #x836F008C) ; lwz r27, 0x8C(r15) (sha_w3)
(sys.gc::gc-write32 #x000031CC #x936E007C) ; stw r27, 0x7C(r14)
(sys.gc::gc-write32 #x000031D0 #x838F0090) ; lwz r28, 0x90(r15) (sha_w4)
(sys.gc::gc-write32 #x000031D4 #x938E0080) ; stw r28, 0x80(r14)
(sys.gc::gc-write32 #x000031D8 #x3E606BC1) ; lis r19, 0x6BC1
(sys.gc::gc-write32 #x000031DC #x6273BEE2) ; ori r19, r19, 0xBEE2
(sys.gc::gc-write32 #x000031E0 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031E4 #x40820094) ; bne send_ack (0x3278)
(sys.gc::gc-write32 #x000031E8 #x3E602E40) ; lis r19, 0x2E40
(sys.gc::gc-write32 #x000031EC #x62739F96) ; ori r19, r19, 0x9F96
(sys.gc::gc-write32 #x000031F0 #x7C159800) ; cmpw r21, r19
(sys.gc::gc-write32 #x000031F4 #x40820084) ; bne send_ack (0x3278)
(sys.gc::gc-write32 #x000031F8 #x3E60E93D) ; lis r19, 0xE93D
(sys.gc::gc-write32 #x000031FC #x62737E11) ; ori r19, r19, 0x7E11
(sys.gc::gc-write32 #x00003200 #x7C169800) ; cmpw r22, r19
(sys.gc::gc-write32 #x00003204 #x40820074) ; bne send_ack (0x3278)
(sys.gc::gc-write32 #x00003208 #x3E607393) ; lis r19, 0x7393
(sys.gc::gc-write32 #x0000320C #x6273172A) ; ori r19, r19, 0x172A
(sys.gc::gc-write32 #x00003210 #x7C179800) ; cmpw r23, r19
(sys.gc::gc-write32 #x00003214 #x40820064) ; bne send_ack (0x3278)
(sys.gc::gc-write32 #x00003218 #x3A400001) ; li r18, 1
(sys.gc::gc-write32 #x0000321C #x924E0034) ; stw r18, 0x34(r14) (aes_match=1)
(sys.gc::gc-write32 #x00003220 #x3E602137) ; lis r19, 0x2137
(sys.gc::gc-write32 #x00003224 #x6273B53F) ; ori r19, r19, 0xB53F
(sys.gc::gc-write32 #x00003228 #x7C189800) ; cmpw r24, r19
(sys.gc::gc-write32 #x0000322C #x4082004C) ; bne send_ack (0x3278)
(sys.gc::gc-write32 #x00003230 #x3E60EF34) ; lis r19, 0xEF34
(sys.gc::gc-write32 #x00003234 #x6273D0D3) ; ori r19, r19, 0xD0D3
(sys.gc::gc-write32 #x00003238 #x7C199800) ; cmpw r25, r19
(sys.gc::gc-write32 #x0000323C #x4082003C) ; bne send_ack (0x3278)
(sys.gc::gc-write32 #x00003240 #x3E601EC3) ; lis r19, 0x1EC3
(sys.gc::gc-write32 #x00003244 #x627388C3) ; ori r19, r19, 0x88C3
(sys.gc::gc-write32 #x00003248 #x7C1A9800) ; cmpw r26, r19
(sys.gc::gc-write32 #x0000324C #x4082002C) ; bne send_ack (0x3278)
(sys.gc::gc-write32 #x00003250 #x3E60966E) ; lis r19, 0x966E
(sys.gc::gc-write32 #x00003254 #x6273DE21) ; ori r19, r19, 0xDE21
(sys.gc::gc-write32 #x00003258 #x7C1B9800) ; cmpw r27, r19
(sys.gc::gc-write32 #x0000325C #x4082001C) ; bne send_ack (0x3278)
(sys.gc::gc-write32 #x00003260 #x3E605F50) ; lis r19, 0x5F50
(sys.gc::gc-write32 #x00003264 #x6273D07B) ; ori r19, r19, 0xD07B
(sys.gc::gc-write32 #x00003268 #x7C1C9800) ; cmpw r28, r19
(sys.gc::gc-write32 #x0000326C #x4082000C) ; bne send_ack (0x3278)
(sys.gc::gc-write32 #x00003270 #x3A400001) ; li r18, 1
(sys.gc::gc-write32 #x00003274 #x924E0038) ; stw r18, 0x38(r14) (sha_match=1)
(sys.gc::gc-write32 #x00003278 #x3E40B140) ; lis r18, 0xB140
(sys.gc::gc-write32 #x0000327C #x6252AC00) ; ori r18, r18, 0xAC00
(sys.gc::gc-write32 #x00003280 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003284 #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003288 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x0000328C #x3E40B140) ; lis r18, 0xB140
(sys.gc::gc-write32 #x00003290 #x6252D00E) ; ori r18, r18, 0xD00E
(sys.gc::gc-write32 #x00003294 #x924E003C) ; stw r18, 0x3C(r14) (ppc_done)
(sys.gc::gc-write32 #x00003298 #x48000000) ; b halt

;; === Starlet Boot0 reset vector (FFFF0000h) -> SRAM main (0D400040h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400040) ; jump to Starlet SRAM main

;; === Starlet SRAM Prefetch Abort vector (0D40000Ch, mirrored at FFFF000Ch) ===
(starlet-sram-write32 #x000C #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x2C
(starlet-sram-write32 #x002C #x0D400400) ; jump to Prefetch Abort handler

;; === Starlet ARM926EJ-S main program in internal SRAM (0D400040h) ===
(starlet-sram-write32 #x0040 #xE59F0278) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0044 #xE59F5278) ; LDR R5, =MBOX_BASE (0x10004100)
(starlet-sram-write32 #x0048 #xE59F1278) ; LDR R1, =BOOT0_LOCK (0x00001000)
(starlet-sram-write32 #x004C #xE580118C) ; STR R1, [R0, #0x18C] (HW_BOOT0)
(starlet-sram-write32 #x0050 #xE321F0D7) ; MSR CPSR_c, #0xD7 (Abort mode, I=1, F=1)
(starlet-sram-write32 #x0054 #xE59FD270) ; LDR R13, =SP_ABT (0x0D403F00)
(starlet-sram-write32 #x0058 #xE321F0D3) ; MSR CPSR_c, #0xD3 (Supervisor mode, I=1, F=1)
(starlet-sram-write32 #x005C #xE59FD26C) ; LDR R13, =SP_SVC (0x0D403E00)
(starlet-sram-write32 #x0060 #xE59F426C) ; LDR R4, =L1_TABLE (0x10008000)
(starlet-sram-write32 #x0064 #xE59F126C) ; LDR R1, =SEC_0D0 (0x0D000C12)
(starlet-sram-write32 #x0068 #xE5841340) ; STR R1, [R4, #0x340] (0x0D0 -> 0x0D000000)
(starlet-sram-write32 #x006C #xE59F1268) ; LDR R1, =SEC_0D4 (0x0D400C12)
(starlet-sram-write32 #x0070 #xE5841350) ; STR R1, [R4, #0x350] (0x0D4 -> 0x0D400000)
(starlet-sram-write32 #x0074 #xE59F1264) ; LDR R1, =SEC_0D8 (0x0D800C12)
(starlet-sram-write32 #x0078 #xE5841360) ; STR R1, [R4, #0x360] (0x0D8 -> 0x0D800000)
(starlet-sram-write32 #x007C #xE59F1260) ; LDR R1, =SEC_100 (0x10000C12)
(starlet-sram-write32 #x0080 #xE5841400) ; STR R1, [R4, #0x400] (0x100 -> 0x10000000)
(starlet-sram-write32 #x0084 #xE59F125C) ; LDR R1, =L1_C200 (0x1000C011)
(starlet-sram-write32 #x0088 #xE5841800) ; STR R1, [R4, #0x800] (0x200 -> Coarse L2 @ 0x1000C000)
(starlet-sram-write32 #x008C #xE59F1258) ; LDR R1, =SEC_FFF (0xFFF00C12)
(starlet-sram-write32 #x0090 #xE2842DFF) ; ADD R2, R4, #0x3FC0
(starlet-sram-write32 #x0094 #xE582103C) ; STR R1, [R2, #0x3C] (0xFFF -> 0xFFF00000 HIVECS)
(starlet-sram-write32 #x0098 #xE3A01001) ; MOV R1, #0x01 (Dom0=Client)
(starlet-sram-write32 #x009C #xEE031F10) ; MCR p15, 0, R1, c3, c0, 0 (DACR)
(starlet-sram-write32 #x00A0 #xEE024F10) ; MCR p15, 0, R4, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x00A4 #xE59F1244) ; LDR R1, =SCTLR_VAL (0x00002079)
(starlet-sram-write32 #x00A8 #xEE011F10) ; MCR p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x00AC #xEE111F10) ; MRC p15, 0, R1, c1, c0, 0 (SCTLR)
(starlet-sram-write32 #x00B0 #xE5851058) ; STR R1, [R5, #0x58] (arm_sctlr LE)
(starlet-sram-write32 #x00B4 #xEE121F10) ; MRC p15, 0, R1, c2, c0, 0 (TTBR0)
(starlet-sram-write32 #x00B8 #xE585105C) ; STR R1, [R5, #0x5C] (arm_ttbr LE)
(starlet-sram-write32 #x00BC #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x00C0 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00C4 #xE3E02000) ; MVN R2, #0 (0xFFFFFFFF)
(starlet-sram-write32 #x00C8 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x00CC #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x00D0 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x00D4 #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x00D8 #xE5908000) ; LDR R8, [R0, #0x000] (NAND page index from Broadway)
(starlet-sram-write32 #x00DC #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00E0 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x00E4 #xE59F71D4) ; LDR R7, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x00E8 #xE59F0204) ; LDR R0, =THUMB_SEED (0x1400CAFE)
(starlet-sram-write32 #x00EC #xE59F9204) ; LDR R9, =VA_THUMB (0x20042001)
(starlet-sram-write32 #x00F0 #xE1500000) ; CMP R0, R0 (NZCV=0x6 -> deterministic SPSR_abt)
(starlet-sram-write32 #x00F4 #xE1A0E00F) ; MOV LR, PC
(starlet-sram-write32 #x00F8 #xE12FFF19) ; BX R9 (Thumb @ 0x20042000 -> PAbt coarse L2)
(starlet-sram-write32 #x00FC #xE5850068) ; STR R0, [R5, #0x68] (thumb_result LE)
(starlet-sram-write32 #x0100 #xE59F41F4) ; LDR R4, =HW_NAND_BASE (0x0D010000)
(starlet-sram-write32 #x0104 #xE59F31F4) ; LDR R3, =NAND_DST (0x10050100)
(starlet-sram-write32 #x0108 #xE584800C) ; STR R8, [R4, #0x00C] (HW_NAND_ADDR1 = page 5)
(starlet-sram-write32 #x010C #xE5843010) ; STR R3, [R4, #0x010] (HW_NAND_DATABUF = 0x10050100)
(starlet-sram-write32 #x0110 #xE59F21EC) ; LDR R2, =NAND_CTRL (0x90300800)
(starlet-sram-write32 #x0114 #xE5842000) ; STR R2, [R4, #0x000] (HW_NAND_CTRL)
(starlet-sram-write32 #x0118 #xE5942000) ; LDR R2, [R4, #0x000] (post-exec ctrl)
(starlet-sram-write32 #x011C #xE585204C) ; STR R2, [R5, #0x4C] (nand_ctrl_post LE)
(starlet-sram-write32 #x0120 #xE5858050) ; STR R8, [R5, #0x50] (nand_page_req LE)
(starlet-sram-write32 #x0124 #xE59F41DC) ; LDR R4, =HW_AES_BASE (0x0D020000)
(starlet-sram-write32 #x0128 #xE59F61DC) ; LDR R6, =KEY_IV_BASE (0x10005100)
(starlet-sram-write32 #x012C #xE5962000) ; LDR R2, [R6, #0] (key[0])
(starlet-sram-write32 #x0130 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0134 #xE5962004) ; LDR R2, [R6, #4] (key[1])
(starlet-sram-write32 #x0138 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x013C #xE5962008) ; LDR R2, [R6, #8] (key[2])
(starlet-sram-write32 #x0140 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0144 #xE596200C) ; LDR R2, [R6, #12] (key[3])
(starlet-sram-write32 #x0148 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x014C #xE5962010) ; LDR R2, [R6, #16] (iv[0])
(starlet-sram-write32 #x0150 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0154 #xE5962014) ; LDR R2, [R6, #20] (iv[1])
(starlet-sram-write32 #x0158 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x015C #xE5962018) ; LDR R2, [R6, #24] (iv[2])
(starlet-sram-write32 #x0160 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0164 #xE596201C) ; LDR R2, [R6, #28] (iv[3])
(starlet-sram-write32 #x0168 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x016C #xE5843004) ; STR R3, [R4, #0x004] (HW_AES_SRC = 0x10050100)
(starlet-sram-write32 #x0170 #xE59F3198) ; LDR R3, =PT_DST (0x10050000)
(starlet-sram-write32 #x0174 #xE5843008) ; STR R3, [R4, #0x008] (HW_AES_DST = 0x10050000)
(starlet-sram-write32 #x0178 #xE59F2194) ; LDR R2, =AES_DEC_CTL (0x98000000)
(starlet-sram-write32 #x017C #xE5842000) ; STR R2, [R4, #0x000] (HW_AES_CTRL)
(starlet-sram-write32 #x0180 #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x0184 #xE5832014) ; STR R2, [R3, #0x14] (zero pad)
(starlet-sram-write32 #x0188 #xE5832018) ; STR R2, [R3, #0x18] (zero pad)
(starlet-sram-write32 #x018C #xE583201C) ; STR R2, [R3, #0x1C] (zero pad)
(starlet-sram-write32 #x0190 #xE5832020) ; STR R2, [R3, #0x20] (zero pad)
(starlet-sram-write32 #x0194 #xE5832024) ; STR R2, [R3, #0x24] (zero pad)
(starlet-sram-write32 #x0198 #xE5832028) ; STR R2, [R3, #0x28] (zero pad)
(starlet-sram-write32 #x019C #xE583202C) ; STR R2, [R3, #0x2C] (zero pad)
(starlet-sram-write32 #x01A0 #xE5832030) ; STR R2, [R3, #0x30] (zero pad)
(starlet-sram-write32 #x01A4 #xE5832034) ; STR R2, [R3, #0x34] (zero pad)
(starlet-sram-write32 #x01A8 #xE5832038) ; STR R2, [R3, #0x38] (zero pad)
(starlet-sram-write32 #x01AC #xE3A02080) ; MOV R2, #0x80 (SHA-1 pad byte 0x80 @ offset 0x10)
(starlet-sram-write32 #x01B0 #xE5832010) ; STR R2, [R3, #0x10] (LE 0x00000080 == BE 0x80000000)
(starlet-sram-write32 #x01B4 #xE59F215C) ; LDR R2, =SHA_LEN_LE (0x80000000)
(starlet-sram-write32 #x01B8 #xE583203C) ; STR R2, [R3, #0x3C] (LE 0x80000000 == BE 0x00000080 = 128 bits)
(starlet-sram-write32 #x01BC #xE59F4158) ; LDR R4, =HW_SHA_BASE (0x0D030000)
(starlet-sram-write32 #x01C0 #xE59F2158) ; LDR R2, =SHA_H0 (0x67452301)
(starlet-sram-write32 #x01C4 #xE5842008) ; STR R2, [R4, #0x8] (SHA H0)
(starlet-sram-write32 #x01C8 #xE59F2154) ; LDR R2, =SHA_H1 (0xEFCDAB89)
(starlet-sram-write32 #x01CC #xE584200C) ; STR R2, [R4, #0xC] (SHA H1)
(starlet-sram-write32 #x01D0 #xE59F2150) ; LDR R2, =SHA_H2 (0x98BADCFE)
(starlet-sram-write32 #x01D4 #xE5842010) ; STR R2, [R4, #0x10] (SHA H2)
(starlet-sram-write32 #x01D8 #xE59F214C) ; LDR R2, =SHA_H3 (0x10325476)
(starlet-sram-write32 #x01DC #xE5842014) ; STR R2, [R4, #0x14] (SHA H3)
(starlet-sram-write32 #x01E0 #xE59F2148) ; LDR R2, =SHA_H4 (0xC3D2E1F0)
(starlet-sram-write32 #x01E4 #xE5842018) ; STR R2, [R4, #0x18] (SHA H4)
(starlet-sram-write32 #x01E8 #xE5843004) ; STR R3, [R4, #0x004] (HW_SHA_SRC = 0x10050000)
(starlet-sram-write32 #x01EC #xE59F2140) ; LDR R2, =SHA_CTRL (0x80000000)
(starlet-sram-write32 #x01F0 #xE5842000) ; STR R2, [R4, #0x000] (HW_SHA_CTRL)
(starlet-sram-write32 #x01F4 #xE59F613C) ; LDR R6, =DIGEST_DST (0x10050080)
(starlet-sram-write32 #x01F8 #xE5942008) ; LDR R2, [R4, #0x8] (read H0)
(starlet-sram-write32 #x01FC #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0200 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0204 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0208 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x020C #xE5862000) ; STR R2, [R6, #0x0] (H0 BE)
(starlet-sram-write32 #x0210 #xE594200C) ; LDR R2, [R4, #0xC] (read H1)
(starlet-sram-write32 #x0214 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0218 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x021C #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0220 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0224 #xE5862004) ; STR R2, [R6, #0x4] (H1 BE)
(starlet-sram-write32 #x0228 #xE5942010) ; LDR R2, [R4, #0x10] (read H2)
(starlet-sram-write32 #x022C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0230 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0234 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0238 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x023C #xE5862008) ; STR R2, [R6, #0x8] (H2 BE)
(starlet-sram-write32 #x0240 #xE5942014) ; LDR R2, [R4, #0x14] (read H3)
(starlet-sram-write32 #x0244 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0248 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x024C #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0250 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0254 #xE586200C) ; STR R2, [R6, #0xC] (H3 BE)
(starlet-sram-write32 #x0258 #xE5942018) ; LDR R2, [R4, #0x18] (read H4)
(starlet-sram-write32 #x025C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0260 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0264 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0268 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x026C #xE5862010) ; STR R2, [R6, #0x10] (H4 BE)
(starlet-sram-write32 #x0270 #xE5873008) ; STR R3, [R7, #0x008] (HW_IPC_ARMMSG = 0x10050000)
(starlet-sram-write32 #x0274 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0278 #xE587200C) ; STR R2, [R7, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x027C #xE597200C) ; LDR R2, [R7, #0x00C] (poll X1 ack)
(starlet-sram-write32 #x0280 #xE3120001) ; TST R2, #1
(starlet-sram-write32 #x0284 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x0288 #xE5973000) ; LDR R3, [R7, #0x000] (HW_IPC_PPCMSG = ppc_ack)
(starlet-sram-write32 #x028C #xE3A02011) ; MOV R2, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0290 #xE587200C) ; STR R2, [R7, #0x00C] (ack X1)
(starlet-sram-write32 #x0294 #xE59F20A0) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x0298 #xE5852044) ; STR R2, [R5, #0x44] (arm_done LE)
(starlet-sram-write32 #x029C #xE5853048) ; STR R3, [R5, #0x48] (ppc_ack LE)
(starlet-sram-write32 #x02A0 #xEAFFFFFE) ; B . (halt)
;; Main literal pool
(starlet-sram-write32 #x02C0 #x0D800000) ; .word HW_BASE
(starlet-sram-write32 #x02C4 #x10004100) ; .word MBOX_BASE
(starlet-sram-write32 #x02C8 #x00001000) ; .word BOOT0_LOCK
(starlet-sram-write32 #x02CC #x0D403F00) ; .word SP_ABT
(starlet-sram-write32 #x02D0 #x0D403E00) ; .word SP_SVC
(starlet-sram-write32 #x02D4 #x10008000) ; .word L1_TABLE
(starlet-sram-write32 #x02D8 #x0D000C12) ; .word SEC_0D0
(starlet-sram-write32 #x02DC #x0D400C12) ; .word SEC_0D4
(starlet-sram-write32 #x02E0 #x0D800C12) ; .word SEC_0D8
(starlet-sram-write32 #x02E4 #x10000C12) ; .word SEC_100
(starlet-sram-write32 #x02E8 #x1000C011) ; .word L1_C200
(starlet-sram-write32 #x02EC #xFFF00C12) ; .word SEC_FFF
(starlet-sram-write32 #x02F0 #x00002079) ; .word SCTLR_VAL
(starlet-sram-write32 #x02F4 #x1400CAFE) ; .word THUMB_SEED
(starlet-sram-write32 #x02F8 #x20042001) ; .word VA_THUMB
(starlet-sram-write32 #x02FC #x0D010000) ; .word HW_NAND_BASE
(starlet-sram-write32 #x0300 #x10050100) ; .word NAND_DST
(starlet-sram-write32 #x0304 #x90300800) ; .word NAND_CTRL
(starlet-sram-write32 #x0308 #x0D020000) ; .word HW_AES_BASE
(starlet-sram-write32 #x030C #x10005100) ; .word KEY_IV_BASE
(starlet-sram-write32 #x0310 #x10050000) ; .word PT_DST
(starlet-sram-write32 #x0314 #x98000000) ; .word AES_DEC_CTL
(starlet-sram-write32 #x0318 #x80000000) ; .word SHA_LEN_LE
(starlet-sram-write32 #x031C #x0D030000) ; .word HW_SHA_BASE
(starlet-sram-write32 #x0320 #x67452301) ; .word SHA_H0
(starlet-sram-write32 #x0324 #xEFCDAB89) ; .word SHA_H1
(starlet-sram-write32 #x0328 #x98BADCFE) ; .word SHA_H2
(starlet-sram-write32 #x032C #x10325476) ; .word SHA_H3
(starlet-sram-write32 #x0330 #xC3D2E1F0) ; .word SHA_H4
(starlet-sram-write32 #x0334 #x80000000) ; .word SHA_CTRL
(starlet-sram-write32 #x0338 #x10050080) ; .word DIGEST_DST
(starlet-sram-write32 #x033C #xCAFEBABE) ; .word ARM_DONE

;; === Starlet ARM926EJ-S Prefetch Abort handler (0D400400h) ===
(starlet-sram-write32 #x0400 #xE92D000F) ; STMDB SP!, {R0-R3}
(starlet-sram-write32 #x0404 #xEE150F30) ; MRC p15, 0, R0, c5, c0, 1 (IFSR)
(starlet-sram-write32 #x0408 #xEE161F10) ; MRC p15, 0, R1, c6, c0, 0 (FAR)
(starlet-sram-write32 #x040C #xE59F206C) ; LDR R2, =MBOX_BASE (0x10004100)
(starlet-sram-write32 #x0410 #xE200300F) ; AND R3, R0, #0x0F (IFSR[3:0])
(starlet-sram-write32 #x0414 #xE3530007) ; CMP R3, #0x07 (Page Translation Fault)
(starlet-sram-write32 #x0418 #x1A00000C) ; BNE pabt_done
(starlet-sram-write32 #x041C #xE5820010) ; STR R0, [R2, #0x10] (ifsr LE)
(starlet-sram-write32 #x0420 #xE5821014) ; STR R1, [R2, #0x14] (far LE)
(starlet-sram-write32 #x0424 #xE14F3000) ; MRS R3, SPSR
(starlet-sram-write32 #x0428 #xE5823070) ; STR R3, [R2, #0x70] (spsr LE)
(starlet-sram-write32 #x042C #xE582E078) ; STR LR, [R2, #0x78] (lr_abt LE)
(starlet-sram-write32 #x0430 #xE5923008) ; LDR R3, [R2, #0x08] (pabt_cnt)
(starlet-sram-write32 #x0434 #xE2833001) ; ADD R3, R3, #1
(starlet-sram-write32 #x0438 #xE5823008) ; STR R3, [R2, #0x08]
(starlet-sram-write32 #x043C #xE59F3040) ; LDR R3, =L2_TABLE (0x1000C000)
(starlet-sram-write32 #x0440 #xE59F0040) ; LDR R0, =L2_PAGE (0x10042FFE)
(starlet-sram-write32 #x0444 #xE5830108) ; STR R0, [R3, #0x108] (L2[0x42] -> PA 0x10042000)
(starlet-sram-write32 #x0448 #xE3A00000) ; MOV R0, #0
(starlet-sram-write32 #x044C #xEE080F17) ; MCR p15, 0, R0, c8, c7, 0 (TLB invalidate all)
(starlet-sram-write32 #x0450 #xE8BD000F) ; LDMIA SP!, {R0-R3}
(starlet-sram-write32 #x0454 #xE25EF004) ; SUBS PC, LR, #4 (retry faulting fetch)
;; PAbt literal pool
(starlet-sram-write32 #x0480 #x10004100) ; .word MBOX_BASE
(starlet-sram-write32 #x0484 #x1000C000) ; .word L2_TABLE
(starlet-sram-write32 #x0488 #x10042FFE) ; .word L2_PAGE

(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  (loop while (and (< steps 4000)
                   (or (/= (sys.gc::gc-read32 #x1000403C) #xB140D00E)
                       (/= (mem-read 32 #x10004144 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "arm-mmu: pabt-cnt=~D ifsr=~8,'0X far=~8,'0X sctlr=~8,'0X ttbr=~8,'0X l2=~8,'0X thumb=~8,'0X boot0=~8,'0X~%"
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004114 :le)
          (mem-read 32 #x10004158 :le)
          (mem-read 32 #x1000415C :le)
          (mem-read 32 #x1000C108 :le)
          (mem-read 32 #x10004168 :le)
          (sys.gc::hw-read32-raw #x18C))
  (format t "ppc-mmu: isi=~D srr0=~8,'0X srr1=~8,'0X dsi=~D dar=~8,'0X dsisr=~8,'0X sc=~D sc-srr1=~8,'0X~%"
          (sys.gc::gc-read32 #x10004050)
          (sys.gc::gc-read32 #x10004054)
          (sys.gc::gc-read32 #x10004058)
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004064)
          (sys.gc::gc-read32 #x10004068))
  (format t "nand-aes: page=~D ctrl-post=~8,'0X pt=~8,'0X ~8,'0X ~8,'0X ~8,'0X match=~D~%"
          (mem-read 32 #x10004150 :le)
          (mem-read 32 #x1000414C :le)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004030)
          (sys.gc::gc-read32 #x10004034))
  (format t "sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X match=~D~%"
          (sys.gc::gc-read32 #x10004070)
          (sys.gc::gc-read32 #x10004074)
          (sys.gc::gc-read32 #x10004078)
          (sys.gc::gc-read32 #x1000407C)
          (sys.gc::gc-read32 #x10004080)
          (sys.gc::gc-read32 #x10004038))
  (format t "ipc: irq-cnt=~D armmsg=~8,'0X ppc-ack=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X total-irqs=~D~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (mem-read 32 #x10004148 :le)
          rst-before
          (if (sys.gc::hw-ppc-in-reset-p) 1 0)
          (mem-read 32 #x10004144 :le)
          (sys.gc::gc-read32 #x1000403C)
          (sys.gc::gc-read32 #x10004040))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch140: done~%"))
