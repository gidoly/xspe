;;;; starlet_lle_batch138.lisp - Wii LLE Batch 138: Coupled Live Dual-CPU Test:
;;;; Broadway PPC32 Instruction Fetch MMU (ISI 0x400, SRR0/SRR1) + Secondary PTEG
;;;; (H=1) + User-Mode (MSR.PR=1) Write-Protection DSI 0x300 (DSISR=0x0A000000)
;;;; coupled with Starlet HW_SHA-1 + HW_IPC Round-Trip.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway (HW_RESETS). Broadway loops waiting for Starlet IPC.
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)

;; Clear MEM2 mailbox (10004000h) and payload/digest page (10050000h).
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Clear 64 KiB Broadway Hashed Page Table (HTABORG = 00100000h, HTABMASK = 0).
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs (EA 30000000h-3FFFFFFFh intentionally unmapped by BATs).
;;   IBAT0/DBAT0: 80000000h -> MEM1 00000000h (256 MiB, Vs=1, Vp=0)
;;   DBAT1:       90000000h -> MEM2 10000000h (256 MiB, Vs=1, Vp=0)
;;   DBAT2:       CD000000h -> Hollywood MMIO 0D000000h (16 MiB, CI/G)
;;   DBAT3:       CC000000h -> GC MMIO 0C000000h (16 MiB, CI/G)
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

;; === Broadway real-mode exception vector 0x300: DSI handler ===
;; Saves DAR/DSISR, increments dsi_cnt, upgrades data PTE PP=11->10 (RW),
;; runs tlbie + sync, returns via rfi.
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
(sys.gc::gc-write32 #x0000033C #x914C0020) ; stw r10, 0x20(r12) (saved data pte_w1_new)
(sys.gc::gc-write32 #x00000340 #x7C004A64) ; tlbie r9
(sys.gc::gc-write32 #x00000344 #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00000348 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x0000034C #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0x400: ISI handler ===
;; Saves SRR0/SRR1, increments isi_cnt, installs Secondary PTEG (H=1) PTE
;; mapping EA 30040000h (SR[3].VSID=0x35, API=0, h2=0x7FF8A, PTEG2=0010E280h)
;; -> PA 10040000h (PP=10 RW), runs tlbie + sync, returns via rfi.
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
;; Returns user mode (MSR.PR=1) back to supervisor mode (MSR=0x8030).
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
(sys.gc::gc-write32 #x10040000 #x3E80B138) ; lis r20, 0xB138
(sys.gc::gc-write32 #x10040004 #x62940001) ; ori r20, r20, 0x0001
(sys.gc::gc-write32 #x10040008 #x3EA0B138) ; lis r21, 0xB138
(sys.gc::gc-write32 #x1004000C #x62B50002) ; ori r21, r21, 0x0002
(sys.gc::gc-write32 #x10040010 #x3EC0B138) ; lis r22, 0xB138
(sys.gc::gc-write32 #x10040014 #x62D60003) ; ori r22, r22, 0x0003
(sys.gc::gc-write32 #x10040018 #x3EE0B138) ; lis r23, 0xB138
(sys.gc::gc-write32 #x1004001C #x62F70004) ; ori r23, r23, 0x0004
(sys.gc::gc-write32 #x10040020 #x3A404030) ; li r18, 0x4030 (PR|IR|DR)
(sys.gc::gc-write32 #x10040024 #x7E400124) ; mtmsr r18
(sys.gc::gc-write32 #x10040028 #x4C00012C) ; isync
(sys.gc::gc-write32 #x1004002C #x928F0000) ; stw r20, 0x00(r15) (RO->DSI->RW retry)
(sys.gc::gc-write32 #x10040030 #x92AF0004) ; stw r21, 0x04(r15)
(sys.gc::gc-write32 #x10040034 #x92CF0008) ; stw r22, 0x08(r15)
(sys.gc::gc-write32 #x10040038 #x92EF000C) ; stw r23, 0x0C(r15)
(sys.gc::gc-write32 #x1004003C #x3E408000) ; lis r18, 0x8000
(sys.gc::gc-write32 #x10040040 #x924F0010) ; stw r18, 0x10(r15) (SHA-1 pad 0x80)
(sys.gc::gc-write32 #x10040044 #x3A400080) ; li r18, 128 (bit length)
(sys.gc::gc-write32 #x10040048 #x924F003C) ; stw r18, 0x3C(r15)
(sys.gc::gc-write32 #x1004004C #x44000002) ; sc (return to supervisor)
(sys.gc::gc-write32 #x10040050 #x4E800020) ; blr (return to main)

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
(sys.gc::gc-write32 #x00003140 #x924B0000) ; stw r18, 0x00(r11) (data PTE[0].W0)
(sys.gc::gc-write32 #x00003144 #x3E401005) ; lis r18, 0x1005
(sys.gc::gc-write32 #x00003148 #x62520003) ; ori r18, r18, 0x0003 (RPN=0x10050|PP=11 RO)
(sys.gc::gc-write32 #x0000314C #x924B0004) ; stw r18, 0x04(r11) (data PTE[0].W1)
(sys.gc::gc-write32 #x00003150 #x924E001C) ; stw r18, 0x1C(r14) (saved data pte_w1_init)
(sys.gc::gc-write32 #x00003154 #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00003158 #x3E403004) ; lis r18, 0x3004
(sys.gc::gc-write32 #x0000315C #x7E4803A6) ; mtlr r18
(sys.gc::gc-write32 #x00003160 #x4E800021) ; blrl (call EA 30040000h)
(sys.gc::gc-write32 #x00003164 #x3A404000) ; li r18, 0x4000 (PI ACR/IPC)
(sys.gc::gc-write32 #x00003168 #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000316C #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003170 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003174 #x3E401005) ; lis r18, 0x1005
(sys.gc::gc-write32 #x00003178 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG = payload PA 10050000h)
(sys.gc::gc-write32 #x0000317C #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003180 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003184 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003188 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x0000318C #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x00003190 #x3DE09005) ; lis r15, 0x9005
(sys.gc::gc-write32 #x00003194 #x61EF0080) ; ori r15, r15, 0x0080 (digest VA)
(sys.gc::gc-write32 #x00003198 #x828F0000) ; lwz r20, 0x0(r15)
(sys.gc::gc-write32 #x0000319C #x928E0024) ; stw r20, 0x24(r14) (sha_w0)
(sys.gc::gc-write32 #x000031A0 #x82AF0004) ; lwz r21, 0x4(r15)
(sys.gc::gc-write32 #x000031A4 #x92AE0028) ; stw r21, 0x28(r14) (sha_w1)
(sys.gc::gc-write32 #x000031A8 #x82CF0008) ; lwz r22, 0x8(r15)
(sys.gc::gc-write32 #x000031AC #x92CE002C) ; stw r22, 0x2c(r14) (sha_w2)
(sys.gc::gc-write32 #x000031B0 #x82EF000C) ; lwz r23, 0xc(r15)
(sys.gc::gc-write32 #x000031B4 #x92EE0030) ; stw r23, 0x30(r14) (sha_w3)
(sys.gc::gc-write32 #x000031B8 #x830F0010) ; lwz r24, 0x10(r15)
(sys.gc::gc-write32 #x000031BC #x930E0034) ; stw r24, 0x34(r14) (sha_w4)
(sys.gc::gc-write32 #x000031C0 #x3E60203B) ; lis r19, 0x203b
(sys.gc::gc-write32 #x000031C4 #x62730289) ; ori r19, r19, 0x0289
(sys.gc::gc-write32 #x000031C8 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031CC #x4082006C) ; bne fail (+0x6c)
(sys.gc::gc-write32 #x000031D0 #x3E60E9B4) ; lis r19, 0xe9b4
(sys.gc::gc-write32 #x000031D4 #x62739DF8) ; ori r19, r19, 0x9df8
(sys.gc::gc-write32 #x000031D8 #x7C159800) ; cmpw r21, r19
(sys.gc::gc-write32 #x000031DC #x4082005C) ; bne fail (+0x5c)
(sys.gc::gc-write32 #x000031E0 #x3E60A5E9) ; lis r19, 0xa5e9
(sys.gc::gc-write32 #x000031E4 #x62735E40) ; ori r19, r19, 0x5e40
(sys.gc::gc-write32 #x000031E8 #x7C169800) ; cmpw r22, r19
(sys.gc::gc-write32 #x000031EC #x4082004C) ; bne fail (+0x4c)
(sys.gc::gc-write32 #x000031F0 #x3E605ED7) ; lis r19, 0x5ed7
(sys.gc::gc-write32 #x000031F4 #x6273E3E6) ; ori r19, r19, 0xe3e6
(sys.gc::gc-write32 #x000031F8 #x7C179800) ; cmpw r23, r19
(sys.gc::gc-write32 #x000031FC #x4082003C) ; bne fail (+0x3c)
(sys.gc::gc-write32 #x00003200 #x3E601DAB) ; lis r19, 0x1dab
(sys.gc::gc-write32 #x00003204 #x62732496) ; ori r19, r19, 0x2496
(sys.gc::gc-write32 #x00003208 #x7C189800) ; cmpw r24, r19
(sys.gc::gc-write32 #x0000320C #x4082002C) ; bne fail (+0x2c)
(sys.gc::gc-write32 #x00003210 #x3A400001) ; li r18, 1
(sys.gc::gc-write32 #x00003214 #x924E0038) ; stw r18, 0x38(r14) (sha_match)
(sys.gc::gc-write32 #x00003218 #x3E40B138) ; lis r18, 0xB138
(sys.gc::gc-write32 #x0000321C #x6252AC00) ; ori r18, r18, 0xAC00
(sys.gc::gc-write32 #x00003220 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003224 #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003228 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x0000322C #x3E40B138) ; lis r18, 0xB138
(sys.gc::gc-write32 #x00003230 #x6252D00E) ; ori r18, r18, 0xD00E
(sys.gc::gc-write32 #x00003234 #x924E003C) ; stw r18, 0x3C(r14) (ppc_done)
(sys.gc::gc-write32 #x00003238 #x48000000) ; b halt

;; === Starlet boot0 reset vector (FFFF0000h) -> internal SRAM (0D400000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400000) ; jump to Starlet SRAM code

;; === Starlet ARM926EJ-S SRAM program (0D400000h) ===
;; Waits for X1 doorbell (payload PA in HW_IPC_PPCMSG), runs HW_SHA-1 over the
;; 64-byte padded block, writes BE digest H0..H4 -> 10050080h, notifies Broadway
;; via HW_IPC_ARMMSG = 10050080h + IY1|Y1_W1S, waits for X1 ACK, writes
;; arm_done = CAFEBABEh & ppc_ack, and halts.
(starlet-sram-write32 #x0000 #xE59F713C) ; LDR R7, =HW_IPC_BASE
(starlet-sram-write32 #x0004 #xE3A02010) ; MOV R2, #0x10 (IY1)
(starlet-sram-write32 #x0008 #xE587200C) ; STR R2, [R7, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x000C #xE597200C) ; LDR R2, [R7, #0x00C] (poll X1)
(starlet-sram-write32 #x0010 #xE3120001) ; TST R2, #1
(starlet-sram-write32 #x0014 #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0018 #xE5973000) ; LDR R3, [R7, #0x000] (payload PA from Broadway)
(starlet-sram-write32 #x001C #xE3A02011) ; MOV R2, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0020 #xE587200C) ; STR R2, [R7, #0x00C] (ack X1)
(starlet-sram-write32 #x0024 #xE59F4114) ; LDR R4, =HW_SHA_BASE
(starlet-sram-write32 #x0028 #xE59F2128) ; LDR R2, =SHA_H0
(starlet-sram-write32 #x002C #xE5842008) ; STR R2, [R4, #0x8] (SHA H0)
(starlet-sram-write32 #x0030 #xE59F2124) ; LDR R2, =SHA_H1
(starlet-sram-write32 #x0034 #xE584200C) ; STR R2, [R4, #0xc] (SHA H1)
(starlet-sram-write32 #x0038 #xE59F2120) ; LDR R2, =SHA_H2
(starlet-sram-write32 #x003C #xE5842010) ; STR R2, [R4, #0x10] (SHA H2)
(starlet-sram-write32 #x0040 #xE59F211C) ; LDR R2, =SHA_H3
(starlet-sram-write32 #x0044 #xE5842014) ; STR R2, [R4, #0x14] (SHA H3)
(starlet-sram-write32 #x0048 #xE59F2118) ; LDR R2, =SHA_H4
(starlet-sram-write32 #x004C #xE5842018) ; STR R2, [R4, #0x18] (SHA H4)
(starlet-sram-write32 #x0050 #xE5843004) ; STR R3, [R4, #0x04] (HW_SHA_SRC)
(starlet-sram-write32 #x0054 #xE59F20F4) ; LDR R2, =SHA_CTRL
(starlet-sram-write32 #x0058 #xE5842000) ; STR R2, [R4, #0x00] (HW_SHA_CTRL)
(starlet-sram-write32 #x005C #xE59F50E8) ; LDR R5, =DIGEST_DST
(starlet-sram-write32 #x0060 #xE5942008) ; LDR R2, [R4, #0x8] (read H0)
(starlet-sram-write32 #x0064 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0068 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x006C #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0070 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0074 #xE5852000) ; STR R2, [R5, #0x0] (H0 BE)
(starlet-sram-write32 #x0078 #xE594200C) ; LDR R2, [R4, #0xc] (read H1)
(starlet-sram-write32 #x007C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0080 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0084 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0088 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x008C #xE5852004) ; STR R2, [R5, #0x4] (H1 BE)
(starlet-sram-write32 #x0090 #xE5942010) ; LDR R2, [R4, #0x10] (read H2)
(starlet-sram-write32 #x0094 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0098 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x009C #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x00A0 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x00A4 #xE5852008) ; STR R2, [R5, #0x8] (H2 BE)
(starlet-sram-write32 #x00A8 #xE5942014) ; LDR R2, [R4, #0x14] (read H3)
(starlet-sram-write32 #x00AC #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x00B0 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x00B4 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x00B8 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x00BC #xE585200C) ; STR R2, [R5, #0xc] (H3 BE)
(starlet-sram-write32 #x00C0 #xE5942018) ; LDR R2, [R4, #0x18] (read H4)
(starlet-sram-write32 #x00C4 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x00C8 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x00CC #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x00D0 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x00D4 #xE5852010) ; STR R2, [R5, #0x10] (H4 BE)
(starlet-sram-write32 #x00D8 #xE5875008) ; STR R5, [R7, #0x008] (HW_IPC_ARMMSG = DIGEST_DST)
(starlet-sram-write32 #x00DC #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x00E0 #xE587200C) ; STR R2, [R7, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00E4 #xE597200C) ; LDR R2, [R7, #0x00C] (poll X1 ack)
(starlet-sram-write32 #x00E8 #xE3120001) ; TST R2, #1
(starlet-sram-write32 #x00EC #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x00F0 #xE5973000) ; LDR R3, [R7, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x00F4 #xE3A02011) ; MOV R2, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00F8 #xE587200C) ; STR R2, [R7, #0x00C] (ack X1)
(starlet-sram-write32 #x00FC #xE59F6044) ; LDR R6, =MBOX_BASE
(starlet-sram-write32 #x0100 #xE59F204C) ; LDR R2, =ARM_DONE
(starlet-sram-write32 #x0104 #xE5862044) ; STR R2, [R6, #0x44] (arm_done LE)
(starlet-sram-write32 #x0108 #xE5863048) ; STR R3, [R6, #0x48] (ppc_ack LE)
(starlet-sram-write32 #x010C #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x0140 #x0D030000) ; .word 0x0D030000 ; HW_SHA_BASE
(starlet-sram-write32 #x0144 #x0D800000) ; .word 0x0D800000 ; HW_IPC_BASE
(starlet-sram-write32 #x0148 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x014C #x10050080) ; .word 0x10050080 ; DIGEST_DST
(starlet-sram-write32 #x0150 #x80000000) ; .word 0x80000000 ; SHA_CTRL (EXEC|1blk)
(starlet-sram-write32 #x0154 #xCAFEBABE) ; .word 0xCAFEBABE ; ARM_DONE
(starlet-sram-write32 #x0158 #x67452301) ; .word 0x67452301 ; SHA_H0
(starlet-sram-write32 #x015C #xEFCDAB89) ; .word 0xEFCDAB89 ; SHA_H1
(starlet-sram-write32 #x0160 #x98BADCFE) ; .word 0x98BADCFE ; SHA_H2
(starlet-sram-write32 #x0164 #x10325476) ; .word 0x10325476 ; SHA_H3
(starlet-sram-write32 #x0168 #xC3D2E1F0) ; .word 0xC3D2E1F0 ; SHA_H4

(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 3000)
                   (or (/= (sys.gc::gc-read32 #x1000403C) #xB138D00E)
                       (/= (mem-read 32 #x10004044 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "isi: cnt=~D srr0=~8,'0X srr1=~8,'0X code-w0=~8,'0X code-w1-init=~8,'0X code-w1-final=~8,'0X~%"
          (sys.gc::gc-read32 #x10004050)
          (sys.gc::gc-read32 #x10004054)
          (sys.gc::gc-read32 #x10004058)
          (sys.gc::gc-read32 #x1000405C)
          (sys.gc::gc-read32 #x10004060)
          (sys.gc::gc-read32 #x0010E284))
  (format t "dsi-prot: cnt=~D dar=~8,'0X dsisr=~8,'0X data-w1-init=~8,'0X data-w1-new=~8,'0X data-w1-final=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x00101944))
  (format t "sc: cnt=~D srr1=~8,'0X sdr1=~8,'0X sr3=~8,'0X~%"
          (sys.gc::gc-read32 #x10004064)
          (sys.gc::gc-read32 #x10004068)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018))
  (format t "sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X match=~D~%"
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004030)
          (sys.gc::gc-read32 #x10004034)
          (sys.gc::gc-read32 #x10004038))
  (format t "ipc: irq-cnt=~D armmsg=~8,'0X ppc-ack=~8,'0X arm-done=~8,'0X ppc-done=~8,'0X total-irqs=~D~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          (mem-read 32 #x10004048 :le)
          (mem-read 32 #x10004044 :le)
          (sys.gc::gc-read32 #x1000403C)
          (sys.gc::gc-read32 #x10004040))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch138: done~%"))
