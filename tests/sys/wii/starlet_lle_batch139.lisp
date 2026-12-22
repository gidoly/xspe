;;;; starlet_lle_batch139.lisp - Wii LLE Batch 139: Coupled Live Dual-CPU Test:
;;;; Broadway PPC32 SR.N=1 No-Execute ISI 0x400 recovery (SRR1=0x10008030) +
;;;; User-Mode (MSR.PR=1) Privileged Instruction Program 0x700 trap (mfmsr,
;;;; SRR1=0x00044030) + SC return, coupled with Starlet HW_NAND Page Read DMA
;;;; into MEM2 and HW_IPC round-trip verified through Broadway hashed page table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway (HW_RESETS). Broadway loops waiting for Starlet IPC.
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)

;; Clear MEM2 mailbox (10004000h) and NAND DMA destination page (10050000h).
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 512)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Clear 64 KiB Broadway Hashed Page Table (HTABORG = 00100000h, HTABMASK = 0).
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Seed Hollywood NAND page 5 with a deterministic 2048-byte pattern.
(dotimes (i 2048)
  (starlet-nand-poke8 5 i (logand (+ (* i 7) 3) #xFF)))
(let ((hdr #(#xB1 #x39 #x00 #x01
             #xB1 #x39 #x00 #x02
             #xB1 #x39 #x00 #x03
             #xB1 #x39 #x00 #x04)))
  (dotimes (i 16)
    (starlet-nand-poke8 5 i (aref hdr i))))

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

;; === Broadway real-mode exception vector 0x400: ISI handler ===
;; Saves SRR0/SRR1, increments isi_cnt, clears SR[3].N via mtsr + isync, returns via rfi.
(sys.gc::gc-write32 #x00000400 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000404 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000408 #x618C4000) ; ori r12, r12, 0x4000 (MBOX PA)
(sys.gc::gc-write32 #x0000040C #x812C0008) ; lwz r9, 0x08(r12) (isi_cnt)
(sys.gc::gc-write32 #x00000410 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000414 #x912C0008) ; stw r9, 0x08(r12)
(sys.gc::gc-write32 #x00000418 #x7D3A02A6) ; mfspr r9, SRR0 (26)
(sys.gc::gc-write32 #x0000041C #x912C000C) ; stw r9, 0x0C(r12) (isi_srr0)
(sys.gc::gc-write32 #x00000420 #x7D5B02A6) ; mfspr r10, SRR1 (27)
(sys.gc::gc-write32 #x00000424 #x914C0010) ; stw r10, 0x10(r12) (isi_srr1)
(sys.gc::gc-write32 #x00000428 #x39400035) ; li r10, 0x0035 (VSID=0x35, N=0)
(sys.gc::gc-write32 #x0000042C #x7D4301A4) ; mtsr 3, r10
(sys.gc::gc-write32 #x00000430 #x914C0018) ; stw r10, 0x18(r12) (sr3_new)
(sys.gc::gc-write32 #x00000434 #x4C00012C) ; isync
(sys.gc::gc-write32 #x00000438 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x0000043C #x4C000064) ; rfi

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

;; === Broadway real-mode exception vector 0x700: Program handler ===
;; Records SRR0/SRR1, increments prog_cnt, advances SRR0 by 4, returns via rfi.
(sys.gc::gc-write32 #x00000700 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000704 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000708 #x618C4000) ; ori r12, r12, 0x4000 (MBOX PA)
(sys.gc::gc-write32 #x0000070C #x812C001C) ; lwz r9, 0x1C(r12) (prog_cnt)
(sys.gc::gc-write32 #x00000710 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000714 #x912C001C) ; stw r9, 0x1C(r12)
(sys.gc::gc-write32 #x00000718 #x7D3A02A6) ; mfspr r9, SRR0 (26)
(sys.gc::gc-write32 #x0000071C #x912C0020) ; stw r9, 0x20(r12) (prog_srr0)
(sys.gc::gc-write32 #x00000720 #x7D5B02A6) ; mfspr r10, SRR1 (27)
(sys.gc::gc-write32 #x00000724 #x914C0024) ; stw r10, 0x24(r12) (prog_srr1)
(sys.gc::gc-write32 #x00000728 #x39290004) ; addi r9, r9, 4
(sys.gc::gc-write32 #x0000072C #x7D3A03A6) ; mtspr SRR0(26), r9
(sys.gc::gc-write32 #x00000730 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000734 #x4C000064) ; rfi

;; === Broadway real-mode exception vector 0xC00: SC handler ===
;; Returns user mode (MSR.PR=1) back to supervisor mode (MSR=0x8030).
(sys.gc::gc-write32 #x00000C00 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000C04 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x00000C08 #x618C4000) ; ori r12, r12, 0x4000 (MBOX PA)
(sys.gc::gc-write32 #x00000C0C #x812C0028) ; lwz r9, 0x28(r12) (sc_cnt)
(sys.gc::gc-write32 #x00000C10 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000C14 #x912C0028) ; stw r9, 0x28(r12)
(sys.gc::gc-write32 #x00000C18 #x7D5B02A6) ; mfspr r10, SRR1 (27)
(sys.gc::gc-write32 #x00000C1C #x914C002C) ; stw r10, 0x2C(r12) (sc_srr1)
(sys.gc::gc-write32 #x00000C20 #x600A8030) ; ori r10, r0, 0x8030 (EE|IR|DR, PR=0)
(sys.gc::gc-write32 #x00000C24 #x7D5B03A6) ; mtspr SRR1(27), r10
(sys.gc::gc-write32 #x00000C28 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000C2C #x4C000064) ; rfi

;; === Broadway MEM2 routine (PA 10040000h / EA 30040000h via Secondary PTEG H=1) ===
(sys.gc::gc-write32 #x10040000 #x3A404030) ; li r18, 0x4030 (PR|IR|DR)
(sys.gc::gc-write32 #x10040004 #x7E400124) ; mtmsr r18
(sys.gc::gc-write32 #x10040008 #x4C00012C) ; isync
(sys.gc::gc-write32 #x1004000C #x7E6000A6) ; mfmsr r19 (privileged -> Program 0x700)
(sys.gc::gc-write32 #x10040010 #x44000002) ; sc (return to supervisor)
(sys.gc::gc-write32 #x10040014 #x4E800020) ; blr (return to main)

;; === Broadway main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MBOX VA)
(sys.gc::gc-write32 #x00003108 #x3DE03005) ; lis r15, 0x3005 (NAND data EA 30050000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3E400010) ; lis r18, 0x0010 (HTABORG=00100000h, MASK=0)
(sys.gc::gc-write32 #x00003118 #x7E5903A6) ; mtspr SDR1(25), r18
(sys.gc::gc-write32 #x0000311C #x924E005C) ; stw r18, 0x5C(r14) (sdr1_val)
(sys.gc::gc-write32 #x00003120 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x00003124 #x62520035) ; ori r18, r18, 0x0035 (N=1 | VSID=0x35)
(sys.gc::gc-write32 #x00003128 #x7E4301A4) ; mtsr 3, r18
(sys.gc::gc-write32 #x0000312C #x924E0014) ; stw r18, 0x14(r14) (sr3_init)
(sys.gc::gc-write32 #x00003130 #x7C0004AC) ; sync
;; Code PTE: EA 30040000h -> PA 10040000h (Secondary PTEG2 = 0010E280h, H=1)
(sys.gc::gc-write32 #x00003134 #x3D608010) ; lis r11, 0x8010
(sys.gc::gc-write32 #x00003138 #x616BE280) ; ori r11, r11, 0xE280
(sys.gc::gc-write32 #x0000313C #x3E408000) ; lis r18, 0x8000
(sys.gc::gc-write32 #x00003140 #x62521AC0) ; ori r18, r18, 0x1AC0 (V=1|VSID=0x35|H=1|API=0)
(sys.gc::gc-write32 #x00003144 #x924B0000) ; stw r18, 0x00(r11)
(sys.gc::gc-write32 #x00003148 #x3E401004) ; lis r18, 0x1004
(sys.gc::gc-write32 #x0000314C #x62520002) ; ori r18, r18, 0x0002 (RPN=0x10040|PP=10 RW)
(sys.gc::gc-write32 #x00003150 #x924B0004) ; stw r18, 0x04(r11)
;; Data PTE: EA 30050000h -> PA 10050000h (Primary PTEG1 = 00101940h, H=0)
(sys.gc::gc-write32 #x00003154 #x3D608010) ; lis r11, 0x8010
(sys.gc::gc-write32 #x00003158 #x616B1940) ; ori r11, r11, 0x1940
(sys.gc::gc-write32 #x0000315C #x3E408000) ; lis r18, 0x8000
(sys.gc::gc-write32 #x00003160 #x62521A80) ; ori r18, r18, 0x1A80 (V=1|VSID=0x35|H=0|API=0)
(sys.gc::gc-write32 #x00003164 #x924B0000) ; stw r18, 0x00(r11)
(sys.gc::gc-write32 #x00003168 #x3E401005) ; lis r18, 0x1005
(sys.gc::gc-write32 #x0000316C #x62520002) ; ori r18, r18, 0x0002 (RPN=0x10050|PP=10 RW)
(sys.gc::gc-write32 #x00003170 #x924B0004) ; stw r18, 0x04(r11)
(sys.gc::gc-write32 #x00003174 #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00003178 #x3E403004) ; lis r18, 0x3004
(sys.gc::gc-write32 #x0000317C #x7E4803A6) ; mtlr r18
(sys.gc::gc-write32 #x00003180 #x4E800021) ; blrl (call EA 30040000h -> ISI -> Prog -> SC -> blr)
(sys.gc::gc-write32 #x00003184 #x3A404000) ; li r18, 0x4000 (PI ACR/IPC)
(sys.gc::gc-write32 #x00003188 #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000318C #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003190 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003194 #x3A400005) ; li r18, 5 (NAND page 5 request)
(sys.gc::gc-write32 #x00003198 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000319C #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x000031A0 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000031A4 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000031A8 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x000031AC #x4182FFF8) ; beq wait_ipc
(sys.gc::gc-write32 #x000031B0 #x828F0000) ; lwz r20, 0x00(r15) (EA 30050000h)
(sys.gc::gc-write32 #x000031B4 #x928E0034) ; stw r20, 0x34(r14) (nand_w0)
(sys.gc::gc-write32 #x000031B8 #x82AF0004) ; lwz r21, 0x04(r15)
(sys.gc::gc-write32 #x000031BC #x92AE0038) ; stw r21, 0x38(r14) (nand_w1)
(sys.gc::gc-write32 #x000031C0 #x82CF0008) ; lwz r22, 0x08(r15)
(sys.gc::gc-write32 #x000031C4 #x92CE0054) ; stw r22, 0x54(r14) (nand_w2)
(sys.gc::gc-write32 #x000031C8 #x82EF000C) ; lwz r23, 0x0C(r15)
(sys.gc::gc-write32 #x000031CC #x92EE0058) ; stw r23, 0x58(r14) (nand_w3)
(sys.gc::gc-write32 #x000031D0 #x3E60B139) ; lis r19, 0xB139
(sys.gc::gc-write32 #x000031D4 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x000031D8 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x000031DC #x4082003C) ; bne send_ack (skip nand_match)
(sys.gc::gc-write32 #x000031E0 #x3E60B139) ; lis r19, 0xB139
(sys.gc::gc-write32 #x000031E4 #x62730002) ; ori r19, r19, 0x0002
(sys.gc::gc-write32 #x000031E8 #x7C159800) ; cmpw r21, r19
(sys.gc::gc-write32 #x000031EC #x4082002C) ; bne send_ack
(sys.gc::gc-write32 #x000031F0 #x3E60B139) ; lis r19, 0xB139
(sys.gc::gc-write32 #x000031F4 #x62730003) ; ori r19, r19, 0x0003
(sys.gc::gc-write32 #x000031F8 #x7C169800) ; cmpw r22, r19
(sys.gc::gc-write32 #x000031FC #x4082001C) ; bne send_ack
(sys.gc::gc-write32 #x00003200 #x3E60B139) ; lis r19, 0xB139
(sys.gc::gc-write32 #x00003204 #x62730004) ; ori r19, r19, 0x0004
(sys.gc::gc-write32 #x00003208 #x7C179800) ; cmpw r23, r19
(sys.gc::gc-write32 #x0000320C #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x00003210 #x3A400001) ; li r18, 1
(sys.gc::gc-write32 #x00003214 #x924E0030) ; stw r18, 0x30(r14) (nand_match = 1)
(sys.gc::gc-write32 #x00003218 #x3E40B139) ; lis r18, 0xB139
(sys.gc::gc-write32 #x0000321C #x6252AC00) ; ori r18, r18, 0xAC00
(sys.gc::gc-write32 #x00003220 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003224 #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003228 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x0000322C #x3E40B139) ; lis r18, 0xB139
(sys.gc::gc-write32 #x00003230 #x6252D00E) ; ori r18, r18, 0xD00E
(sys.gc::gc-write32 #x00003234 #x924E003C) ; stw r18, 0x3C(r14) (ppc_done)
(sys.gc::gc-write32 #x00003238 #x48000000) ; b halt

;; === Starlet boot0 reset vector (FFFF0000h) -> internal SRAM (0D400000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400000) ; jump to Starlet SRAM code

;; === Starlet ARM926EJ-S SRAM program (0D400000h) ===
;; Waits for X1 doorbell (NAND page index in HW_IPC_PPCMSG), reads page via
;; HW_NAND DMA into MEM2 10050000h, notifies Broadway via HW_IPC_ARMMSG = 10050000h
;; + IY1|Y1_W1S, waits for X1 ACK, writes arm_done/ppc_ack/nand_ctrl_post/page, halts.
(starlet-sram-write32 #x0000 #xE59F7078) ; LDR R7, =HW_IPC_BASE
(starlet-sram-write32 #x0004 #xE3A02010) ; MOV R2, #0x10 (IY1)
(starlet-sram-write32 #x0008 #xE587200C) ; STR R2, [R7, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x000C #xE597200C) ; LDR R2, [R7, #0x00C] (poll X1)
(starlet-sram-write32 #x0010 #xE3120001) ; TST R2, #1
(starlet-sram-write32 #x0014 #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0018 #xE5973000) ; LDR R3, [R7, #0x000] (NAND page index)
(starlet-sram-write32 #x001C #xE3A02011) ; MOV R2, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0020 #xE587200C) ; STR R2, [R7, #0x00C] (ack X1)
(starlet-sram-write32 #x0024 #xE59F4058) ; LDR R4, =HW_NAND_BASE
(starlet-sram-write32 #x0028 #xE59F5060) ; LDR R5, =NAND_DST (10050000h)
(starlet-sram-write32 #x002C #xE584300C) ; STR R3, [R4, #0x00C] (HW_NAND_ADDR1)
(starlet-sram-write32 #x0030 #xE5845010) ; STR R5, [R4, #0x010] (HW_NAND_DATABUF)
(starlet-sram-write32 #x0034 #xE59F2058) ; LDR R2, =NAND_CTRL (90300800h)
(starlet-sram-write32 #x0038 #xE5842000) ; STR R2, [R4, #0x000] (HW_NAND_CTRL)
(starlet-sram-write32 #x003C #xE5948000) ; LDR R8, [R4, #0x000] (post-exec ctrl)
(starlet-sram-write32 #x0040 #xE5875008) ; STR R5, [R7, #0x008] (HW_IPC_ARMMSG = NAND_DST)
(starlet-sram-write32 #x0044 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0048 #xE587200C) ; STR R2, [R7, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x004C #xE597200C) ; LDR R2, [R7, #0x00C] (poll X1 ack)
(starlet-sram-write32 #x0050 #xE3120001) ; TST R2, #1
(starlet-sram-write32 #x0054 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x0058 #xE5979000) ; LDR R9, [R7, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x005C #xE3A02011) ; MOV R2, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0060 #xE587200C) ; STR R2, [R7, #0x00C] (ack X1)
(starlet-sram-write32 #x0064 #xE59F601C) ; LDR R6, =MBOX_BASE
(starlet-sram-write32 #x0068 #xE59F2028) ; LDR R2, =ARM_DONE
(starlet-sram-write32 #x006C #xE5862044) ; STR R2, [R6, #0x044] (arm_done LE)
(starlet-sram-write32 #x0070 #xE5869048) ; STR R9, [R6, #0x048] (ppc_ack LE)
(starlet-sram-write32 #x0074 #xE586804C) ; STR R8, [R6, #0x04C] (nand_ctrl_post LE)
(starlet-sram-write32 #x0078 #xE5863050) ; STR R3, [R6, #0x050] (nand_page_req LE)
(starlet-sram-write32 #x007C #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x0080 #x0D800000) ; .word 0x0D800000 ; HW_IPC_BASE
(starlet-sram-write32 #x0084 #x0D010000) ; .word 0x0D010000 ; HW_NAND_BASE
(starlet-sram-write32 #x0088 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x008C #x00000000) ; .word 0x00000000 ; pad
(starlet-sram-write32 #x0090 #x10050000) ; .word 0x10050000 ; NAND_DST
(starlet-sram-write32 #x0094 #x90300800) ; .word 0x90300800 ; NAND_CTRL (EXEC|RD|0x30|2048)
(starlet-sram-write32 #x0098 #xCAFEBABE) ; .word 0xCAFEBABE ; ARM_DONE

(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 3000)
                   (or (/= (sys.gc::gc-read32 #x1000403C) #xB139D00E)
                       (/= (mem-read 32 #x10004044 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "isi-noexec: cnt=~D srr0=~8,'0X srr1=~8,'0X sr3-init=~8,'0X sr3-new=~8,'0X code-w1-final=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x0010E284))
  (format t "prog-priv: cnt=~D srr0=~8,'0X srr1=~8,'0X sc-cnt=~D sc-srr1=~8,'0X sdr1=~8,'0X~%"
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x1000405C))
  (format t "nand: page=~D ctrl-post=~8,'0X w0=~8,'0X w1=~8,'0X w2=~8,'0X w3=~8,'0X match=~D data-w1-final=~8,'0X~%"
          (mem-read 32 #x10004050 :le)
          (mem-read 32 #x1000404C :le)
          (sys.gc::gc-read32 #x10004034)
          (sys.gc::gc-read32 #x10004038)
          (sys.gc::gc-read32 #x10004054)
          (sys.gc::gc-read32 #x10004058)
          (sys.gc::gc-read32 #x10004030)
          (sys.gc::gc-read32 #x00101944))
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
  (format t "lle-batch139: done~%"))
