;;;; starlet_lle_batch137.lisp - Wii LLE Batch 137: Coupled Live Dual-CPU Test:
;;;; Broadway PPC32 Segmented Hash-Page-Table MMU (SDR1 + MTSR + PTE Walk +
;;;; DSI 0x300 Fault Recovery via DAR/DSISR + TLBIE) coupled with Starlet
;;;; HW_AES-128-CBC Decrypt + HW_IPC Round-Trip.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway (HW_RESETS). Broadway loops waiting for Starlet IPC.
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)

;; Clear MEM2 mailbox (10004000h), AES key/IV (10005100h), and PT/CT page (10050000h).
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005100 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10050100 (ash i 2)) 0))

;; Clear 64 KiB Broadway Hashed Page Table (HTABORG = 00100000h, HTABMASK = 0).
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Seed NIST SP 800-38A F.2.2 AES-128-CBC key & IV @ MEM2 10005100h
;; (LE u32 words matching BE HW_AES FIFO push order).
(mem-write 32 #x10005100 #x2B7E1516 :le) ; key[0]
(mem-write 32 #x10005104 #x28AED2A6 :le) ; key[1]
(mem-write 32 #x10005108 #xABF71588 :le) ; key[2]
(mem-write 32 #x1000510C #x09CF4F3C :le) ; key[3]
(mem-write 32 #x10005110 #x00010203 :le) ; iv[0]
(mem-write 32 #x10005114 #x04050607 :le) ; iv[1]
(mem-write 32 #x10005118 #x08090A0B :le) ; iv[2]
(mem-write 32 #x1000511C #x0C0D0E0F :le) ; iv[3]

;; Seed ciphertext block #1 @ MEM2 10050100h (BE byte stream for HW_AES DMA).
;; Decrypts to plaintext: 6BC1BEE2 2E409F96 E93D7E11 7393172A.
(sys.gc::gc-write32 #x10050100 #x7649ABAC)
(sys.gc::gc-write32 #x10050104 #x8119B246)
(sys.gc::gc-write32 #x10050108 #xCEE98E9B)
(sys.gc::gc-write32 #x1005010C #x12E9197D)

;; Configure Broadway BATs (EA 20000000h-2FFFFFFFh intentionally unmapped by BATs).
;;   IBAT0/DBAT0: 80000000h -> MEM1 00000000h (256 MiB)
;;   DBAT1:       90000000h -> MEM2 10000000h (256 MiB)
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
;; Saves DAR/DSISR, increments dsi_cnt, installs valid PTE mapping
;; EA 20050000h (SR[2].VSID=0x123, API=0, h1=0x173, PTEG=00105CC0h)
;; -> PA 10050000h (PP=10 RW), runs tlbie + sync, returns via rfi.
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
(sys.gc::gc-write32 #x0000032C #x616B5CC0) ; ori r11, r11, 0x5CC0 (PTEG PA)
(sys.gc::gc-write32 #x00000330 #x3D408000) ; lis r10, 0x8000
(sys.gc::gc-write32 #x00000334 #x614A9180) ; ori r10, r10, 0x9180 (V=1|VSID=0x123|H=0|API=0)
(sys.gc::gc-write32 #x00000338 #x914B0000) ; stw r10, 0x00(r11) (PTE[0].W0)
(sys.gc::gc-write32 #x0000033C #x914C001C) ; stw r10, 0x1C(r12) (saved pte_w0)
(sys.gc::gc-write32 #x00000340 #x3D401005) ; lis r10, 0x1005
(sys.gc::gc-write32 #x00000344 #x614A0002) ; ori r10, r10, 0x0002 (RPN=0x10050|PP=2 RW)
(sys.gc::gc-write32 #x00000348 #x914B0004) ; stw r10, 0x04(r11) (PTE[0].W1)
(sys.gc::gc-write32 #x0000034C #x914C0020) ; stw r10, 0x20(r12) (saved pte_w1)
(sys.gc::gc-write32 #x00000350 #x7C004A64) ; tlbie r9
(sys.gc::gc-write32 #x00000354 #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00000358 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x0000035C #x4C000064) ; rfi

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

;; === Broadway main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MBOX VA)
(sys.gc::gc-write32 #x00003108 #x3DE02005) ; lis r15, 0x2005 (segmented EA 20050000h)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003114 #x3E400010) ; lis r18, 0x0010 (HTABORG=00100000h, MASK=0)
(sys.gc::gc-write32 #x00003118 #x7E5903A6) ; mtspr SDR1(25), r18
(sys.gc::gc-write32 #x0000311C #x924E0014) ; stw r18, 0x14(r14) (sdr1_val)
(sys.gc::gc-write32 #x00003120 #x3A400123) ; li r18, 0x0123 (VSID=0x123)
(sys.gc::gc-write32 #x00003124 #x7E4201A4) ; mtsr 2, r18
(sys.gc::gc-write32 #x00003128 #x924E0018) ; stw r18, 0x18(r14) (sr2_val)
(sys.gc::gc-write32 #x0000312C #x7C0004AC) ; sync
(sys.gc::gc-write32 #x00003130 #x3A404000) ; li r18, 0x4000 (PI ACR/IPC)
(sys.gc::gc-write32 #x00003134 #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x00003138 #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x0000313C #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
;; Initial doorbell to Starlet: PPCMSG = CT PA (10050100h), PPCCTRL = IY1 | X1_W1S (0x11).
(sys.gc::gc-write32 #x00003140 #x3E401005) ; lis r18, 0x1005
(sys.gc::gc-write32 #x00003144 #x62520100) ; ori r18, r18, 0x0100
(sys.gc::gc-write32 #x00003148 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000314C #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003150 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003154 #x824E0000) ; lwz r18, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003158 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x0000315C #x4182FFF8) ; beq wait_ipc
;; First load from EA 20050000h triggers DSI 0x300 -> handler installs PTE -> rfi retries.
(sys.gc::gc-write32 #x00003160 #x828F0000) ; lwz r20, 0x00(r15)
(sys.gc::gc-write32 #x00003164 #x928E0024) ; stw r20, 0x24(r14) (aes_w0)
(sys.gc::gc-write32 #x00003168 #x82AF0004) ; lwz r21, 0x04(r15)
(sys.gc::gc-write32 #x0000316C #x92AE0028) ; stw r21, 0x28(r14) (aes_w1)
(sys.gc::gc-write32 #x00003170 #x82CF0008) ; lwz r22, 0x08(r15)
(sys.gc::gc-write32 #x00003174 #x92CE002C) ; stw r22, 0x2C(r14) (aes_w2)
(sys.gc::gc-write32 #x00003178 #x82EF000C) ; lwz r23, 0x0C(r15)
(sys.gc::gc-write32 #x0000317C #x92EE0030) ; stw r23, 0x30(r14) (aes_w3)
;; Store verification marker back through EA 20050010h (sets PTE.C=1).
(sys.gc::gc-write32 #x00003180 #x3E40A513) ; lis r18, 0xA513
(sys.gc::gc-write32 #x00003184 #x6252700D) ; ori r18, r18, 0x700D
(sys.gc::gc-write32 #x00003188 #x924F0010) ; stw r18, 0x10(r15)
;; Verify all 4 decrypted AES plaintext words.
(sys.gc::gc-write32 #x0000318C #x3E606BC1) ; lis r19, 0x6BC1
(sys.gc::gc-write32 #x00003190 #x6273BEE2) ; ori r19, r19, 0xBEE2
(sys.gc::gc-write32 #x00003194 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003198 #x40820050) ; bne fail
(sys.gc::gc-write32 #x0000319C #x3E602E40) ; lis r19, 0x2E40
(sys.gc::gc-write32 #x000031A0 #x62739F96) ; ori r19, r19, 0x9F96
(sys.gc::gc-write32 #x000031A4 #x7C159800) ; cmpw r21, r19
(sys.gc::gc-write32 #x000031A8 #x40820040) ; bne fail
(sys.gc::gc-write32 #x000031AC #x3E60E93D) ; lis r19, 0xE93D
(sys.gc::gc-write32 #x000031B0 #x62737E11) ; ori r19, r19, 0x7E11
(sys.gc::gc-write32 #x000031B4 #x7C169800) ; cmpw r22, r19
(sys.gc::gc-write32 #x000031B8 #x40820030) ; bne fail
(sys.gc::gc-write32 #x000031BC #x3E607393) ; lis r19, 0x7393
(sys.gc::gc-write32 #x000031C0 #x6273172A) ; ori r19, r19, 0x172A
(sys.gc::gc-write32 #x000031C4 #x7C179800) ; cmpw r23, r19
(sys.gc::gc-write32 #x000031C8 #x40820020) ; bne fail
(sys.gc::gc-write32 #x000031CC #x3A400001) ; li r18, 1
(sys.gc::gc-write32 #x000031D0 #x924E0034) ; stw r18, 0x34(r14) (aes_match)
;; ACK Starlet over HW_IPC_PPCMSG + HW_IPC_PPCCTRL.
(sys.gc::gc-write32 #x000031D4 #x3E40B137) ; lis r18, 0xB137
(sys.gc::gc-write32 #x000031D8 #x6252AC00) ; ori r18, r18, 0xAC00
(sys.gc::gc-write32 #x000031DC #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x000031E0 #x3A400011) ; li r18, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x000031E4 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
;; Mark ppc_done = 0xB137D00E and halt.
(sys.gc::gc-write32 #x000031E8 #x3E40B137) ; lis r18, 0xB137
(sys.gc::gc-write32 #x000031EC #x6252D00E) ; ori r18, r18, 0xD00E
(sys.gc::gc-write32 #x000031F0 #x924E003C) ; stw r18, 0x3C(r14) (ppc_done)
(sys.gc::gc-write32 #x000031F4 #x48000000) ; b halt

;; === Starlet boot0 reset vector (FFFF0000h) -> internal SRAM (0D400000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400000) ; jump to Starlet SRAM code

;; === Starlet ARM926EJ-S SRAM program (0D400000h) ===
;; Waits for initial X1 doorbell (CT PA in HW_IPC_PPCMSG), decrypts 16-byte
;; ciphertext -> 10050000h with HW_AES-128-CBC, notifies Broadway via
;; HW_IPC_ARMMSG = 10050000h + IY1|Y1_W1S, waits for X1 ACK from Broadway,
;; writes arm_done = CAFEBABEh & ppc_ack, and halts.
(starlet-sram-write32 #x0000 #xE59F7108) ; LDR R7, =HW_IPC_BASE
(starlet-sram-write32 #x0004 #xE3A02010) ; MOV R2, #0x10 (IY1)
(starlet-sram-write32 #x0008 #xE587200C) ; STR R2, [R7, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x000C #xE597200C) ; LDR R2, [R7, #0x00C] (poll X1)
(starlet-sram-write32 #x0010 #xE3120001) ; TST R2, #1
(starlet-sram-write32 #x0014 #x0AFFFFFC) ; BEQ poll_x1_start
(starlet-sram-write32 #x0018 #xE5973000) ; LDR R3, [R7, #0x000] (CT PA from Broadway)
(starlet-sram-write32 #x001C #xE3A02011) ; MOV R2, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0020 #xE587200C) ; STR R2, [R7, #0x00C] (ack X1)
(starlet-sram-write32 #x0024 #xE59F40D4) ; LDR R4, =HW_AES_BASE
(starlet-sram-write32 #x0028 #xE59F50D4) ; LDR R5, =KEY_IV_BASE
(starlet-sram-write32 #x002C #xE5952000) ; LDR R2, [R5, #0]
(starlet-sram-write32 #x0030 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0034 #xE5952004) ; LDR R2, [R5, #4]
(starlet-sram-write32 #x0038 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x003C #xE5952008) ; LDR R2, [R5, #8]
(starlet-sram-write32 #x0040 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0044 #xE595200C) ; LDR R2, [R5, #12]
(starlet-sram-write32 #x0048 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x004C #xE5952010) ; LDR R2, [R5, #16]
(starlet-sram-write32 #x0050 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0054 #xE5952014) ; LDR R2, [R5, #20]
(starlet-sram-write32 #x0058 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x005C #xE5952018) ; LDR R2, [R5, #24]
(starlet-sram-write32 #x0060 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0064 #xE595201C) ; LDR R2, [R5, #28]
(starlet-sram-write32 #x0068 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x006C #xE5843004) ; STR R3, [R4, #0x04] (HW_AES_SRC)
(starlet-sram-write32 #x0070 #xE59F2090) ; LDR R2, =PT_DST
(starlet-sram-write32 #x0074 #xE5842008) ; STR R2, [R4, #0x08] (HW_AES_DST)
(starlet-sram-write32 #x0078 #xE59F208C) ; LDR R2, =AES_DEC_CTL (EXEC|AES|DEC|1blk)
(starlet-sram-write32 #x007C #xE5842000) ; STR R2, [R4, #0x00] (HW_AES_CTRL)
(starlet-sram-write32 #x0080 #xE59F2090) ; LDR R2, =ARM_MSG
(starlet-sram-write32 #x0084 #xE5872008) ; STR R2, [R7, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x0088 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x008C #xE587200C) ; STR R2, [R7, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0090 #xE597200C) ; LDR R2, [R7, #0x00C] (poll X1 ack)
(starlet-sram-write32 #x0094 #xE3120001) ; TST R2, #1
(starlet-sram-write32 #x0098 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x009C #xE5973000) ; LDR R3, [R7, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x00A0 #xE3A02011) ; MOV R2, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00A4 #xE587200C) ; STR R2, [R7, #0x00C] (ack X1)
(starlet-sram-write32 #x00A8 #xE59F5064) ; LDR R5, =MBOX_BASE
(starlet-sram-write32 #x00AC #xE59F2068) ; LDR R2, =ARM_DONE
(starlet-sram-write32 #x00B0 #xE5852044) ; STR R2, [R5, #0x44] (arm_done LE)
(starlet-sram-write32 #x00B4 #xE5853048) ; STR R3, [R5, #0x48] (ppc_ack LE)
(starlet-sram-write32 #x00B8 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x0100 #x0D020000) ; .word 0x0D020000 ; HW_AES_BASE
(starlet-sram-write32 #x0104 #x10005100) ; .word 0x10005100 ; KEY_IV_BASE
(starlet-sram-write32 #x0108 #x10050000) ; .word 0x10050000 ; PT_DST
(starlet-sram-write32 #x010C #x98000000) ; .word 0x98000000 ; AES_DEC_CTL
(starlet-sram-write32 #x0110 #x0D800000) ; .word 0x0D800000 ; HW_IPC_BASE
(starlet-sram-write32 #x0114 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x0118 #x10050000) ; .word 0x10050000 ; ARM_MSG
(starlet-sram-write32 #x011C #xCAFEBABE) ; .word 0xCAFEBABE ; ARM_DONE

(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 2000)
                   (or (/= (sys.gc::gc-read32 #x1000403C) #xB137D00E)
                       (/= (mem-read 32 #x10004044 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "dsi: cnt=~D dar=~8,'0X dsisr=~8,'0X sdr1=~8,'0X sr2=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018))
  (format t "pte: w0=~8,'0X w1-init=~8,'0X w1-final=~8,'0X~%"
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x00105CC4))
  (format t "aes-via-pte: w0=~8,'0X w1=~8,'0X w2=~8,'0X w3=~8,'0X match=~D echo=~8,'0X~%"
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004030)
          (sys.gc::gc-read32 #x10004034)
          (sys.gc::gc-read32 #x10050010))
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
  (format t "lle-batch137: done~%"))
