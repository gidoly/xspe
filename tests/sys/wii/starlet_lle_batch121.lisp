;;;; starlet_lle_batch121.lisp - Wii LLE Batch 121: Coupled Live Broadway PPC32 +
;;;; Starlet ARM926EJ-S Dual-CPU LLE IPC + MEM2 + Hardware AES-128-CBC / SHA-1 Integration.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway and clear MEM2 mailbox (10004000h) and request/staging buffers (10005000h).
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005100 (ash i 2)) 0))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables +int-acr+.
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

;; Configure Broadway BATs and start with MSR.EE|IR|DR = 0x8030 at VA 0x80003100.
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

;; === Broadway real-mode exception vector 0x500: Hollywood IPC IRQ handler ===
;; Reads HW_IPC_ARMMSG, saves to MEM2 10004004h, acks HW_IPC_PPCCTRL (IY1|Y1_W1C|Y2_W1C),
;; W1Cs HW_PPCIRQFLAG.IPC, increments ipc_irq_cnt at MEM2 10004000h, and returns via rfi.
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000 (MEM2 mailbox PA 10004000h)
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00000518 #x4182002C) ; beq done_irq
(sys.gc::gc-write32 #x0000051C #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x00000520 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000524 #x912C0004) ; stw r9, 0x0004(r12) (save last_armmsg)
(sys.gc::gc-write32 #x00000528 #x39200016) ; li r9, 0x0016 (IY1|Y1_W1C|Y2_W1C)
(sys.gc::gc-write32 #x0000052C #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000530 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00000534 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x00000538 #x812C0000) ; lwz r9, 0x0000(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000540 #x912C0000) ; stw r9, 0x0000(r12)
(sys.gc::gc-write32 #x00000544 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000548 #x4C000064) ; rfi

;; === Broadway PPC32 main routine at VA 0x80003100 (PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MEM2 mailbox VA 90004000h)
(sys.gc::gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(sys.gc::gc-write32 #x0000310C #x61EF5000) ; ori r15, r15, 0x5000 (MEM2 req VA 90005000h)
(sys.gc::gc-write32 #x00003110 #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA via DBAT3)
(sys.gc::gc-write32 #x00003114 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA via DBAT2)
(sys.gc::gc-write32 #x00003118 #x3E405749) ; lis r18, 0x5749
(sys.gc::gc-write32 #x0000311C #x62524944) ; ori r18, r18, 0x4944
(sys.gc::gc-write32 #x00003120 #x924F0000) ; stw r18, 0x00(r15) (pt[0] = 57494944h)
(sys.gc::gc-write32 #x00003124 #x3E404953) ; lis r18, 0x4953
(sys.gc::gc-write32 #x00003128 #x62524330) ; ori r18, r18, 0x4330
(sys.gc::gc-write32 #x0000312C #x924F0004) ; stw r18, 0x04(r15) (pt[1] = 49534330h)
(sys.gc::gc-write32 #x00003130 #x3E401122) ; lis r18, 0x1122
(sys.gc::gc-write32 #x00003134 #x62523344) ; ori r18, r18, 0x3344
(sys.gc::gc-write32 #x00003138 #x924F0008) ; stw r18, 0x08(r15) (pt[2] = 11223344h)
(sys.gc::gc-write32 #x0000313C #x3E40CAFE) ; lis r18, 0xCAFE
(sys.gc::gc-write32 #x00003140 #x6252BABE) ; ori r18, r18, 0xBABE
(sys.gc::gc-write32 #x00003144 #x924F000C) ; stw r18, 0x0C(r15) (pt[3] = CAFEBABEh)
(sys.gc::gc-write32 #x00003148 #x3A404000) ; li r18, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x0000314C #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x00003150 #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003154 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003158 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x0000315C #x62525000) ; ori r18, r18, 0x5000 (10005000h)
(sys.gc::gc-write32 #x00003160 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003164 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003168 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x0000316C #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003170 #x2C120000) ; cmpwi r18, 0
(sys.gc::gc-write32 #x00003174 #x4182FFF8) ; beq wait_ipc_irq
(sys.gc::gc-write32 #x00003178 #x826E0004) ; lwz r19, 0x0004(r14) (last_armmsg PA)
(sys.gc::gc-write32 #x0000317C #x3E808000) ; lis r20, 0x8000 (cached VA offset)
(sys.gc::gc-write32 #x00003180 #x7E73A214) ; add r19, r19, r20 (reply VA 90005040h)
(sys.gc::gc-write32 #x00003184 #x82530000) ; lwz r18, 0x00(r19) (ct[0])
(sys.gc::gc-write32 #x00003188 #x924E0008) ; stw r18, 0x08(r14)
(sys.gc::gc-write32 #x0000318C #x82530004) ; lwz r18, 0x04(r19) (ct[1])
(sys.gc::gc-write32 #x00003190 #x924E000C) ; stw r18, 0x0C(r14)
(sys.gc::gc-write32 #x00003194 #x82530008) ; lwz r18, 0x08(r19) (ct[2])
(sys.gc::gc-write32 #x00003198 #x924E0010) ; stw r18, 0x10(r14)
(sys.gc::gc-write32 #x0000319C #x8253000C) ; lwz r18, 0x0C(r19) (ct[3])
(sys.gc::gc-write32 #x000031A0 #x924E0014) ; stw r18, 0x14(r14)
(sys.gc::gc-write32 #x000031A4 #x82530010) ; lwz r18, 0x10(r19) (sha h[0])
(sys.gc::gc-write32 #x000031A8 #x924E0018) ; stw r18, 0x18(r14)
(sys.gc::gc-write32 #x000031AC #x82530014) ; lwz r18, 0x14(r19) (sha h[1])
(sys.gc::gc-write32 #x000031B0 #x924E001C) ; stw r18, 0x1C(r14)
(sys.gc::gc-write32 #x000031B4 #x82530018) ; lwz r18, 0x18(r19) (sha h[2])
(sys.gc::gc-write32 #x000031B8 #x924E0020) ; stw r18, 0x20(r14)
(sys.gc::gc-write32 #x000031BC #x8253001C) ; lwz r18, 0x1C(r19) (sha h[3])
(sys.gc::gc-write32 #x000031C0 #x924E0024) ; stw r18, 0x24(r14)
(sys.gc::gc-write32 #x000031C4 #x82530020) ; lwz r18, 0x20(r19) (sha h[4])
(sys.gc::gc-write32 #x000031C8 #x924E0028) ; stw r18, 0x28(r14)
(sys.gc::gc-write32 #x000031CC #x3E40B121) ; lis r18, 0xB121
(sys.gc::gc-write32 #x000031D0 #x6252D00E) ; ori r18, r18, 0xD00E
(sys.gc::gc-write32 #x000031D4 #x924E002C) ; stw r18, 0x002C(r14) (done 0xB121D00E)
(sys.gc::gc-write32 #x000031D8 #x48000000) ; b . (done)

;; === Starlet boot0 reset vector (FFFF0000h) -> internal SRAM (0D400000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400000) ; jump to Starlet SRAM code

;; === Starlet ARM926EJ-S program in internal SRAM (0D400000h) ===
;; Polls HW_IPC_ARMCTRL.X1, reads HW_IPC_PPCMSG (10005000h), acks X1, runs live
;; HW_AES-128-CBC encrypt (0D020000h) + HW_SHA-1 (0D030000h) on MEM2 buffer,
;; writes BE digest & 0xCAFEBABE done marker, rings Broadway via HW_IPC_ARMMSG
;; + HW_IPC_ARMCTRL (IY1|Y1_W1S), and halts cleanly.
(starlet-sram-write32 #x0000 #xE59F01A0) ; LDR R0, =0x0D800000
(starlet-sram-write32 #x0004 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x0008 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x000C #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x0010 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0014 #x0AFFFFFC) ; BEQ poll_x1
(starlet-sram-write32 #x0018 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x001C #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0020 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0024 #xE59F4180) ; LDR R4, =0x0D020000
(starlet-sram-write32 #x0028 #xE59F5180) ; LDR R5, =0x10005100
(starlet-sram-write32 #x002C #xE5952000) ; LDR R2, [R5, #0] (key[0])
(starlet-sram-write32 #x0030 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0034 #xE5952004) ; LDR R2, [R5, #4] (key[1])
(starlet-sram-write32 #x0038 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x003C #xE5952008) ; LDR R2, [R5, #8] (key[2])
(starlet-sram-write32 #x0040 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x0044 #xE595200C) ; LDR R2, [R5, #12] (key[3])
(starlet-sram-write32 #x0048 #xE584200C) ; STR R2, [R4, #0x0C] (HW_AES_KEY)
(starlet-sram-write32 #x004C #xE5952010) ; LDR R2, [R5, #16] (iv[0])
(starlet-sram-write32 #x0050 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0054 #xE5952014) ; LDR R2, [R5, #20] (iv[1])
(starlet-sram-write32 #x0058 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x005C #xE5952018) ; LDR R2, [R5, #24] (iv[2])
(starlet-sram-write32 #x0060 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x0064 #xE595201C) ; LDR R2, [R5, #28] (iv[3])
(starlet-sram-write32 #x0068 #xE5842010) ; STR R2, [R4, #0x10] (HW_AES_IV)
(starlet-sram-write32 #x006C #xE2836040) ; ADD R6, R3, #0x40 (CT dst = 0x10005040)
(starlet-sram-write32 #x0070 #xE5843004) ; STR R3, [R4, #0x04] (HW_AES_SRC)
(starlet-sram-write32 #x0074 #xE5846008) ; STR R6, [R4, #0x08] (HW_AES_DST)
(starlet-sram-write32 #x0078 #xE59F2134) ; LDR R2, =0x90000000 (EXEC|AES|ENC|1blk)
(starlet-sram-write32 #x007C #xE5842000) ; STR R2, [R4, #0x00] (HW_AES_CTRL)
(starlet-sram-write32 #x0080 #xE2837080) ; ADD R7, R3, #0x80 (SHA blk = 0x10005080)
(starlet-sram-write32 #x0084 #xE5962000) ; LDR R2, [R6, #0] (ct[0])
(starlet-sram-write32 #x0088 #xE5872000) ; STR R2, [R7, #0]
(starlet-sram-write32 #x008C #xE5962004) ; LDR R2, [R6, #4] (ct[1])
(starlet-sram-write32 #x0090 #xE5872004) ; STR R2, [R7, #4]
(starlet-sram-write32 #x0094 #xE5962008) ; LDR R2, [R6, #8] (ct[2])
(starlet-sram-write32 #x0098 #xE5872008) ; STR R2, [R7, #8]
(starlet-sram-write32 #x009C #xE596200C) ; LDR R2, [R6, #12] (ct[3])
(starlet-sram-write32 #x00A0 #xE587200C) ; STR R2, [R7, #12]
(starlet-sram-write32 #x00A4 #xE3A02080) ; MOV R2, #0x80 (SHA pad byte)
(starlet-sram-write32 #x00A8 #xE5872010) ; STR R2, [R7, #0x10]
(starlet-sram-write32 #x00AC #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x00B0 #xE5872014) ; STR R2, [R7, #0x14]
(starlet-sram-write32 #x00B4 #xE5872018) ; STR R2, [R7, #0x18]
(starlet-sram-write32 #x00B8 #xE587201C) ; STR R2, [R7, #0x1c]
(starlet-sram-write32 #x00BC #xE5872020) ; STR R2, [R7, #0x20]
(starlet-sram-write32 #x00C0 #xE5872024) ; STR R2, [R7, #0x24]
(starlet-sram-write32 #x00C4 #xE5872028) ; STR R2, [R7, #0x28]
(starlet-sram-write32 #x00C8 #xE587202C) ; STR R2, [R7, #0x2c]
(starlet-sram-write32 #x00CC #xE5872030) ; STR R2, [R7, #0x30]
(starlet-sram-write32 #x00D0 #xE5872034) ; STR R2, [R7, #0x34]
(starlet-sram-write32 #x00D4 #xE5872038) ; STR R2, [R7, #0x38]
(starlet-sram-write32 #x00D8 #xE59F20D8) ; LDR R2, =0x80000000 (BE 128 bits)
(starlet-sram-write32 #x00DC #xE587203C) ; STR R2, [R7, #0x3C]
(starlet-sram-write32 #x00E0 #xE59F40D4) ; LDR R4, =0x0D030000
(starlet-sram-write32 #x00E4 #xE59F20D4) ; LDR R2, =SHA_H0
(starlet-sram-write32 #x00E8 #xE5842008) ; STR R2, [R4, #0x8] (SHA H0)
(starlet-sram-write32 #x00EC #xE59F20D0) ; LDR R2, =SHA_H1
(starlet-sram-write32 #x00F0 #xE584200C) ; STR R2, [R4, #0xc] (SHA H1)
(starlet-sram-write32 #x00F4 #xE59F20CC) ; LDR R2, =SHA_H2
(starlet-sram-write32 #x00F8 #xE5842010) ; STR R2, [R4, #0x10] (SHA H2)
(starlet-sram-write32 #x00FC #xE59F20C8) ; LDR R2, =SHA_H3
(starlet-sram-write32 #x0100 #xE5842014) ; STR R2, [R4, #0x14] (SHA H3)
(starlet-sram-write32 #x0104 #xE59F20C4) ; LDR R2, =SHA_H4
(starlet-sram-write32 #x0108 #xE5842018) ; STR R2, [R4, #0x18] (SHA H4)
(starlet-sram-write32 #x010C #xE5847004) ; STR R7, [R4, #0x04] (HW_SHA_SRC)
(starlet-sram-write32 #x0110 #xE59F20BC) ; LDR R2, =0x80000000 (EXEC|1blk)
(starlet-sram-write32 #x0114 #xE5842000) ; STR R2, [R4, #0x00] (HW_SHA_CTRL)
(starlet-sram-write32 #x0118 #xE5942008) ; LDR R2, [R4, #0x8] (read H0)
(starlet-sram-write32 #x011C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0120 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0124 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0128 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x012C #xE5832050) ; STR R2, [R3, #0x50] (H0 BE)
(starlet-sram-write32 #x0130 #xE594200C) ; LDR R2, [R4, #0xc] (read H1)
(starlet-sram-write32 #x0134 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0138 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x013C #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0140 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0144 #xE5832054) ; STR R2, [R3, #0x54] (H1 BE)
(starlet-sram-write32 #x0148 #xE5942010) ; LDR R2, [R4, #0x10] (read H2)
(starlet-sram-write32 #x014C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0150 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0154 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0158 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x015C #xE5832058) ; STR R2, [R3, #0x58] (H2 BE)
(starlet-sram-write32 #x0160 #xE5942014) ; LDR R2, [R4, #0x14] (read H3)
(starlet-sram-write32 #x0164 #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0168 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x016C #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0170 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x0174 #xE583205C) ; STR R2, [R3, #0x5c] (H3 BE)
(starlet-sram-write32 #x0178 #xE5942018) ; LDR R2, [R4, #0x18] (read H4)
(starlet-sram-write32 #x017C #xE022C862) ; EOR R12, R2, R2, ROR #16
(starlet-sram-write32 #x0180 #xE3CCC8FF) ; BIC R12, R12, #0x00FF0000
(starlet-sram-write32 #x0184 #xE1A02462) ; MOV R2, R2, ROR #8
(starlet-sram-write32 #x0188 #xE022242C) ; EOR R2, R2, R12, LSR #8
(starlet-sram-write32 #x018C #xE5832060) ; STR R2, [R3, #0x60] (H4 BE)
(starlet-sram-write32 #x0190 #xE59F2040) ; LDR R2, =0xCAFEBABE
(starlet-sram-write32 #x0194 #xE5832064) ; STR R2, [R3, #0x64] (Starlet done)
(starlet-sram-write32 #x0198 #xE5806008) ; STR R6, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x019C #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x01A0 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x01A4 #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x01A8 #x0D800000) ; .word 0X0D800000 ; HW_IPC_BASE
(starlet-sram-write32 #x01AC #x0D020000) ; .word 0X0D020000 ; HW_AES_BASE
(starlet-sram-write32 #x01B0 #x10005100) ; .word 0X10005100 ; KEY_IV_BASE
(starlet-sram-write32 #x01B4 #x90000000) ; .word 0X90000000 ; AES_CTRL
(starlet-sram-write32 #x01B8 #x80000000) ; .word 0X80000000 ; SHA_LEN_128
(starlet-sram-write32 #x01BC #x0D030000) ; .word 0X0D030000 ; HW_SHA_BASE
(starlet-sram-write32 #x01C0 #x67452301) ; .word 0X67452301 ; SHA_H0
(starlet-sram-write32 #x01C4 #xEFCDAB89) ; .word 0XEFCDAB89 ; SHA_H1
(starlet-sram-write32 #x01C8 #x98BADCFE) ; .word 0X98BADCFE ; SHA_H2
(starlet-sram-write32 #x01CC #x10325476) ; .word 0X10325476 ; SHA_H3
(starlet-sram-write32 #x01D0 #xC3D2E1F0) ; .word 0XC3D2E1F0 ; SHA_H4
(starlet-sram-write32 #x01D4 #x80000000) ; .word 0X80000000 ; SHA_CTRL
(starlet-sram-write32 #x01D8 #xCAFEBABE) ; .word 0XCAFEBABE ; DONE_MAGIC

;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB121D00E.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 200)
                   (/= (sys.gc::gc-read32 #x1000402C) #xB121D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1))))

(format t "ipc: irq-cnt=~D armmsg=~8,'0X arm-done=~8,'0X ppc-done=~8,'0X~%"
        (sys.gc::gc-read32 #x10004000)
        (sys.gc::gc-read32 #x10004004)
        (mem-read 32 #x10005064 :le)
        (sys.gc::gc-read32 #x1000402C))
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
(format t "mem-sync: arm-ct=~8,'0X arm-h0=~8,'0X ppc-ct=~8,'0X ppc-h0=~8,'0X~%"
        (sys.gc::gc-read32 #x10005040)
        (sys.gc::gc-read32 #x10005050)
        (sys.gc::gc-read32 #x10004008)
        (sys.gc::gc-read32 #x10004018))
(format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
(format t "lle-batch121: done~%")
