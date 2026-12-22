;;;; starlet_lle_batch122.lisp - Wii LLE Batch 122: Coupled Live Broadway PPC32 +
;;;; Starlet ARM926EJ-S Dual-CPU LLE SDHC0 DMA & NAND Flash IPC Service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway and clear MEM2 mailbox/stats (10004000h-100041FFh),
;; SDHC0 buffers (10006000h/10006800h, 512B each), and NAND buffers (10007000h/10007800h, 2048B each).
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10006000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10006800 (ash i 2)) 0))
(dotimes (i 512)
  (sys.gc::gc-write32 (+ #x10007000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10007800 (ash i 2)) 0))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables +int-acr+.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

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
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (mailbox VA)
(sys.gc::gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(sys.gc::gc-write32 #x0000310C #x61EF6000) ; ori r15, r15, 0x6000 (SD src VA)
(sys.gc::gc-write32 #x00003110 #x3EA09000) ; lis r21, 0x9000
(sys.gc::gc-write32 #x00003114 #x62B56800) ; ori r21, r21, 0x6800 (SD dst VA)
(sys.gc::gc-write32 #x00003118 #x3EC09000) ; lis r22, 0x9000
(sys.gc::gc-write32 #x0000311C #x62D67000) ; ori r22, r22, 0x7000 (NAND src VA)
(sys.gc::gc-write32 #x00003120 #x3EE09000) ; lis r23, 0x9000
(sys.gc::gc-write32 #x00003124 #x62F77800) ; ori r23, r23, 0x7800 (NAND dst VA)
(sys.gc::gc-write32 #x00003128 #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA)
(sys.gc::gc-write32 #x0000312C #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA)
(sys.gc::gc-write32 #x00003130 #x3E405344) ; lis r18, 0x5344 ('SD')
(sys.gc::gc-write32 #x00003134 #x62524843) ; ori r18, r18, 0x4843 ('HC')
(sys.gc::gc-write32 #x00003138 #x924F0000) ; stw r18, 0x000(r15) (sd_src[0])
(sys.gc::gc-write32 #x0000313C #x3E403044) ; lis r18, 0x3044 ('0D')
(sys.gc::gc-write32 #x00003140 #x62524D41) ; ori r18, r18, 0x4D41 ('MA')
(sys.gc::gc-write32 #x00003144 #x924F0004) ; stw r18, 0x004(r15) (sd_src[1])
(sys.gc::gc-write32 #x00003148 #x3E40A55A) ; lis r18, 0xA55A
(sys.gc::gc-write32 #x0000314C #x625201FF) ; ori r18, r18, 0x01FF
(sys.gc::gc-write32 #x00003150 #x924F01FC) ; stw r18, 0x1FC(r15) (sd_src[127])
(sys.gc::gc-write32 #x00003154 #x3E404E41) ; lis r18, 0x4E41 ('NA')
(sys.gc::gc-write32 #x00003158 #x62524E44) ; ori r18, r18, 0x4E44 ('ND')
(sys.gc::gc-write32 #x0000315C #x92560000) ; stw r18, 0x000(r22) (nand_src[0])
(sys.gc::gc-write32 #x00003160 #x3E405041) ; lis r18, 0x5041 ('PA')
(sys.gc::gc-write32 #x00003164 #x62524745) ; ori r18, r18, 0x4745 ('GE')
(sys.gc::gc-write32 #x00003168 #x92560004) ; stw r18, 0x004(r22) (nand_src[1])
(sys.gc::gc-write32 #x0000316C #x3E405AA5) ; lis r18, 0x5AA5
(sys.gc::gc-write32 #x00003170 #x625207FF) ; ori r18, r18, 0x07FF
(sys.gc::gc-write32 #x00003174 #x925607FC) ; stw r18, 0x7FC(r22) (nand_src[511])
(sys.gc::gc-write32 #x00003178 #x3A404000) ; li r18, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x0000317C #x92503004) ; stw r18, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x00003180 #x3E404000) ; lis r18, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003184 #x92510034) ; stw r18, 0x0034(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003188 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x0000318C #x62526000) ; ori r18, r18, 0x6000 (SD req PA)
(sys.gc::gc-write32 #x00003190 #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003194 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003198 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x0000319C #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000031A0 #x2C120001) ; cmpwi r18, 1
(sys.gc::gc-write32 #x000031A4 #x4082FFF8) ; bne wait_tx1
(sys.gc::gc-write32 #x000031A8 #x824E0004) ; lwz r18, 0x0004(r14) (last_armmsg)
(sys.gc::gc-write32 #x000031AC #x924E0008) ; stw r18, 0x0008(r14) (tx1_armmsg)
(sys.gc::gc-write32 #x000031B0 #x82550000) ; lwz r18, 0x000(r21) (sd_dst[0])
(sys.gc::gc-write32 #x000031B4 #x924E000C) ; stw r18, 0x000C(r14) (tx1_sd_w0)
(sys.gc::gc-write32 #x000031B8 #x826F0000) ; lwz r19, 0x000(r15) (sd_src[0])
(sys.gc::gc-write32 #x000031BC #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x000031C0 #x40820034) ; bne sd_fail
(sys.gc::gc-write32 #x000031C4 #x82550004) ; lwz r18, 0x004(r21) (sd_dst[1])
(sys.gc::gc-write32 #x000031C8 #x924E0010) ; stw r18, 0x0010(r14) (tx1_sd_w1)
(sys.gc::gc-write32 #x000031CC #x826F0004) ; lwz r19, 0x004(r15) (sd_src[1])
(sys.gc::gc-write32 #x000031D0 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x000031D4 #x40820020) ; bne sd_fail
(sys.gc::gc-write32 #x000031D8 #x825501FC) ; lwz r18, 0x1FC(r21) (sd_dst[127])
(sys.gc::gc-write32 #x000031DC #x924E0014) ; stw r18, 0x0014(r14) (tx1_sd_wlast)
(sys.gc::gc-write32 #x000031E0 #x826F01FC) ; lwz r19, 0x1FC(r15) (sd_src[127])
(sys.gc::gc-write32 #x000031E4 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x000031E8 #x4082000C) ; bne sd_fail
(sys.gc::gc-write32 #x000031EC #x3A400001) ; li r18, 1 (sd match)
(sys.gc::gc-write32 #x000031F0 #x924E0028) ; stw r18, 0x0028(r14) (tx1_sd_match)
(sys.gc::gc-write32 #x000031F4 #x3E401000) ; lis r18, 0x1000
(sys.gc::gc-write32 #x000031F8 #x62527000) ; ori r18, r18, 0x7000 (NAND req PA)
(sys.gc::gc-write32 #x000031FC #x92510000) ; stw r18, 0x0000(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003200 #x3A400011) ; li r18, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003204 #x92510004) ; stw r18, 0x0004(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003208 #x824E0000) ; lwz r18, 0x0000(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000320C #x2C120002) ; cmpwi r18, 2
(sys.gc::gc-write32 #x00003210 #x4082FFF8) ; bne wait_tx2
(sys.gc::gc-write32 #x00003214 #x824E0004) ; lwz r18, 0x0004(r14) (last_armmsg)
(sys.gc::gc-write32 #x00003218 #x924E0018) ; stw r18, 0x0018(r14) (tx2_armmsg)
(sys.gc::gc-write32 #x0000321C #x82570000) ; lwz r18, 0x000(r23) (nand_dst[0])
(sys.gc::gc-write32 #x00003220 #x924E001C) ; stw r18, 0x001C(r14) (tx2_nand_w0)
(sys.gc::gc-write32 #x00003224 #x82760000) ; lwz r19, 0x000(r22) (nand_src[0])
(sys.gc::gc-write32 #x00003228 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x0000322C #x40820034) ; bne nand_fail
(sys.gc::gc-write32 #x00003230 #x82570004) ; lwz r18, 0x004(r23) (nand_dst[1])
(sys.gc::gc-write32 #x00003234 #x924E0020) ; stw r18, 0x0020(r14) (tx2_nand_w1)
(sys.gc::gc-write32 #x00003238 #x82760004) ; lwz r19, 0x004(r22) (nand_src[1])
(sys.gc::gc-write32 #x0000323C #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003240 #x40820020) ; bne nand_fail
(sys.gc::gc-write32 #x00003244 #x825707FC) ; lwz r18, 0x7FC(r23) (nand_dst[511])
(sys.gc::gc-write32 #x00003248 #x924E0024) ; stw r18, 0x0024(r14) (tx2_nand_wlast)
(sys.gc::gc-write32 #x0000324C #x827607FC) ; lwz r19, 0x7FC(r22) (nand_src[511])
(sys.gc::gc-write32 #x00003250 #x7C129800) ; cmpw r18, r19
(sys.gc::gc-write32 #x00003254 #x4082000C) ; bne nand_fail
(sys.gc::gc-write32 #x00003258 #x3A400001) ; li r18, 1 (nand match)
(sys.gc::gc-write32 #x0000325C #x924E002C) ; stw r18, 0x002C(r14) (tx2_nand_match)
(sys.gc::gc-write32 #x00003260 #x3E40B122) ; lis r18, 0xB122
(sys.gc::gc-write32 #x00003264 #x6252D00E) ; ori r18, r18, 0xD00E
(sys.gc::gc-write32 #x00003268 #x924E0030) ; stw r18, 0x0030(r14) (done 0xB122D00E)
(sys.gc::gc-write32 #x0000326C #x48000000) ; b . (done)

;; === Starlet boot0 reset vector (FFFF0000h) -> internal SRAM (0D400000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400000) ; jump to Starlet SRAM code

;; === Starlet ARM926EJ-S program in internal SRAM (0D400000h) ===
;; TX1: polls HW_IPC_ARMCTRL.X1, reads 10006000h, runs live SDHC0 (0D070000h) CMD24 DMA write
;;      + CMD17 DMA readback to 10006800h, W1Cs SD0 IRQ, replies via HW_IPC_ARMMSG = 10006800h + Y1.
;; TX2: polls HW_IPC_ARMCTRL.X1, reads 10007000h, runs live NAND (0D010000h) 2-phase CMD80/CMD10
;;      program + CMD00/CMD30 readback to 10007800h, W1Cs NAND IRQ, writes 0xCAFEBABE, replies
;;      via HW_IPC_ARMMSG = 10007800h + Y1, and halts cleanly.
(starlet-sram-write32 #x0000 #xE59F0148) ; LDR R0, =0x0D800000
(starlet-sram-write32 #x0004 #xE59F8148) ; LDR R8, =0x10004100
(starlet-sram-write32 #x0008 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x000C #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0010 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x0014 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0018 #x0AFFFFFC) ; BEQ poll_x1_tx1
(starlet-sram-write32 #x001C #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG = 0x10006000)
(starlet-sram-write32 #x0020 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0024 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0028 #xE59F6128) ; LDR R6, =0x0D070000
(starlet-sram-write32 #x002C #xE3A02003) ; MOV R2, #0x03 (CMD_COMPLETE | XFER_COMPLETE)
(starlet-sram-write32 #x0030 #xE5862034) ; STR R2, [R6, #0x34] (INT_STATUS_EN)
(starlet-sram-write32 #x0034 #xE5862038) ; STR R2, [R6, #0x38] (INT_SIGNAL_EN)
(starlet-sram-write32 #x0038 #xE5863000) ; STR R3, [R6, #0x00] (SDMA_SYSTEM_ADDRESS = src)
(starlet-sram-write32 #x003C #xE59F2118) ; LDR R2, =0x00010200 (1 block * 512B)
(starlet-sram-write32 #x0040 #xE5862004) ; STR R2, [R6, #0x04] (BLOCK_SIZE_COUNT)
(starlet-sram-write32 #x0044 #xE3A02000) ; MOV R2, #0 (sector 0)
(starlet-sram-write32 #x0048 #xE5862008) ; STR R2, [R6, #0x08] (ARGUMENT)
(starlet-sram-write32 #x004C #xE59F210C) ; LDR R2, =0x18200001 (CMD24 single-block DMA write)
(starlet-sram-write32 #x0050 #xE586200C) ; STR R2, [R6, #0x0C] (TRANSFER_MODE_COMMAND)
(starlet-sram-write32 #x0054 #xE5962000) ; LDR R2, [R6, #0x00] (sd_wr_sysaddr)
(starlet-sram-write32 #x0058 #xE5882000) ; STR R2, [R8, #0x00]
(starlet-sram-write32 #x005C #xE5962030) ; LDR R2, [R6, #0x30] (sd_wr_sts)
(starlet-sram-write32 #x0060 #xE5882008) ; STR R2, [R8, #0x08]
(starlet-sram-write32 #x0064 #xE5902038) ; LDR R2, [R0, #0x38] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x0068 #xE2022080) ; AND R2, R2, #0x80 (HW_IRQ_SD0)
(starlet-sram-write32 #x006C #xE588200C) ; STR R2, [R8, #0x0C] (sd_armirq_set)
(starlet-sram-write32 #x0070 #xE3A02003) ; MOV R2, #0x03
(starlet-sram-write32 #x0074 #xE5862030) ; STR R2, [R6, #0x30] (W1C INT_STATUS)
(starlet-sram-write32 #x0078 #xE5902038) ; LDR R2, [R0, #0x38] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x007C #xE2022080) ; AND R2, R2, #0x80
(starlet-sram-write32 #x0080 #xE5882010) ; STR R2, [R8, #0x10] (sd_armirq_clr)
(starlet-sram-write32 #x0084 #xE2837C08) ; ADD R7, R3, #0x800 (dst = 0x10006800)
(starlet-sram-write32 #x0088 #xE5867000) ; STR R7, [R6, #0x00] (SDMA_SYSTEM_ADDRESS = dst)
(starlet-sram-write32 #x008C #xE59F20C8) ; LDR R2, =0x00010200 (1 block * 512B)
(starlet-sram-write32 #x0090 #xE5862004) ; STR R2, [R6, #0x04] (BLOCK_SIZE_COUNT)
(starlet-sram-write32 #x0094 #xE3A02000) ; MOV R2, #0 (sector 0)
(starlet-sram-write32 #x0098 #xE5862008) ; STR R2, [R6, #0x08] (ARGUMENT)
(starlet-sram-write32 #x009C #xE59F20C0) ; LDR R2, =0x11200011 (CMD17 single-block DMA read)
(starlet-sram-write32 #x00A0 #xE586200C) ; STR R2, [R6, #0x0C] (TRANSFER_MODE_COMMAND)
(starlet-sram-write32 #x00A4 #xE5962000) ; LDR R2, [R6, #0x00] (sd_rd_sysaddr)
(starlet-sram-write32 #x00A8 #xE5882004) ; STR R2, [R8, #0x04]
(starlet-sram-write32 #x00AC #xE3A02003) ; MOV R2, #0x03
(starlet-sram-write32 #x00B0 #xE5862030) ; STR R2, [R6, #0x30] (W1C INT_STATUS)
(starlet-sram-write32 #x00B4 #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG = 0x10006800)
(starlet-sram-write32 #x00B8 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x00BC #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x00C0 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1)
(starlet-sram-write32 #x00C4 #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x00C8 #x0AFFFFFC) ; BEQ poll_x1_tx2
(starlet-sram-write32 #x00CC #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG = 0x10007000)
(starlet-sram-write32 #x00D0 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x00D4 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x00D8 #xE59F6088) ; LDR R6, =0x0D010000
(starlet-sram-write32 #x00DC #xE3A02003) ; MOV R2, #3 (page 3)
(starlet-sram-write32 #x00E0 #xE586200C) ; STR R2, [R6, #0x0C] (NAND_ADDR1 = 3)
(starlet-sram-write32 #x00E4 #xE5863010) ; STR R3, [R6, #0x10] (NAND_DATABUF = src)
(starlet-sram-write32 #x00E8 #xE59F207C) ; LDR R2, =0x88800800 (EXEC | WR | CMD80 | 2048B)
(starlet-sram-write32 #x00EC #xE5862000) ; STR R2, [R6, #0x00] (NAND_CTRL)
(starlet-sram-write32 #x00F0 #xE59F2078) ; LDR R2, =0xC0100000 (EXEC | IRQ | CMD10 commit)
(starlet-sram-write32 #x00F4 #xE5862000) ; STR R2, [R6, #0x00] (NAND_CTRL)
(starlet-sram-write32 #x00F8 #xE5902038) ; LDR R2, [R0, #0x38] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x00FC #xE2022002) ; AND R2, R2, #0x02 (HW_IRQ_NAND)
(starlet-sram-write32 #x0100 #xE5882014) ; STR R2, [R8, #0x14] (nand_armirq_set)
(starlet-sram-write32 #x0104 #xE3A02002) ; MOV R2, #0x02
(starlet-sram-write32 #x0108 #xE5802038) ; STR R2, [R0, #0x38] (W1C HW_ARMIRQFLAG.NAND)
(starlet-sram-write32 #x010C #xE5902038) ; LDR R2, [R0, #0x38] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x0110 #xE2022002) ; AND R2, R2, #0x02
(starlet-sram-write32 #x0114 #xE5882018) ; STR R2, [R8, #0x18] (nand_armirq_clr)
(starlet-sram-write32 #x0118 #xE2837C08) ; ADD R7, R3, #0x800 (dst = 0x10007800)
(starlet-sram-write32 #x011C #xE5867010) ; STR R7, [R6, #0x10] (NAND_DATABUF = dst)
(starlet-sram-write32 #x0120 #xE59F204C) ; LDR R2, =0x80000000 (EXEC | CMD00 read setup)
(starlet-sram-write32 #x0124 #xE5862000) ; STR R2, [R6, #0x00] (NAND_CTRL)
(starlet-sram-write32 #x0128 #xE59F2048) ; LDR R2, =0xD0300800 (EXEC | IRQ | RD | CMD30 | 2048B)
(starlet-sram-write32 #x012C #xE5862000) ; STR R2, [R6, #0x00] (NAND_CTRL)
(starlet-sram-write32 #x0130 #xE3A02002) ; MOV R2, #0x02
(starlet-sram-write32 #x0134 #xE5802038) ; STR R2, [R0, #0x38] (W1C HW_ARMIRQFLAG.NAND)
(starlet-sram-write32 #x0138 #xE59F203C) ; LDR R2, =0xCAFEBABE
(starlet-sram-write32 #x013C #xE588201C) ; STR R2, [R8, #0x1C] (arm_done)
(starlet-sram-write32 #x0140 #xE5807008) ; STR R7, [R0, #0x008] (HW_IPC_ARMMSG = 0x10007800)
(starlet-sram-write32 #x0144 #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0148 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x014C #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x0150 #x0D800000) ; .word 0X0D800000 (HW_IPC_BASE)
(starlet-sram-write32 #x0154 #x10004100) ; .word 0X10004100 (ARM_STATS)
(starlet-sram-write32 #x0158 #x0D070000) ; .word 0X0D070000 (SDHC0_BASE)
(starlet-sram-write32 #x015C #x00010200) ; .word 0X00010200 (BLK_1X512)
(starlet-sram-write32 #x0160 #x18200001) ; .word 0X18200001 (CMD24_WR)
(starlet-sram-write32 #x0164 #x11200011) ; .word 0X11200011 (CMD17_RD)
(starlet-sram-write32 #x0168 #x0D010000) ; .word 0X0D010000 (NAND_BASE)
(starlet-sram-write32 #x016C #x88800800) ; .word 0X88800800 (NAND_CMD80)
(starlet-sram-write32 #x0170 #xC0100000) ; .word 0XC0100000 (NAND_CMD10)
(starlet-sram-write32 #x0174 #x80000000) ; .word 0X80000000 (NAND_CMD00)
(starlet-sram-write32 #x0178 #xD0300800) ; .word 0XD0300800 (NAND_CMD30)
(starlet-sram-write32 #x017C #xCAFEBABE) ; .word 0XCAFEBABE (DONE_MAGIC)

;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB122D00E.
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 300)
                   (/= (sys.gc::gc-read32 #x10004030) #xB122D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1))))

(format t "ipc: irq-cnt=~D tx1-armmsg=~8,'0X tx2-armmsg=~8,'0X arm-done=~8,'0X ppc-done=~8,'0X~%"
        (sys.gc::gc-read32 #x10004000)
        (sys.gc::gc-read32 #x10004008)
        (sys.gc::gc-read32 #x10004018)
        (mem-read 32 #x1000411C :le)
        (sys.gc::gc-read32 #x10004030))
(format t "sdhc0: wr-sysaddr=~8,'0X rd-sysaddr=~8,'0X wr-sts=~8,'0X irq-set=~8,'0X irq-clr=~8,'0X~%"
        (mem-read 32 #x10004100 :le)
        (mem-read 32 #x10004104 :le)
        (mem-read 32 #x10004108 :le)
        (mem-read 32 #x1000410C :le)
        (mem-read 32 #x10004110 :le))
(format t "sdhc0-data: w0=~8,'0X w1=~8,'0X wlast=~8,'0X match=~D~%"
        (sys.gc::gc-read32 #x1000400C)
        (sys.gc::gc-read32 #x10004010)
        (sys.gc::gc-read32 #x10004014)
        (sys.gc::gc-read32 #x10004028))
(format t "nand: irq-set=~8,'0X irq-clr=~8,'0X~%"
        (mem-read 32 #x10004114 :le)
        (mem-read 32 #x10004118 :le))
(format t "nand-data: w0=~8,'0X w1=~8,'0X wlast=~8,'0X match=~D~%"
        (sys.gc::gc-read32 #x1000401C)
        (sys.gc::gc-read32 #x10004020)
        (sys.gc::gc-read32 #x10004024)
        (sys.gc::gc-read32 #x1000402C))
(format t "mem-sync: arm-sd0=~8,'0X arm-nand0=~8,'0X ppc-sd0=~8,'0X ppc-nand0=~8,'0X~%"
        (sys.gc::gc-read32 #x10006800)
        (sys.gc::gc-read32 #x10007800)
        (sys.gc::gc-read32 #x1000400C)
        (sys.gc::gc-read32 #x1000401C))
(format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
(format t "lle-batch122: done~%")
