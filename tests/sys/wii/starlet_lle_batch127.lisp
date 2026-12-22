;;;; starlet_lle_batch127.lisp - Wii LLE Batch 127: Coupled Live Broadway PPC32 +
;;;; Starlet ARM926EJ-S Dual-CPU LLE EXI + DSP ARAM-DMA Concurrent with Starlet
;;;; HW_SHA-1 & OHCI0/EHCI USB Reset Verification IPC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet enables HW_IPC_ARMCTRL.IY1 and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM1 (00004000h..000041FFh) and MEM2 (10004000h..100040FFh, 10005000h..100050FFh).
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00004100 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10005000 (ash i 2)) 0))

;; Seed 32-byte MEM1 ARAM-DMA source pattern at 0x00004100 and sentinel at 0x00004140.
(sys.gc::gc-write32 #x00004100 #xCAFEBABE)
(sys.gc::gc-write32 #x00004104 #x11223344)
(sys.gc::gc-write32 #x00004108 #x55667788)
(sys.gc::gc-write32 #x0000410C #x99AABBCC)
(sys.gc::gc-write32 #x00004110 #xDEADBEEF)
(sys.gc::gc-write32 #x00004114 #x01234567)
(sys.gc::gc-write32 #x00004118 #x89ABCDEF)
(sys.gc::gc-write32 #x0000411C #xF0E1D2C3)
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004140 (ash i 2)) #xDEADBEEF))

;; Clear initial PI_INTSR causes and mask all PI IRQs before Broadway enables them.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C003004 0)

;; Configure Broadway BATs and start with MSR.EE|IR|DR = 0x8030 at VA 0x80003100.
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

;; === Broadway unified real-mode 0x500 IRQ handler (IPC 0x4000 + DSP ARINT 0x0040) ===
;; Uses r8..r13 strictly disjoint from main routine r14..r25.
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(sys.gc::gc-write32 #x00000508 #x39A04000) ; li r13, 0x4000 (MEM1 mailbox PA 00004000h)
(sys.gc::gc-write32 #x0000050C #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000510 #x916D000C) ; stw r11, 0x0C(r13) (last_pi_intsr)
(sys.gc::gc-write32 #x00000514 #x71694000) ; andi. r9, r11, 0x4000 (PI +int-acr+)
(sys.gc::gc-write32 #x00000518 #x4182002C) ; beq check_dsp
(sys.gc::gc-write32 #x0000051C #x3D400D00) ; lis r10, 0x0D00 (Hollywood MMIO PA)
(sys.gc::gc-write32 #x00000520 #x812A0008) ; lwz r9, 0x0008(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x00000524 #x912D0004) ; stw r9, 0x04(r13) (last_armmsg)
(sys.gc::gc-write32 #x00000528 #x39200016) ; li r9, 0x0016 (IY1|Y1_W1C|Y2_W1C)
(sys.gc::gc-write32 #x0000052C #x912A0004) ; stw r9, 0x0004(r10) (ack HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00000530 #x3D204000) ; lis r9, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00000534 #x912A0030) ; stw r9, 0x0030(r10) (W1C HW_PPCIRQFLAG.IPC)
(sys.gc::gc-write32 #x00000538 #x812D0000) ; lwz r9, 0x00(r13) (ipc_irq_cnt)
(sys.gc::gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000540 #x912D0000) ; stw r9, 0x00(r13)
(sys.gc::gc-write32 #x00000544 #x71690040) ; andi. r9, r11, 0x0040 (PI +int-dsp+)
(sys.gc::gc-write32 #x00000548 #x41820028) ; beq done_irq
(sys.gc::gc-write32 #x0000054C #x3D400C00) ; lis r10, 0x0C00
(sys.gc::gc-write32 #x00000550 #x614A5000) ; ori r10, r10, 0x5000 (DSP MMIO PA)
(sys.gc::gc-write32 #x00000554 #xA12A000A) ; lhz r9, 0x0A(r10) (DSP_CSR)
(sys.gc::gc-write32 #x00000558 #x912D0010) ; stw r9, 0x10(r13) (last_dsp_csr)
(sys.gc::gc-write32 #x0000055C #x39200064) ; li r9, 0x0064 (HALT|ARINTMSK|W1C ARINT)
(sys.gc::gc-write32 #x00000560 #xB12A000A) ; sth r9, 0x0A(r10) (ack DSP_CSR.ARINT)
(sys.gc::gc-write32 #x00000564 #x812D0008) ; lwz r9, 0x08(r13) (arint_cnt)
(sys.gc::gc-write32 #x00000568 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000056C #x912D0008) ; stw r9, 0x08(r13)
(sys.gc::gc-write32 #x00000570 #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x00000574 #x4C000064) ; rfi

;; === Broadway PPC32 main routine at VA 0x80003100 (PA 0x00003100) ===
;; Uses r14..r25 strictly disjoint from 0x500 IRQ handler r8..r13.
(sys.gc::gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000 (MEM1 mailbox VA 80004000h)
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000
(sys.gc::gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000 (MEM2 mailbox VA 90004000h)
(sys.gc::gc-write32 #x0000310C #x61EF4000) ; ori r15, r15, 0x4000
(sys.gc::gc-write32 #x00003110 #x3E00CC00) ; lis r16, 0xCC00 (PI MMIO VA CC003000h)
(sys.gc::gc-write32 #x00003114 #x62103000) ; ori r16, r16, 0x3000
(sys.gc::gc-write32 #x00003118 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO VA CD000000h)
(sys.gc::gc-write32 #x0000311C #x3E40CC00) ; lis r18, 0xCC00 (DSP MMIO VA CC005000h)
(sys.gc::gc-write32 #x00003120 #x62525000) ; ori r18, r18, 0x5000
(sys.gc::gc-write32 #x00003124 #x3E60CC00) ; lis r19, 0xCC00 (EXI MMIO VA CC006800h)
(sys.gc::gc-write32 #x00003128 #x62736800) ; ori r19, r19, 0x6800
(sys.gc::gc-write32 #x0000312C #x3E809000) ; lis r20, 0x9000 (MEM2 SHA src VA 90005000h)
(sys.gc::gc-write32 #x00003130 #x62945000) ; ori r20, r20, 0x5000
(sys.gc::gc-write32 #x00003134 #x3AA04040) ; li r21, 0x4040 (PI +int-acr+ | +int-dsp+)
(sys.gc::gc-write32 #x00003138 #x92B00004) ; stw r21, 0x04(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000313C #x3EA04000) ; lis r21, 0x4000 (+hw-irq-ipc+)
(sys.gc::gc-write32 #x00003140 #x92B10034) ; stw r21, 0x34(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003144 #x3AA00044) ; li r21, 0x0044 (HALT | ARINTMSK)
(sys.gc::gc-write32 #x00003148 #xB2B2000A) ; sth r21, 0x0A(r18) (DSP_CSR)
(sys.gc::gc-write32 #x0000314C #x3AA00130) ; li r21, 0x0130 (CS1 | CLK=3)
(sys.gc::gc-write32 #x00003150 #x92B30000) ; stw r21, 0x00(r19) (EXI0_CSR)
(sys.gc::gc-write32 #x00003154 #x3EA02000) ; lis r21, 0x2000 (cmd: read 0x800000 RTC)
(sys.gc::gc-write32 #x00003158 #x92B30010) ; stw r21, 0x10(r19) (EXI0_DATA)
(sys.gc::gc-write32 #x0000315C #x3AA00035) ; li r21, 0x0035 (TSTART|RW=write|TLEN=4)
(sys.gc::gc-write32 #x00003160 #x92B3000C) ; stw r21, 0x0C(r19) (EXI0_CR)
(sys.gc::gc-write32 #x00003164 #x3AA00031) ; li r21, 0x0031 (TSTART|RW=read|TLEN=4)
(sys.gc::gc-write32 #x00003168 #x92B3000C) ; stw r21, 0x0C(r19) (EXI0_CR skip RTC)
(sys.gc::gc-write32 #x0000316C #x3AA00031) ; li r21, 0x0031 (TSTART|RW=read|TLEN=4)
(sys.gc::gc-write32 #x00003170 #x92B3000C) ; stw r21, 0x0C(r19) (EXI0_CR read SRAM hdr)
(sys.gc::gc-write32 #x00003174 #x82B30010) ; lwz r21, 0x10(r19) (EXI0_DATA = SRAM hdr)
(sys.gc::gc-write32 #x00003178 #x92AE0014) ; stw r21, 0x14(r14) (MEM1 exi_sram)
(sys.gc::gc-write32 #x0000317C #x3AA00008) ; li r21, 0x0008 (CS=0 | W1C TCINT)
(sys.gc::gc-write32 #x00003180 #x92B30000) ; stw r21, 0x00(r19) (EXI0_CSR deselect)
(sys.gc::gc-write32 #x00003184 #x3AA00000) ; li r21, 0
(sys.gc::gc-write32 #x00003188 #xB2B20020) ; sth r21, 0x20(r18) (AR_DMA_MMADDR_H)
(sys.gc::gc-write32 #x0000318C #x3AA04100) ; li r21, 0x4100
(sys.gc::gc-write32 #x00003190 #xB2B20022) ; sth r21, 0x22(r18) (AR_DMA_MMADDR_L)
(sys.gc::gc-write32 #x00003194 #x3AA00000) ; li r21, 0
(sys.gc::gc-write32 #x00003198 #xB2B20024) ; sth r21, 0x24(r18) (AR_DMA_ARADDR_H)
(sys.gc::gc-write32 #x0000319C #x3AA01000) ; li r21, 0x1000
(sys.gc::gc-write32 #x000031A0 #xB2B20026) ; sth r21, 0x26(r18) (AR_DMA_ARADDR_L)
(sys.gc::gc-write32 #x000031A4 #x3AA00000) ; li r21, 0 (dir=MEM1->ARAM)
(sys.gc::gc-write32 #x000031A8 #xB2B20028) ; sth r21, 0x28(r18) (AR_DMA_CNT_H)
(sys.gc::gc-write32 #x000031AC #x3AA00020) ; li r21, 0x0020 (32 bytes, start DMA)
(sys.gc::gc-write32 #x000031B0 #xB2B2002A) ; sth r21, 0x2A(r18) (AR_DMA_CNT_L)
(sys.gc::gc-write32 #x000031B4 #x82AE0008) ; lwz r21, 0x08(r14) (arint_cnt)
(sys.gc::gc-write32 #x000031B8 #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x000031BC #x4180FFF8) ; blt wait_ar1
(sys.gc::gc-write32 #x000031C0 #x3AA00000) ; li r21, 0
(sys.gc::gc-write32 #x000031C4 #xB2B20020) ; sth r21, 0x20(r18) (AR_DMA_MMADDR_H)
(sys.gc::gc-write32 #x000031C8 #x3AA04140) ; li r21, 0x4140
(sys.gc::gc-write32 #x000031CC #xB2B20022) ; sth r21, 0x22(r18) (AR_DMA_MMADDR_L)
(sys.gc::gc-write32 #x000031D0 #x3AA00000) ; li r21, 0
(sys.gc::gc-write32 #x000031D4 #xB2B20024) ; sth r21, 0x24(r18) (AR_DMA_ARADDR_H)
(sys.gc::gc-write32 #x000031D8 #x3AA01000) ; li r21, 0x1000
(sys.gc::gc-write32 #x000031DC #xB2B20026) ; sth r21, 0x26(r18) (AR_DMA_ARADDR_L)
(sys.gc::gc-write32 #x000031E0 #x3AA08000) ; li r21, 0x8000 (dir=ARAM->MEM1)
(sys.gc::gc-write32 #x000031E4 #xB2B20028) ; sth r21, 0x28(r18) (AR_DMA_CNT_H)
(sys.gc::gc-write32 #x000031E8 #x3AA00020) ; li r21, 0x0020 (32 bytes, start DMA)
(sys.gc::gc-write32 #x000031EC #xB2B2002A) ; sth r21, 0x2A(r18) (AR_DMA_CNT_L)
(sys.gc::gc-write32 #x000031F0 #x82AE0008) ; lwz r21, 0x08(r14) (arint_cnt)
(sys.gc::gc-write32 #x000031F4 #x2C150002) ; cmpwi r21, 2
(sys.gc::gc-write32 #x000031F8 #x4180FFF8) ; blt wait_ar2
(sys.gc::gc-write32 #x000031FC #x3AC00000) ; li r22, 0 (diff accumulator)
(sys.gc::gc-write32 #x00003200 #x3AE00000) ; li r23, 0 (byte offset)
(sys.gc::gc-write32 #x00003204 #x3B170100) ; addi r24, r23, 0x0100
(sys.gc::gc-write32 #x00003208 #x7F2EC02E) ; lwzx r25, r14, r24 (src word)
(sys.gc::gc-write32 #x0000320C #x3B170140) ; addi r24, r23, 0x0140
(sys.gc::gc-write32 #x00003210 #x7EAEC02E) ; lwzx r21, r14, r24 (dst word)
(sys.gc::gc-write32 #x00003214 #x7EB4B92E) ; stwx r21, r20, r23 (copy ARAM out -> MEM2 10005000h)
(sys.gc::gc-write32 #x00003218 #x7F39AA78) ; xor r25, r25, r21
(sys.gc::gc-write32 #x0000321C #x7ED6CB78) ; or r22, r22, r25
(sys.gc::gc-write32 #x00003220 #x3AF70004) ; addi r23, r23, 4
(sys.gc::gc-write32 #x00003224 #x2C170020) ; cmpwi r23, 32
(sys.gc::gc-write32 #x00003228 #x4180FFDC) ; blt cmp_loop
(sys.gc::gc-write32 #x0000322C #x3AA00001) ; li r21, 1 (assume match)
(sys.gc::gc-write32 #x00003230 #x2C160000) ; cmpwi r22, 0
(sys.gc::gc-write32 #x00003234 #x41820008) ; beq match_ok
(sys.gc::gc-write32 #x00003238 #x3AA00000) ; li r21, 0 (mismatch)
(sys.gc::gc-write32 #x0000323C #x92AE0018) ; stw r21, 0x18(r14) (MEM1 aram_match)
(sys.gc::gc-write32 #x00003240 #x3EA01000) ; lis r21, 0x1000 (TX1 req)
(sys.gc::gc-write32 #x00003244 #x62B56001) ; ori r21, r21, 0x6001
(sys.gc::gc-write32 #x00003248 #x92B10000) ; stw r21, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x0000324C #x3AA00011) ; li r21, 0x0011 (IY1 | X1)
(sys.gc::gc-write32 #x00003250 #x92B10004) ; stw r21, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003254 #x82AE0000) ; lwz r21, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003258 #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x0000325C #x4082FFF8) ; bne wait_tx1
(sys.gc::gc-write32 #x00003260 #x82AE0000) ; lwz r21, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x00003264 #x92AF0000) ; stw r21, 0x00(r15) (MEM2 ipc_irq_cnt)
(sys.gc::gc-write32 #x00003268 #x82AE0004) ; lwz r21, 0x04(r14) (last_armmsg)
(sys.gc::gc-write32 #x0000326C #x92AF0004) ; stw r21, 0x04(r15) (MEM2 msg1)
(sys.gc::gc-write32 #x00003270 #x3EC01000) ; lis r22, 0x1000 (expected TX1 ack)
(sys.gc::gc-write32 #x00003274 #x62D66101) ; ori r22, r22, 0x6101
(sys.gc::gc-write32 #x00003278 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x0000327C #x408200CC) ; bne fail
(sys.gc::gc-write32 #x00003280 #x82AE0008) ; lwz r21, 0x08(r14) (arint_cnt)
(sys.gc::gc-write32 #x00003284 #x92AF0008) ; stw r21, 0x08(r15) (MEM2 arint_cnt)
(sys.gc::gc-write32 #x00003288 #x2C150002) ; cmpwi r21, 2
(sys.gc::gc-write32 #x0000328C #x408200BC) ; bne fail
(sys.gc::gc-write32 #x00003290 #x82AE0014) ; lwz r21, 0x14(r14) (exi_sram)
(sys.gc::gc-write32 #x00003294 #x92AF000C) ; stw r21, 0x0C(r15) (MEM2 exi_sram)
(sys.gc::gc-write32 #x00003298 #x3EC0002C) ; lis r22, 0x002C (expected SRAM hdr 0x002CFFD0)
(sys.gc::gc-write32 #x0000329C #x62D6FFD0) ; ori r22, r22, 0xFFD0
(sys.gc::gc-write32 #x000032A0 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x000032A4 #x408200A4) ; bne fail
(sys.gc::gc-write32 #x000032A8 #x82AE0018) ; lwz r21, 0x18(r14) (aram_match)
(sys.gc::gc-write32 #x000032AC #x92AF0010) ; stw r21, 0x10(r15) (MEM2 aram_match)
(sys.gc::gc-write32 #x000032B0 #x2C150001) ; cmpwi r21, 1
(sys.gc::gc-write32 #x000032B4 #x40820094) ; bne fail
(sys.gc::gc-write32 #x000032B8 #x82AF0050) ; lwz r21, 0x50(r15) (arm_sha[0])
(sys.gc::gc-write32 #x000032BC #x92AF0014) ; stw r21, 0x14(r15) (ppc_sha[0])
(sys.gc::gc-write32 #x000032C0 #x3EC0CCD9) ; lis r22, 0xCCD9
(sys.gc::gc-write32 #x000032C4 #x62D6F339) ; ori r22, r22, 0xF339
(sys.gc::gc-write32 #x000032C8 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x000032CC #x4082007C) ; bne fail
(sys.gc::gc-write32 #x000032D0 #x82AF0054) ; lwz r21, 0x54(r15) (arm_sha[1])
(sys.gc::gc-write32 #x000032D4 #x92AF0018) ; stw r21, 0x18(r15) (ppc_sha[1])
(sys.gc::gc-write32 #x000032D8 #x3EC07533) ; lis r22, 0x7533
(sys.gc::gc-write32 #x000032DC #x62D6885E) ; ori r22, r22, 0x885E
(sys.gc::gc-write32 #x000032E0 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x000032E4 #x40820064) ; bne fail
(sys.gc::gc-write32 #x000032E8 #x82AF0058) ; lwz r21, 0x58(r15) (arm_sha[2])
(sys.gc::gc-write32 #x000032EC #x92AF001C) ; stw r21, 0x1C(r15) (ppc_sha[2])
(sys.gc::gc-write32 #x000032F0 #x3EC03759) ; lis r22, 0x3759
(sys.gc::gc-write32 #x000032F4 #x62D67139) ; ori r22, r22, 0x7139
(sys.gc::gc-write32 #x000032F8 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x000032FC #x4082004C) ; bne fail
(sys.gc::gc-write32 #x00003300 #x82AF005C) ; lwz r21, 0x5C(r15) (arm_sha[3])
(sys.gc::gc-write32 #x00003304 #x92AF0020) ; stw r21, 0x20(r15) (ppc_sha[3])
(sys.gc::gc-write32 #x00003308 #x3EC075B4) ; lis r22, 0x75B4
(sys.gc::gc-write32 #x0000330C #x62D63AB9) ; ori r22, r22, 0x3AB9
(sys.gc::gc-write32 #x00003310 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x00003314 #x40820034) ; bne fail
(sys.gc::gc-write32 #x00003318 #x82AF0060) ; lwz r21, 0x60(r15) (arm_sha[4])
(sys.gc::gc-write32 #x0000331C #x92AF0024) ; stw r21, 0x24(r15) (ppc_sha[4])
(sys.gc::gc-write32 #x00003320 #x3EC0EBC8) ; lis r22, 0xEBC8
(sys.gc::gc-write32 #x00003324 #x62D64689) ; ori r22, r22, 0x4689
(sys.gc::gc-write32 #x00003328 #x7C15B000) ; cmpw r21, r22
(sys.gc::gc-write32 #x0000332C #x4082001C) ; bne fail
(sys.gc::gc-write32 #x00003330 #x3AA00001) ; li r21, 1 (match)
(sys.gc::gc-write32 #x00003334 #x92AF0040) ; stw r21, 0x40(r15) (match)
(sys.gc::gc-write32 #x00003338 #x3EA0B127) ; lis r21, 0xB127 (done marker)
(sys.gc::gc-write32 #x0000333C #x62B5D00E) ; ori r21, r21, 0xD00E
(sys.gc::gc-write32 #x00003340 #x92AF0048) ; stw r21, 0x48(r15) (done marker LAST)
(sys.gc::gc-write32 #x00003344 #x48000000) ; b . (done)
(sys.gc::gc-write32 #x00003348 #x3AA00000) ; li r21, 0 (match fail)
(sys.gc::gc-write32 #x0000334C #x92AF0040) ; stw r21, 0x40(r15)
(sys.gc::gc-write32 #x00003350 #x3EA0B127) ; lis r21, 0xB127 (fail marker)
(sys.gc::gc-write32 #x00003354 #x62B5FA11) ; ori r21, r21, 0xFA11
(sys.gc::gc-write32 #x00003358 #x92AF0048) ; stw r21, 0x48(r15)
(sys.gc::gc-write32 #x0000335C #x48000000) ; b . (fail)

;; === Starlet Boot0 reset vector (FFFF0000h) -> Stage-1 internal SRAM (0D400000h) ===
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x0D400000) ; jump to Starlet SRAM code

;; === Starlet ARM926EJ-S in internal SRAM (0D400000h) ===
(starlet-sram-write32 #x0000 #xE59F016C) ; LDR R0, =HW_BASE (0x0D800000)
(starlet-sram-write32 #x0004 #xE59F516C) ; LDR R5, =MBOX_BASE (0x10004000)
(starlet-sram-write32 #x0008 #xE59F616C) ; LDR R6, =SHA_SRC (0x10005000)
(starlet-sram-write32 #x000C #xE59F716C) ; LDR R7, =EHCI_BASE (0x0D040000)
(starlet-sram-write32 #x0010 #xE59F816C) ; LDR R8, =OHCI0_BASE (0x0D050000)
(starlet-sram-write32 #x0014 #xE59F916C) ; LDR R9, =HW_SHA_BASE (0x0D030000)
(starlet-sram-write32 #x0018 #xE3A01010) ; MOV R1, #0x10 (IY1)
(starlet-sram-write32 #x001C #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0020 #xE59F2164) ; LDR R2, =HW_RESETS_REL (0xFFFFFFFF)
(starlet-sram-write32 #x0024 #xE5802194) ; STR R2, [R0, #0x194] (HW_RESETS release Broadway)
(starlet-sram-write32 #x0028 #xE590100C) ; LDR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x002C #xE3110001) ; TST R1, #1 (X1)
(starlet-sram-write32 #x0030 #x0AFFFFFC) ; BEQ poll_tx1
(starlet-sram-write32 #x0034 #xE5903000) ; LDR R3, [R0, #0x000] (HW_IPC_PPCMSG)
(starlet-sram-write32 #x0038 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x003C #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0040 #xE59F4148) ; LDR R4, =TX1_REQ (0x10006001)
(starlet-sram-write32 #x0044 #xE1530004) ; CMP R3, R4
(starlet-sram-write32 #x0048 #x1A000048) ; BNE fail_arm
(starlet-sram-write32 #x004C #xE5972000) ; LDR R2, [R7, #0x00] (EHCI CAPLENGTH/HCIVERSION)
(starlet-sram-write32 #x0050 #xE5852064) ; STR R2, [R5, #0x64] (arm_ehci_cap LE)
(starlet-sram-write32 #x0054 #xE3A02002) ; MOV R2, #2 (EHCI HCRESET)
(starlet-sram-write32 #x0058 #xE5872010) ; STR R2, [R7, #0x10] (EHCI USBCMD reset)
(starlet-sram-write32 #x005C #xE5972010) ; LDR R2, [R7, #0x10] (EHCI USBCMD after reset)
(starlet-sram-write32 #x0060 #xE5852068) ; STR R2, [R5, #0x68] (arm_ehci_cmd LE)
(starlet-sram-write32 #x0064 #xE5982000) ; LDR R2, [R8, #0x00] (OHCI0 HcRevision)
(starlet-sram-write32 #x0068 #xE585206C) ; STR R2, [R5, #0x6C] (arm_ohci_rev LE)
(starlet-sram-write32 #x006C #xE3A02001) ; MOV R2, #1 (OHCI0 HCR)
(starlet-sram-write32 #x0070 #xE5882008) ; STR R2, [R8, #0x08] (OHCI0 HcCommandStatus reset)
(starlet-sram-write32 #x0074 #xE5982008) ; LDR R2, [R8, #0x08] (OHCI0 HcCommandStatus after reset)
(starlet-sram-write32 #x0078 #xE5852070) ; STR R2, [R5, #0x70] (arm_ohci_cmdsts LE)
(starlet-sram-write32 #x007C #xE3A02080) ; MOV R2, #0x80 (SHA pad byte -> BE 80 00 00 00)
(starlet-sram-write32 #x0080 #xE5862020) ; STR R2, [R6, #0x20]
(starlet-sram-write32 #x0084 #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x0088 #xE5862024) ; STR R2, [R6, #0x24]
(starlet-sram-write32 #x008C #xE5862028) ; STR R2, [R6, #0x28]
(starlet-sram-write32 #x0090 #xE586202C) ; STR R2, [R6, #0x2C]
(starlet-sram-write32 #x0094 #xE5862030) ; STR R2, [R6, #0x30]
(starlet-sram-write32 #x0098 #xE5862034) ; STR R2, [R6, #0x34]
(starlet-sram-write32 #x009C #xE5862038) ; STR R2, [R6, #0x38]
(starlet-sram-write32 #x00A0 #xE59F20EC) ; LDR R2, =SHA_LEN_256_BE (0x00010000)
(starlet-sram-write32 #x00A4 #xE586203C) ; STR R2, [R6, #0x3C] (BE 256 bits)
(starlet-sram-write32 #x00A8 #xE59F20E8) ; LDR R2, =SHA_H0 (0x67452301)
(starlet-sram-write32 #x00AC #xE5892008) ; STR R2, [R9, #0x08] (SHA_H0)
(starlet-sram-write32 #x00B0 #xE59F20E4) ; LDR R2, =SHA_H1 (0xEFCDAB89)
(starlet-sram-write32 #x00B4 #xE589200C) ; STR R2, [R9, #0x0C] (SHA_H1)
(starlet-sram-write32 #x00B8 #xE59F20E0) ; LDR R2, =SHA_H2 (0x98BADCFE)
(starlet-sram-write32 #x00BC #xE5892010) ; STR R2, [R9, #0x10] (SHA_H2)
(starlet-sram-write32 #x00C0 #xE59F20DC) ; LDR R2, =SHA_H3 (0x10325476)
(starlet-sram-write32 #x00C4 #xE5892014) ; STR R2, [R9, #0x14] (SHA_H3)
(starlet-sram-write32 #x00C8 #xE59F20D8) ; LDR R2, =SHA_H4 (0xC3D2E1F0)
(starlet-sram-write32 #x00CC #xE5892018) ; STR R2, [R9, #0x18] (SHA_H4)
(starlet-sram-write32 #x00D0 #xE5896004) ; STR R6, [R9, #0x04] (HW_SHA_SRC)
(starlet-sram-write32 #x00D4 #xE59F20D0) ; LDR R2, =SHA_CTRL (0x80000000)
(starlet-sram-write32 #x00D8 #xE5892000) ; STR R2, [R9, #0x00] (HW_SHA_CTRL EXEC|1blk)
(starlet-sram-write32 #x00DC #xE5992008) ; LDR R2, [R9, #0x08] (read H0)
(starlet-sram-write32 #x00E0 #xE022C862) ; bswap R2 (EOR)
(starlet-sram-write32 #x00E4 #xE3CCC8FF) ; bswap R2 (BIC)
(starlet-sram-write32 #x00E8 #xE1A02462) ; bswap R2 (ROR #8)
(starlet-sram-write32 #x00EC #xE022242C) ; bswap R2 (EOR LSR #8)
(starlet-sram-write32 #x00F0 #xE5852050) ; STR R2, [R5, #0x50] (arm_sha[0] BE)
(starlet-sram-write32 #x00F4 #xE599200C) ; LDR R2, [R9, #0x0C] (read H1)
(starlet-sram-write32 #x00F8 #xE022C862) ; bswap R2 (EOR)
(starlet-sram-write32 #x00FC #xE3CCC8FF) ; bswap R2 (BIC)
(starlet-sram-write32 #x0100 #xE1A02462) ; bswap R2 (ROR #8)
(starlet-sram-write32 #x0104 #xE022242C) ; bswap R2 (EOR LSR #8)
(starlet-sram-write32 #x0108 #xE5852054) ; STR R2, [R5, #0x54] (arm_sha[1] BE)
(starlet-sram-write32 #x010C #xE5992010) ; LDR R2, [R9, #0x10] (read H2)
(starlet-sram-write32 #x0110 #xE022C862) ; bswap R2 (EOR)
(starlet-sram-write32 #x0114 #xE3CCC8FF) ; bswap R2 (BIC)
(starlet-sram-write32 #x0118 #xE1A02462) ; bswap R2 (ROR #8)
(starlet-sram-write32 #x011C #xE022242C) ; bswap R2 (EOR LSR #8)
(starlet-sram-write32 #x0120 #xE5852058) ; STR R2, [R5, #0x58] (arm_sha[2] BE)
(starlet-sram-write32 #x0124 #xE5992014) ; LDR R2, [R9, #0x14] (read H3)
(starlet-sram-write32 #x0128 #xE022C862) ; bswap R2 (EOR)
(starlet-sram-write32 #x012C #xE3CCC8FF) ; bswap R2 (BIC)
(starlet-sram-write32 #x0130 #xE1A02462) ; bswap R2 (ROR #8)
(starlet-sram-write32 #x0134 #xE022242C) ; bswap R2 (EOR LSR #8)
(starlet-sram-write32 #x0138 #xE585205C) ; STR R2, [R5, #0x5C] (arm_sha[3] BE)
(starlet-sram-write32 #x013C #xE5992018) ; LDR R2, [R9, #0x18] (read H4)
(starlet-sram-write32 #x0140 #xE022C862) ; bswap R2 (EOR)
(starlet-sram-write32 #x0144 #xE3CCC8FF) ; bswap R2 (BIC)
(starlet-sram-write32 #x0148 #xE1A02462) ; bswap R2 (ROR #8)
(starlet-sram-write32 #x014C #xE022242C) ; bswap R2 (EOR LSR #8)
(starlet-sram-write32 #x0150 #xE5852060) ; STR R2, [R5, #0x60] (arm_sha[4] BE)
(starlet-sram-write32 #x0154 #xE59F2054) ; LDR R2, =TX1_ACK (0x10006101)
(starlet-sram-write32 #x0158 #xE5802008) ; STR R2, [R0, #0x008] (HW_IPC_ARMMSG)
(starlet-sram-write32 #x015C #xE3A02014) ; MOV R2, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0160 #xE580200C) ; STR R2, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0164 #xE59F2048) ; LDR R2, =ARM_DONE (0xCAFEBABE)
(starlet-sram-write32 #x0168 #xE5852074) ; STR R2, [R5, #0x74] (arm_done LE)
(starlet-sram-write32 #x016C #xEAFFFFFE) ; B . (halt)
(starlet-sram-write32 #x0170 #xEAFFFFFE) ; B . (fail)
(starlet-sram-write32 #x0174 #x0D800000) ; .word 0x0D800000 ; HW_BASE
(starlet-sram-write32 #x0178 #x10004000) ; .word 0x10004000 ; MBOX_BASE
(starlet-sram-write32 #x017C #x10005000) ; .word 0x10005000 ; SHA_SRC
(starlet-sram-write32 #x0180 #x0D040000) ; .word 0x0D040000 ; EHCI_BASE
(starlet-sram-write32 #x0184 #x0D050000) ; .word 0x0D050000 ; OHCI0_BASE
(starlet-sram-write32 #x0188 #x0D030000) ; .word 0x0D030000 ; HW_SHA_BASE
(starlet-sram-write32 #x018C #xFFFFFFFF) ; .word 0xFFFFFFFF ; HW_RESETS_REL
(starlet-sram-write32 #x0190 #x10006001) ; .word 0x10006001 ; TX1_REQ
(starlet-sram-write32 #x0194 #x00010000) ; .word 0x00010000 ; SHA_LEN_256_BE
(starlet-sram-write32 #x0198 #x67452301) ; .word 0x67452301 ; SHA_H0
(starlet-sram-write32 #x019C #xEFCDAB89) ; .word 0xEFCDAB89 ; SHA_H1
(starlet-sram-write32 #x01A0 #x98BADCFE) ; .word 0x98BADCFE ; SHA_H2
(starlet-sram-write32 #x01A4 #x10325476) ; .word 0x10325476 ; SHA_H3
(starlet-sram-write32 #x01A8 #xC3D2E1F0) ; .word 0xC3D2E1F0 ; SHA_H4
(starlet-sram-write32 #x01AC #x80000000) ; .word 0x80000000 ; SHA_CTRL
(starlet-sram-write32 #x01B0 #x10006101) ; .word 0x10006101 ; TX1_ACK
(starlet-sram-write32 #x01B4 #xCAFEBABE) ; .word 0xCAFEBABE ; ARM_DONE

(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  ;; Bounded coupled dual-CPU execution until Broadway writes MEM2 done marker 0xB127D00E.
  (loop while (and (< steps 1600)
                   (/= (sys.gc::gc-read32 #x10004048) #xB127D00E))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "exi: sram=~8,'0X~%"
          (sys.gc::gc-read32 #x1000400C))
  (format t "aram-irq: cnt=~D match=~D last-pi=~8,'0X last-csr=~4,'0X end-pi=~8,'0X end-csr=~4,'0X pend=~D~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x0000400C)
          (sys.gc::gc-read32 #x00004010)
          (sys.gc::gc-read32 #x0C003000)
          (sys.gc::dsp-read16 #x0A)
          (if (sys.gc::pi-pending-p) 1 0))
  (format t "ipc: irq-cnt=~D msg1=~8,'0X rst-before=~D rst-after=~D arm-done=~8,'0X ppc-done=~8,'0X match=~D~%"
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004004)
          rst-before
          (if (sys.gc::hw-ppc-in-reset-p) 1 0)
          (mem-read 32 #x10004074 :le)
          (sys.gc::gc-read32 #x10004048)
          (sys.gc::gc-read32 #x10004040))
  (format t "usb: ehci-cap=~8,'0X ehci-cmd=~8,'0X ohci-rev=~8,'0X ohci-cmdsts=~8,'0X~%"
          (mem-read 32 #x10004064 :le)
          (mem-read 32 #x10004068 :le)
          (mem-read 32 #x1000406C :le)
          (mem-read 32 #x10004070 :le))
  (format t "sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024))
  (format t "mem-sync: arm-h0=~8,'0X ppc-h0=~8,'0X arm-h4=~8,'0X ppc-h4=~8,'0X~%"
          (sys.gc::gc-read32 #x10004050)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004060)
          (sys.gc::gc-read32 #x10004024))
  (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*)
  (format t "lle-batch127: done~%"))
