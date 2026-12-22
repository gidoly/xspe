;;;; starlet_lle_batch143.lisp - Wii LLE Milestone Batch 143: Coupled Dual-CPU
;;;; Broadway multi-IRQ 0x500 dispatch (DSP ARAM DMA ARINT + EXI0 IPL RTC TCINT +
;;;; SI0 GC controller probe TCINT + ACR/IPC) paired with Starlet Hollywood
;;;; HW_SDHC1 (Wi-Fi SDIO slot 0D080000h) + HW_EHCI (0D040000h) + HW_OHCI0 (0D050000h)
;;;; probe/reset/status over shared MEM2.
;;;;   Starlet (ARM926EJ-S): Boot0 -> SRAM, locks HW_BOOT0, releases Broadway,
;;;;     waits for start X1 doorbell, resets/probes HW_SDHC1 (CAPS + CMD8 R7 +
;;;;     HW_ARMIRQFLAG bit 8 + W1C), HW_EHCI (HCRESET + CAPLEN/VER + HCHalted),
;;;;     and HW_OHCI0 (HCR + HcRevision + HcRhDescriptorA), writes 6-word summary
;;;;     to MEM2 10050000h, notifies Broadway via HW_IPC_ARMMSG, waits for X1 ACK.
;;;;   Broadway (PPC32): enables PI_INTMR=0x4058, starts DSP ARAM DMA (MEM1 4000h
;;;;     -> ARAM 0h, 32 bytes), reads EXI0 IPL RTC, probes SI0 controller, dispatches
;;;;     all 5 IRQs (DSP + EXI*2 + SI + IPC) in 0x500, verifies Starlet's 6-word
;;;;     MEM2 buffer, sends X1 ACK (0xB143AC00), halts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Hold Broadway in reset until Starlet locks HW_BOOT0, enables IY1, and releases HW_RESETS.
(sys.gc::hw-write32-raw #x194 #xFFFFFFCF)

;; Clear MEM2 telemetry blocks (10004000h-100041FFh) and shared buffer (10050000h-100500FFh).
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x10004000 (ash i 2)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10050000 (ash i 2)) 0))

;; Seed 32-byte ARAM DMA source buffer in MEM1 (00004000h) and zero ARAM destination.
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0)
  (mem-write 32 (+ sys.gc::+aram-base+ (ash i 2)) 0))
(sys.gc::gc-write32 #x00004000 #xD5A00143)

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
;; Dispatches DSP (0x0040), EXI (0x0010), SI (0x0008), and ACR/IPC (0x4000).
(sys.gc::gc-write32 #x00000500 #x7D000026) ; mfcr r8
(sys.gc::gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00
(sys.gc::gc-write32 #x00000508 #x3D801000) ; lis r12, 0x1000
(sys.gc::gc-write32 #x0000050C #x618C4000) ; ori r12, r12, 0x4000
(sys.gc::gc-write32 #x00000510 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(sys.gc::gc-write32 #x00000514 #x812C0040) ; lwz r9, 0x40(r12) (total_irqs)
(sys.gc::gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000051C #x912C0040) ; stw r9, 0x40(r12)
(sys.gc::gc-write32 #x00000520 #x812C0044) ; lwz r9, 0x44(r12) (pi_seen)
(sys.gc::gc-write32 #x00000524 #x716D4058) ; andi. r13, r11, 0x4058
(sys.gc::gc-write32 #x00000528 #x7D296B78) ; or r9, r9, r13
(sys.gc::gc-write32 #x0000052C #x912C0044) ; stw r9, 0x44(r12)
(sys.gc::gc-write32 #x00000530 #x71690040) ; andi. r9, r11, 0x0040 (DSP)
(sys.gc::gc-write32 #x00000534 #x41820020) ; beq chk_exi
(sys.gc::gc-write32 #x00000538 #xA12A500A) ; lhz r9, 0x500A(r10) (DSPCR)
(sys.gc::gc-write32 #x0000053C #x912C0020) ; stw r9, 0x20(r12) (dsp_cr_val)
(sys.gc::gc-write32 #x00000540 #x39200060) ; li r9, 0x0060 (ARINTMASK | ARINT W1C)
(sys.gc::gc-write32 #x00000544 #xB12A500A) ; sth r9, 0x500A(r10) (DSPCR)
(sys.gc::gc-write32 #x00000548 #x812C0008) ; lwz r9, 0x08(r12) (dsp_irq_cnt)
(sys.gc::gc-write32 #x0000054C #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000550 #x912C0008) ; stw r9, 0x08(r12)
(sys.gc::gc-write32 #x00000554 #x71690010) ; andi. r9, r11, 0x0010 (EXI)
(sys.gc::gc-write32 #x00000558 #x41820018) ; beq chk_si
(sys.gc::gc-write32 #x0000055C #x3920010C) ; li r9, 0x010C (CS1 | TCINTMASK | TCINT W1C)
(sys.gc::gc-write32 #x00000560 #x912A6800) ; stw r9, 0x6800(r10) (EXI0_CSR)
(sys.gc::gc-write32 #x00000564 #x812C000C) ; lwz r9, 0x0C(r12) (exi_irq_cnt)
(sys.gc::gc-write32 #x00000568 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x0000056C #x912C000C) ; stw r9, 0x0C(r12)
(sys.gc::gc-write32 #x00000570 #x71690008) ; andi. r9, r11, 0x0008 (SI)
(sys.gc::gc-write32 #x00000574 #x41820028) ; beq chk_ipc
(sys.gc::gc-write32 #x00000578 #x812A6434) ; lwz r9, 0x6434(r10) (SI_CSR)
(sys.gc::gc-write32 #x0000057C #x912C0018) ; stw r9, 0x18(r12) (si_csr_val)
(sys.gc::gc-write32 #x00000580 #x812A6438) ; lwz r9, 0x6438(r10) (SI_SR)
(sys.gc::gc-write32 #x00000584 #x912C001C) ; stw r9, 0x1C(r12) (si_sr_val)
(sys.gc::gc-write32 #x00000588 #x3D20C000) ; lis r9, 0xC000 (TCINT W1C | TCINTMSK)
(sys.gc::gc-write32 #x0000058C #x912A6434) ; stw r9, 0x6434(r10) (SI_CSR)
(sys.gc::gc-write32 #x00000590 #x812C0010) ; lwz r9, 0x10(r12) (si_irq_cnt)
(sys.gc::gc-write32 #x00000594 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x00000598 #x912C0010) ; stw r9, 0x10(r12)
(sys.gc::gc-write32 #x0000059C #x71694000) ; andi. r9, r11, 0x4000 (ACR/IPC)
(sys.gc::gc-write32 #x000005A0 #x4182002C) ; beq done
(sys.gc::gc-write32 #x000005A4 #x3D400D00) ; lis r10, 0x0D00
(sys.gc::gc-write32 #x000005A8 #x812A0008) ; lwz r9, 0x08(r10) (HW_IPC_ARMMSG)
(sys.gc::gc-write32 #x000005AC #x912C0004) ; stw r9, 0x04(r12)
(sys.gc::gc-write32 #x000005B0 #x39200016) ; li r9, 0x0016 (IY1 | Y1_W1C)
(sys.gc::gc-write32 #x000005B4 #x912A0004) ; stw r9, 0x04(r10) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000005B8 #x3D204000) ; lis r9, 0x4000
(sys.gc::gc-write32 #x000005BC #x912A0030) ; stw r9, 0x30(r10) (HW_PPCIRQFLAG W1C)
(sys.gc::gc-write32 #x000005C0 #x812C0000) ; lwz r9, 0x00(r12) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000005C4 #x39290001) ; addi r9, r9, 1
(sys.gc::gc-write32 #x000005C8 #x912C0000) ; stw r9, 0x00(r12)
(sys.gc::gc-write32 #x000005CC #x7D0FF120) ; mtcrf 0xFF, r8
(sys.gc::gc-write32 #x000005D0 #x4C000064) ; rfi

;; === Broadway main program (VA 0x80003100 / PA 0x00003100) ===
(sys.gc::gc-write32 #x00003100 #x3DC09000) ; lis r14, 0x9000
(sys.gc::gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (telemetry)
(sys.gc::gc-write32 #x00003108 #x3DE09005) ; lis r15, 0x9005 (shared MEM2 buf)
(sys.gc::gc-write32 #x0000310C #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO)
(sys.gc::gc-write32 #x00003110 #x3E20CD00) ; lis r17, 0xCD00 (Hollywood MMIO)
(sys.gc::gc-write32 #x00003114 #x3A604058) ; li r19, 0x4058
(sys.gc::gc-write32 #x00003118 #x92703004) ; stw r19, 0x3004(r16) (PI_INTMR)
(sys.gc::gc-write32 #x0000311C #x3E604000) ; lis r19, 0x4000
(sys.gc::gc-write32 #x00003120 #x92710034) ; stw r19, 0x34(r17) (HW_PPCIRQMASK)
(sys.gc::gc-write32 #x00003124 #x3A600040) ; li r19, 0x0040 (ARINTMASK)
(sys.gc::gc-write32 #x00003128 #xB270500A) ; sth r19, 0x500A(r16) (DSPCR)
(sys.gc::gc-write32 #x0000312C #x3A600000) ; li r19, 0x0000
(sys.gc::gc-write32 #x00003130 #xB2705020) ; sth r19, 0x5020(r16) (AR_MM_H)
(sys.gc::gc-write32 #x00003134 #x3A604000) ; li r19, 0x4000
(sys.gc::gc-write32 #x00003138 #xB2705022) ; sth r19, 0x5022(r16) (AR_MM_L)
(sys.gc::gc-write32 #x0000313C #x3A600000) ; li r19, 0x0000
(sys.gc::gc-write32 #x00003140 #xB2705024) ; sth r19, 0x5024(r16) (AR_AR_H)
(sys.gc::gc-write32 #x00003144 #xB2705026) ; sth r19, 0x5026(r16) (AR_AR_L)
(sys.gc::gc-write32 #x00003148 #xB2705028) ; sth r19, 0x5028(r16) (AR_CNT_H = MEM->ARAM)
(sys.gc::gc-write32 #x0000314C #x3A600020) ; li r19, 0x0020 (32 bytes -> start DMA)
(sys.gc::gc-write32 #x00003150 #xB270502A) ; sth r19, 0x502A(r16) (AR_CNT_L)
(sys.gc::gc-write32 #x00003154 #x3A600104) ; li r19, 0x0104 (CS1 | TCINTMASK)
(sys.gc::gc-write32 #x00003158 #x92706800) ; stw r19, 0x6800(r16) (EXI0_CSR)
(sys.gc::gc-write32 #x0000315C #x3E602000) ; lis r19, 0x2000 (IPL RTC read cmd)
(sys.gc::gc-write32 #x00003160 #x92706810) ; stw r19, 0x6810(r16) (EXI0_DATA)
(sys.gc::gc-write32 #x00003164 #x3A600035) ; li r19, 0x0035 (TSTART|RW=W|TLEN=4)
(sys.gc::gc-write32 #x00003168 #x9270680C) ; stw r19, 0x680C(r16) (EXI0_CR)
(sys.gc::gc-write32 #x0000316C #x826E000C) ; lwz r19, 0x0C(r14) (exi_irq_cnt)
(sys.gc::gc-write32 #x00003170 #x2C130001) ; cmpwi r19, 1
(sys.gc::gc-write32 #x00003174 #x4180FFF8) ; blt wait_exi1
(sys.gc::gc-write32 #x00003178 #x3A600031) ; li r19, 0x0031 (TSTART|RW=R|TLEN=4)
(sys.gc::gc-write32 #x0000317C #x9270680C) ; stw r19, 0x680C(r16) (EXI0_CR)
(sys.gc::gc-write32 #x00003180 #x826E000C) ; lwz r19, 0x0C(r14) (exi_irq_cnt)
(sys.gc::gc-write32 #x00003184 #x2C130002) ; cmpwi r19, 2
(sys.gc::gc-write32 #x00003188 #x4180FFF8) ; blt wait_exi2
(sys.gc::gc-write32 #x0000318C #x82706810) ; lwz r19, 0x6810(r16) (EXI0_DATA RTC)
(sys.gc::gc-write32 #x00003190 #x926E0014) ; stw r19, 0x14(r14) (exi_rtc_val)
(sys.gc::gc-write32 #x00003194 #x3A600000) ; li r19, 0x0000 (deselect EXI0 CS1)
(sys.gc::gc-write32 #x00003198 #x92706800) ; stw r19, 0x6800(r16) (EXI0_CSR)
(sys.gc::gc-write32 #x0000319C #x3A600000) ; li r19, 0x0000 (SI cmd 0x00)
(sys.gc::gc-write32 #x000031A0 #x92706480) ; stw r19, 0x6480(r16) (SI_IOBUF[0])
(sys.gc::gc-write32 #x000031A4 #x3E604001) ; lis r19, 0x4001 (TCINTMSK|OUT=1)
(sys.gc::gc-write32 #x000031A8 #x62730301) ; ori r19, r19, 0x0301 (IN=3|TSTART)
(sys.gc::gc-write32 #x000031AC #x92706434) ; stw r19, 0x6434(r16) (SI_CSR)
(sys.gc::gc-write32 #x000031B0 #x826E0008) ; lwz r19, 0x08(r14) (dsp_irq_cnt)
(sys.gc::gc-write32 #x000031B4 #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x000031B8 #x4182FFF8) ; beq wait_dsp
(sys.gc::gc-write32 #x000031BC #x3E60B143) ; lis r19, 0xB143
(sys.gc::gc-write32 #x000031C0 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x000031C4 #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x000031C8 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x000031CC #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x000031D0 #x826E0000) ; lwz r19, 0x00(r14) (ipc_irq_cnt)
(sys.gc::gc-write32 #x000031D4 #x2C130000) ; cmpwi r19, 0
(sys.gc::gc-write32 #x000031D8 #x4182FFF8) ; beq poll_ipc
(sys.gc::gc-write32 #x000031DC #x828F0000) ; lwz r20, 0x00(r15)
(sys.gc::gc-write32 #x000031E0 #x928E0024) ; stw r20, 0x24(r14)
(sys.gc::gc-write32 #x000031E4 #x82AF0004) ; lwz r21, 0x04(r15)
(sys.gc::gc-write32 #x000031E8 #x92AE0028) ; stw r21, 0x28(r14)
(sys.gc::gc-write32 #x000031EC #x82CF0008) ; lwz r22, 0x08(r15)
(sys.gc::gc-write32 #x000031F0 #x92CE002C) ; stw r22, 0x2C(r14)
(sys.gc::gc-write32 #x000031F4 #x82EF000C) ; lwz r23, 0x0C(r15)
(sys.gc::gc-write32 #x000031F8 #x92EE0030) ; stw r23, 0x30(r14)
(sys.gc::gc-write32 #x000031FC #x830F0010) ; lwz r24, 0x10(r15)
(sys.gc::gc-write32 #x00003200 #x930E0034) ; stw r24, 0x34(r14)
(sys.gc::gc-write32 #x00003204 #x832F0014) ; lwz r25, 0x14(r15)
(sys.gc::gc-write32 #x00003208 #x932E0038) ; stw r25, 0x38(r14)
(sys.gc::gc-write32 #x0000320C #x3E60B232) ; lis r19, 0xB232
(sys.gc::gc-write32 #x00003210 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x00003214 #x7C149800) ; cmpw r20, r19
(sys.gc::gc-write32 #x00003218 #x4082004C) ; bne send_ack
(sys.gc::gc-write32 #x0000321C #x3E60AA01) ; lis r19, 0xAA01
(sys.gc::gc-write32 #x00003220 #x7C159800) ; cmpw r21, r19
(sys.gc::gc-write32 #x00003224 #x40820040) ; bne send_ack
(sys.gc::gc-write32 #x00003228 #x3E600001) ; lis r19, 0x0001
(sys.gc::gc-write32 #x0000322C #x7C169800) ; cmpw r22, r19
(sys.gc::gc-write32 #x00003230 #x40820034) ; bne send_ack
(sys.gc::gc-write32 #x00003234 #x3E601000) ; lis r19, 0x1000
(sys.gc::gc-write32 #x00003238 #x62730001) ; ori r19, r19, 0x0001
(sys.gc::gc-write32 #x0000323C #x7C179800) ; cmpw r23, r19
(sys.gc::gc-write32 #x00003240 #x40820024) ; bne send_ack
(sys.gc::gc-write32 #x00003244 #x3E600010) ; lis r19, 0x0010
(sys.gc::gc-write32 #x00003248 #x7C189800) ; cmpw r24, r19
(sys.gc::gc-write32 #x0000324C #x40820018) ; bne send_ack
(sys.gc::gc-write32 #x00003250 #x3E601000) ; lis r19, 0x1000
(sys.gc::gc-write32 #x00003254 #x7C199800) ; cmpw r25, r19
(sys.gc::gc-write32 #x00003258 #x4082000C) ; bne send_ack
(sys.gc::gc-write32 #x0000325C #x3A600001) ; li r19, 1
(sys.gc::gc-write32 #x00003260 #x926E0048) ; stw r19, 0x48(r14) (ppc_match=1)
(sys.gc::gc-write32 #x00003264 #x3E60B143) ; lis r19, 0xB143
(sys.gc::gc-write32 #x00003268 #x6273AC00) ; ori r19, r19, 0xAC00
(sys.gc::gc-write32 #x0000326C #x92710000) ; stw r19, 0x00(r17) (HW_IPC_PPCMSG)
(sys.gc::gc-write32 #x00003270 #x3A600011) ; li r19, 0x0011 (IY1 | X1_W1S)
(sys.gc::gc-write32 #x00003274 #x92710004) ; stw r19, 0x04(r17) (HW_IPC_PPCCTRL)
(sys.gc::gc-write32 #x00003278 #x3E60B143) ; lis r19, 0xB143
(sys.gc::gc-write32 #x0000327C #x6273D00E) ; ori r19, r19, 0xD00E
(sys.gc::gc-write32 #x00003280 #x926E003C) ; stw r19, 0x3C(r14) (ppc_done)
(sys.gc::gc-write32 #x00003284 #x48000000) ; b . (halt)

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
(starlet-sram-write32 #x0070 #xE5908000) ; LDR R8, [R0, #0x000] (start msg)
(starlet-sram-write32 #x0074 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x0078 #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x007C #xE59F110C) ; LDR R1, =FFFFFFFFh
(starlet-sram-write32 #x0080 #xE5801038) ; STR R1, [R0, #0x038] (W1C HW_ARMIRQFLAG)
(starlet-sram-write32 #x0084 #xE3A01C01) ; MOV R1, #0x0100 (+hw-irq-sd1+)
(starlet-sram-write32 #x0088 #xE580103C) ; STR R1, [R0, #0x03C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x008C #xE59F4100) ; LDR R4, =SDHC1_BASE (0x0D080000)
(starlet-sram-write32 #x0090 #xE59F1108) ; LDR R1, =01000000h (SW_RESET_ALL)
(starlet-sram-write32 #x0094 #xE584102C) ; STR R1, [R4, #0x2C] (SDHC1 SW_RESET_ALL)
(starlet-sram-write32 #x0098 #xE5941040) ; LDR R1, [R4, #0x40] (SDHC1 CAPS)
(starlet-sram-write32 #x009C #xE5851000) ; STR R1, [R5, #0x00] (sdhc1_caps LE)
(starlet-sram-write32 #x00A0 #xE5831000) ; STR R1, [R3, #0x00] (MEM2+00)
(starlet-sram-write32 #x00A4 #xE3A01001) ; MOV R1, #1 (COMMAND_COMPLETE)
(starlet-sram-write32 #x00A8 #xE5841034) ; STR R1, [R4, #0x34] (INT_STATUS_EN)
(starlet-sram-write32 #x00AC #xE5841038) ; STR R1, [R4, #0x38] (INT_SIGNAL_EN)
(starlet-sram-write32 #x00B0 #xE59F10F0) ; LDR R1, =000001AAh
(starlet-sram-write32 #x00B4 #xE5841008) ; STR R1, [R4, #0x08] (SDHC1 ARG)
(starlet-sram-write32 #x00B8 #xE59F10E4) ; LDR R1, =08000000h (CMD8)
(starlet-sram-write32 #x00BC #xE584100C) ; STR R1, [R4, #0x0C] (SDHC1 CMD)
(starlet-sram-write32 #x00C0 #xE5941010) ; LDR R1, [R4, #0x10] (SDHC1 RESP0)
(starlet-sram-write32 #x00C4 #xE5851004) ; STR R1, [R5, #0x04] (sdhc1_resp0 LE)
(starlet-sram-write32 #x00C8 #xE5831004) ; STR R1, [R3, #0x04] (MEM2+04)
(starlet-sram-write32 #x00CC #xE5941030) ; LDR R1, [R4, #0x30] (SDHC1 INT_STATUS)
(starlet-sram-write32 #x00D0 #xE5851008) ; STR R1, [R5, #0x08] (sdhc1_intsts LE)
(starlet-sram-write32 #x00D4 #xE5901038) ; LDR R1, [R0, #0x038] (HW_ARMIRQFLAG -> 0x100)
(starlet-sram-write32 #x00D8 #xE585100C) ; STR R1, [R5, #0x0C] (sdhc1_irqflag LE)
(starlet-sram-write32 #x00DC #xE5831008) ; STR R1, [R3, #0x08] (MEM2+08)
(starlet-sram-write32 #x00E0 #xE3A01001) ; MOV R1, #1 (W1C COMMAND_COMPLETE)
(starlet-sram-write32 #x00E4 #xE5841030) ; STR R1, [R4, #0x30] (SDHC1 INT_STATUS W1C)
(starlet-sram-write32 #x00E8 #xE3A01C01) ; MOV R1, #0x0100 (+hw-irq-sd1+)
(starlet-sram-write32 #x00EC #xE5801038) ; STR R1, [R0, #0x038] (HW_ARMIRQFLAG W1C)
(starlet-sram-write32 #x00F0 #xE59F40A0) ; LDR R4, =EHCI_BASE (0x0D040000)
(starlet-sram-write32 #x00F4 #xE3A01002) ; MOV R1, #2 (HCRESET)
(starlet-sram-write32 #x00F8 #xE5841010) ; STR R1, [R4, #0x10] (EHCI USBCMD)
(starlet-sram-write32 #x00FC #xE5941000) ; LDR R1, [R4, #0x00] (EHCI CAPLEN/VER)
(starlet-sram-write32 #x0100 #xE5851010) ; STR R1, [R5, #0x10] (ehci_cap LE)
(starlet-sram-write32 #x0104 #xE583100C) ; STR R1, [R3, #0x0C] (MEM2+0C)
(starlet-sram-write32 #x0108 #xE5941014) ; LDR R1, [R4, #0x14] (EHCI USBSTS -> 0x1000)
(starlet-sram-write32 #x010C #xE5851014) ; STR R1, [R5, #0x14] (ehci_sts LE)
(starlet-sram-write32 #x0110 #xE5831010) ; STR R1, [R3, #0x10] (MEM2+10)
(starlet-sram-write32 #x0114 #xE59F4080) ; LDR R4, =OHCI0_BASE (0x0D050000)
(starlet-sram-write32 #x0118 #xE3A01001) ; MOV R1, #1 (HCR)
(starlet-sram-write32 #x011C #xE5841008) ; STR R1, [R4, #0x08] (OHCI0 HcCommandStatus)
(starlet-sram-write32 #x0120 #xE5941000) ; LDR R1, [R4, #0x00] (OHCI0 HcRevision)
(starlet-sram-write32 #x0124 #xE5851018) ; STR R1, [R5, #0x18] (ohci0_rev LE)
(starlet-sram-write32 #x0128 #xE5831014) ; STR R1, [R3, #0x14] (MEM2+14)
(starlet-sram-write32 #x012C #xE5941048) ; LDR R1, [R4, #0x48] (OHCI0 HcRhDescriptorA)
(starlet-sram-write32 #x0130 #xE585101C) ; STR R1, [R5, #0x1C] (ohci0_rhdesca LE)
(starlet-sram-write32 #x0134 #xE5941008) ; LDR R1, [R4, #0x08] (OHCI0 HcCommandStatus -> 0)
(starlet-sram-write32 #x0138 #xE5851020) ; STR R1, [R5, #0x20] (ohci0_cmdsts LE)
(starlet-sram-write32 #x013C #xE5803008) ; STR R3, [R0, #0x008] (HW_IPC_ARMMSG = 0x10050000)
(starlet-sram-write32 #x0140 #xE3A01014) ; MOV R1, #0x14 (IY1 | Y1_W1S)
(starlet-sram-write32 #x0144 #xE580100C) ; STR R1, [R0, #0x00C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x0148 #xE590100C) ; LDR R1, [R0, #0x00C] (poll X1 ack)
(starlet-sram-write32 #x014C #xE3110001) ; TST R1, #1
(starlet-sram-write32 #x0150 #x0AFFFFFC) ; BEQ poll_x1_ack
(starlet-sram-write32 #x0154 #xE5909000) ; LDR R9, [R0, #0x000] (HW_IPC_PPCMSG = ppc_ack)
(starlet-sram-write32 #x0158 #xE3A01011) ; MOV R1, #0x11 (IY1 | X1_W1C)
(starlet-sram-write32 #x015C #xE580100C) ; STR R1, [R0, #0x00C] (ack X1)
(starlet-sram-write32 #x0160 #xE59F2044) ; LDR R2, =CAFEBABEh
(starlet-sram-write32 #x0164 #xE5852044) ; STR R2, [R5, #0x44] (arm_done LE)
(starlet-sram-write32 #x0168 #xE5859048) ; STR R9, [R5, #0x48] (ppc_ack LE)
(starlet-sram-write32 #x016C #xEAFFFFFE) ; B . (halt)
;; Literal pool
(starlet-sram-write32 #x0180 #x0D800000) ; .word HW_BASE
(starlet-sram-write32 #x0184 #x10004100) ; .word MBOX_BASE
(starlet-sram-write32 #x0188 #x10050000) ; .word MEM2_BUF
(starlet-sram-write32 #x018C #x00001000) ; .word BOOT0_LOCK
(starlet-sram-write32 #x0190 #xFFFFFFFF) ; .word ALL_ONES
(starlet-sram-write32 #x0194 #x0D080000) ; .word SDHC1_BASE
(starlet-sram-write32 #x0198 #x0D040000) ; .word EHCI_BASE
(starlet-sram-write32 #x019C #x0D050000) ; .word OHCI0_BASE
(starlet-sram-write32 #x01A0 #x01000000) ; .word SW_RST_ALL
(starlet-sram-write32 #x01A4 #x08000000) ; .word CMD8_VAL
(starlet-sram-write32 #x01A8 #x000001AA) ; .word CMD8_ARG
(starlet-sram-write32 #x01AC #xCAFEBABE) ; .word ARM_DONE

(let ((rst-before (if (sys.gc::hw-ppc-in-reset-p) 1 0))
      (steps 0))
  (declare (type u32 rst-before steps))
  (loop while (and (< steps 4000)
                   (or (/= (sys.gc::gc-read32 #x1000403C) #xB143D00E)
                       (/= (mem-read 32 #x10004144 :le) #xCAFEBABE)))
        do (starlet-step-dual 1 4)
           (setq steps (+ steps 1)))
  (format t "sdhc1: caps=~8,'0X resp0=~8,'0X int=~8,'0X irq=~8,'0X~%"
          (mem-read 32 #x10004100 :le)
          (mem-read 32 #x10004104 :le)
          (mem-read 32 #x10004108 :le)
          (mem-read 32 #x1000410C :le))
  (format t "usb: ehci-cap=~8,'0X ehci-sts=~8,'0X ohci0-rev=~8,'0X ohci0-rh=~8,'0X ohci0-cmd=~8,'0X~%"
          (mem-read 32 #x10004110 :le)
          (mem-read 32 #x10004114 :le)
          (mem-read 32 #x10004118 :le)
          (mem-read 32 #x1000411C :le)
          (mem-read 32 #x10004120 :le))
  (format t "ppc-irq: dsp=~D dspcr=~4,'0X aram=~8,'0X exi=~D rtc=~8,'0X si=~D si-csr=~8,'0X si-sr=~8,'0X ipc=~D total=~D seen=~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x10004020)
          (mem-read 32 sys.gc::+aram-base+)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000401C)
          (sys.gc::gc-read32 #x10004000)
          (sys.gc::gc-read32 #x10004040)
          (sys.gc::gc-read32 #x10004044))
  (format t "mem2-buf: caps=~8,'0X resp0=~8,'0X irq=~8,'0X ehci-cap=~8,'0X ehci-sts=~8,'0X ohci0-rev=~8,'0X match=~D~%"
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C)
          (sys.gc::gc-read32 #x10004030)
          (sys.gc::gc-read32 #x10004034)
          (sys.gc::gc-read32 #x10004038)
          (sys.gc::gc-read32 #x10004048))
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
  (format t "lle-batch143: done~%"))
