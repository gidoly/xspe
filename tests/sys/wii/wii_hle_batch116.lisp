;;;; wii_hle_batch116.lisp - Wii HLE/MLE/LLE Batch 116: Live Broadway PPC32
;;;; EXI RTC/SRAM + SI controller poll + DSP ARAM-DMA (ARINT 0x500 IRQ) integration.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 (00004000h..000041FFh) and MEM2 (10004000h..100040FFh) mailboxes & buffers.
(dotimes (i 64)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x00004100 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0))

;; Seed 32-byte MEM1 ARAM DMA source pattern at 0x00004100 and sentinel at 0x00004140.
(gc-write32 #x00004100 #xCAFEBABE)
(gc-write32 #x00004104 #x11223344)
(gc-write32 #x00004108 #x55667788)
(gc-write32 #x0000410C #x99AABBCC)
(gc-write32 #x00004110 #xDEADBEEF)
(gc-write32 #x00004114 #x01234567)
(gc-write32 #x00004118 #x89ABCDEF)
(gc-write32 #x0000411C #xF0E1D2C3)
(dotimes (i 8)
  (gc-write32 (+ #x00004140 (ash i 2)) #xDEADBEEF))

;; Clear initial PI_INTSR causes (keep +rsw-up+ = 00010000h) and mask all IRQs.
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write32 #x0C003004 0)

;; === Exception vector 0x500: External Interrupt (real mode, MSR.IR=0 DR=0 EE=0) ===
(gc-write32 #x00000500 #x7D000026) ; mfcr r8
(gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (PI MMIO PA)
(gc-write32 #x00000508 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000050C #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(gc-write32 #x00000510 #x71690040) ; andi. r9, r11, 0x0040 (PI +int-dsp+)
(gc-write32 #x00000514 #x4182002C) ; beq done_irq
(gc-write32 #x00000518 #x916C0004) ; stw r11, 0x04(r12) (save last_pi_intsr)
(gc-write32 #x0000051C #x3D400C00) ; lis r10, 0x0C00
(gc-write32 #x00000520 #x614A5000) ; ori r10, r10, 0x5000 (DSP MMIO PA)
(gc-write32 #x00000524 #xA12A000A) ; lhz r9, 0x0A(r10) (DSP_CSR)
(gc-write32 #x00000528 #x912C0008) ; stw r9, 0x08(r12) (save last_dsp_csr)
(gc-write32 #x0000052C #x39200064) ; li r9, 0x0064 (HALT | ARINTMSK | W1C ARINT)
(gc-write32 #x00000530 #xB12A000A) ; sth r9, 0x0A(r10) (ack DSP_CSR.ARINT)
(gc-write32 #x00000534 #x812C0000) ; lwz r9, 0x00(r12) (arint_cnt)
(gc-write32 #x00000538 #x39290001) ; addi r9, r9, 1
(gc-write32 #x0000053C #x912C0000) ; stw r9, 0x00(r12)
(gc-write32 #x00000540 #x7D0FF120) ; mtcrf 0xFF, r8
(gc-write32 #x00000544 #x4C000064) ; rfi

;; === Main Broadway PPC32 routine at VA 0x80003100 (PA 0x00003100, MSR.EE|IR|DR) ===
(gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000
(gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MEM1 mailbox VA)
(gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(gc-write32 #x0000310C #x61EF4000) ; ori r15, r15, 0x4000 (MEM2 mailbox VA)
(gc-write32 #x00003110 #x3E00CC00) ; lis r16, 0xCC00
(gc-write32 #x00003114 #x62103000) ; ori r16, r16, 0x3000 (PI MMIO VA)
(gc-write32 #x00003118 #x3E20CC00) ; lis r17, 0xCC00
(gc-write32 #x0000311C #x62315000) ; ori r17, r17, 0x5000 (DSP MMIO VA)
(gc-write32 #x00003120 #x3E40CC00) ; lis r18, 0xCC00
(gc-write32 #x00003124 #x62526400) ; ori r18, r18, 0x6400 (SI MMIO VA)
(gc-write32 #x00003128 #x3E60CC00) ; lis r19, 0xCC00
(gc-write32 #x0000312C #x62736800) ; ori r19, r19, 0x6800 (EXI MMIO VA)
;; (a) EXI ch0 dev1 immediate read: RTC (0x800000) and SRAM header (0x800004)
(gc-write32 #x00003130 #x39200130) ; li r9, 0x0130 (CS1 | CLK=3)
(gc-write32 #x00003134 #x91330000) ; stw r9, 0x00(r19) (EXI0_CSR)
(gc-write32 #x00003138 #x3D202000) ; lis r9, 0x2000 (cmd: read 0x800000 RTC)
(gc-write32 #x0000313C #x91330010) ; stw r9, 0x10(r19) (EXI0_DATA)
(gc-write32 #x00003140 #x39200035) ; li r9, 0x0035 (TSTART | RW=write | TLEN=4)
(gc-write32 #x00003144 #x9133000C) ; stw r9, 0x0C(r19) (EXI0_CR)
(gc-write32 #x00003148 #x39200031) ; li r9, 0x0031 (TSTART | RW=read | TLEN=4)
(gc-write32 #x0000314C #x9133000C) ; stw r9, 0x0C(r19) (EXI0_CR)
(gc-write32 #x00003150 #x81330010) ; lwz r9, 0x10(r19) (EXI0_DATA = RTC word)
(gc-write32 #x00003154 #x912E000C) ; stw r9, 0x0C(r14) (save exi_rtc)
(gc-write32 #x00003158 #x39200031) ; li r9, 0x0031 (TSTART | RW=read | TLEN=4)
(gc-write32 #x0000315C #x9133000C) ; stw r9, 0x0C(r19) (EXI0_CR)
(gc-write32 #x00003160 #x81330010) ; lwz r9, 0x10(r19) (EXI0_DATA = SRAM hdr)
(gc-write32 #x00003164 #x912E0010) ; stw r9, 0x10(r14) (save exi_sram)
(gc-write32 #x00003168 #x39200008) ; li r9, 0x0008 (CS=0 | W1C TCINT)
(gc-write32 #x0000316C #x91330000) ; stw r9, 0x00(r19) (EXI0_CSR deselect)
;; (b) SI controller poll setup + wait for vblank field poll + read latched status
(gc-write32 #x00003170 #x3D200040) ; lis r9, 0x0040
(gc-write32 #x00003174 #x61290300) ; ori r9, r9, 0x0300 (poll cmd=0x40 mode=3)
(gc-write32 #x00003178 #x91320000) ; stw r9, 0x00(r18) (SI_C0OUTBUF -> sets WRST)
(gc-write32 #x0000317C #x39200080) ; li r9, 0x0080 (EN0=1)
(gc-write32 #x00003180 #x91320030) ; stw r9, 0x30(r18) (SI_POLL)
(gc-write32 #x00003184 #x81320038) ; lwz r9, 0x38(r18) (SI_SR)
(gc-write32 #x00003188 #x752A1000) ; andis. r10, r9, 0x1000 (WRST bit 28)
(gc-write32 #x0000318C #x4082FFF8) ; bne wait_si_poll
(gc-write32 #x00003190 #x912E0014) ; stw r9, 0x14(r14) (save si_sr)
(gc-write32 #x00003194 #x81320004) ; lwz r9, 0x04(r18) (SI_C0INBUFH)
(gc-write32 #x00003198 #x912E0018) ; stw r9, 0x18(r14) (save si_inbufh)
;; (c) Enable PI_INTMR (+int-dsp+ = 0x0040) and DSP_CSR (HALT | ARINTMSK = 0x0044)
(gc-write32 #x0000319C #x39200040) ; li r9, 0x0040 (+int-dsp+)
(gc-write32 #x000031A0 #x91300004) ; stw r9, 0x04(r16) (PI_INTMR)
(gc-write32 #x000031A4 #x39200044) ; li r9, 0x0044 (HALT | ARINTMSK)
(gc-write32 #x000031A8 #xB131000A) ; sth r9, 0x0A(r17) (DSP_CSR)
;; ARAM DMA #1: MEM1 0x00004100 -> ARAM 0x00001000, 32 bytes
(gc-write32 #x000031AC #x39200000) ; li r9, 0x0000
(gc-write32 #x000031B0 #xB1310020) ; sth r9, 0x20(r17) (AR_DMA_MMADDR_H)
(gc-write32 #x000031B4 #x39204100) ; li r9, 0x4100
(gc-write32 #x000031B8 #xB1310022) ; sth r9, 0x22(r17) (AR_DMA_MMADDR_L)
(gc-write32 #x000031BC #x39200000) ; li r9, 0x0000
(gc-write32 #x000031C0 #xB1310024) ; sth r9, 0x24(r17) (AR_DMA_ARADDR_H)
(gc-write32 #x000031C4 #x39201000) ; li r9, 0x1000
(gc-write32 #x000031C8 #xB1310026) ; sth r9, 0x26(r17) (AR_DMA_ARADDR_L)
(gc-write32 #x000031CC #x39200000) ; li r9, 0x0000 (dir=MEM1->ARAM)
(gc-write32 #x000031D0 #xB1310028) ; sth r9, 0x28(r17) (AR_DMA_CNT_H)
(gc-write32 #x000031D4 #x39200020) ; li r9, 0x0020 (32 bytes, start DMA)
(gc-write32 #x000031D8 #xB131002A) ; sth r9, 0x2A(r17) (AR_DMA_CNT_L)
(gc-write32 #x000031DC #x812E0000) ; lwz r9, 0x00(r14) (arint_cnt)
(gc-write32 #x000031E0 #x2C090001) ; cmpwi r9, 1
(gc-write32 #x000031E4 #x4180FFF8) ; blt wait_ar1
;; ARAM DMA #2: ARAM 0x00001000 -> MEM1 0x00004140, 32 bytes
(gc-write32 #x000031E8 #x39200000) ; li r9, 0x0000
(gc-write32 #x000031EC #xB1310020) ; sth r9, 0x20(r17) (AR_DMA_MMADDR_H)
(gc-write32 #x000031F0 #x39204140) ; li r9, 0x4140
(gc-write32 #x000031F4 #xB1310022) ; sth r9, 0x22(r17) (AR_DMA_MMADDR_L)
(gc-write32 #x000031F8 #x39200000) ; li r9, 0x0000
(gc-write32 #x000031FC #xB1310024) ; sth r9, 0x24(r17) (AR_DMA_ARADDR_H)
(gc-write32 #x00003200 #x39201000) ; li r9, 0x1000
(gc-write32 #x00003204 #xB1310026) ; sth r9, 0x26(r17) (AR_DMA_ARADDR_L)
(gc-write32 #x00003208 #x39208000) ; li r9, 0x8000 (dir=ARAM->MEM1)
(gc-write32 #x0000320C #xB1310028) ; sth r9, 0x28(r17) (AR_DMA_CNT_H)
(gc-write32 #x00003210 #x39200020) ; li r9, 0x0020 (32 bytes, start DMA)
(gc-write32 #x00003214 #xB131002A) ; sth r9, 0x2A(r17) (AR_DMA_CNT_L)
(gc-write32 #x00003218 #x812E0000) ; lwz r9, 0x00(r14) (arint_cnt)
(gc-write32 #x0000321C #x2C090002) ; cmpwi r9, 2
(gc-write32 #x00003220 #x4180FFF8) ; blt wait_ar2
;; Verify 32-byte round-trip (8 words: 0x4100 vs 0x4140)
(gc-write32 #x00003224 #x39400000) ; li r10, 0 (diff accumulator)
(gc-write32 #x00003228 #x39600000) ; li r11, 0 (offset)
(gc-write32 #x0000322C #x398B0100) ; addi r12, r11, 0x0100
(gc-write32 #x00003230 #x7E8E602E) ; lwzx r20, r14, r12 (src word)
(gc-write32 #x00003234 #x398B0140) ; addi r12, r11, 0x0140
(gc-write32 #x00003238 #x7EAE602E) ; lwzx r21, r14, r12 (dst word)
(gc-write32 #x0000323C #x7E94AA78) ; xor r20, r20, r21
(gc-write32 #x00003240 #x7D4AA378) ; or r10, r10, r20
(gc-write32 #x00003244 #x396B0004) ; addi r11, r11, 4
(gc-write32 #x00003248 #x2C0B0020) ; cmpwi r11, 32
(gc-write32 #x0000324C #x4180FFE0) ; blt cmp_loop
(gc-write32 #x00003250 #x39200001) ; li r9, 1 (assume match)
(gc-write32 #x00003254 #x2C0A0000) ; cmpwi r10, 0
(gc-write32 #x00003258 #x41820008) ; beq match_ok
(gc-write32 #x0000325C #x39200000) ; li r9, 0 (mismatch)
(gc-write32 #x00003260 #x912E001C) ; stw r9, 0x1C(r14) (save aram_match)
;; (d) Mirror results to MEM2 and write done marker LAST.
(gc-write32 #x00003264 #x812E0000) ; lwz r9, 0x00(r14) (arint_cnt)
(gc-write32 #x00003268 #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x0000326C #x812E000C) ; lwz r9, 0x0C(r14) (exi_rtc)
(gc-write32 #x00003270 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x00003274 #x812E0010) ; lwz r9, 0x10(r14) (exi_sram)
(gc-write32 #x00003278 #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x0000327C #x812E0014) ; lwz r9, 0x14(r14) (si_sr)
(gc-write32 #x00003280 #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x00003284 #x812E0018) ; lwz r9, 0x18(r14) (si_inbufh)
(gc-write32 #x00003288 #x912F0010) ; stw r9, 0x10(r15)
(gc-write32 #x0000328C #x812E001C) ; lwz r9, 0x1C(r14) (aram_match)
(gc-write32 #x00003290 #x912F0014) ; stw r9, 0x14(r15)
(gc-write32 #x00003294 #x3D20B116) ; lis r9, 0xB116
(gc-write32 #x00003298 #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x0000329C #x912E0020) ; stw r9, 0x20(r14) (MEM1 done)
(gc-write32 #x000032A0 #x912F0018) ; stw r9, 0x18(r15) (MEM2 done - LAST)
(gc-write32 #x000032A4 #x48000000) ; b .

;; Execute Broadway PPC32 with MSR.EE|IR|DR until MEM2 done marker appears.
(let ((cpu *cpu*) (si-polled 0))
  (declare (type u8 si-polled))
  (setf (ppu-pc cpu) #x80003100
        (ppu-npc cpu) #x80003100
        (ppu-msr cpu) #x00008030
        (aref (ppu-gpr cpu) 0) 0)
  (dotimes (i 4000)
    (when (/= (gc-read32 #x10004018) #xB116D00E)
      (when (and (= si-polled 0) (/= *si-poll* 0))
        (setq si-polled 1)
        (si-poll-field))
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((arint-cnt (gc-read32 #x00004000))
        (pi-last   (gc-read32 #x00004004))
        (csr-last  (gc-read32 #x00004008))
        (exi-rtc   (gc-read32 #x0000400C))
        (exi-sram  (gc-read32 #x00004010))
        (si-sr     (gc-read32 #x00004014))
        (si-inbufh (gc-read32 #x00004018))
        (ar-match  (gc-read32 #x0000401C))
        (m1-done   (gc-read32 #x00004020))
        (m2-cnt    (gc-read32 #x10004000))
        (m2-rtc    (gc-read32 #x10004004))
        (m2-sram   (gc-read32 #x10004008))
        (m2-sisr   (gc-read32 #x1000400C))
        (m2-sih    (gc-read32 #x10004010))
        (m2-match  (gc-read32 #x10004014))
        (m2-done   (gc-read32 #x10004018))
        (pi-end    (gc-read32 #x0C003000))
        (csr-end   (dsp-read16 #x0A))
        (pend      (if (pi-pending-p) 1 0)))
    (declare (type u32 arint-cnt pi-last csr-last exi-rtc exi-sram
                   si-sr si-inbufh ar-match m1-done
                   m2-cnt m2-rtc m2-sram m2-sisr m2-sih m2-match m2-done
                   pi-end pend)
             (type u16 csr-end))
    (format t "exi: rtc ~8,'0X sram ~8,'0X~%" exi-rtc exi-sram)
    (format t "si: sr ~8,'0X inbufh ~8,'0X~%" si-sr si-inbufh)
    (format t "aram-irq: cnt ~D match ~D last-pi ~8,'0X last-csr ~4,'0X end-pi ~8,'0X end-csr ~4,'0X pend ~D~%"
            arint-cnt ar-match pi-last csr-last pi-end csr-end pend)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~D/~8,'0X~%"
            m1-done m2-cnt m2-rtc m2-sram m2-sisr m2-sih m2-match m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch116: done~%")
