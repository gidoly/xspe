;;;; wii_hle_batch117.lisp - Wii HLE/MLE/LLE Batch 117: Live Broadway PPC32
;;;; Audio Interface (AI) + DSP AID DMA (AIDINT 0x500 IRQ) + CP FIFO integration.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 (00004000h..000040FFh), AID DMA buffer (00005000h..000050FFh),
;; and MEM2 (10004000h..100040FFh) mailboxes.
(dotimes (i 64)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x00005000 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0))

;; Seed 32-byte MEM1 AID DMA source buffer at 0x00005000.
(dotimes (i 8)
  (gc-write32 (+ #x00005000 (ash i 2)) (+ #x11002200 i)))

;; Clear initial PI_INTSR causes (keep +rsw-up+ = 00010000h) and mask all IRQs.
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write32 #x0C003004 0)

;; === Exception vector 0x500: External Interrupt (real mode, MSR.IR=0 DR=0 EE=0) ===
(gc-write32 #x00000500 #x7D000026) ; mfcr r8
(gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (PI MMIO PA)
(gc-write32 #x00000508 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000050C #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(gc-write32 #x00000510 #x71690040) ; andi. r9, r11, 0x0040 (PI +int-dsp+)
(gc-write32 #x00000514 #x4182002C) ; beq done_irq (0x0540)
(gc-write32 #x00000518 #x916C0004) ; stw r11, 0x04(r12) (save last_pi_intsr)
(gc-write32 #x0000051C #x3D400C00) ; lis r10, 0x0C00
(gc-write32 #x00000520 #x614A5000) ; ori r10, r10, 0x5000 (DSP MMIO PA)
(gc-write32 #x00000524 #xA12A000A) ; lhz r9, 0x0A(r10) (DSP_CSR)
(gc-write32 #x00000528 #x912C0008) ; stw r9, 0x08(r12) (save last_dsp_csr)
(gc-write32 #x0000052C #x3920001C) ; li r9, 0x001C (HALT | W1C AIDINT | AIDINTMSK)
(gc-write32 #x00000530 #xB12A000A) ; sth r9, 0x0A(r10) (ack DSP_CSR.AIDINT)
(gc-write32 #x00000534 #x812C0000) ; lwz r9, 0x00(r12) (aid_irq_cnt)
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
(gc-write32 #x00003120 #x3E40CD00) ; lis r18, 0xCD00
(gc-write32 #x00003124 #x62526C00) ; ori r18, r18, 0x6C00 (AI MMIO VA, Hollywood)
(gc-write32 #x00003128 #x3E60CC00) ; lis r19, 0xCC00 (CP MMIO VA)
;; (a) Program AI (0xCD006C00): AI_CONTROL = PSTAT|AISFR(48kHz), AI_VOLUME = 0xABCD
(gc-write32 #x0000312C #x39200003) ; li r9, 0x0003
(gc-write32 #x00003130 #x91320000) ; stw r9, 0x00(r18) (AI_CONTROL)
(gc-write32 #x00003134 #x39200000) ; li r9, 0x0000
(gc-write32 #x00003138 #x6129ABCD) ; ori r9, r9, 0xABCD
(gc-write32 #x0000313C #x91320004) ; stw r9, 0x04(r18) (AI_VOLUME)
(gc-write32 #x00003140 #x81320000) ; lwz r9, 0x00(r18) (read back AI_CONTROL)
(gc-write32 #x00003144 #x912E000C) ; stw r9, 0x0C(r14) (save ai_cr)
(gc-write32 #x00003148 #x81320004) ; lwz r9, 0x04(r18) (read back AI_VOLUME)
(gc-write32 #x0000314C #x912E0010) ; stw r9, 0x10(r14) (save ai_vr)
;; (b) Enable PI_INTMR (+int-dsp+ = 0x0040) and DSP_CSR (HALT | AIDINTMSK = 0x0014),
;;     start DSP AID DMA (MEM1 0x00005000, 1 block = 32 bytes), wait for AIDINT IRQ.
(gc-write32 #x00003150 #x39200040) ; li r9, 0x0040 (+int-dsp+)
(gc-write32 #x00003154 #x91300004) ; stw r9, 0x04(r16) (PI_INTMR)
(gc-write32 #x00003158 #x39200014) ; li r9, 0x0014 (HALT | AIDINTMSK)
(gc-write32 #x0000315C #xB131000A) ; sth r9, 0x0A(r17) (DSP_CSR)
(gc-write32 #x00003160 #x39200000) ; li r9, 0x0000
(gc-write32 #x00003164 #xB1310030) ; sth r9, 0x30(r17) (AID_START_H)
(gc-write32 #x00003168 #x39205000) ; li r9, 0x5000
(gc-write32 #x0000316C #xB1310032) ; sth r9, 0x32(r17) (AID_START_L)
(gc-write32 #x00003170 #x39200000) ; li r9, 0x0000
(gc-write32 #x00003174 #x61298001) ; ori r9, r9, 0x8001 (EN | 1 block)
(gc-write32 #x00003178 #xB1310036) ; sth r9, 0x36(r17) (AID_CONTROL)
(gc-write32 #x0000317C #x812E0000) ; lwz r9, 0x00(r14) (aid_irq_cnt)
(gc-write32 #x00003180 #x2C090001) ; cmpwi r9, 1
(gc-write32 #x00003184 #x4180FFF8) ; blt wait_aid (0x317C)
(gc-write32 #x00003188 #x39200000) ; li r9, 0x0000
(gc-write32 #x0000318C #xB1310036) ; sth r9, 0x36(r17) (disable AID_CONTROL)
;; (c) Program CP FIFO pointers (0xCC000020..0xCC00003A) and read back + CP_SR.
(gc-write32 #x00003190 #x39200000) ; li r9, 0x0000
(gc-write32 #x00003194 #xB1330020) ; sth r9, 0x20(r19) (CP_BASE_LO)
(gc-write32 #x00003198 #x39200010) ; li r9, 0x0010
(gc-write32 #x0000319C #xB1330022) ; sth r9, 0x22(r19) (CP_BASE_HI)
(gc-write32 #x000031A0 #x39200000) ; li r9, 0x0000
(gc-write32 #x000031A4 #x6129FFE0) ; ori r9, r9, 0xFFE0
(gc-write32 #x000031A8 #xB1330024) ; sth r9, 0x24(r19) (CP_END_LO)
(gc-write32 #x000031AC #x39200010) ; li r9, 0x0010
(gc-write32 #x000031B0 #xB1330026) ; sth r9, 0x26(r19) (CP_END_HI)
(gc-write32 #x000031B4 #x39200000) ; li r9, 0x0000
(gc-write32 #x000031B8 #x61298000) ; ori r9, r9, 0x8000
(gc-write32 #x000031BC #xB1330028) ; sth r9, 0x28(r19) (CP_HI_LO)
(gc-write32 #x000031C0 #x39200000) ; li r9, 0x0000
(gc-write32 #x000031C4 #xB133002A) ; sth r9, 0x2A(r19) (CP_HI_HI)
(gc-write32 #x000031C8 #x39204000) ; li r9, 0x4000
(gc-write32 #x000031CC #xB133002C) ; sth r9, 0x2C(r19) (CP_LO_LO)
(gc-write32 #x000031D0 #x39200000) ; li r9, 0x0000
(gc-write32 #x000031D4 #xB133002E) ; sth r9, 0x2E(r19) (CP_LO_HI)
(gc-write32 #x000031D8 #x39200040) ; li r9, 0x0040
(gc-write32 #x000031DC #xB1330034) ; sth r9, 0x34(r19) (CP_WPTR_LO)
(gc-write32 #x000031E0 #x39200010) ; li r9, 0x0010
(gc-write32 #x000031E4 #xB1330036) ; sth r9, 0x36(r19) (CP_WPTR_HI)
(gc-write32 #x000031E8 #x39200020) ; li r9, 0x0020
(gc-write32 #x000031EC #xB1330038) ; sth r9, 0x38(r19) (CP_RPTR_LO)
(gc-write32 #x000031F0 #x39200010) ; li r9, 0x0010
(gc-write32 #x000031F4 #xB133003A) ; sth r9, 0x3A(r19) (CP_RPTR_HI)
;; Read back CP registers (hi << 16 | lo) and CP_SR
(gc-write32 #x000031F8 #xA1330022) ; lhz r9, 0x22(r19) (CP_BASE_HI)
(gc-write32 #x000031FC #x5529801E) ; slwi r9, r9, 16
(gc-write32 #x00003200 #xA1530020) ; lhz r10, 0x20(r19) (CP_BASE_LO)
(gc-write32 #x00003204 #x7D295378) ; or r9, r9, r10
(gc-write32 #x00003208 #x912E0014) ; stw r9, 0x14(r14) (save cp_base)
(gc-write32 #x0000320C #xA1330026) ; lhz r9, 0x26(r19) (CP_END_HI)
(gc-write32 #x00003210 #x5529801E) ; slwi r9, r9, 16
(gc-write32 #x00003214 #xA1530024) ; lhz r10, 0x24(r19) (CP_END_LO)
(gc-write32 #x00003218 #x7D295378) ; or r9, r9, r10
(gc-write32 #x0000321C #x912E0018) ; stw r9, 0x18(r14) (save cp_end)
(gc-write32 #x00003220 #xA133002A) ; lhz r9, 0x2A(r19) (CP_HI_HI)
(gc-write32 #x00003224 #x5529801E) ; slwi r9, r9, 16
(gc-write32 #x00003228 #xA1530028) ; lhz r10, 0x28(r19) (CP_HI_LO)
(gc-write32 #x0000322C #x7D295378) ; or r9, r9, r10
(gc-write32 #x00003230 #x912E001C) ; stw r9, 0x1C(r14) (save cp_hi)
(gc-write32 #x00003234 #xA133002E) ; lhz r9, 0x2E(r19) (CP_LO_HI)
(gc-write32 #x00003238 #x5529801E) ; slwi r9, r9, 16
(gc-write32 #x0000323C #xA153002C) ; lhz r10, 0x2C(r19) (CP_LO_LO)
(gc-write32 #x00003240 #x7D295378) ; or r9, r9, r10
(gc-write32 #x00003244 #x912E0020) ; stw r9, 0x20(r14) (save cp_lo)
(gc-write32 #x00003248 #xA1330036) ; lhz r9, 0x36(r19) (CP_WPTR_HI)
(gc-write32 #x0000324C #x5529801E) ; slwi r9, r9, 16
(gc-write32 #x00003250 #xA1530034) ; lhz r10, 0x34(r19) (CP_WPTR_LO)
(gc-write32 #x00003254 #x7D295378) ; or r9, r9, r10
(gc-write32 #x00003258 #x912E0024) ; stw r9, 0x24(r14) (save cp_wptr)
(gc-write32 #x0000325C #xA133003A) ; lhz r9, 0x3A(r19) (CP_RPTR_HI)
(gc-write32 #x00003260 #x5529801E) ; slwi r9, r9, 16
(gc-write32 #x00003264 #xA1530038) ; lhz r10, 0x38(r19) (CP_RPTR_LO)
(gc-write32 #x00003268 #x7D295378) ; or r9, r9, r10
(gc-write32 #x0000326C #x912E0028) ; stw r9, 0x28(r14) (save cp_rptr)
(gc-write32 #x00003270 #xA1330000) ; lhz r9, 0x00(r19) (CP_SR)
(gc-write32 #x00003274 #x912E002C) ; stw r9, 0x2C(r14) (save cp_sr)
;; (d) Mirror results to MEM2 and write done marker 0xB117D00E LAST.
(gc-write32 #x00003278 #x812E0000) ; lwz r9, 0x00(r14) (aid_irq_cnt)
(gc-write32 #x0000327C #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x00003280 #x812E000C) ; lwz r9, 0x0C(r14) (ai_cr)
(gc-write32 #x00003284 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x00003288 #x812E0010) ; lwz r9, 0x10(r14) (ai_vr)
(gc-write32 #x0000328C #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x00003290 #x812E0014) ; lwz r9, 0x14(r14) (cp_base)
(gc-write32 #x00003294 #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x00003298 #x812E0018) ; lwz r9, 0x18(r14) (cp_end)
(gc-write32 #x0000329C #x912F0010) ; stw r9, 0x10(r15)
(gc-write32 #x000032A0 #x812E0024) ; lwz r9, 0x24(r14) (cp_wptr)
(gc-write32 #x000032A4 #x912F0014) ; stw r9, 0x14(r15)
(gc-write32 #x000032A8 #x812E0028) ; lwz r9, 0x28(r14) (cp_rptr)
(gc-write32 #x000032AC #x912F0018) ; stw r9, 0x18(r15)
(gc-write32 #x000032B0 #x812E002C) ; lwz r9, 0x2C(r14) (cp_sr)
(gc-write32 #x000032B4 #x912F001C) ; stw r9, 0x1C(r15)
(gc-write32 #x000032B8 #x3D20B117) ; lis r9, 0xB117
(gc-write32 #x000032BC #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x000032C0 #x912E0030) ; stw r9, 0x30(r14) (MEM1 done)
(gc-write32 #x000032C4 #x912F0020) ; stw r9, 0x20(r15) (MEM2 done - LAST)
(gc-write32 #x000032C8 #x48000000) ; b .

;; Execute Broadway PPC32 with MSR.EE|IR|DR until MEM2 done marker appears.
;; Use cpi=100 so ev-aid (121500 cycles at 48 kHz) fires within bounded iterations.
(let ((cpu *cpu*))
  (setf (ppu-pc cpu) #x80003100
        (ppu-npc cpu) #x80003100
        (ppu-msr cpu) #x00008030
        (aref (ppu-gpr cpu) 0) 0)
  (dotimes (i 2500)
    (when (/= (gc-read32 #x10004020) #xB117D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 100)
          (setq *now* (+ *now* 100)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((aid-cnt  (gc-read32 #x00004000))
        (pi-last  (gc-read32 #x00004004))
        (csr-last (gc-read32 #x00004008))
        (ai-cr    (gc-read32 #x0000400C))
        (ai-vr    (gc-read32 #x00004010))
        (cp-base  (gc-read32 #x00004014))
        (cp-end   (gc-read32 #x00004018))
        (cp-hi    (gc-read32 #x0000401C))
        (cp-lo    (gc-read32 #x00004020))
        (cp-wptr  (gc-read32 #x00004024))
        (cp-rptr  (gc-read32 #x00004028))
        (cp-sr    (gc-read32 #x0000402C))
        (m1-done  (gc-read32 #x00004030))
        (m2-cnt   (gc-read32 #x10004000))
        (m2-aicr  (gc-read32 #x10004004))
        (m2-aivr  (gc-read32 #x10004008))
        (m2-base  (gc-read32 #x1000400C))
        (m2-end   (gc-read32 #x10004010))
        (m2-wptr  (gc-read32 #x10004014))
        (m2-rptr  (gc-read32 #x10004018))
        (m2-cpsr  (gc-read32 #x1000401C))
        (m2-done  (gc-read32 #x10004020))
        (pi-end   (gc-read32 #x0C003000))
        (csr-end  (dsp-read16 #x0A))
        (pend     (if (pi-pending-p) 1 0)))
    (declare (type u32 aid-cnt pi-last csr-last ai-cr ai-vr
                   cp-base cp-end cp-hi cp-lo cp-wptr cp-rptr cp-sr m1-done
                   m2-cnt m2-aicr m2-aivr m2-base m2-end m2-wptr m2-rptr m2-cpsr m2-done
                   pi-end pend)
             (type u16 csr-end))
    (format t "ai: cr ~8,'0X vr ~8,'0X~%" ai-cr ai-vr)
    (format t "aid-irq: cnt ~D last-pi ~8,'0X last-csr ~4,'0X end-pi ~8,'0X end-csr ~4,'0X pend ~D~%"
            aid-cnt pi-last csr-last pi-end csr-end pend)
    (format t "cp: base ~8,'0X end ~8,'0X hi ~8,'0X lo ~8,'0X wptr ~8,'0X rptr ~8,'0X sr ~4,'0X~%"
            cp-base cp-end cp-hi cp-lo cp-wptr cp-rptr cp-sr)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~4,'0X/~8,'0X~%"
            m1-done m2-cnt m2-aicr m2-aivr m2-base m2-end m2-wptr m2-rptr m2-cpsr m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch117: done~%")
