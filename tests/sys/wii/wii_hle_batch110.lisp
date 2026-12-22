;;;; wii_hle_batch110.lisp - Wii HLE/MLE/LLE Batch 110: Live Broadway PPC32 GX WGP
;;;; (BP 0x48 SET_TOKEN_INT + BP 0x45 DRAWDONE), PE Token/Finish 0x500 IRQs,
;;;; VI MEM2 XFB (TFBL POFF=1) + DI0 IRQ, and DSP mailbox round-trip + DSP_CSR IRQ.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 (00004000h) and MEM2 (10004000h) mailbox regions.
(dotimes (i 16)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0))

;; Clear initial PI_INTSR causes (keep +rsw-up+ = 00010000h) and mask all IRQs.
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write32 #x0C003004 0)

;; === Exception vector 0x500: External Interrupt (real mode, MSR.IR=0 DR=0 EE=0) ===
;; Dispatches on PI_INTSR bits: PE_TOKEN (0x0200), PE_FINISH (0x0400), VI (0x0100), DSP (0x0040).
;; Preserves CR across handler via r8; uses r9-r12 (main uses r14-r17).
(gc-write32 #x00000500 #x7D000026) ; mfcr r8
(gc-write32 #x00000504 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(gc-write32 #x00000508 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000050C #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR)
(gc-write32 #x00000510 #x916C0018) ; stw r11, 0x18(r12) (save last PI_INTSR)
(gc-write32 #x00000514 #x812C001C) ; lwz r9, 0x1C(r12) (total_irqs)
(gc-write32 #x00000518 #x39290001) ; addi r9, r9, 1
(gc-write32 #x0000051C #x912C001C) ; stw r9, 0x1C(r12)
;; PE_TOKEN (0x0200)
(gc-write32 #x00000520 #x71690200) ; andi. r9, r11, 0x0200
(gc-write32 #x00000524 #x41820020) ; beq skip_tok (0x544)
(gc-write32 #x00000528 #xA12A100E) ; lhz r9, 0x100E(r10) (PE_TOKEN)
(gc-write32 #x0000052C #x912C0010) ; stw r9, 0x10(r12) (save pe_token_val)
(gc-write32 #x00000530 #x39200007) ; li r9, 0x0007 (TOK_EN|FIN_EN|TOK_W1C)
(gc-write32 #x00000534 #xB12A100A) ; sth r9, 0x100A(r10) (W1C PE_SR TOKEN)
(gc-write32 #x00000538 #x812C0000) ; lwz r9, 0x00(r12) (pe_tok_cnt)
(gc-write32 #x0000053C #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000540 #x912C0000) ; stw r9, 0x00(r12)
;; skip_tok: PE_FINISH (0x0400)
(gc-write32 #x00000544 #x71690400) ; andi. r9, r11, 0x0400
(gc-write32 #x00000548 #x41820018) ; beq skip_fin (0x560)
(gc-write32 #x0000054C #x3920000B) ; li r9, 0x000B (TOK_EN|FIN_EN|FIN_W1C)
(gc-write32 #x00000550 #xB12A100A) ; sth r9, 0x100A(r10) (W1C PE_SR FINISH)
(gc-write32 #x00000554 #x812C0004) ; lwz r9, 0x04(r12) (pe_fin_cnt)
(gc-write32 #x00000558 #x39290001) ; addi r9, r9, 1
(gc-write32 #x0000055C #x912C0004) ; stw r9, 0x04(r12)
;; skip_fin: VI (0x0100)
(gc-write32 #x00000560 #x71690100) ; andi. r9, r11, 0x0100
(gc-write32 #x00000564 #x41820018) ; beq skip_vi (0x57C)
(gc-write32 #x00000568 #x39201001) ; li r9, 0x1001 (IR_INT=0, IR_MASK=1, VCT=1)
(gc-write32 #x0000056C #xB12A2030) ; sth r9, 0x2030(r10) (clear VI DI0 IR_INT)
(gc-write32 #x00000570 #x812C0008) ; lwz r9, 0x08(r12) (vi_cnt)
(gc-write32 #x00000574 #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000578 #x912C0008) ; stw r9, 0x08(r12)
;; skip_vi: DSP (0x0040)
(gc-write32 #x0000057C #x71690040) ; andi. r9, r11, 0x0040
(gc-write32 #x00000580 #x4182002C) ; beq done_irq (0x5AC)
(gc-write32 #x00000584 #xA12A5004) ; lhz r9, 0x5004(r10) (DSP DMBH)
(gc-write32 #x00000588 #x5529801E) ; slwi r9, r9, 16
(gc-write32 #x0000058C #xA16A5006) ; lhz r11, 0x5006(r10) (DSP DMBL, pop FIFO)
(gc-write32 #x00000590 #x7D295B78) ; or r9, r9, r11
(gc-write32 #x00000594 #x912C0014) ; stw r9, 0x14(r12) (save dsp_mail_rx)
(gc-write32 #x00000598 #x39200180) ; li r9, 0x0180 (DSPINTMSK|DSPINT W1C)
(gc-write32 #x0000059C #xB12A500A) ; sth r9, 0x500A(r10) (W1C DSP_CSR DSPINT)
(gc-write32 #x000005A0 #x812C000C) ; lwz r9, 0x0C(r12) (dsp_cnt)
(gc-write32 #x000005A4 #x39290001) ; addi r9, r9, 1
(gc-write32 #x000005A8 #x912C000C) ; stw r9, 0x0C(r12)
;; done_irq:
(gc-write32 #x000005AC #x7D0FF120) ; mtcrf 0xFF, r8
(gc-write32 #x000005B0 #x4C000064) ; rfi

;; === Main Broadway PPC32 routine at VA 0x80003100 (PA 0x00003100, MSR.IR|DR|EE) ===
(gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000
(gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MEM1 mailbox VA)
(gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(gc-write32 #x0000310C #x61EF4000) ; ori r15, r15, 0x4000 (MEM2 mailbox VA)
(gc-write32 #x00003110 #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA via DBAT1)
(gc-write32 #x00003114 #x62118000) ; ori r17, r16, 0x8000 (WGP VA 0xCC008000)
;; (a) Enable PE_SR (TOKEN+FINISH) and PI_INTMR (PE_FIN|PE_TOK|VI|DSP = 0x0740)
(gc-write32 #x00003118 #x39200003) ; li r9, 0x0003
(gc-write32 #x0000311C #xB130100A) ; sth r9, 0x100A(r16) (PE_SR)
(gc-write32 #x00003120 #x39200740) ; li r9, 0x0740
(gc-write32 #x00003124 #x91303004) ; stw r9, 0x3004(r16) (PI_INTMR)
;; Write GX BP 0x48 (SET_TOKEN_INT 0x1234) through WGP
(gc-write32 #x00003128 #x39200061) ; li r9, 0x61 (GX BP opcode)
(gc-write32 #x0000312C #x99310000) ; stb r9, 0(r17)
(gc-write32 #x00003130 #x3D204800) ; lis r9, 0x4800
(gc-write32 #x00003134 #x61291234) ; ori r9, r9, 0x1234 (BP 0x48 token 0x1234)
(gc-write32 #x00003138 #x91310000) ; stw r9, 0(r17)
;; Write GX BP 0x45 (DRAWDONE) through WGP
(gc-write32 #x0000313C #x39200061) ; li r9, 0x61 (GX BP opcode)
(gc-write32 #x00003140 #x99310000) ; stb r9, 0(r17)
(gc-write32 #x00003144 #x3D204500) ; lis r9, 0x4500
(gc-write32 #x00003148 #x61290002) ; ori r9, r9, 0x0002 (BP 0x45 DrawDone)
(gc-write32 #x0000314C #x91310000) ; stw r9, 0(r17)
;; Wait for PE Token and PE Finish 0x500 IRQs
(gc-write32 #x00003150 #x812E0000) ; poll_tok: lwz r9, 0x00(r14)
(gc-write32 #x00003154 #x2C090000) ; cmpwi r9, 0
(gc-write32 #x00003158 #x4182FFF8) ; beq poll_tok
(gc-write32 #x0000315C #x812E0004) ; poll_fin: lwz r9, 0x04(r14)
(gc-write32 #x00003160 #x2C090000) ; cmpwi r9, 0
(gc-write32 #x00003164 #x4182FFF8) ; beq poll_fin
;; (b) Program VI XFB base in MEM2 (0x10100000 -> TFBL POFF=1 | 0x00808000 = 0x10808000) and DI0 IRQ
(gc-write32 #x00003168 #x39201080) ; li r9, 0x1080
(gc-write32 #x0000316C #xB130201C) ; sth r9, 0x201C(r16) (VI_TFBL hi)
(gc-write32 #x00003170 #x60098000) ; ori r9, r0, 0x8000
(gc-write32 #x00003174 #xB130201E) ; sth r9, 0x201E(r16) (VI_TFBL lo)
(gc-write32 #x00003178 #x39200001) ; li r9, 0x0001
(gc-write32 #x0000317C #xB1302032) ; sth r9, 0x2032(r16) (VI_DI0 lo)
(gc-write32 #x00003180 #x60099001) ; ori r9, r0, 0x9001 (IR_INT|IR_MASK|VCT=1)
(gc-write32 #x00003184 #xB1302030) ; sth r9, 0x2030(r16) (VI_DI0 hi -> PI VI IRQ)
;; Wait for VI 0x500 IRQ
(gc-write32 #x00003188 #x812E0008) ; poll_vi: lwz r9, 0x08(r14)
(gc-write32 #x0000318C #x2C090000) ; cmpwi r9, 0
(gc-write32 #x00003190 #x4182FFF8) ; beq poll_vi
;; (c) DSP mailbox round-trip with DSPINTMSK enabled (0xCDD10002 -> reply 0xDCD10003 + DSP IRQ)
(gc-write32 #x00003194 #x39200104) ; li r9, 0x0104 (DSPINTMSK | HALT)
(gc-write32 #x00003198 #xB130500A) ; sth r9, 0x500A(r16) (DSP_CSR)
(gc-write32 #x0000319C #x6009CDD1) ; ori r9, r0, 0xCDD1
(gc-write32 #x000031A0 #xB1305000) ; sth r9, 0x5000(r16) (DSP_CMBH)
(gc-write32 #x000031A4 #x39200002) ; li r9, 0x0002
(gc-write32 #x000031A8 #xB1305002) ; sth r9, 0x5002(r16) (DSP_CMBL -> triggers 0xDCD10003 + DSP IRQ)
;; Wait for DSP 0x500 IRQ
(gc-write32 #x000031AC #x812E000C) ; poll_dsp: lwz r9, 0x0C(r14)
(gc-write32 #x000031B0 #x2C090000) ; cmpwi r9, 0
(gc-write32 #x000031B4 #x4182FFF8) ; beq poll_dsp
;; (d) Mirror final results to MEM2 and write done marker LAST
(gc-write32 #x000031B8 #x812E0000) ; lwz r9, 0x00(r14) (pe_tok_cnt)
(gc-write32 #x000031BC #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x000031C0 #x812E0004) ; lwz r9, 0x04(r14) (pe_fin_cnt)
(gc-write32 #x000031C4 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x000031C8 #x812E0008) ; lwz r9, 0x08(r14) (vi_cnt)
(gc-write32 #x000031CC #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x000031D0 #x812E000C) ; lwz r9, 0x0C(r14) (dsp_cnt)
(gc-write32 #x000031D4 #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x000031D8 #x812E0010) ; lwz r9, 0x10(r14) (pe_token_val)
(gc-write32 #x000031DC #x912F0010) ; stw r9, 0x10(r15)
(gc-write32 #x000031E0 #x812E0014) ; lwz r9, 0x14(r14) (dsp_mail_rx)
(gc-write32 #x000031E4 #x912F0014) ; stw r9, 0x14(r15)
(gc-write32 #x000031E8 #x812E001C) ; lwz r9, 0x1C(r14) (total_irqs)
(gc-write32 #x000031EC #x912F0018) ; stw r9, 0x18(r15)
(gc-write32 #x000031F0 #x3D20B110) ; lis r9, 0xB110
(gc-write32 #x000031F4 #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x000031F8 #x912E0020) ; stw r9, 0x20(r14) (MEM1 done)
(gc-write32 #x000031FC #x912F001C) ; stw r9, 0x1C(r15) (MEM2 done - LAST)
(gc-write32 #x00003200 #x48000000) ; b .

;; Execute Broadway PPC32 with MSR.EE|IR|DR until MEM2 done marker appears.
(let ((cpu *cpu*))
  (setf (ppu-pc cpu) #x80003100
        (ppu-npc cpu) #x80003100
        (ppu-msr cpu) #x00008030
        (aref (ppu-gpr cpu) 0) 0)
  (dotimes (i 500)
    (when (/= (gc-read32 #x1000401C) #xB110D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((tok-cnt (gc-read32 #x00004000))
        (fin-cnt (gc-read32 #x00004004))
        (vi-cnt  (gc-read32 #x00004008))
        (dsp-cnt (gc-read32 #x0000400C))
        (tok-val (gc-read32 #x00004010))
        (dsp-rx  (gc-read32 #x00004014))
        (pi-last (gc-read32 #x00004018))
        (tot-irq (gc-read32 #x0000401C))
        (m1-done (gc-read32 #x00004020))
        (m2-tok  (gc-read32 #x10004000))
        (m2-fin  (gc-read32 #x10004004))
        (m2-vi   (gc-read32 #x10004008))
        (m2-dsp  (gc-read32 #x1000400C))
        (m2-tval (gc-read32 #x10004010))
        (m2-rx   (gc-read32 #x10004014))
        (m2-tot  (gc-read32 #x10004018))
        (m2-done (gc-read32 #x1000401C))
        (pe-sr   (gc-read16 #x0C00100A))
        (pe-tok  (gc-read16 #x0C00100E))
        (xfb-pa  (vi-xfb-address 0))
        (di0-hi  (gc-read16 #x0C002030))
        (dsp-csr (gc-read16 #x0C00500A))
        (pi-end  (gc-read32 #x0C003000))
        (pend    (if (pi-pending-p) 1 0)))
    (declare (type u32 tok-cnt fin-cnt vi-cnt dsp-cnt tok-val dsp-rx pi-last tot-irq m1-done
                   m2-tok m2-fin m2-vi m2-dsp m2-tval m2-rx m2-tot m2-done
                   xfb-pa pi-end pend)
             (type u16 pe-sr pe-tok di0-hi dsp-csr))
    (format t "pe-irq: tok ~D fin ~D val ~4,'0X reg ~4,'0X sr ~4,'0X~%"
            tok-cnt fin-cnt tok-val pe-tok pe-sr)
    (format t "vi-irq: cnt ~D xfb ~8,'0X di0 ~4,'0X~%"
            vi-cnt xfb-pa di0-hi)
    (format t "dsp-irq: cnt ~D rx ~8,'0X csr ~4,'0X~%"
            dsp-cnt dsp-rx dsp-csr)
    (format t "pi-end: total ~D last ~8,'0X sr ~8,'0X pend ~D~%"
            tot-irq pi-last pi-end pend)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~D/~D/~D/~4,'0X/~8,'0X/~D/~8,'0X~%"
            m1-done m2-tok m2-fin m2-vi m2-dsp m2-tval m2-rx m2-tot m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch110: done~%")
