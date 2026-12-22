;;;; wii_hle_batch119.lisp - Wii HLE/MLE/LLE Batch 119: Live Broadway PPC32
;;;; Paired-Singles Quantized GQR (u8/s16 + Scale) and HID2.PSE=0 Illegal 0x700 Recovery.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 mailbox (00004000h..000040FFh), quantized input buffer (00005000h..000050FFh),
;; and MEM2 mailbox (10004000h..100040FFh).
(dotimes (i 64)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x00005000 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0))

;; Seed quantized paired-single inputs at MEM1 0x00005000:
;; 0x5000: u8 pairs [10, 20] and [3, 4]  -> with GQR1 (u8, scale 0): (10.0, 20.0), (3.0, 4.0)
;; 0x5008: s16 pair [-8, 12]             -> with GQR2 (s16, scale 1): (-4.0, 6.0)
;; 0x500C: s16 pair [10, -6]             -> with GQR2 (s16, scale 1): (5.0, -3.0)
(gc-write32 #x00005000 #x0A140304)
(gc-write32 #x00005008 #xFFF8000C)
(gc-write32 #x0000500C #x000AFFFA)

;; === Exception vector 0x700: Program / Illegal (real mode, MSR.IR=0 DR=0 EE=0) ===
;; Checks SRR1 illegal bit (0x00080000); if set, enables HID2.LSQE|PSE (0xA0000000),
;; increments pse_fault_cnt, and leaves SRR0 unchanged to retry the faulting instruction.
(gc-write32 #x00000700 #x7D5A02A6) ; mfspr r10, SRR0
(gc-write32 #x00000704 #x7D7B02A6) ; mfspr r11, SRR1
(gc-write32 #x00000708 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000070C #x914C0004) ; stw r10, 0x04(r12) (save pse_srr0)
(gc-write32 #x00000710 #x916C0008) ; stw r11, 0x08(r12) (save pse_srr1)
(gc-write32 #x00000714 #x75690008) ; andis. r9, r11, 0x0008 (check SRR1 illegal bit)
(gc-write32 #x00000718 #x4182001C) ; beq +0x1C (0x0734 if not illegal)
(gc-write32 #x0000071C #x3D20A000) ; lis r9, 0xA000 (HID2.LSQE | HID2.PSE)
(gc-write32 #x00000720 #x7D38E3A6) ; mtspr HID2 (920), r9
(gc-write32 #x00000724 #x812C0000) ; lwz r9, 0x00(r12) (pse_fault_cnt)
(gc-write32 #x00000728 #x39290001) ; addi r9, r9, 1
(gc-write32 #x0000072C #x912C0000) ; stw r9, 0x00(r12)
(gc-write32 #x00000730 #x4C000064) ; rfi (retry faulting instruction)
(gc-write32 #x00000734 #x394A0004) ; addi r10, r10, 4 (non-illegal: advance past insn)
(gc-write32 #x00000738 #x7D5A03A6) ; mtspr SRR0, r10
(gc-write32 #x0000073C #x4C000064) ; rfi

;; === Main Broadway PPC32 routine at VA 0x80003100 (PA 0x00003100, MSR=0xA030, HID2=0) ===
(gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000
(gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MEM1 mailbox VA)
(gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(gc-write32 #x0000310C #x61EF4000) ; ori r15, r15, 0x4000 (MEM2 mailbox VA)
(gc-write32 #x00003110 #x3E008000) ; lis r16, 0x8000
(gc-write32 #x00003114 #x62105000) ; ori r16, r16, 0x5000 (input buffer VA)
;; (a) Execute ps_add with HID2.PSE=0 -> triggers 0x700 illegal, handler enables HID2 and retries.
(gc-write32 #x00003118 #x1000002A) ; ps_add f0, f0, f0
;; (b) Program GQR1 (u8, scale 0 -> 00040004h) and GQR2 (s16, scale 1 -> 01070107h).
(gc-write32 #x0000311C #x3D200004) ; lis r9, 0x0004
(gc-write32 #x00003120 #x61290004) ; ori r9, r9, 0x0004
(gc-write32 #x00003124 #x7D31E3A6) ; mtspr GQR1 (913), r9
(gc-write32 #x00003128 #x3D200107) ; lis r9, 0x0107
(gc-write32 #x0000312C #x61290107) ; ori r9, r9, 0x0107
(gc-write32 #x00003130 #x7D32E3A6) ; mtspr GQR2 (914), r9
;; Load quantized pairs from MEM1 with psq_l.
(gc-write32 #x00003134 #xE0301000) ; psq_l f1, 0(r16), 0, 1  (10.0, 20.0)
(gc-write32 #x00003138 #xE0501002) ; psq_l f2, 2(r16), 0, 1  (3.0, 4.0)
(gc-write32 #x0000313C #xE0702008) ; psq_l f3, 8(r16), 0, 2  (-4.0, 6.0)
(gc-write32 #x00003140 #xE090200C) ; psq_l f4, 12(r16), 0, 2 (5.0, -3.0)
;; Compute ps_madd, ps_sub, ps_merge01.
(gc-write32 #x00003144 #x10A118BA) ; ps_madd f5, f1, f2, f3  (26.0, 86.0)
(gc-write32 #x00003148 #x10C32028) ; ps_sub f6, f3, f4       (-9.0, 9.0)
(gc-write32 #x0000314C #x10E53460) ; ps_merge01 f7, f5, f6   (26.0, 9.0)
;; Store quantized results to MEM2 with psq_st.
(gc-write32 #x00003150 #xF0AF1010) ; psq_st f5, 0x10(r15), 0, 1 (u8:  1A 56 -> 1A560000h)
(gc-write32 #x00003154 #xF0CF2014) ; psq_st f6, 0x14(r15), 0, 2 (s16*2: -18, 18 -> FFEE0012h)
(gc-write32 #x00003158 #xF0EF2018) ; psq_st f7, 0x18(r15), 0, 2 (s16*2:  52, 18 -> 00340012h)
;; (c) Mirror fault records to MEM2 and write done marker 0xB119D00E LAST.
(gc-write32 #x0000315C #x812E0000) ; lwz r9, 0x00(r14) (pse_fault_cnt)
(gc-write32 #x00003160 #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x00003164 #x812E0004) ; lwz r9, 0x04(r14) (pse_srr0)
(gc-write32 #x00003168 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x0000316C #x812E0008) ; lwz r9, 0x08(r14) (pse_srr1)
(gc-write32 #x00003170 #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x00003174 #x3D20B119) ; lis r9, 0xB119
(gc-write32 #x00003178 #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x0000317C #x912E001C) ; stw r9, 0x1C(r14) (MEM1 done)
(gc-write32 #x00003180 #x912F001C) ; stw r9, 0x1C(r15) (MEM2 done - LAST)
(gc-write32 #x00003184 #x48000000) ; b .

;; Execute Broadway PPC32 starting with MSR.EE|FP|IR|DR = 0xA030 and HID2 = 0.
(let ((cpu *cpu*))
  (setf (ppu-pc cpu) #x80003100
        (ppu-npc cpu) #x80003100
        (ppu-msr cpu) #x0000A030
        (aref (ppu-spr cpu) 920) 0
        (aref (ppu-gpr cpu) 0) 0)
  (dotimes (i 500)
    (when (/= (gc-read32 #x1000401C) #xB119D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((pse-cnt   (gc-read32 #x00004000))
        (pse-srr0  (gc-read32 #x00004004))
        (pse-srr1  (gc-read32 #x00004008))
        (hid2-end  (aref (ppu-spr cpu) 920))
        (m1-done   (gc-read32 #x0000401C))
        (m2-cnt    (gc-read32 #x10004000))
        (m2-srr0   (gc-read32 #x10004004))
        (m2-srr1   (gc-read32 #x10004008))
        (m2-u8     (gc-read32 #x10004010))
        (m2-s16a   (gc-read32 #x10004014))
        (m2-s16b   (gc-read32 #x10004018))
        (m2-done   (gc-read32 #x1000401C)))
    (declare (type u32 pse-cnt pse-srr0 pse-srr1 hid2-end m1-done
                   m2-cnt m2-srr0 m2-srr1 m2-u8 m2-s16a m2-s16b m2-done))
    (format t "pse-exc: cnt ~D srr0 ~8,'0X srr1 ~8,'0X hid2 ~8,'0X~%"
            pse-cnt pse-srr0 pse-srr1 hid2-end)
    (format t "gqr-psq: u8-madd ~8,'0X s16-sub ~8,'0X s16-merge01 ~8,'0X~%"
            m2-u8 m2-s16a m2-s16b)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X~%"
            m1-done m2-cnt m2-srr0 m2-srr1 m2-u8 m2-s16a m2-s16b m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch119: done~%")
