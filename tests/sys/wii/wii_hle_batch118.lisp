;;;; wii_hle_batch118.lisp - Wii HLE/MLE/LLE Batch 118: Live Broadway PPC32
;;;; Exception Vectors: Program/Trap (0x700), FPU Unavailable (0x800), and
;;;; Paired-Singles FPU Arithmetic (HID2.PSE/LSQE, ps_add, ps_mul).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.
;;;; Note: DSI (0x300) on unmapped BATs is not tested here because sys/gc/bus.lisp
;;;;       bat-miss intentionally halts (*gc-stop* = 3) while the page table walk
;;;;       is undescribed.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 mailbox (00004000h..000040FFh), FP input buffer (00005000h..000050FFh),
;; and MEM2 mailbox (10004000h..100040FFh).
(dotimes (i 64)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x00005000 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0))

;; Seed IEEE-754 single-precision float inputs at MEM1 0x00005000:
;; 1.5f, 2.5f, 3.0f, 4.0f
(gc-write32 #x00005000 #x3FC00000)
(gc-write32 #x00005004 #x40200000)
(gc-write32 #x00005008 #x40400000)
(gc-write32 #x0000500C #x40800000)

;; === Exception vector 0x700: Program / Trap (real mode, MSR.IR=0 DR=0 EE=0) ===
(gc-write32 #x00000700 #x7D5A02A6) ; mfspr r10, SRR0
(gc-write32 #x00000704 #x7D7B02A6) ; mfspr r11, SRR1
(gc-write32 #x00000708 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000070C #x914C0004) ; stw r10, 0x04(r12) (save prog_srr0)
(gc-write32 #x00000710 #x916C0008) ; stw r11, 0x08(r12) (save prog_srr1)
(gc-write32 #x00000714 #x812C0000) ; lwz r9, 0x00(r12) (prog_cnt)
(gc-write32 #x00000718 #x39290001) ; addi r9, r9, 1
(gc-write32 #x0000071C #x912C0000) ; stw r9, 0x00(r12)
(gc-write32 #x00000720 #x394A0004) ; addi r10, r10, 4 (advance past trap insn)
(gc-write32 #x00000724 #x7D5A03A6) ; mtspr SRR0, r10
(gc-write32 #x00000728 #x4C000064) ; rfi

;; === Exception vector 0x800: FPU Unavailable (real mode, MSR.IR=0 DR=0 EE=0) ===
(gc-write32 #x00000800 #x7D5A02A6) ; mfspr r10, SRR0
(gc-write32 #x00000804 #x7D7B02A6) ; mfspr r11, SRR1
(gc-write32 #x00000808 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000080C #x914C0010) ; stw r10, 0x10(r12) (save fpunavail_srr0)
(gc-write32 #x00000810 #x916C0014) ; stw r11, 0x14(r12) (save fpunavail_srr1)
(gc-write32 #x00000814 #x812C000C) ; lwz r9, 0x0C(r12) (fpunavail_cnt)
(gc-write32 #x00000818 #x39290001) ; addi r9, r9, 1
(gc-write32 #x0000081C #x912C000C) ; stw r9, 0x0C(r12)
(gc-write32 #x00000820 #x616B2000) ; ori r11, r11, 0x2000 (enable MSR.FP in SRR1)
(gc-write32 #x00000824 #x7D7B03A6) ; mtspr SRR1, r11 (leave SRR0 unchanged to retry)
(gc-write32 #x00000828 #x4C000064) ; rfi

;; === Main Broadway PPC32 routine at VA 0x80003100 (PA 0x00003100, MSR.EE|IR|DR, FP=0) ===
(gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000
(gc-write32 #x00003104 #x61CE4000) ; ori r14, r14, 0x4000 (MEM1 mailbox VA)
(gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(gc-write32 #x0000310C #x61EF4000) ; ori r15, r15, 0x4000 (MEM2 mailbox VA)
(gc-write32 #x00003110 #x3E008000) ; lis r16, 0x8000
(gc-write32 #x00003114 #x62105000) ; ori r16, r16, 0x5000 (FP input buffer VA)
;; (a) Execute unconditional trap -> triggers 0x700 Program Exception, resumes at 0x8000311C.
(gc-write32 #x00003118 #x7FE00008) ; tw 31, r0, r0
;; (b) Execute FP load with MSR.FP=0 -> triggers 0x800 FP Unavailable, enables FP, retries.
(gc-write32 #x0000311C #xC0300000) ; lfs f1, 0(r16) (1.5f)
(gc-write32 #x00003120 #xC0500004) ; lfs f2, 4(r16) (2.5f)
(gc-write32 #x00003124 #xFC61102A) ; fadd f3, f1, f2 (4.0f = 40800000h)
(gc-write32 #x00003128 #xD06E0018) ; stfs f3, 0x18(r14)
;; (c) Enable Broadway Paired-Singles (HID2.LSQE | HID2.PSE = A0000000h) and compute ps_add/ps_mul.
(gc-write32 #x0000312C #x3D20A000) ; lis r9, 0xA000
(gc-write32 #x00003130 #x7D38E3A6) ; mtspr HID2 (920), r9
(gc-write32 #x00003134 #xE0900000) ; psq_l f4, 0(r16), 0, 0 (1.5f, 2.5f)
(gc-write32 #x00003138 #xE0B00008) ; psq_l f5, 8(r16), 0, 0 (3.0f, 4.0f)
(gc-write32 #x0000313C #x10C4282A) ; ps_add f6, f4, f5 (4.5f, 6.5f)
(gc-write32 #x00003140 #x10E40172) ; ps_mul f7, f4, f5 (4.5f, 10.0f)
(gc-write32 #x00003144 #xF0CE001C) ; psq_st f6, 0x1C(r14), 0, 0 (40900000h, 40D00000h)
(gc-write32 #x00003148 #xF0EE0024) ; psq_st f7, 0x24(r14), 0, 0 (40900000h, 41200000h)
;; (d) Mirror results to MEM2 and write done marker 0xB118D00E LAST.
(gc-write32 #x0000314C #x812E0000) ; lwz r9, 0x00(r14) (prog_cnt)
(gc-write32 #x00003150 #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x00003154 #x812E000C) ; lwz r9, 0x0C(r14) (fpunavail_cnt)
(gc-write32 #x00003158 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x0000315C #x812E0018) ; lwz r9, 0x18(r14) (fadd_res)
(gc-write32 #x00003160 #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x00003164 #x812E001C) ; lwz r9, 0x1C(r14) (psadd0)
(gc-write32 #x00003168 #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x0000316C #x812E0020) ; lwz r9, 0x20(r14) (psadd1)
(gc-write32 #x00003170 #x912F0010) ; stw r9, 0x10(r15)
(gc-write32 #x00003174 #x812E0024) ; lwz r9, 0x24(r14) (psmul0)
(gc-write32 #x00003178 #x912F0014) ; stw r9, 0x14(r15)
(gc-write32 #x0000317C #x812E0028) ; lwz r9, 0x28(r14) (psmul1)
(gc-write32 #x00003180 #x912F0018) ; stw r9, 0x18(r15)
(gc-write32 #x00003184 #x3D20B118) ; lis r9, 0xB118
(gc-write32 #x00003188 #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x0000318C #x912E002C) ; stw r9, 0x2C(r14) (MEM1 done)
(gc-write32 #x00003190 #x912F001C) ; stw r9, 0x1C(r15) (MEM2 done - LAST)
(gc-write32 #x00003194 #x48000000) ; b .

;; Execute Broadway PPC32 starting with MSR.EE|IR|DR = 0x8030 (MSR.FP=0).
(let ((cpu *cpu*))
  (setf (ppu-pc cpu) #x80003100
        (ppu-npc cpu) #x80003100
        (ppu-msr cpu) #x00008030
        (aref (ppu-gpr cpu) 0) 0)
  (dotimes (i 500)
    (when (/= (gc-read32 #x1000401C) #xB118D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((prog-cnt   (gc-read32 #x00004000))
        (prog-srr0  (gc-read32 #x00004004))
        (prog-srr1  (gc-read32 #x00004008))
        (fpu-cnt    (gc-read32 #x0000400C))
        (fpu-srr0   (gc-read32 #x00004010))
        (fpu-srr1   (gc-read32 #x00004014))
        (fadd-res   (gc-read32 #x00004018))
        (psadd0     (gc-read32 #x0000401C))
        (psadd1     (gc-read32 #x00004020))
        (psmul0     (gc-read32 #x00004024))
        (psmul1     (gc-read32 #x00004028))
        (m1-done    (gc-read32 #x0000402C))
        (m2-prog    (gc-read32 #x10004000))
        (m2-fpu     (gc-read32 #x10004004))
        (m2-fadd    (gc-read32 #x10004008))
        (m2-psadd0  (gc-read32 #x1000400C))
        (m2-psadd1  (gc-read32 #x10004010))
        (m2-psmul0  (gc-read32 #x10004014))
        (m2-psmul1  (gc-read32 #x10004018))
        (m2-done    (gc-read32 #x1000401C))
        (msr-end    (ppu-msr cpu)))
    (declare (type u32 prog-cnt prog-srr0 prog-srr1 fpu-cnt fpu-srr0 fpu-srr1
                   fadd-res psadd0 psadd1 psmul0 psmul1 m1-done
                   m2-prog m2-fpu m2-fadd m2-psadd0 m2-psadd1 m2-psmul0 m2-psmul1 m2-done
                   msr-end))
    (format t "prog-exc: cnt ~D srr0 ~8,'0X srr1 ~8,'0X~%"
            prog-cnt prog-srr0 prog-srr1)
    (format t "fpunavail-exc: cnt ~D srr0 ~8,'0X srr1 ~8,'0X msr-end ~8,'0X~%"
            fpu-cnt fpu-srr0 fpu-srr1 msr-end)
    (format t "fp-arith: fadd ~8,'0X ps-add ~8,'0X/~8,'0X ps-mul ~8,'0X/~8,'0X~%"
            fadd-res psadd0 psadd1 psmul0 psmul1)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~D/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X~%"
            m1-done m2-prog m2-fpu m2-fadd m2-psadd0 m2-psadd1 m2-psmul0 m2-psmul1 m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch118: done~%")
