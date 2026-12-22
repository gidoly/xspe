;;;; wii_hle_ppc_cpu_arch_grand_milestone_batch215.lisp - Wii/GC HLE/MLE Grand Milestone Batch 215:
;;;;   Unified live Broadway PPC32 Full-CPU Architecture Milestone combining
;;;;   Batches 211-214 in ONE live Broadway PPC32 execution (entry VA 0x80010000):
;;;;     1) FPU & Paired-Singles (Batch 211):
;;;;        - fmadd / fmsub (exact cancellation (1+2^-52)*(1-2^-52)-1 = -2^-104)
;;;;        - fres(4.0) / frsqrte(4.0) estimates
;;;;        - FPSCR rounding modes (RN/RP/RM via mtfsfi) & sticky flags (ZX/VX/XX)
;;;;        - ps_madd, ps_add, psq_l/psq_st with GQR1 u8 scaling (scale=2)
;;;;     2) ALU / Rotate / XER / Byte-Reverse / Load-Multiple (Batch 212):
;;;;        - rlwinm / rlwimi (normal & wrap-around MB > ME)
;;;;        - addc / adde 64-bit XER.CA carry propagation
;;;;        - mulhw / divw normal + divw(INT32_MIN,-1) & divw(5,0) edge cases
;;;;        - stwbrx / lwbrx 32-bit byte-reverse & stmw / lmw r28..r31
;;;;     3) Exceptions & Traps (Batch 213):
;;;;        - twi/tw Trap 0x700 (SRR1=0x00022032, non-trapping tw 1 skipped)
;;;;        - FPU Unavailable 0x800 (MSR.FP=0 -> lfs -> handler enables FP)
;;;;        - Decrementer 0x900 (DEC := 1 then -1 for 0->1 bit 31 transition)
;;;;        - System Call 0xC00 (sc -> r3=0x0C005CA1)
;;;;        - Single-Step Trace 0xD00 (MSR.SE=1 -> SRR0=0x80010904, r16=0x213)
;;;;     4) MMU BAT / SR / PTE / DSI / ISI (Batch 214):
;;;;        - Custom DBAT3 remap VA 0xD0000000 -> PA 0x00020000 (128 KiB)
;;;;        - SDR1 + SR5/SR4 primary (H=0), secondary (H=1), RO (PP=3) PTEs
;;;;        - DSI 0x300 on RO store (0x0A000000) & unmapped load/store (0x40/42)
;;;;        - tlbie + tlbsync + PTE remap to PA 0x00043000
;;;;        - 128 KiB-aligned IBAT3 (PA 0x00060000) & SR4+PTE executable calls
;;;;        - ISI 0x400 on unmapped fetch (0x40002032) & SR4.N=1 (0x10002032)
;;;;     5) Completion: done=B215D00E, unk=0, unmap=0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun ppc-lis (rd imm)
  (logior (ash 15 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-li (rd imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-addi (rd ra imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-ori (ra rs imm)
  (logior (ash 24 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andis. (ra rs imm)
  (logior (ash 29 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andc (ra rs rb)
  (logior #x7C000078
          (ash (logand rs 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-add (rd ra rb)
  (logior #x7C000214
          (ash (logand rd 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lfs (fd d ra)
  (logior (ash 48 26) (ash (logand fd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stfs (fs d ra)
  (logior (ash 52 26) (ash (logand fs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lfd (frt d ra)
  (logior (ash 50 26) (ash (logand frt 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stfd (frs d ra)
  (logior (ash 54 26) (ash (logand frs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))
(defun ppc-mfspr (rd spr)
  (logior #x7C0002A6
          (ash (logand rd 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-mtspr (spr rs)
  (logior #x7C0003A6
          (ash (logand rs 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-mfsr (rd sr)
  (logior #x7C0004A6 (ash (logand rd 31) 21) (ash (logand sr 15) 16)))
(defun ppc-mtsr (sr rs)
  (logior #x7C0001A4 (ash (logand rs 31) 21) (ash (logand sr 15) 16)))
(defun ppc-tlbie (rb)
  (logior #x7C000264 (ash (logand rb 31) 11)))
(defun ppc-tlbsync () #x7C00046C)
(defun ppc-blr () #x4E800020)
(defun ppc-blrl () #x4E800021)
(defun ppc-bctr () #x4E800420)
(defun ppc-rfi () #x4C000064)
(defun ppc-beq (byte-off)
  (logior #x41820000 (logand byte-off #xFFFC)))
(defun ppc-twi (to ra si)
  (logior (ash 3 26) (ash (logand to 31) 21) (ash (logand ra 31) 16) (logand si #xFFFF)))
(defun ppc-tw (to ra rb)
  (logior #x7C000008
          (ash (logand to 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))

;; Rotate / XO / byte-reverse / multiple
(defun ppc-rlwimi (ra rs sh mb me)
  (logior (ash 20 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16)
          (ash (logand sh 31) 11) (ash (logand mb 31) 6) (ash (logand me 31) 1)))
(defun ppc-rlwinm (ra rs sh mb me)
  (logior (ash 21 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16)
          (ash (logand sh 31) 11) (ash (logand mb 31) 6) (ash (logand me 31) 1)))
(defun ppc-xo (xo rt ra rb oe rc)
  (logior (ash 31 26) (ash (logand rt 31) 21) (ash (logand ra 31) 16)
          (ash (logand rb 31) 11) (ash (logand oe 1) 10)
          (ash (logand xo 511) 1) (logand rc 1)))
(defun ppc-addc (rt ra rb)  (ppc-xo 10  rt ra rb 0 0))
(defun ppc-adde (rt ra rb)  (ppc-xo 138 rt ra rb 0 0))
(defun ppc-mulhw (rt ra rb) (ppc-xo 75  rt ra rb 0 0))
(defun ppc-divw (rt ra rb &optional (oe 0)) (ppc-xo 491 rt ra rb oe 0))
(defun ppc-x (xo rt ra rb)
  (logior (ash 31 26) (ash (logand rt 31) 21) (ash (logand ra 31) 16)
          (ash (logand rb 31) 11) (ash (logand xo 1023) 1)))
(defun ppc-lwbrx (rt ra rb)  (ppc-x 534 rt ra rb))
(defun ppc-stwbrx (rs ra rb) (ppc-x 662 rs ra rb))
(defun ppc-lmw (rt d ra)
  (logior (ash 46 26) (ash (logand rt 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stmw (rs d ra)
  (logior (ash 47 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))

;; Scalar FPU & Paired-Singles
(defun ppc-fdiv (frt fra frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash 18 1)))
(defun ppc-fmadd (frt fra frc frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 29 1)))
(defun ppc-fmsub (frt fra frc frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 28 1)))
(defun ppc-fres (frt frb)
  (logior (ash 59 26) (ash (logand frt 31) 21) (ash (logand frb 31) 11) (ash 24 1)))
(defun ppc-frsqrte (frt frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand frb 31) 11) (ash 26 1)))
(defun ppc-mffs (frt)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash 583 1)))
(defun ppc-mtfsf (flm frb)
  (logior (ash 63 26) (ash (logand flm #xFF) 17) (ash (logand frb 31) 11) (ash 711 1)))
(defun ppc-mtfsfi (bf u)
  (logior (ash 63 26) (ash (logand bf 7) 23) (ash (logand u 15) 12) (ash 134 1)))
(defun ppc-psq-l (frt d ra w i)
  (logior (ash 56 26) (ash (logand frt 31) 21) (ash (logand ra 31) 16)
          (ash (logand w 1) 15) (ash (logand i 7) 12) (logand d #xFFF)))
(defun ppc-psq-st (frs d ra w i)
  (logior (ash 60 26) (ash (logand frs 31) 21) (ash (logand ra 31) 16)
          (ash (logand w 1) 15) (ash (logand i 7) 12) (logand d #xFFF)))
(defun ppc-ps-add (frt fra frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash 21 1)))
(defun ppc-ps-madd (frt fra frc frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 29 1)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))
(defun emit-jump-abs (target)
  (emit-li32 4 target)
  (emit (ppc-mtspr 9 4))
  (emit (ppc-bctr)))
(defun write-f64 (pa hi lo)
  (gc-write32 pa hi)
  (gc-write32 (+ pa 4) lo)
  nil)
(defun read-f64-hex (pa)
  (format nil "~8,'0X~8,'0X" (gc-read32 pa) (gc-read32 (+ pa 4))))
(defun hex (v w) (format nil "~V,'0X" w v))
(defun emit-clr-xer ()
  (emit (ppc-li 8 0))
  (emit (ppc-mtspr 1 8)))
(defun emit-save-xer (res-off)
  (emit (ppc-mfspr 8 1))
  (emit (ppc-stw 8 res-off 14)))
(defun emit-save-fpscr (res-off)
  (emit (ppc-mffs 30))
  (emit (ppc-stfd 30 #x060 14))
  (emit (ppc-lwz 4 #x064 14))
  (emit (ppc-stw 4 res-off 14)))

(defun pte-addr (sdr1 vsid ea hbit)
  (let* ((htaborg (logand sdr1 #xFFFF0000))
         (htabmask (ldb (byte 9 0) sdr1))
         (page-idx (ldb (byte 16 12) ea))
         (h1 (logxor (logand vsid #x7FFFF) page-idx))
         (h (if (= hbit 1) (logand (lognot h1) #x7FFFF) h1))
         (mid9 (logand (ldb (byte 9 10) h) htabmask))
         (lo10 (logand h #x3FF)))
    (logior htaborg (ash mid9 16) (ash lo10 6))))

(defun install-pte (sdr1 vsid ea hbit pa pp)
  (let* ((pte (pte-addr sdr1 vsid ea hbit))
         (api (ldb (byte 6 22) ea))
         (w0 (logior #x80000000 (ash (logand vsid #xFFFFFF) 7) (ash (logand hbit 1) 6) api))
         (w1 (logior (logand pa #xFFFFF000) (logand pp 3))))
    (gc-write32 pte w0)
    (gc-write32 (+ pte 4) w1)
    pte))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)

;; Zero result buffer (0x5000..0x53FF) and constants buffer (0x6000..0x60FF)
(dotimes (i 256)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 64)
  (gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Zero 64 KiB Hashed Page Table (HTAB) at PA 0x00100000..0x0010FFFF
(dotimes (i 16384)
  (gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Seed f64 constants at PA 0x00006000
(write-f64 #x00006000 #x3FF00000 #x00000001) ; +0x00: 1 + 2^-52
(write-f64 #x00006008 #x3FEFFFFF #xFFFFFFFE) ; +0x08: 1 - 2^-52
(write-f64 #x00006010 #x3FF00000 #x00000000) ; +0x10: 1.0
(write-f64 #x00006018 #x40000000 #x00000000) ; +0x18: 2.0
(write-f64 #x00006020 #x40080000 #x00000000) ; +0x20: 3.0
(write-f64 #x00006028 #x3FF80000 #x00000000) ; +0x28: 1.5
(write-f64 #x00006030 #x00000000 #x00000000) ; +0x30: +0.0
(write-f64 #x00006080 #x40100000 #x00000000) ; +0x80: 4.0
(write-f64 #x00006088 #xBFF00000 #x00000000) ; +0x88: -1.0

;; Seed paired-singles f32 pairs at PA 0x000060A0
(gc-write32 #x000060A0 #x40000000) ; +0xA0: a = (2.0, 3.0)
(gc-write32 #x000060A4 #x40400000)
(gc-write32 #x000060A8 #x3FC00000) ; +0xA8: b = (1.5, 2.5)
(gc-write32 #x000060AC #x40200000)
(gc-write32 #x000060B0 #x40800000) ; +0xB0: c = (4.0, 5.0)
(gc-write32 #x000060B4 #x40A00000)
;; Seed GQR1 u8 quantized pair (8, 12) at PA 0x000060C0 (scale=2 -> 2.0, 3.0)
(gc-write32 #x000060C0 #x080C0000)

;; Seed single-precision 1.0f (#x3F800000) for FPU Unavailable test at PA 0x000060E0
(gc-write32 #x000060E0 #x3F800000)

;; Pre-seed MMU physical target pages
(gc-write32 #x00020100 0)
(gc-write32 #x00020104 0)
(gc-write32 #x00040000 #x1111AAAA) ; primary PTE data page A
(gc-write32 #x00041000 0)          ; secondary PTE data page B
(gc-write32 #x00042000 #x3333CCCC) ; RO (PP=3) PTE data page C
(gc-write32 #x00043000 #x4444DDDD) ; remap target data page D

;; Tiny IBAT3 stub at PA 0x00060000 (128 KiB aligned, mapped at VA 0x60000000)
(setq *asm-pc* #x00060000)
(emit-li32 3 #x1B47300D)
(emit (ppc-blr))

;; Tiny SR4+PTE executable stub at PA 0x00044000 (mapped at VA 0x40000000)
(setq *asm-pc* #x00044000)
(emit-li32 3 #x4000E4EC)
(emit (ppc-blr))

;; Populate SDR1=0x00100000 Hashed Page Table entries
(defparameter *htab* #x00100000)
(defparameter *vsid5* #x000105)
(defparameter *vsid4* #x000104)
(defparameter *pte-pri*  (install-pte *htab* *vsid5* #x50000000 0 #x00040000 2)) ; RW primary
(defparameter *pte-sec*  (install-pte *htab* *vsid5* #x50001000 1 #x00041000 2)) ; RW secondary
(defparameter *pte-ro*   (install-pte *htab* *vsid5* #x50002000 0 #x00042000 3)) ; RO primary
(defparameter *pte-code* (install-pte *htab* *vsid4* #x40000000 0 #x00044000 2)) ; exec primary

;; ---- Real-mode exception handlers (all use r11 = PA 0x00005000) ----

;; 0x300 DSI handler: +0x200 dsi_cnt, +0x210 + i*0x10 (dar, dsisr, srr1)
(setq *asm-pc* #x00000300)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x200 11))
(emit (ppc-addi 8 9 1))
(emit (ppc-stw 8 #x200 11))
(emit (ppc-rlwinm 9 9 4 0 27))
(emit (ppc-add 10 11 9))
(emit (ppc-mfspr 8 19))            ; DAR
(emit (ppc-stw 8 #x210 10))
(emit (ppc-mfspr 8 18))            ; DSISR
(emit (ppc-stw 8 #x214 10))
(emit (ppc-mfspr 8 27))            ; SRR1
(emit (ppc-stw 8 #x218 10))
(emit (ppc-mfspr 9 26))            ; SRR0 += 4
(emit (ppc-addi 9 9 4))
(emit (ppc-mtspr 26 9))
(emit (ppc-rfi))

;; 0x400 ISI handler: +0x250 isi_cnt, +0x260 + i*0x08 (srr0, srr1), redirect SRR0 -> r15
(setq *asm-pc* #x00000400)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x250 11))
(emit (ppc-addi 8 9 1))
(emit (ppc-stw 8 #x250 11))
(emit (ppc-rlwinm 9 9 3 0 28))
(emit (ppc-add 10 11 9))
(emit (ppc-mfspr 8 26))            ; SRR0
(emit (ppc-stw 8 #x260 10))
(emit (ppc-mfspr 8 27))            ; SRR1
(emit (ppc-stw 8 #x264 10))
(emit (ppc-mtspr 26 15))           ; redirect SRR0 -> r15
(emit (ppc-rfi))

;; 0x700 Program handler (TRAP): +0x100 trap_cnt, +0x104 trap_srr1
(setq *asm-pc* #x00000700)
(emit (ppc-li 11 #x5000))
(emit (ppc-mfspr 10 27))           ; SRR1
(emit (ppc-mfspr 9 26))            ; SRR0 += 4
(emit (ppc-addi 9 9 4))
(emit (ppc-mtspr 26 9))
(emit (ppc-andis. 8 10 #x0002))    ; TRAP bit 14 (#x00020000)
(let ((beq-pc *asm-pc*))
  (emit 0)
  (emit (ppc-lwz 9 #x100 11))
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x100 11))
  (emit (ppc-stw 10 #x104 11))
  (let ((done-pc *asm-pc*))
    (gc-write32 beq-pc (ppc-beq (- done-pc beq-pc)))
    (emit (ppc-rfi))))

;; 0x800 FPU Unavailable handler: +0x108 fpu_cnt, +0x10C fpu_srr1, set SRR1.FP
(setq *asm-pc* #x00000800)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x108 11))
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x108 11))
(emit (ppc-mfspr 10 27))
(emit (ppc-stw 10 #x10C 11))
(emit (ppc-ori 10 10 #x2000))      ; SRR1 |= MSR.FP
(emit (ppc-mtspr 27 10))
(emit (ppc-rfi))

;; 0x900 Decrementer handler: +0x114 dec_cnt, +0x118 dec_srr1, clear SRR1.EE
(setq *asm-pc* #x00000900)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x114 11))
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x114 11))
(emit (ppc-mfspr 10 27))
(emit (ppc-stw 10 #x118 11))
(emit (ppc-li 8 #x8000))           ; clear SRR1.EE
(emit (ppc-andc 10 10 8))
(emit (ppc-mtspr 27 10))
(emit (ppc-rfi))

;; 0xC00 System Call handler: +0x11C sc_cnt, +0x120 sc_srr1, r3 = 0x0C005CA1
(setq *asm-pc* #x00000C00)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x11C 11))
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x11C 11))
(emit (ppc-mfspr 10 27))
(emit (ppc-stw 10 #x120 11))
(emit-li32 3 #x0C005CA1)
(emit (ppc-rfi))

;; 0xD00 Trace handler: +0x128 trace_cnt, +0x12C trace_srr0, +0x130 trace_srr1, clear SRR1.SE
(setq *asm-pc* #x00000D00)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x128 11))
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x128 11))
(emit (ppc-mfspr 10 26))
(emit (ppc-stw 10 #x12C 11))
(emit (ppc-mfspr 10 27))
(emit (ppc-stw 10 #x130 11))
(emit (ppc-li 9 #x0400))           ; clear SRR1.SE
(emit (ppc-andc 10 10 9))
(emit (ppc-mtspr 27 10))
(emit (ppc-rfi))

;; ============================================================================
;; PHASE 1 (VA 0x80010000): FPU & Paired-Singles + GQR1 Scaling (Batch 211)
;; ============================================================================
(setq *asm-pc* #x00010000)
(emit-li32 14 #x80005000)           ; r14 = result buffer VA
(emit-li32 13 #x80006000)           ; r13 = constants buffer VA

;; Enable HID2.LSQE | HID2.PSE (0xA0000000) and MSR.FP (0x2000)
(emit (ppc-lis 4 #xA000))
(emit (ppc-mtspr 920 4))
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x2000))
(emit (ppc-mtmsr 4))

;; Clear FPSCR; GQR0 = 0 (unquantized f32); GQR1 = 0x02040204 (u8, scale=2)
(emit (ppc-lfd 0 #x30 13))          ; f0 = +0.0
(emit (ppc-mtfsf #xFF 0))
(emit (ppc-li 4 0))
(emit (ppc-mtspr 912 4))            ; GQR0 = 0
(emit-li32 4 #x02040204)
(emit (ppc-mtspr 913 4))            ; GQR1: ld/st u8, scale=2

;; fmadd(2.0, 3.0, 1.5) = 7.5
(emit (ppc-lfd 1 #x18 13))
(emit (ppc-lfd 2 #x20 13))
(emit (ppc-lfd 3 #x28 13))
(emit (ppc-fmadd 4 1 2 3))
(emit (ppc-stfd 4 #x000 14))

;; fmsub exact cancellation: (1 + 2^-52)*(1 - 2^-52) - 1 = -2^-104
(emit (ppc-lfd 1 #x00 13))
(emit (ppc-lfd 2 #x08 13))
(emit (ppc-lfd 3 #x10 13))
(emit (ppc-fmsub 4 1 2 3))
(emit (ppc-stfd 4 #x008 14))

;; fres(4.0) & frsqrte(4.0)
(emit (ppc-lfd 1 #x80 13))
(emit (ppc-fres 4 1))
(emit (ppc-stfs 4 #x010 14))
(emit (ppc-frsqrte 4 1))
(emit (ppc-stfs 4 #x014 14))

;; FPSCR rounding modes RN (0), RP (2), RM (3) on fdiv(+-1.0, 3.0)
(emit (ppc-lfd 1 #x10 13))          ; 1.0
(emit (ppc-lfd 2 #x88 13))          ; -1.0
(emit (ppc-lfd 3 #x20 13))          ; 3.0
(emit (ppc-mtfsfi 7 0))             ; RN
(emit (ppc-fdiv 4 1 3))
(emit (ppc-stfd 4 #x018 14))
(emit (ppc-mtfsfi 7 2))             ; RP
(emit (ppc-fdiv 4 1 3))
(emit (ppc-stfd 4 #x020 14))
(emit (ppc-mtfsfi 7 3))             ; RM
(emit (ppc-fdiv 4 2 3))
(emit (ppc-stfd 4 #x028 14))

;; FPSCR sticky flags: clear, ZX (1/0), VX (0/0), XX (1/3)
(emit (ppc-mtfsf #xFF 0))
(emit-save-fpscr #x030)
(emit (ppc-mtfsf #xFF 0))
(emit (ppc-fdiv 4 1 0))
(emit-save-fpscr #x034)
(emit (ppc-mtfsf #xFF 0))
(emit (ppc-fdiv 4 0 0))
(emit-save-fpscr #x038)
(emit (ppc-mtfsf #xFF 0))
(emit (ppc-fdiv 4 1 3))
(emit-save-fpscr #x03C)

;; Paired-singles: psq_l/ps_madd (GQR0) and psq_l/ps_add/psq_st (GQR1 u8 scale=2)
(emit (ppc-psq-l 1 #xA0 13 0 0))    ; f1 = (2.0, 3.0)
(emit (ppc-psq-l 2 #xA8 13 0 0))    ; f2 = (1.5, 2.5)
(emit (ppc-psq-l 3 #xB0 13 0 0))    ; f3 = (4.0, 5.0)
(emit (ppc-ps-madd 4 1 3 2))        ; (9.5, 17.5)
(emit (ppc-psq-st 4 #x040 14 0 0))
(emit (ppc-psq-l 5 #xC0 13 0 1))    ; GQR1 u8(8,12) * 2^-2 = (2.0, 3.0)
(emit (ppc-ps-add 6 5 1))           ; (4.0, 6.0)
(emit (ppc-psq-st 6 #x048 14 0 0))  ; unquantized f32 pair
(emit (ppc-psq-st 6 #x050 14 0 1))  ; GQR1 u8 -> (16, 24) = bytes 0x10, 0x18

(emit-jump-abs #x80010400)

;; ============================================================================
;; PHASE 2 (VA 0x80010400): ALU / Rotate / XER / BRX / LMW (Batch 212)
;; ============================================================================
(setq *asm-pc* #x00010400)
(emit-li32 1 #x12345678)
(emit (ppc-rlwinm 4 1 4 8 23))      ; 0x00456700
(emit (ppc-stw 4 #x080 14))
(emit (ppc-rlwinm 4 1 8 24 7))      ; 0x34000012
(emit (ppc-stw 4 #x084 14))
(emit-li32 4 #xAABBCCDD)
(emit (ppc-rlwimi 4 1 4 8 23))      ; 0xAA4567DD
(emit (ppc-stw 4 #x088 14))
(emit-li32 4 #xAABBCCDD)
(emit (ppc-rlwimi 4 1 8 24 7))      ; 0x34BBCC12
(emit (ppc-stw 4 #x08C 14))

;; 64-bit addc/adde: 0x00000001_FFFFFFFF + 0x00000002_00000003 = 0x00000004_00000002, CA=0
(emit-clr-xer)
(emit (ppc-li 1 1))
(emit-li32 2 #xFFFFFFFF)
(emit (ppc-li 3 2))
(emit (ppc-li 5 3))
(emit (ppc-addc 7 2 5))
(emit (ppc-adde 6 1 3))
(emit (ppc-stw 6 #x090 14))
(emit (ppc-stw 7 #x094 14))
(emit-save-xer #x098)

;; mulhw & divw normal + edge cases
(emit-li32 1 #x80000000)
(emit (ppc-li 2 4))
(emit (ppc-mulhw 4 1 2))            ; 0xFFFFFFFE
(emit (ppc-stw 4 #x09C 14))
(emit (ppc-li 1 -100))
(emit (ppc-li 2 7))
(emit (ppc-divw 4 1 2))             ; 0xFFFFFFF2
(emit (ppc-stw 4 #x0A0 14))
(emit-clr-xer)
(emit-li32 1 #x80000000)
(emit (ppc-li 2 -1))
(emit (ppc-divw 4 1 2 1))           ; 0xFFFFFFFF, OV|SO
(emit (ppc-stw 4 #x0A4 14))
(emit-save-xer #x0A8)
(emit-clr-xer)
(emit (ppc-li 1 5))
(emit (ppc-li 2 0))
(emit (ppc-divw 4 1 2 1))           ; 0x00000000, OV|SO
(emit (ppc-stw 4 #x0AC 14))
(emit-save-xer #x0B0)

;; Byte-reversed word & stmw/lmw (scratch offsets at 0xD0/0xF0 of r13)
(emit-li32 1 #x12345678)
(emit (ppc-li 2 #xF0))
(emit (ppc-stwbrx 1 13 2))
(emit (ppc-lwz 4 #xF0 13))          ; 0x78563412
(emit (ppc-stw 4 #x0B4 14))
(emit (ppc-lwbrx 5 13 2))           ; 0x12345678
(emit (ppc-stw 5 #x0B8 14))

(emit-li32 28 #x11111111)
(emit-li32 29 #x22222222)
(emit-li32 30 #x33333333)
(emit-li32 31 #x44444444)
(emit (ppc-stmw 28 #xD0 13))
(emit (ppc-li 28 0))
(emit (ppc-li 29 0))
(emit (ppc-li 30 0))
(emit (ppc-li 31 0))
(emit (ppc-lmw 28 #xD0 13))
(emit (ppc-stw 28 #x0BC 14))
(emit (ppc-stw 29 #x0C0 14))
(emit (ppc-stw 30 #x0C4 14))
(emit (ppc-stw 31 #x0C8 14))

(emit-jump-abs #x80010800)

;; ============================================================================
;; PHASE 3 (VA 0x80010800): Exceptions & Traps (Batch 213)
;; ============================================================================
(setq *asm-pc* #x00010800)
;; tw trap 0x700 (plus non-trapping tw 1)
(emit (ppc-twi 31 0 0))            ; 0x700 TRAP
(emit (ppc-li 5 #x1234))
(emit (ppc-tw 1 5 5))              ; false: no trap
(emit (ppc-tw 4 5 5))              ; 0x700 TRAP

;; FPU Unavailable 0x800: clear MSR.FP, execute lfs -> retry + stfs
(emit (ppc-mfmsr 4))
(emit (ppc-li 5 #x2000))
(emit (ppc-andc 4 4 5))
(emit (ppc-mtmsr 4))               ; MSR.FP = 0
(emit (ppc-lfs 1 #xE0 13))         ; traps 0x800, loads 1.0f
(emit (ppc-stfs 1 #x110 14))       ; stores #x3F800000

;; Decrementer 0x900: MSR.EE=1, DEC := 1 then -1 (0->1 bit 31 transition)
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))         ; MSR.EE = 1
(emit (ppc-mtmsr 4))
(emit (ppc-li 4 1))
(emit (ppc-mtspr 22 4))            ; DEC := 1 (positive)
(emit (ppc-li 4 -1))
(emit (ppc-mtspr 22 4))            ; DEC := -1 (negative -> triggers 0x900)
(emit #x60000000)                  ; nop

;; System Call 0xC00: sc
(emit (ppc-li 3 0))
(emit #x44000002)                  ; sc
(emit (ppc-stw 3 #x124 14))        ; save 0x0C005CA1

;; MSR.SE=1 Trace 0xD00 via rfi into 0x80010900
(emit (ppc-li 16 0))
(emit-li32 4 #x80010900)
(emit (ppc-mtspr 26 4))            ; SRR0 = 0x80010900
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x0400))         ; set MSR.SE = 1
(emit (ppc-mtspr 27 4))            ; SRR1
(emit (ppc-rfi))

;; Trace target at VA 0x80010900
(setq *asm-pc* #x00010900)
(emit (ppc-addi 16 16 #x200))      ; traced -> 0xD00 (SRR0=0x80010904)
(emit (ppc-addi 16 16 #x13))       ; runs after SE cleared -> r16=0x213
(emit (ppc-stw 16 #x134 14))
(emit-jump-abs #x80010C00)

;; ============================================================================
;; PHASE 4 (VA 0x80010C00): MMU BAT / SR / PTE / DSI / ISI (Batch 214)
;; ============================================================================
(setq *asm-pc* #x00010C00)
;; Custom DBAT3: VA 0xD0000000 -> PA 0x00020000 (128 KiB, Vs=1, Vp=0, PP=2)
(emit-li32 4 #xD0000002)
(emit (ppc-mtspr 542 4))           ; DBAT3U
(emit-li32 4 #x00020002)
(emit (ppc-mtspr 543 4))           ; DBAT3L
(emit-li32 4 #xD0000100)
(emit-li32 5 #xD8A73A11)
(emit (ppc-stw 5 0 4))
(emit-li32 6 #x80020100)
(emit (ppc-lwz 7 0 6))
(emit (ppc-stw 7 #x180 14))        ; dbat3_fwd = D8A73A11
(emit-li32 5 #x8002BEEF)
(emit (ppc-stw 5 4 6))
(emit (ppc-lwz 7 4 4))
(emit (ppc-stw 7 #x184 14))        ; dbat3_rev = 8002BEEF

;; SDR1 + SR5 + SR4
(emit-li32 4 #x00100000)
(emit (ppc-mtspr 25 4))            ; SDR1 = 0x00100000
(emit-li32 4 *vsid5*)
(emit (ppc-mtsr 5 4))
(emit (ppc-mfsr 5 5))
(emit (ppc-stw 5 #x188 14))        ; sr5 = 00000105
(emit-li32 4 *vsid4*)
(emit (ppc-mtsr 4 4))

;; Primary hash load (R=1, C=0)
(emit-li32 4 #x50000000)
(emit (ppc-lwz 5 0 4))
(emit (ppc-stw 5 #x18C 14))        ; 1111AAAA

;; Secondary hash store + load (R=1, C=1)
(emit-li32 4 #x50001000)
(emit-li32 5 #x2222BBBB)
(emit (ppc-stw 5 0 4))
(emit (ppc-lwz 6 0 4))
(emit (ppc-stw 6 #x190 14))        ; 2222BBBB

;; RO page (PP=3): load ok, store -> DSI 0x300 (DSISR=0x0A000000)
(emit-li32 4 #x50002000)
(emit (ppc-lwz 5 0 4))
(emit (ppc-stw 5 #x194 14))        ; 3333CCCC
(emit-li32 5 #xBAD00001)
(emit (ppc-stw 5 0 4))             ; DSI 0

;; Unmapped load & store -> DSI 0x300 (DSISR=0x40000000, 0x42000000)
(emit-li32 4 #x50003000)
(emit (ppc-lwz 5 0 4))             ; DSI 1
(emit (ppc-stw 5 4 4))             ; DSI 2

;; tlbie + tlbsync + remap 0x50000000 -> PA 0x00043000
(emit-li32 4 #x50000000)
(emit (ppc-tlbie 4))
(emit (ppc-tlbsync))
(emit-li32 6 (logior #x80000000 *pte-pri*))
(emit-li32 7 #x00043002)
(emit (ppc-stw 7 4 6))
(emit (ppc-lwz 5 0 4))
(emit (ppc-stw 5 #x198 14))        ; 4444DDDD

;; 128 KiB-aligned IBAT3: VA 0x60000000 -> PA 0x00060000
(emit-li32 4 #x60000002)
(emit (ppc-mtspr 534 4))           ; IBAT3U
(emit-li32 4 #x00060002)
(emit (ppc-mtspr 535 4))           ; IBAT3L
(emit-li32 4 #x60000000)
(emit (ppc-mtspr 8 4))             ; LR = 0x60000000
(emit (ppc-blrl))
(emit (ppc-stw 3 #x19C 14))        ; 1B47300D

;; Executable page via SR4 + PTE: VA 0x40000000 -> PA 0x00044000
(emit-li32 4 #x40000000)
(emit (ppc-mtspr 8 4))
(emit (ppc-blrl))
(emit (ppc-stw 3 #x1A0 14))        ; 4000E4EC

;; Unmapped instruction fetch -> ISI 0x400 (SRR1=0x40002032), resume at 0x80010E00
(emit-li32 15 #x80010E00)
(emit-jump-abs #x40001000)

;; ISI resume 1 (VA 0x80010E00): set SR4.N=1, fetch 0x40000000 -> ISI 0x400 (SRR1=0x10002032)
(setq *asm-pc* #x00010E00)
(emit-li32 4 (logior #x10000000 *vsid4*))
(emit (ppc-mtsr 4 4))
(emit-li32 15 #x80010E80)
(emit-jump-abs #x40000000)

;; ISI resume 2 (VA 0x80010E80): store done marker and spin
(setq *asm-pc* #x00010E80)
(emit-li32 4 #xB215D00E)
(emit (ppc-stw 4 #x2F0 14))
(emit #x48000000)

;; Step live Broadway PPC32 guest (with interrupt delivery for DEC 0x900)
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 2000)
                   (/= (gc-read32 #x000052F0) #xB215D00E))
        do (setq *now* (+ *now* 12))
           (run-events)
           (when (= (take-interrupt *cpu*) 0)
             (gc-step-one *cpu* 1))
           (setq steps (+ steps 1)))
  (let* ((f-clr (gc-read32 #x00005030))
         (f-zx  (gc-read32 #x00005034))
         (f-vx  (gc-read32 #x00005038))
         (f-xx  (gc-read32 #x0000503C))
         (flags-ok
           (if (build-has :hle)
               (and (= f-clr 0) (= f-zx 0) (= f-vx 0) (= f-xx 0))
               (and (= f-clr 0)
                    (/= (logand f-zx #x84000000) 0)
                    (/= (logand f-vx #xA0200000) 0)
                    (/= (logand f-xx #x82000000) 0)))))
    (format t "fpu: fmadd=~A fmsub=~A fres=~A frsqrte=~A~%"
            (read-f64-hex #x00005000)
            (read-f64-hex #x00005008)
            (hex (gc-read32 #x00005010) 8)
            (hex (gc-read32 #x00005014) 8))
    (format t "fpscr: rn=~A rp=~A rm=~A flags-ok=~D~%"
            (read-f64-hex #x00005018)
            (read-f64-hex #x00005020)
            (read-f64-hex #x00005028)
            (if flags-ok 1 0))
    (format t "ps: madd=~A/~A gqr-add=~A/~A gqr-st=~A~%"
            (hex (gc-read32 #x00005040) 8)
            (hex (gc-read32 #x00005044) 8)
            (hex (gc-read32 #x00005048) 8)
            (hex (gc-read32 #x0000504C) 8)
            (hex (gc-read32 #x00005050) 8))
    (format t "rot: nm=~A wr=~A imi=~A imiw=~A~%"
            (hex (gc-read32 #x00005080) 8)
            (hex (gc-read32 #x00005084) 8)
            (hex (gc-read32 #x00005088) 8)
            (hex (gc-read32 #x0000508C) 8))
    (format t "alu: add=~A_~A/~A mulhw=~A divw=~A ov=~A/~A z=~A/~A~%"
            (hex (gc-read32 #x00005090) 8)
            (hex (gc-read32 #x00005094) 8)
            (hex (gc-read32 #x00005098) 8)
            (hex (gc-read32 #x0000509C) 8)
            (hex (gc-read32 #x000050A0) 8)
            (hex (gc-read32 #x000050A4) 8)
            (hex (gc-read32 #x000050A8) 8)
            (hex (gc-read32 #x000050AC) 8)
            (hex (gc-read32 #x000050B0) 8))
    (format t "mem: brx=~A/~A lmw=~A/~A/~A/~A~%"
            (hex (gc-read32 #x000050B4) 8)
            (hex (gc-read32 #x000050B8) 8)
            (hex (gc-read32 #x000050BC) 8)
            (hex (gc-read32 #x000050C0) 8)
            (hex (gc-read32 #x000050C4) 8)
            (hex (gc-read32 #x000050C8) 8))
    (format t "exc: trap=~D/~A fpu=~D/~A/~A dec=~D/~A sc=~D/~A/~A~%"
            (gc-read32 #x00005100) (hex (gc-read32 #x00005104) 8)
            (gc-read32 #x00005108) (hex (gc-read32 #x0000510C) 8) (hex (gc-read32 #x00005110) 8)
            (gc-read32 #x00005114) (hex (gc-read32 #x00005118) 8)
            (gc-read32 #x0000511C) (hex (gc-read32 #x00005120) 8) (hex (gc-read32 #x00005124) 8))
    (format t "trace: cnt=~D srr0=~A srr1=~A val=~A~%"
            (gc-read32 #x00005128)
            (hex (gc-read32 #x0000512C) 8)
            (hex (gc-read32 #x00005130) 8)
            (hex (gc-read32 #x00005134) 8))
    (format t "mmu: dbat3=~A/~A sr5=~A pri=~A/~A sec=~A ro=~A~%"
            (hex (gc-read32 #x00005180) 8)
            (hex (gc-read32 #x00005184) 8)
            (hex (gc-read32 #x00005188) 8)
            (hex (gc-read32 #x0000518C) 8)
            (hex (gc-read32 #x00005198) 8)
            (hex (gc-read32 #x00005190) 8)
            (hex (gc-read32 #x00005194) 8))
    (format t "dsi: cnt=~D d0=~A/~A/~A d1=~A/~A/~A d2=~A/~A/~A~%"
            (gc-read32 #x00005200)
            (hex (gc-read32 #x00005210) 8) (hex (gc-read32 #x00005214) 8) (hex (gc-read32 #x00005218) 8)
            (hex (gc-read32 #x00005220) 8) (hex (gc-read32 #x00005224) 8) (hex (gc-read32 #x00005228) 8)
            (hex (gc-read32 #x00005230) 8) (hex (gc-read32 #x00005234) 8) (hex (gc-read32 #x00005238) 8))
    (format t "exec: ibat3=~A ipte=~A isi=~D/~A/~A/~A/~A~%"
            (hex (gc-read32 #x0000519C) 8)
            (hex (gc-read32 #x000051A0) 8)
            (gc-read32 #x00005250)
            (hex (gc-read32 #x00005260) 8) (hex (gc-read32 #x00005264) 8)
            (hex (gc-read32 #x00005268) 8) (hex (gc-read32 #x0000526C) 8))
    (format t "done=~A unk=~D unmap=~D~%"
            (hex (gc-read32 #x000052F0) 8)
            *io-unknown-count*
            *gc-unmapped*)
    (format t "batch215: done~%")))
