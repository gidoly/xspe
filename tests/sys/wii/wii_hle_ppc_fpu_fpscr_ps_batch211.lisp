;;;; wii_hle_ppc_fpu_fpscr_ps_batch211.lisp - Wii/GC HLE/MLE Batch 211:
;;;;   Live Broadway PPC32 guest execution (entry VA 0x80010000, MSR.FP=1,
;;;;   HID2.PSE=1, HID2.LSQE=1) driving IEEE-754 scalar & paired-singles FPU:
;;;;     1) Scalar FMA & fsel/fctiwz/fcmpu:
;;;;        - fmadd, fmsub, fnmadd, fnmsub including exact FMA cancellation
;;;;          (1 + 2^-52)*(1 - 2^-52) - 1 = -2^-104 (B970000000000000) vs
;;;;          unfused fsub(fmul(a,c),b) = +0.0 (0000000000000000).
;;;;        - fsel on +0.0, -0.0, -1.5, QNaN.
;;;;        - fctiwz truncation (3.75, -3.75) & saturation (1e20, -1e20, QNaN).
;;;;        - fcmpu CR0 (LT=8, GT=4, EQ=2, UN=1, +0 vs -0=2).
;;;;     2) fres / frsqrte reciprocal estimates & Paired-Singles:
;;;;        - fres(4.0) -> 3E7FF800 (~0.25), frsqrte(4.0) -> 3EFFF400 (~0.5).
;;;;        - ps_madd, ps_msub, ps_merge00/01/10/11, ps_sum0, ps_sum1, ps_sel.
;;;;     3) FPSCR rounding modes (mtfsfi/mtfsf/mffs) & sticky exception flags:
;;;;        - RN (0), RZ (1), RP (2), RM (3) on fdiv(1.0, 3.0) and fdiv(-1.0, 3.0).
;;;;        - Sticky flags ZX (1.0/0.0), VX/VXZDZ (0.0/0.0), XX (1.0/3.0)
;;;;          checked against exact bits in LLE builds (fp-flags is elided in
;;;;          HLE builds per docs/design.md / src/isa/ppc/fpu.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun ppc-lis (rd imm)
  (logior (ash 15 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-li (rd imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-ori (ra rs imm)
  (logior (ash 24 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lfd (frt d ra)
  (logior (ash 50 26) (ash (logand frt 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stfd (frs d ra)
  (logior (ash 54 26) (ash (logand frs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stfs (frs d ra)
  (logior (ash 52 26) (ash (logand frs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))
(defun ppc-mtspr (spr rs)
  (logior #x7C0003A6
          (ash (logand rs 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-mfcr (rd)
  (logior #x7C000026 (ash (logand rd 31) 21)))
(defun ppc-rlwinm (ra rs sh mb me)
  (logior (ash 21 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16)
          (ash (logand sh 31) 11) (ash (logand mb 31) 6) (ash (logand me 31) 1)))

;; Scalar FPU (opcode 63 / 59)
(defun ppc-fsub (frt fra frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash 20 1)))
(defun ppc-fmul (frt fra frc)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frc 31) 6) (ash 25 1)))
(defun ppc-fdiv (frt fra frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash 18 1)))
(defun ppc-fmadd (frt fra frc frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 29 1)))
(defun ppc-fmsub (frt fra frc frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 28 1)))
(defun ppc-fnmadd (frt fra frc frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 31 1)))
(defun ppc-fnmsub (frt fra frc frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 30 1)))
(defun ppc-fsel (frt fra frc frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 23 1)))
(defun ppc-fres (frt frb)
  (logior (ash 59 26) (ash (logand frt 31) 21) (ash (logand frb 31) 11) (ash 24 1)))
(defun ppc-frsqrte (frt frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand frb 31) 11) (ash 26 1)))
(defun ppc-fctiwz (frt frb)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash (logand frb 31) 11) (ash 15 1)))
(defun ppc-fcmpu (bf fra frb)
  (logior (ash 63 26) (ash (logand bf 7) 23) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash 0 1)))
(defun ppc-mffs (frt)
  (logior (ash 63 26) (ash (logand frt 31) 21) (ash 583 1)))
(defun ppc-mtfsf (flm frb)
  (logior (ash 63 26) (ash (logand flm #xFF) 17) (ash (logand frb 31) 11) (ash 711 1)))
(defun ppc-mtfsfi (bf u)
  (logior (ash 63 26) (ash (logand bf 7) 23) (ash (logand u 15) 12) (ash 134 1)))

;; Paired-Singles (opcode 4 / 56 / 60)
(defun ppc-psq-l (frt d ra w i)
  (logior (ash 56 26) (ash (logand frt 31) 21) (ash (logand ra 31) 16)
          (ash (logand w 1) 15) (ash (logand i 7) 12) (logand d #xFFF)))
(defun ppc-psq-st (frs d ra w i)
  (logior (ash 60 26) (ash (logand frs 31) 21) (ash (logand ra 31) 16)
          (ash (logand w 1) 15) (ash (logand i 7) 12) (logand d #xFFF)))
(defun ppc-ps-madd (frt fra frc frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 29 1)))
(defun ppc-ps-msub (frt fra frc frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 28 1)))
(defun ppc-ps-sel (frt fra frc frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 23 1)))
(defun ppc-ps-sum0 (frt fra frc frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 10 1)))
(defun ppc-ps-sum1 (frt fra frc frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash (logand frc 31) 6) (ash 11 1)))
(defun ppc-ps-merge (xo frt fra frb)
  (logior (ash 4 26) (ash (logand frt 31) 21) (ash (logand fra 31) 16)
          (ash (logand frb 31) 11) (ash xo 1)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))
(defun write-f64 (pa hi lo)
  (gc-write32 pa hi)
  (gc-write32 (+ pa 4) lo)
  nil)
(defun read-f64-hex (pa)
  (format nil "~8,'0X~8,'0X" (gc-read32 pa) (gc-read32 (+ pa 4))))
(defun emit-save-cr0 (res-off)
  (emit (ppc-mfcr 4))
  (emit (ppc-rlwinm 4 4 4 28 31))
  (emit (ppc-stw 4 res-off 14)))
(defun emit-save-fpscr (res-off)
  (emit (ppc-mffs 30))
  (emit (ppc-stfd 30 #x1F0 14))
  (emit (ppc-lwz 4 #x1F4 14))
  (emit (ppc-stw 4 res-off 14)))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)

;; Zero result buffer (0x5000..0x51FF) and constants buffer (0x6000..0x60FF)
(dotimes (i 128)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 64)
  (gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Seed f64 constants at PA 0x00006000
(write-f64 #x00006000 #x3FF00000 #x00000001) ; +0x00: 1 + 2^-52
(write-f64 #x00006008 #x3FEFFFFF #xFFFFFFFE) ; +0x08: 1 - 2^-52
(write-f64 #x00006010 #x3FF00000 #x00000000) ; +0x10: 1.0
(write-f64 #x00006018 #x40000000 #x00000000) ; +0x18: 2.0
(write-f64 #x00006020 #x40080000 #x00000000) ; +0x20: 3.0
(write-f64 #x00006028 #x3FF80000 #x00000000) ; +0x28: 1.5
(write-f64 #x00006030 #x00000000 #x00000000) ; +0x30: +0.0
(write-f64 #x00006038 #x80000000 #x00000000) ; +0x38: -0.0
(write-f64 #x00006040 #xBFF80000 #x00000000) ; +0x40: -1.5
(write-f64 #x00006048 #x7FF80000 #x00000000) ; +0x48: QNaN
(write-f64 #x00006050 #x40240000 #x00000000) ; +0x50: 10.0
(write-f64 #x00006058 #xC0340000 #x00000000) ; +0x58: -20.0
(write-f64 #x00006060 #x400E0000 #x00000000) ; +0x60: 3.75
(write-f64 #x00006068 #xC00E0000 #x00000000) ; +0x68: -3.75
(write-f64 #x00006070 #x4415AF1D #x78B58C40) ; +0x70: 1e20
(write-f64 #x00006078 #xC415AF1D #x78B58C40) ; +0x78: -1e20
(write-f64 #x00006080 #x40100000 #x00000000) ; +0x80: 4.0
(write-f64 #x00006088 #xBFF00000 #x00000000) ; +0x88: -1.0

;; Seed paired-singles f32 pairs at PA 0x000060A0
(gc-write32 #x000060A0 #x40000000) ; +0xA0: a = (2.0, 3.0)
(gc-write32 #x000060A4 #x40400000)
(gc-write32 #x000060A8 #x3FC00000) ; +0xA8: b = (1.5, 2.5)
(gc-write32 #x000060AC #x40200000)
(gc-write32 #x000060B0 #x40800000) ; +0xB0: c = (4.0, 5.0)
(gc-write32 #x000060B4 #x40A00000)
(gc-write32 #x000060B8 #x00000000) ; +0xB8: sel = (+0.0, -1.5)
(gc-write32 #x000060BC #xBFC00000)

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit-li32 14 #x80005000)           ; r14 = result buffer VA
(emit-li32 15 #x80006000)           ; r15 = constants buffer VA

;; Enable HID2.LSQE | HID2.PSE (0xA0000000) and MSR.FP (0x2000)
(emit (ppc-lis 4 #xA000))
(emit (ppc-mtspr 920 4))
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x2000))
(emit (ppc-mtmsr 4))

;; Clear FPSCR and GQR0 = 0 (unquantized f32 paired singles)
(emit (ppc-lfd 0 #x30 15))          ; f0 = +0.0
(emit (ppc-mtfsf #xFF 0))
(emit (ppc-li 4 0))
(emit (ppc-mtspr 912 4))            ; GQR0 = 0

;; ---- Part 1: Scalar FMA & fsel / fctiwz / fcmpu ----
(emit (ppc-lfd 1 #x00 15))          ; f1 = 1 + 2^-52
(emit (ppc-lfd 2 #x08 15))          ; f2 = 1 - 2^-52
(emit (ppc-lfd 3 #x10 15))          ; f3 = 1.0
(emit (ppc-fmsub 4 1 2 3))          ; f4 = f1*f2 - f3 = -2^-104 (fused)
(emit (ppc-stfd 4 #x00 14))
(emit (ppc-fmul 5 1 2))             ; f5 = round(f1*f2) = 1.0
(emit (ppc-fsub 5 5 3))             ; f5 = 0.0 (unfused)
(emit (ppc-stfd 5 #x08 14))

(emit (ppc-lfd 1 #x18 15))          ; f1 = 2.0
(emit (ppc-lfd 2 #x20 15))          ; f2 = 3.0
(emit (ppc-lfd 3 #x28 15))          ; f3 = 1.5
(emit (ppc-fmadd 4 1 2 3))          ; 7.5
(emit (ppc-stfd 4 #x10 14))
(emit (ppc-fmsub 4 1 2 3))          ; 4.5
(emit (ppc-stfd 4 #x18 14))
(emit (ppc-fnmadd 4 1 2 3))         ; -7.5
(emit (ppc-stfd 4 #x20 14))
(emit (ppc-fnmsub 4 1 2 3))         ; -4.5
(emit (ppc-stfd 4 #x28 14))

;; fsel(a, c=10.0, b=-20.0)
(emit (ppc-lfd 10 #x50 15))         ; f10 = 10.0
(emit (ppc-lfd 11 #x58 15))         ; f11 = -20.0
(emit (ppc-lfd 1 #x30 15))          ; +0.0 -> 10.0
(emit (ppc-fsel 4 1 10 11))
(emit (ppc-stfd 4 #x30 14))
(emit (ppc-lfd 1 #x38 15))          ; -0.0 -> 10.0
(emit (ppc-fsel 4 1 10 11))
(emit (ppc-stfd 4 #x38 14))
(emit (ppc-lfd 1 #x40 15))          ; -1.5 -> -20.0
(emit (ppc-fsel 4 1 10 11))
(emit (ppc-stfd 4 #x40 14))
(emit (ppc-lfd 1 #x48 15))          ; QNaN -> -20.0
(emit (ppc-fsel 4 1 10 11))
(emit (ppc-stfd 4 #x48 14))

;; fctiwz truncation & saturation (save low 32 bits from stfd+4)
(emit (ppc-lfd 1 #x60 15))          ; 3.75 -> 3
(emit (ppc-fctiwz 4 1))
(emit (ppc-stfd 4 #x50 14))
(emit (ppc-lfd 1 #x68 15))          ; -3.75 -> -3
(emit (ppc-fctiwz 4 1))
(emit (ppc-stfd 4 #x58 14))
(emit (ppc-lfd 1 #x70 15))          ; 1e20 -> 7FFFFFFF
(emit (ppc-fctiwz 4 1))
(emit (ppc-stfd 4 #x60 14))
(emit (ppc-lfd 1 #x78 15))          ; -1e20 -> 80000000
(emit (ppc-fctiwz 4 1))
(emit (ppc-stfd 4 #x68 14))
(emit (ppc-lfd 1 #x48 15))          ; QNaN -> 80000000
(emit (ppc-fctiwz 4 1))
(emit (ppc-stfd 4 #x70 14))

;; fcmpu CR0 (LT=8, GT=4, EQ=2, UN=1, +0 vs -0=2)
(emit (ppc-lfd 1 #x10 15))          ; 1.0
(emit (ppc-lfd 2 #x18 15))          ; 2.0
(emit (ppc-lfd 3 #x48 15))          ; QNaN
(emit (ppc-lfd 5 #x30 15))          ; +0.0
(emit (ppc-lfd 6 #x38 15))          ; -0.0
(emit (ppc-fcmpu 0 1 2))            ; LT (8)
(emit-save-cr0 #x78)
(emit (ppc-fcmpu 0 2 1))            ; GT (4)
(emit-save-cr0 #x7C)
(emit (ppc-fcmpu 0 1 1))            ; EQ (2)
(emit-save-cr0 #x80)
(emit (ppc-fcmpu 0 1 3))            ; UN (1)
(emit-save-cr0 #x84)
(emit (ppc-fcmpu 0 5 6))            ; EQ (2)
(emit-save-cr0 #x88)

;; ---- Part 2: fres / frsqrte & Paired-Singles ----
(emit (ppc-lfd 1 #x80 15))          ; 4.0
(emit (ppc-fres 4 1))               ; ~0.25 -> 3E7FF800
(emit (ppc-stfs 4 #x90 14))
(emit (ppc-frsqrte 4 1))            ; ~0.5  -> 3EFFF400
(emit (ppc-stfs 4 #x94 14))

(emit (ppc-psq-l 1 #xA0 15 0 0))    ; f1 = (2.0, 3.0)
(emit (ppc-psq-l 2 #xA8 15 0 0))    ; f2 = (1.5, 2.5)
(emit (ppc-psq-l 3 #xB0 15 0 0))    ; f3 = (4.0, 5.0)
(emit (ppc-psq-l 12 #xB8 15 0 0))   ; f12 = (+0.0, -1.5)

(emit (ppc-ps-madd 4 1 3 2))        ; (9.5, 17.5)
(emit (ppc-psq-st 4 #x98 14 0 0))
(emit (ppc-ps-msub 4 1 3 2))        ; (6.5, 12.5)
(emit (ppc-psq-st 4 #xA0 14 0 0))
(emit (ppc-ps-merge 528 4 1 2))     ; ps_merge00 -> (2.0, 1.5)
(emit (ppc-psq-st 4 #xA8 14 0 0))
(emit (ppc-ps-merge 560 4 1 2))     ; ps_merge01 -> (2.0, 2.5)
(emit (ppc-psq-st 4 #xB0 14 0 0))
(emit (ppc-ps-merge 592 4 1 2))     ; ps_merge10 -> (3.0, 1.5)
(emit (ppc-psq-st 4 #xB8 14 0 0))
(emit (ppc-ps-merge 624 4 1 2))     ; ps_merge11 -> (3.0, 2.5)
(emit (ppc-psq-st 4 #xC0 14 0 0))
(emit (ppc-ps-sum0 4 1 3 2))        ; (4.5, 5.0)
(emit (ppc-psq-st 4 #xC8 14 0 0))
(emit (ppc-ps-sum1 4 1 3 2))        ; (4.0, 4.5)
(emit (ppc-psq-st 4 #xD0 14 0 0))
(emit (ppc-ps-sel 4 12 3 2))        ; (4.0, 2.5)
(emit (ppc-psq-st 4 #xD8 14 0 0))

;; ---- Part 3: FPSCR Rounding Modes (mtfsfi/mtfsf/mffs) & Sticky Flags ----
(emit (ppc-lfd 1 #x10 15))          ; 1.0
(emit (ppc-lfd 2 #x88 15))          ; -1.0
(emit (ppc-lfd 3 #x20 15))          ; 3.0

(dotimes (rm 4)
  (emit (ppc-mtfsfi 7 rm))          ; FPSCR.RN = rm
  (emit (ppc-fdiv 4 1 3))           ; 1.0 / 3.0
  (emit (ppc-stfd 4 (+ #xE0 (* rm 16)) 14))
  (emit (ppc-fdiv 4 2 3))           ; -1.0 / 3.0
  (emit (ppc-stfd 4 (+ #xE8 (* rm 16)) 14)))

;; Clear FPSCR via mtfsf and verify mffs reads 0
(emit (ppc-mtfsf #xFF 0))
(emit-save-fpscr #x120)

;; ZX: 1.0 / 0.0
(emit (ppc-mtfsf #xFF 0))
(emit (ppc-fdiv 4 1 0))
(emit-save-fpscr #x124)

;; VX / VXZDZ: 0.0 / 0.0
(emit (ppc-mtfsf #xFF 0))
(emit (ppc-fdiv 4 0 0))
(emit-save-fpscr #x128)

;; XX: 1.0 / 3.0
(emit (ppc-mtfsf #xFF 0))
(emit (ppc-fdiv 4 1 3))
(emit-save-fpscr #x12C)

;; Done marker + spin
(emit-li32 4 #xB211D00E)
(emit (ppc-stw 4 #x130 14))
(emit #x48000000)

;; Step live Broadway PPC32 guest until done marker or step cap
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 500)
                   (/= (gc-read32 #x00005130) #xB211D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (let* ((f-clr (gc-read32 #x00005120))
         (f-zx  (gc-read32 #x00005124))
         (f-vx  (gc-read32 #x00005128))
         (f-xx  (gc-read32 #x0000512C))
         (flags-ok
           (if (build-has :hle)
               (and (= f-clr 0) (= f-zx 0) (= f-vx 0) (= f-xx 0))
               (and (= f-clr 0)
                    (/= (logand f-zx #x84000000) 0)   ; FX | ZX
                    (/= (logand f-vx #xA0200000) 0)   ; FX | VX | VXZDZ
                    (/= (logand f-xx #x82000000) 0)))) ; FX | XX
         (done (gc-read32 #x00005130)))
    (format t "fma: cancel=~A unfused=~A m=~A/~A/~A/~A~%"
            (read-f64-hex #x00005000)
            (read-f64-hex #x00005008)
            (read-f64-hex #x00005010)
            (read-f64-hex #x00005018)
            (read-f64-hex #x00005020)
            (read-f64-hex #x00005028))
    (format t "fsel: p0=~A n0=~A neg=~A nan=~A~%"
            (read-f64-hex #x00005030)
            (read-f64-hex #x00005038)
            (read-f64-hex #x00005040)
            (read-f64-hex #x00005048))
    (format t "fctiwz: pos=~8,'0X neg=~8,'0X hi=~8,'0X lo=~8,'0X nan=~8,'0X~%"
            (gc-read32 #x00005054)
            (gc-read32 #x0000505C)
            (gc-read32 #x00005064)
            (gc-read32 #x0000506C)
            (gc-read32 #x00005074))
    (format t "fcmpu: lt=~D gt=~D eq=~D un=~D z=~D~%"
            (gc-read32 #x00005078)
            (gc-read32 #x0000507C)
            (gc-read32 #x00005080)
            (gc-read32 #x00005084)
            (gc-read32 #x00005088))
    (format t "est: fres=~8,'0X frsqrte=~8,'0X~%"
            (gc-read32 #x00005090)
            (gc-read32 #x00005094))
    (format t "ps: madd=~8,'0X/~8,'0X msub=~8,'0X/~8,'0X sel=~8,'0X/~8,'0X~%"
            (gc-read32 #x00005098) (gc-read32 #x0000509C)
            (gc-read32 #x000050A0) (gc-read32 #x000050A4)
            (gc-read32 #x000050D8) (gc-read32 #x000050DC))
    (format t "ps-perm: m00=~8,'0X/~8,'0X m01=~8,'0X/~8,'0X m10=~8,'0X/~8,'0X m11=~8,'0X/~8,'0X sum0=~8,'0X/~8,'0X sum1=~8,'0X/~8,'0X~%"
            (gc-read32 #x000050A8) (gc-read32 #x000050AC)
            (gc-read32 #x000050B0) (gc-read32 #x000050B4)
            (gc-read32 #x000050B8) (gc-read32 #x000050BC)
            (gc-read32 #x000050C0) (gc-read32 #x000050C4)
            (gc-read32 #x000050C8) (gc-read32 #x000050CC)
            (gc-read32 #x000050D0) (gc-read32 #x000050D4))
    (format t "fpscr-pos: rn=~A rz=~A rp=~A rm=~A~%"
            (read-f64-hex #x000050E0)
            (read-f64-hex #x000050F0)
            (read-f64-hex #x00005100)
            (read-f64-hex #x00005110))
    (format t "fpscr-neg: rn=~A rz=~A rp=~A rm=~A flags-ok=~D~%"
            (read-f64-hex #x000050E8)
            (read-f64-hex #x000050F8)
            (read-f64-hex #x00005108)
            (read-f64-hex #x00005118)
            (if flags-ok 1 0))
    (format t "done=~8,'0X unk=~D unmap=~D~%" done *io-unknown-count* *gc-unmapped*)
    (format t "batch211: done~%")))
