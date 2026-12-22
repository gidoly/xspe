;;;; ccplex_fpcr_fpsr_ieee754.lisp - Slice 116 AArch64 FPCR/FPSR Rounding Modes,
;;;; Flush-to-Zero, Default NaN, and IEEE-754 Cumulative Exception Flags.
;;;; Live CCPLEX Core 0 Secure EL3 -> NS EL1h (CPACR_EL1.FPEN=3) -> EL0t exercising:
;;;;   1. FPCR read/write mask (#x07C00000 on Cortex-A57: AHP|DN|FZ|RMode; FZ16
;;;;      is Armv8.2/FEAT_FP16 and RES0 on Cortex-A57) and rounding modes
;;;;      (RN=0, RP=1, RM=2, RZ=3) on FADD, FMUL, FDIV, FSQRT, and FCVT S<-D.
;;;;   2. FPSR sticky cumulative exception flags (IOC bit 0, DZC bit 1, OFC bit 2,
;;;;      UFC bit 3, IXC bit 4), stickiness across ops, and clearing via MSR FPSR, XZR.
;;;;   3. FPCR.DN (bit 25) Default NaN (#x7FC00000) vs NaN payload propagation,
;;;;      and FPCR.FZ (bit 24) subnormal input flush (+IDC bit 7) and tiny
;;;;      output flush (+UFC bit 3 alone, no IXC).
;;;;   4. EL0t MRS/MSR FPCR/FPSR and FP ops allowed when CPACR_EL1.FPEN=3.
;;;;   5. Zero unexpected traps/faults and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-fpcr-fpsr-ieee754
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-fpcr-fpsr-ieee754)

;; SoC MMIO physical bases
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +pmc+     #x7000E400)
(defconstant +tzram+   #x7C010000)

;; DRAM layout (MMU off, identity physical addresses)
(defconstant +el1-c0+  #x80010000)
(defconstant +el0-c0+  #x80011000)
(defconstant +vbar-pa+ #x80012000)
(defconstant +sp3-c0+  #x80018000)
(defconstant +sp1-c0+  #x8001A000)
(defconstant +sp0-c0+  #x8001B000)
(defconstant +mb+      #x80020000)

;; Mailbox offsets (+mb+)
(defconstant +mb-faults+      #x00)
(defconstant +mb-done+        #x04)
(defconstant +mb-fpcr-mask+   #x08)
;; Phase 1: rounding modes
(defconstant +mb-add-rn+      #x10)
(defconstant +mb-add-rp+      #x14)
(defconstant +mb-add-rm+      #x18)
(defconstant +mb-add-rz+      #x1C)
(defconstant +mb-nadd-rp+     #x20)
(defconstant +mb-nadd-rm+     #x24)
(defconstant +mb-mul-rn+      #x28)
(defconstant +mb-mul-rp+      #x2C)
(defconstant +mb-div-rn+      #x30)
(defconstant +mb-div-rz+      #x34)
(defconstant +mb-sqrt-rm+     #x38)
(defconstant +mb-sqrt-rp+     #x3C)
(defconstant +mb-cvt-rn+      #x40)
(defconstant +mb-cvt-rp+      #x44)
;; Phase 2: FPSR cumulative exception flags
(defconstant +mb-fpsr-ioc+    #x50)
(defconstant +mb-fpsr-clr1+   #x54)
(defconstant +mb-fpsr-dzc+    #x58)
(defconstant +mb-fpsr-ofc+    #x5C)
(defconstant +mb-fpsr-ufc+    #x60)
(defconstant +mb-fpsr-ixc+    #x64)
(defconstant +mb-fpsr-sticky+ #x68)
(defconstant +mb-fpsr-clr2+   #x6C)
;; Phase 3: DN and FZ
(defconstant +mb-nan-prop+    #x70)
(defconstant +mb-nan-dn+      #x74)
(defconstant +mb-sub-nofz+    #x78)
(defconstant +mb-fpsr-nofz+   #x7C)
(defconstant +mb-sub-fz-in+   #x80)
(defconstant +mb-fpsr-fz-in+  #x84)
(defconstant +mb-sub-fz-out+  #x88)
(defconstant +mb-fpsr-fz-out+ #x8C)
;; Phase 4: EL0t
(defconstant +mb-el0-fpcr+    #x90)
(defconstant +mb-el0-div+     #x94)
(defconstant +mb-el0-fpsr1+   #x98)
(defconstant +mb-el0-fpsr2+   #x9C)

(defconstant +done-val+       #xC0116D0E)

;; IEEE-754 binary32/binary64 bit patterns
(defconstant +f32-zero+       #x00000000)
(defconstant +f32-half+       #x3F000000) ; 0.5f
(defconstant +f32-one+        #x3F800000) ; 1.0f
(defconstant +f32-one-ulp+    #x3F800001) ; 1.0f + 2^-23
(defconstant +f32-neg-one+    #xBF800000) ; -1.0f
(defconstant +f32-neg-ulp+    #xBF800001) ; -(1.0f + 2^-23)
(defconstant +f32-two+        #x40000000) ; 2.0f
(defconstant +f32-three+      #x40400000) ; 3.0f
(defconstant +f32-2m24+       #x33800000) ; 2^-24f
(defconstant +f32-neg-2m24+   #xB3800000) ; -2^-24f
(defconstant +f32-min-norm+   #x00800000) ; 2^-126f
(defconstant +f32-sub-2m127+  #x00400000) ; 2^-127f (subnormal)
(defconstant +f32-flt-max+    #x7F7FFFFF) ; largest finite f32
(defconstant +f32-qnan-tag+   #x7FC01234) ; non-canonical quiet NaN
(defconstant +f32-qnan-def+   #x7FC00000) ; default quiet NaN
(defconstant +f64-1p2m24+     #x3FF0000010000000) ; double(1.0 + 2^-24)

;; FPCR / FPSR bit definitions (Armv8.0 Cortex-A57)
(defconstant +fpcr-mask+ #x07C00000) ; AHP(26)|DN(25)|FZ(24)|RMode(23:22)
(defconstant +fpcr-rn+   #x00000000)
(defconstant +fpcr-rp+   #x00400000)
(defconstant +fpcr-rm+   #x00800000)
(defconstant +fpcr-rz+   #x00C00000)
(defconstant +fpcr-fz+   #x01000000)
(defconstant +fpcr-dn+   #x02000000)

(defconstant +fpsr-ioc+  #x01)
(defconstant +fpsr-dzc+  #x02)
(defconstant +fpsr-ofc+  #x04)
(defconstant +fpsr-ufc+  #x08)
(defconstant +fpsr-ixc+  #x10)
(defconstant +fpsr-idc+  #x80)

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))

(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-movz (rd imm16 hw)    (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)    (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

;; Scalar FP encodings
(defun a64-fmov-s-w (sd wn)     (logior #x1E270000 (ash (logand wn 31) 5) (logand sd 31)))
(defun a64-fmov-w-s (wd sn)     (logior #x1E260000 (ash (logand sn 31) 5) (logand wd 31)))
(defun a64-fmov-d-x (dd xn)     (logior #x9E670000 (ash (logand xn 31) 5) (logand dd 31)))
(defun a64-fadd-s (sd sn sm)    (logior #x1E202800 (ash (logand sm 31) 16) (ash (logand sn 31) 5) (logand sd 31)))
(defun a64-fmul-s (sd sn sm)    (logior #x1E200800 (ash (logand sm 31) 16) (ash (logand sn 31) 5) (logand sd 31)))
(defun a64-fdiv-s (sd sn sm)    (logior #x1E201800 (ash (logand sm 31) 16) (ash (logand sn 31) 5) (logand sd 31)))
(defun a64-fsqrt-s (sd sn)      (logior #x1E21C000 (ash (logand sn 31) 5) (logand sd 31)))
(defun a64-fcvt-s-d (sd dn)     (logior #x1E624000 (ash (logand dn 31) 5) (logand sd 31)))

(defun emit-imm64 (rd val)
  (let ((w0 (logand val #xFFFF))
        (w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd w0 0))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun emit-set-fpcr (val)
  (emit-imm64 0 val)
  (emit (a64-msr 3 3 4 4 0 0))
  (emit (a64-isb)))

(defun emit-clr-fpsr ()
  (emit (a64-msr 3 3 4 4 1 31)))

(defun emit-store-fpsr (off)
  (emit (a64-mrs 3 3 4 4 1 0))
  (emit (a64-str-w 0 10 off)))

(defun emit-load-s (sd val)
  (emit-imm64 1 val)
  (emit (a64-fmov-s-w sd 1)))

(defun emit-store-s (sn off)
  (emit (a64-fmov-w-s 0 sn))
  (emit (a64-str-w 0 10 off)))

(defun emit-vbar-el1 ()
  (dotimes (slot 16)
    (let ((base (+ +vbar-pa+ (* slot #x80))))
      (setq *cursor* base)
      (emit-imm64 10 +mb+)
      (emit (a64-ldr-w 11 10 +mb-faults+))
      (emit (a64-add-w-imm 11 11 1))
      (emit (a64-str-w 11 10 +mb-faults+))
      (emit (a64-dsb-sy))
      (emit (a64-b 0)))))

(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3-c0+)
  (emit (a64-mov-sp-x 0))
  ;; CNTFRQ_EL0 = 19.2 MHz
  (emit-imm64 0 19200000)
  (emit (a64-msr 3 3 14 0 0 0))
  ;; HCR_EL2.RW = 1
  (emit-imm64 0 #x80000000)
  (emit (a64-msr 3 4 1 1 0 0))
  ;; SCR_EL3: NS(0) | RW(10) = 0x401
  (emit-imm64 0 #x401)
  (emit (a64-msr 3 6 1 1 0 0))
  ;; ERET to NS EL1h
  (emit-imm64 0 #x3C5)
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el1-c0+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

(defun emit-el1-c0 ()
  (setq *cursor* +el1-c0+)
  (emit-imm64 0 +sp1-c0+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-pa+)
  (emit (a64-msr 3 0 12 0 0 0))
  ;; CPACR_EL1.FPEN = 3 (enable FP/SIMD at EL1 and EL0)
  (emit-imm64 0 #x300000)
  (emit (a64-msr 3 0 1 0 2 0))
  (emit (a64-isb))
  (emit-imm64 10 +mb+)

  ;; --- Phase 1: FPCR mask & rounding modes ---
  (emit-set-fpcr #xFFFFFFFF)
  (emit (a64-mrs 3 3 4 4 0 0))
  (emit (a64-str-w 0 10 +mb-fpcr-mask+))
  (emit-clr-fpsr)

  ;; FADD 1.0f + 2^-24f (exact midpoint) across RN/RP/RM/RZ
  (emit-load-s 0 +f32-one+)
  (emit-load-s 1 +f32-2m24+)
  (emit-set-fpcr +fpcr-rn+) (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +mb-add-rn+)
  (emit-set-fpcr +fpcr-rp+) (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +mb-add-rp+)
  (emit-set-fpcr +fpcr-rm+) (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +mb-add-rm+)
  (emit-set-fpcr +fpcr-rz+) (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +mb-add-rz+)

  ;; FADD -1.0f + (-2^-24f) across RP/RM
  (emit-load-s 0 +f32-neg-one+)
  (emit-load-s 1 +f32-neg-2m24+)
  (emit-set-fpcr +fpcr-rp+) (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +mb-nadd-rp+)
  (emit-set-fpcr +fpcr-rm+) (emit (a64-fadd-s 2 0 1)) (emit-store-s 2 +mb-nadd-rm+)

  ;; FMUL (1 + 2^-23) * (1 + 2^-23) across RN/RP
  (emit-load-s 0 +f32-one-ulp+)
  (emit-set-fpcr +fpcr-rn+) (emit (a64-fmul-s 2 0 0)) (emit-store-s 2 +mb-mul-rn+)
  (emit-set-fpcr +fpcr-rp+) (emit (a64-fmul-s 2 0 0)) (emit-store-s 2 +mb-mul-rp+)

  ;; FDIV 1.0f / 3.0f across RN/RZ
  (emit-load-s 0 +f32-one+)
  (emit-load-s 1 +f32-three+)
  (emit-set-fpcr +fpcr-rn+) (emit (a64-fdiv-s 2 0 1)) (emit-store-s 2 +mb-div-rn+)
  (emit-set-fpcr +fpcr-rz+) (emit (a64-fdiv-s 2 0 1)) (emit-store-s 2 +mb-div-rz+)

  ;; FSQRT sqrt(2.0f) across RM/RP
  (emit-load-s 0 +f32-two+)
  (emit-set-fpcr +fpcr-rm+) (emit (a64-fsqrt-s 2 0)) (emit-store-s 2 +mb-sqrt-rm+)
  (emit-set-fpcr +fpcr-rp+) (emit (a64-fsqrt-s 2 0)) (emit-store-s 2 +mb-sqrt-rp+)

  ;; FCVT S, D on double(1.0 + 2^-24) across RN/RP
  (emit-imm64 1 +f64-1p2m24+)
  (emit (a64-fmov-d-x 3 1))
  (emit-set-fpcr +fpcr-rn+) (emit (a64-fcvt-s-d 2 3)) (emit-store-s 2 +mb-cvt-rn+)
  (emit-set-fpcr +fpcr-rp+) (emit (a64-fcvt-s-d 2 3)) (emit-store-s 2 +mb-cvt-rp+)

  ;; --- Phase 2: FPSR cumulative exception flags ---
  (emit-set-fpcr +fpcr-rn+)
  ;; IOC: 0.0f / 0.0f
  (emit-clr-fpsr)
  (emit-load-s 0 +f32-zero+)
  (emit (a64-fdiv-s 2 0 0))
  (emit-store-fpsr +mb-fpsr-ioc+)
  (emit-clr-fpsr)
  (emit-store-fpsr +mb-fpsr-clr1+)

  ;; DZC: 1.0f / 0.0f
  (emit-load-s 0 +f32-one+)
  (emit-load-s 1 +f32-zero+)
  (emit (a64-fdiv-s 2 0 1))
  (emit-store-fpsr +mb-fpsr-dzc+)
  (emit-clr-fpsr)

  ;; OFC|IXC: FLT_MAX * 2.0f
  (emit-load-s 0 +f32-flt-max+)
  (emit-load-s 1 +f32-two+)
  (emit (a64-fmul-s 2 0 1))
  (emit-store-fpsr +mb-fpsr-ofc+)
  (emit-clr-fpsr)

  ;; UFC|IXC: 2^-126f / 3.0f
  (emit-load-s 0 +f32-min-norm+)
  (emit-load-s 1 +f32-three+)
  (emit (a64-fdiv-s 2 0 1))
  (emit-store-fpsr +mb-fpsr-ufc+)
  (emit-clr-fpsr)

  ;; IXC alone, then sticky with DZC, then clear
  (emit-load-s 0 +f32-one+)
  (emit-load-s 1 +f32-three+)
  (emit (a64-fdiv-s 2 0 1))
  (emit-store-fpsr +mb-fpsr-ixc+)
  (emit-load-s 1 +f32-zero+)
  (emit (a64-fdiv-s 2 0 1))
  (emit-store-fpsr +mb-fpsr-sticky+)
  (emit-clr-fpsr)
  (emit-store-fpsr +mb-fpsr-clr2+)

  ;; --- Phase 3: FPCR.DN and FPCR.FZ ---
  ;; DN=0 propagates qNaN payload; DN=1 returns default NaN (#x7FC00000)
  (emit-load-s 0 +f32-qnan-tag+)
  (emit-load-s 1 +f32-one+)
  (emit-set-fpcr 0)
  (emit (a64-fadd-s 2 0 1))
  (emit-store-s 2 +mb-nan-prop+)
  (emit-set-fpcr +fpcr-dn+)
  (emit (a64-fadd-s 2 0 1))
  (emit-store-s 2 +mb-nan-dn+)

  ;; FZ=0 preserves subnormal input with FPSR=0
  (emit-clr-fpsr)
  (emit-set-fpcr 0)
  (emit-load-s 0 +f32-sub-2m127+)
  (emit-load-s 1 +f32-zero+)
  (emit (a64-fadd-s 2 0 1))
  (emit-store-s 2 +mb-sub-nofz+)
  (emit-store-fpsr +mb-fpsr-nofz+)

  ;; FZ=1 flushes subnormal input to +0.0f and sets IDC (bit 7)
  (emit-clr-fpsr)
  (emit-set-fpcr +fpcr-fz+)
  (emit (a64-fadd-s 2 0 1))
  (emit-store-s 2 +mb-sub-fz-in+)
  (emit-store-fpsr +mb-fpsr-fz-in+)

  ;; FZ=1 flushes tiny output (2^-126 * 0.5) to +0.0f and sets UFC (bit 3) alone
  (emit-clr-fpsr)
  (emit-load-s 0 +f32-min-norm+)
  (emit-load-s 1 +f32-half+)
  (emit (a64-fmul-s 2 0 1))
  (emit-store-s 2 +mb-sub-fz-out+)
  (emit-store-fpsr +mb-fpsr-fz-out+)

  ;; --- Phase 4: drop to EL0t ---
  (emit-clr-fpsr)
  (emit-set-fpcr 0)
  (emit-imm64 0 +sp0-c0+)
  (emit (a64-msr 3 0 4 1 0 0)) ; SP_EL0
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 4 0 0 0)) ; SPSR_EL1 = EL0t
  (emit-imm64 0 +el0-c0+)
  (emit (a64-msr 3 0 4 0 1 0)) ; ELR_EL1
  (emit (a64-isb))
  (emit (a64-eret)))

(defun emit-el0-c0 ()
  (setq *cursor* +el0-c0+)
  (emit-imm64 10 +mb+)
  ;; Write FPCR.RMode = RM in EL0t and read back
  (emit-set-fpcr +fpcr-rm+)
  (emit (a64-mrs 3 3 4 4 0 0))
  (emit (a64-str-w 0 10 +mb-el0-fpcr+))
  ;; Compute 1.0f / 3.0f in EL0t under RM
  (emit-load-s 0 +f32-one+)
  (emit-load-s 1 +f32-three+)
  (emit (a64-fdiv-s 2 0 1))
  (emit-store-s 2 +mb-el0-div+)
  ;; Read FPSR (expect IXC), clear via MSR FPSR, XZR, read back (expect 0)
  (emit-store-fpsr +mb-el0-fpsr1+)
  (emit-clr-fpsr)
  (emit-store-fpsr +mb-el0-fpsr2+)
  (emit (a64-dsb-sy))
  (emit-imm64 0 +done-val+)
  (emit (a64-str-w 0 10 +mb-done+))
  (emit (a64-b 0)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 44) (emit-at (+ +mb+ (* i 4)) 0))
  (emit-vbar-el1)
  (emit-el3-stub)
  (emit-el1-c0)
  (emit-el0-c0)
  ;; Release Core 0 from +tzram+
  (w32-mmio (+ +pmc+ #x30) (logior #x100 0))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 15))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 14))
  (w32-mmio (+ +flow+ #x40) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((steps 0))
    (loop while (and (< steps 2000)
                     (/= (dev-dma-read32 (+ +mb+ +mb-done+)) +done-val+))
          do (ccplex-step)
             (incf steps)))
  (check "FPCR mask and rounding modes (FADD/FMUL/FDIV/FSQRT/FCVT)"
         (list (dev-dma-read32 (+ +mb+ +mb-fpcr-mask+))
               (dev-dma-read32 (+ +mb+ +mb-add-rn+))
               (dev-dma-read32 (+ +mb+ +mb-add-rp+))
               (dev-dma-read32 (+ +mb+ +mb-add-rm+))
               (dev-dma-read32 (+ +mb+ +mb-add-rz+))
               (dev-dma-read32 (+ +mb+ +mb-nadd-rp+))
               (dev-dma-read32 (+ +mb+ +mb-nadd-rm+))
               (dev-dma-read32 (+ +mb+ +mb-mul-rn+))
               (dev-dma-read32 (+ +mb+ +mb-mul-rp+))
               (dev-dma-read32 (+ +mb+ +mb-div-rn+))
               (dev-dma-read32 (+ +mb+ +mb-div-rz+))
               (dev-dma-read32 (+ +mb+ +mb-sqrt-rm+))
               (dev-dma-read32 (+ +mb+ +mb-sqrt-rp+))
               (dev-dma-read32 (+ +mb+ +mb-cvt-rn+))
               (dev-dma-read32 (+ +mb+ +mb-cvt-rp+)))
         (list +fpcr-mask+
               +f32-one+ +f32-one-ulp+ +f32-one+ +f32-one+
               +f32-neg-one+ +f32-neg-ulp+
               #x3F800002 #x3F800003
               #x3EAAAAAB #x3EAAAAAA
               #x3FB504F3 #x3FB504F4
               +f32-one+ +f32-one-ulp+))
  (check "FPSR sticky cumulative flags (IOC/DZC/OFC/UFC/IXC) and clear"
         (list (dev-dma-read32 (+ +mb+ +mb-fpsr-ioc+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-clr1+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-dzc+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-ofc+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-ufc+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-ixc+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-sticky+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-clr2+)))
         (list +fpsr-ioc+ 0 +fpsr-dzc+
               (logior +fpsr-ofc+ +fpsr-ixc+)
               (logior +fpsr-ufc+ +fpsr-ixc+)
               +fpsr-ixc+
               (logior +fpsr-dzc+ +fpsr-ixc+)
               0))
  (check "FPCR.DN default NaN and FPCR.FZ input/output flush-to-zero"
         (list (dev-dma-read32 (+ +mb+ +mb-nan-prop+))
               (dev-dma-read32 (+ +mb+ +mb-nan-dn+))
               (dev-dma-read32 (+ +mb+ +mb-sub-nofz+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-nofz+))
               (dev-dma-read32 (+ +mb+ +mb-sub-fz-in+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-fz-in+))
               (dev-dma-read32 (+ +mb+ +mb-sub-fz-out+))
               (dev-dma-read32 (+ +mb+ +mb-fpsr-fz-out+)))
         (list +f32-qnan-tag+ +f32-qnan-def+
               +f32-sub-2m127+ 0
               +f32-zero+ +fpsr-idc+
               +f32-zero+ +fpsr-ufc+))
  (check "EL0t MRS/MSR FPCR/FPSR allowed with FPEN=3, zero faults, unmapped == 0"
         (list (dev-dma-read32 (+ +mb+ +mb-el0-fpcr+))
               (dev-dma-read32 (+ +mb+ +mb-el0-div+))
               (dev-dma-read32 (+ +mb+ +mb-el0-fpsr1+))
               (dev-dma-read32 (+ +mb+ +mb-el0-fpsr2+))
               (dev-dma-read32 (+ +mb+ +mb-faults+))
               (dev-dma-read32 (+ +mb+ +mb-done+))
               *soc-unmapped*)
         (list +fpcr-rm+ #x3EAAAAAA +fpsr-ixc+ 0 0 +done-val+ 0))
  (format t "nx_ccplex_fpcr_fpsr_ieee754: all passed~%"))

(run-test)
