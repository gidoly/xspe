;;;; Switch/NX LLE Slice 252:
;;;; Live 4-Core SMP Cold-Boot AArch64 Scalar FP64, FPCR/FPSR & CPACR_EL1.FPEN Trap
;;;; (BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t):
;;;;
;;;;   1) CPACR_EL1.FPEN FP/SIMD Access Trap & Lazy-Enable Recovery across All 4 Cores (EL1h):
;;;;      - Set CPACR_EL1 = 0 (FPEN=00, traps FP/SIMD at EL1 and EL0).
;;;;      - Execute FMOV D1, X1 -> triggers live Synchronous Exception (VBAR_EL1+0x200,
;;;;        EC=#x07, ESR_EL1=#x1FE00000).
;;;;      - Handler checks EC==#x07, records ESR_EL1 & trap count, enables
;;;;        CPACR_EL1=#x00300000 (FPEN=11), ISB, records CPACR_EL1, and ERETs to
;;;;        re-execute FMOV D1, X1 seamlessly.
;;;;   2) AArch64 Scalar Double-Precision IEEE-754 Arithmetic & Conversion Suite (All 4 Cores):
;;;;      - Load D1=3.5, D2=-2.25, D3=10.0, D4=9.0, D5=2.0, D6=2.75 via FMOV Dd, Xn.
;;;;      - Exact 64-bit IEEE-754 results for FADD, FSUB, FMUL, FDIV (9.0/2.0=4.5),
;;;;        FMADD (3.5*-2.25+10.0=2.125), FSQRT (sqrt(9.0)=3.0), FCMP + FCSEL (GT/LT).
;;;;      - Exact signed 32-bit integer conversions (FCVTZS, FCVTNS, FCVTPS, FCVTMS)
;;;;        on -2.25 (-2, -2, -2, -3) and 2.75 (2, 3, 3, 2).
;;;;      - FPCR rounding mode round-trip (MRS/MSR FPCR = #x00C00000, restored to 0)
;;;;        and FPSR sticky flag (clear to 0, confirm 0, FCVTZS(-2.25) raises IXC #x10).
;;;;   3) Clean EL0t drop (no MPIDR_EL1 read in EL0) -> SVC #0x7F completion,
;;;;      PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2520000, zero unexpected faults, zero unmapped SoC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-fp64-fpcr-cptr-trap-slice252
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-fp64-fpcr-cptr-trap-slice252)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice252 check failed"))))

;; Physical MMIO bases (Tegra X1)
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +tzram+         #x7C010000)

;; CCPLEX layout (TZRAM / DRAM, 4 KiB aligned)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011800)
(defconstant +sp3-base+      #x7C016800)
(defconstant +el1-entry+     #x80012000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-spx+  #x80014A00)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Boot / completion constants
(defconstant +scr-el3-init+   #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+   #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+      #xB2520004)
(defconstant +done-mark+      #xD2520000)
(defconstant +svc-imm-done+   #x7F)
(defconstant +esr-svc-done+   #x5600007F)
(defconstant +esr-fp-trap+    #x1FE00000) ; EC=#x07 | IL=1 | ISS=#x1E00000
(defconstant +cpacr-fpen-on+  #x00300000) ; FPEN = 0b11
(defconstant +fpcr-rmode-rz+  #x00C00000) ; RMode = 0b11 (round toward zero)
(defconstant +fpsr-ixc-bit+   #x00000010) ; IXC = bit 4

;; IEEE-754 double-precision bit patterns (verified in Python)
(defconstant +f64-3p5+        #x400C000000000000) ; 3.5
(defconstant +f64-neg-2p25+   #xC002000000000000) ; -2.25
(defconstant +f64-10p0+       #x4024000000000000) ; 10.0
(defconstant +f64-9p0+        #x4022000000000000) ; 9.0
(defconstant +f64-2p0+        #x4000000000000000) ; 2.0
(defconstant +f64-2p75+       #x4006000000000000) ; 2.75
(defconstant +f64-want-add+   #x3FF4000000000000) ; 3.5 + (-2.25) = 1.25
(defconstant +f64-want-sub+   #x4017000000000000) ; 3.5 - (-2.25) = 5.75
(defconstant +f64-want-mul+   #xC01F800000000000) ; 3.5 * (-2.25) = -7.875
(defconstant +f64-want-div+   #x4012000000000000) ; 9.0 / 2.0 = 4.5
(defconstant +f64-want-madd+  #x4001000000000000) ; 3.5 * (-2.25) + 10.0 = 2.125
(defconstant +f64-want-sqrt+  #x4008000000000000) ; sqrt(9.0) = 3.0

;; Shared mailbox offsets relative to +shared+ (#x80020000)
(defconstant +mb-el3-cur+       #x000)
(defconstant +mb-el2-cur+       #x010)
(defconstant +mb-el1-cur+       #x020)
(defconstant +mb-el0-seen+      #x030)
(defconstant +mb-el0-spsr+      #x040)
(defconstant +mb-done-esr+      #x050)
(defconstant +mb-unexp-cnt+     #x060)
(defconstant +mb-unexp-esr+     #x064)
(defconstant +mb-done-cnt+      #x068)
(defconstant +mb-done-flag+     #x06C)
(defconstant +mb-fp-trap-cnt+   #x070)
(defconstant +mb-fp-trap-esr+   #x080)
(defconstant +mb-fp-trap-cpacr+ #x090)
(defconstant +mb-fpcr-rt+       #x0A0)
(defconstant +mb-fpsr-clr+      #x0B0)
(defconstant +mb-fpsr-ixc+      #x0C0)
(defconstant +mb-bar-done+      #x100)
;; Per-core FP64 result slots (stride #x80 = 128 bytes per core)
(defconstant +mb-fp-base+       #x400)
(defconstant +mb-fp-stride+     #x080)
(defconstant +slot-fmov+        #x00)
(defconstant +slot-fadd+        #x08)
(defconstant +slot-fsub+        #x10)
(defconstant +slot-fmul+        #x18)
(defconstant +slot-fdiv+        #x20)
(defconstant +slot-fmadd+       #x28)
(defconstant +slot-fsqrt+       #x30)
(defconstant +slot-fcsel-gt+    #x38)
(defconstant +slot-fcsel-lt+    #x40)
(defconstant +slot-cvtzs-neg+   #x48)
(defconstant +slot-cvtns-neg+   #x4C)
(defconstant +slot-cvtps-neg+   #x50)
(defconstant +slot-cvtms-neg+   #x54)
(defconstant +slot-cvtzs-pos+   #x58)
(defconstant +slot-cvtns-pos+   #x5C)
(defconstant +slot-cvtps-pos+   #x60)
(defconstant +slot-cvtms-pos+   #x64)

;; Low-level SoC helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa (logand v #xFFFFFFFF) +all+))

(defun r32 (pa)
  (declare (type u32 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

(defun r64 (pa)
  (declare (type u32 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun r32-range (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

;; ARM32 (BPMP) helpers
(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 helpers (verified against src/isa/arm/a64/gen/enc.lisp)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-lsr-w-imm (rd rn s)    (logior #x53007C00 (ash (logand s 31) 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

;; Scalar double-precision FP helpers (ftype = 01)
(defun a64-fmov-x2d (rd rn)       (logior #x9E670000 (ash rn 5) rd))
(defun a64-fmov-d2x (rd rn)       (logior #x9E660000 (ash rn 5) rd))
(defun a64-fadd-d (rd rn rm)      (logior #x1E602800 (ash rm 16) (ash rn 5) rd))
(defun a64-fsub-d (rd rn rm)      (logior #x1E603800 (ash rm 16) (ash rn 5) rd))
(defun a64-fmul-d (rd rn rm)      (logior #x1E600800 (ash rm 16) (ash rn 5) rd))
(defun a64-fdiv-d (rd rn rm)      (logior #x1E601800 (ash rm 16) (ash rn 5) rd))
(defun a64-fmadd-d (rd rn rm ra)  (logior #x1F400000 (ash rm 16) (ash ra 10) (ash rn 5) rd))
(defun a64-fsqrt-d (rd rn)        (logior #x1E61C000 (ash rn 5) rd))
(defun a64-fcmp-d (rn rm)         (logior #x1E602000 (ash rm 16) (ash rn 5)))
(defun a64-fcsel-d (rd rn rm c)   (logior #x1E600C00 (ash rm 16) (ash (logand c 15) 12) (ash rn 5) rd))
(defun a64-fcvtns-w-d (rd rn)     (logior #x1E600000 (ash rn 5) rd))
(defun a64-fcvtps-w-d (rd rn)     (logior #x1E680000 (ash rn 5) rd))
(defun a64-fcvtms-w-d (rd rn)     (logior #x1E700000 (ash rn 5) rd))
(defun a64-fcvtzs-w-d (rd rn)     (logior #x1E780000 (ash rn 5) rd))

(defvar *emit-pc* 0)
(declaim (type u32 *emit-pc*))

(defun emit-at (addr)
  (declare (type u32 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u32 addr insn))
  (w32 addr insn))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (let ((h0 (logand val #xFFFF))
        (h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd h0 0))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun emit-barrier (mb-off)
  (emit (a64-dsb-ish))
  (emit-imm32 24 (+ +shared+ mb-off))
  (emit-atomic-inc 24 25 26)
  (emit-wait-eq 20 mb-off 4))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

(defun emit-vec-branch (base off target)
  (let ((pc (+ base off)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr esr-op1)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 esr-op1 5 2 0 25))
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  (emit #xE3A00101)
  (emit #xE3800801)
  (emit #xE3800C08)
  (emit-bpmp-store-lit 0 1)
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core CCPLEX EL3 -> EL2h
(defun emit-ccplex-el3 ()
  (emit-unexp-handler +el3-unexp+ 6)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))                   ; CurrentEL = 12
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
  ;; Core 0 wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))       ; CE1
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))       ; CE2
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))       ; CE3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (let ((lbl *emit-pc*)) (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h -> EL1h
(defun emit-ccplex-el2 ()
  (emit-unexp-handler +el2-unexp+ 4)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit (a64-movz 9 #x8000 1))
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW(31)
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 3: 4-Core EL0t (+el0-entry+, X19 = core_id, never read MPIDR_EL1 in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core EL1h (CPACR_EL1.FPEN Trap -> FP64 IEEE-754 & FCVT/FPCR/FPSR -> EL0t)
(defun emit-ccplex-el1 ()
  (emit-unexp-handler +el1-unexp+ 0)
  (dolist (off '(#x000 #x080 #x100 #x180 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x200 +el1-sync-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)

  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1

  ;; X22 = per-core FP64 result base (+shared+ + +mb-fp-base+ + core_id * 128)
  (emit-imm32 22 (+ +shared+ +mb-fp-base+))
  (emit (a64-add-x-lsl 22 22 19 7))

  ;; 1) Force CPACR_EL1 = 0 (FPEN=00 -> traps FP/SIMD at EL1 and EL0)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1 = 0
  (emit (a64-isb))

  ;; Load X1 = 3.5 (preserved across trap handler) and execute FMOV D1, X1 -> traps EC=#x07!
  (emit-imm64 1 +f64-3p5+)
  (emit (a64-fmov-x2d 1 1))                             ; TRAPS -> VBAR_EL1+0x200 -> re-executes!

  ;; Store D1 back to verify lazy-enable + ERET re-execution succeeded
  (emit (a64-fmov-d2x 0 1))
  (emit (a64-strx 0 22 +slot-fmov+))

  ;; 2) FPCR rounding mode round-trip (MRS/MSR FPCR)
  (emit-imm32 9 +fpcr-rmode-rz+)
  (emit (a64-msr 3 3 4 4 0 9))                          ; MSR FPCR, #x00C00000
  (emit (a64-mrs 3 3 4 4 0 10))                         ; MRS X10, FPCR
  (emit (a64-strw 10 21 +mb-fpcr-rt+))
  (emit-imm32 9 0)
  (emit (a64-msr 3 3 4 4 0 9))                          ; restore FPCR = 0 (RNE)

  ;; Clear FPSR and confirm 0
  (emit-imm32 9 0)
  (emit (a64-msr 3 3 4 4 1 9))                          ; MSR FPSR, XZR
  (emit (a64-mrs 3 3 4 4 1 10))                         ; MRS X10, FPSR
  (emit (a64-strw 10 21 +mb-fpsr-clr+))

  ;; 3) Load remaining double-precision operands
  (emit-imm64 2 +f64-neg-2p25+) (emit (a64-fmov-x2d 2 2))
  (emit-imm64 3 +f64-10p0+)     (emit (a64-fmov-x2d 3 3))
  (emit-imm64 4 +f64-9p0+)      (emit (a64-fmov-x2d 4 4))
  (emit-imm64 5 +f64-2p0+)      (emit (a64-fmov-x2d 5 5))
  (emit-imm64 6 +f64-2p75+)     (emit (a64-fmov-x2d 6 6))

  ;; Scalar FP64 arithmetic
  (emit (a64-fadd-d 10 1 2))    (emit (a64-fmov-d2x 0 10)) (emit (a64-strx 0 22 +slot-fadd+))
  (emit (a64-fsub-d 11 1 2))    (emit (a64-fmov-d2x 0 11)) (emit (a64-strx 0 22 +slot-fsub+))
  (emit (a64-fmul-d 12 1 2))    (emit (a64-fmov-d2x 0 12)) (emit (a64-strx 0 22 +slot-fmul+))
  (emit (a64-fdiv-d 13 4 5))    (emit (a64-fmov-d2x 0 13)) (emit (a64-strx 0 22 +slot-fdiv+))
  (emit (a64-fmadd-d 14 1 2 3)) (emit (a64-fmov-d2x 0 14)) (emit (a64-strx 0 22 +slot-fmadd+))
  (emit (a64-fsqrt-d 15 4))     (emit (a64-fmov-d2x 0 15)) (emit (a64-strx 0 22 +slot-fsqrt+))

  ;; FCMP + FCSEL (3.5 vs -2.25)
  (emit (a64-fcmp-d 1 2))
  (emit (a64-fcsel-d 16 1 2 12)) (emit (a64-fmov-d2x 0 16)) (emit (a64-strx 0 22 +slot-fcsel-gt+))
  (emit (a64-fcsel-d 17 1 2 11)) (emit (a64-fmov-d2x 0 17)) (emit (a64-strx 0 22 +slot-fcsel-lt+))

  ;; Signed 32-bit integer conversions on -2.25 (-2, -2, -2, -3)
  (emit (a64-fcvtzs-w-d 10 2)) (emit (a64-strw 10 22 +slot-cvtzs-neg+))
  (emit (a64-fcvtns-w-d 11 2)) (emit (a64-strw 11 22 +slot-cvtns-neg+))
  (emit (a64-fcvtps-w-d 12 2)) (emit (a64-strw 12 22 +slot-cvtps-neg+))
  (emit (a64-fcvtms-w-d 13 2)) (emit (a64-strw 13 22 +slot-cvtms-neg+))

  ;; Capture FPSR after inexact FCVT(-2.25) -> IXC (bit 4, #x10) must be set
  (emit (a64-mrs 3 3 4 4 1 10))                         ; MRS X10, FPSR
  (emit (a64-strw 10 21 +mb-fpsr-ixc+))

  ;; Signed 32-bit integer conversions on 2.75 (2, 3, 3, 2)
  (emit (a64-fcvtzs-w-d 10 6)) (emit (a64-strw 10 22 +slot-cvtzs-pos+))
  (emit (a64-fcvtns-w-d 11 6)) (emit (a64-strw 11 22 +slot-cvtns-pos+))
  (emit (a64-fcvtps-w-d 12 6)) (emit (a64-strw 12 22 +slot-cvtps-pos+))
  (emit (a64-fcvtms-w-d 13 6)) (emit (a64-strw 13 22 +slot-cvtms-pos+))

  ;; Barrier before dropping to EL0t
  (emit-barrier +mb-bar-done+)

  ;; Drop cleanly to EL0t (X19 carries core_id; never read MPIDR_EL1 in EL0)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL1h Synchronous Handler (VBAR_EL1 + 0x200): expects CPACR_EL1.FPEN trap (EC=#x07)
  ;; Preserves X1, X19, X20, X21, X22; clobbers only X9, X10, X11.
  (emit-at +el1-sync-spx+)
  (emit (a64-mrs 3 0 5 2 0 9))                          ; W9 = ESR_EL1
  (emit (a64-lsr-w-imm 10 9 26))                        ; W10 = EC
  (emit (a64-cmp-w-imm 10 #x07))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-fp-trap-esr+))
    (emit (a64-ldrw 10 21 +mb-fp-trap-cnt+))
    (emit (a64-add-w-imm 10 10 1))
    (emit (a64-strw 10 21 +mb-fp-trap-cnt+))
    (emit-imm32 11 +cpacr-fpen-on+)
    (emit (a64-msr 3 0 1 0 2 11))                       ; CPACR_EL1 = #x00300000 (FPEN=11)
    (emit (a64-isb))
    (emit (a64-mrs 3 0 1 0 2 10))                       ; read back CPACR_EL1
    (emit (a64-strw 10 21 +mb-fp-trap-cpacr+))
    (emit (a64-eret))                                   ; re-execute faulting FP insn
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))
  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2)))

  ;; EL0t Synchronous Handler (VBAR_EL1 + 0x400): expects SVC #0x7F
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 9))                          ; W9 = ESR_EL1
  (emit-imm32 10 +esr-svc-done+)
  (emit (logior #x6B0A001F (ash 9 5)))                  ; CMP W9, W10
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-done-esr+))
    (emit (a64-mrs 3 0 4 0 0 10))                       ; SPSR_EL1
    (emit (a64-strw 10 21 +mb-el0-spsr+))
    (emit (a64-dsb-ish))
    (emit-imm32 24 (+ +shared+ +mb-done-cnt+))
    (emit-atomic-inc 24 25 26)
    (emit-wait-eq 20 +mb-done-cnt+ 4)
    ;; Core 0 stamps PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2520000
    (emit (a64-cmp-w-imm 19 0))
    (let ((b-done-sec *emit-pc*))
      (emit 0)
      (emit-imm32 11 +pmc+)
      (emit-imm32 12 4)
      (emit (a64-strw 12 11 #x05C))                     ; PMC_SCRATCH3 = 4
      (emit-imm32 12 +done-mark+)
      (emit (a64-strw 12 11 #x060))                     ; PMC_SCRATCH4 = #xD2520000
      (emit-imm32 12 1)
      (emit (a64-strw 12 20 +mb-done-flag+))
      (let ((lbl *emit-pc*)) (patch32 b-done-sec (a64-b-ne (ash (- lbl b-done-sec) -2)))))
    (emit (a64-b 0))
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))

  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 512) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-fpcr-rt+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-fpsr-clr+ (* c 4)) #xDEAD))

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 360000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t and returned via SVC #0x7F"
         (list (r32-range (+ +shared+ +mb-el3-cur+) 4)
               (r32-range (+ +shared+ +mb-el2-cur+) 4)
               (r32-range (+ +shared+ +mb-el1-cur+) 4)
               (r32-range (+ +shared+ +mb-el0-seen+) 4)
               (mapcar (lambda (s) (logand s #x0FFFFFFF))
                       (r32-range (+ +shared+ +mb-el0-spsr+) 4))
               (r32-range (+ +shared+ +mb-done-esr+) 4))
         (list '(12 12 12 12) '(8 8 8 8) '(4 4 4 4) '(1 1 1 1)
               '(0 0 0 0)
               (list +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+)))

  (check "All 4 cores took CPACR_EL1.FPEN trap (EC=0x07), lazy-enabled, and re-executed FMOV"
         (list (r32-range (+ +shared+ +mb-fp-trap-cnt+) 4)
               (r32-range (+ +shared+ +mb-fp-trap-esr+) 4)
               (r32-range (+ +shared+ +mb-fp-trap-cpacr+) 4)
               (loop for c from 0 below 4
                     for base = (+ +shared+ +mb-fp-base+ (* c +mb-fp-stride+))
                     collect (r64 (+ base +slot-fmov+))))
         (list '(1 1 1 1)
               (list +esr-fp-trap+ +esr-fp-trap+ +esr-fp-trap+ +esr-fp-trap+)
               (list +cpacr-fpen-on+ +cpacr-fpen-on+ +cpacr-fpen-on+ +cpacr-fpen-on+)
               (list +f64-3p5+ +f64-3p5+ +f64-3p5+ +f64-3p5+)))

  (check "All 4 cores passed scalar FP64 FADD/FSUB/FMUL/FDIV/FMADD/FSQRT and FCMP/FCSEL"
         (loop for c from 0 below 4
               for base = (+ +shared+ +mb-fp-base+ (* c +mb-fp-stride+))
               collect (list (r64 (+ base +slot-fadd+))
                             (r64 (+ base +slot-fsub+))
                             (r64 (+ base +slot-fmul+))
                             (r64 (+ base +slot-fdiv+))
                             (r64 (+ base +slot-fmadd+))
                             (r64 (+ base +slot-fsqrt+))
                             (r64 (+ base +slot-fcsel-gt+))
                             (r64 (+ base +slot-fcsel-lt+))))
         (loop repeat 4
               collect (list +f64-want-add+
                             +f64-want-sub+
                             +f64-want-mul+
                             +f64-want-div+
                             +f64-want-madd+
                             +f64-want-sqrt+
                             +f64-3p5+
                             +f64-neg-2p25+)))

  (check "All 4 cores passed FCVTZS/FCVTNS/FCVTPS/FCVTMS on -2.25 and 2.75"
         (loop for c from 0 below 4
               for base = (+ +shared+ +mb-fp-base+ (* c +mb-fp-stride+))
               collect (list (r32 (+ base +slot-cvtzs-neg+))
                             (r32 (+ base +slot-cvtns-neg+))
                             (r32 (+ base +slot-cvtps-neg+))
                             (r32 (+ base +slot-cvtms-neg+))
                             (r32 (+ base +slot-cvtzs-pos+))
                             (r32 (+ base +slot-cvtns-pos+))
                             (r32 (+ base +slot-cvtps-pos+))
                             (r32 (+ base +slot-cvtms-pos+))))
         (loop repeat 4
               collect '(#xFFFFFFFE #xFFFFFFFE #xFFFFFFFE #xFFFFFFFD
                         2 3 3 2)))

  (check "All 4 cores verified FPCR RMode round-trip and FPSR IXC sticky flag"
         (list (r32-range (+ +shared+ +mb-fpcr-rt+) 4)
               (r32-range (+ +shared+ +mb-fpsr-clr+) 4)
               (mapcar (lambda (s) (logand s +fpsr-ixc-bit+))
                       (r32-range (+ +shared+ +mb-fpsr-ixc+) 4)))
         (list (list +fpcr-rmode-rz+ +fpcr-rmode-rz+ +fpcr-rmode-rz+ +fpcr-rmode-rz+)
               '(0 0 0 0)
               (list +fpsr-ixc-bit+ +fpsr-ixc-bit+ +fpsr-ixc-bit+ +fpsr-ixc-bit+)))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_fp64_fpcr_cptr_trap_slice252: all passed~%"))

(run-test)
