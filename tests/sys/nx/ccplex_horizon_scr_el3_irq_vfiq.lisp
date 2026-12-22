;;;; ccplex_horizon_scr_el3_irq_vfiq.lisp - Slice 158: Horizon Kernel
;;;;   Live Cortex-A57 SCR_EL3.IRQ Physical IRQ Routing to Secure EL3 &
;;;;   HCR_EL2.FMO/VF Virtual FIQ Injection into EL1:
;;;;   - Core 0 boots in Secure EL3 (+tzram-c0+ = #x7C010000,
;;;;     GICD_IGROUPR0..3=#xFFFFFFFF, GICD_CTLR=#x3, GICC_PMR=#xFF,
;;;;     GICC_CTLR=#x3, CNTFRQ_EL0=19200000, SCR_EL3=#x503 RW|HCE|IRQ|NS)
;;;;     -> ERET to NS EL2h.
;;;;   - NS EL2h enables LIC0 + GICv2 SPI 0 (INTID=32, TMR1), installs
;;;;     VBAR_EL2 (+0x400 lower-EL64 sync: HVC #1 sets HCR_EL2.VF=1
;;;;     #x80000048, HVC #2 clears HCR_EL2.VF=0 #x80000008), sets
;;;;     HCR_EL2 = RW|FMO (#x80000008), and ERETs to NS EL1h with
;;;;     SPSR_EL2 = #x5 (PSTATE.I=0, PSTATE.F=0 unmasked).
;;;;   - NS EL1h installs VBAR_EL1 (+0x300 current-EL SPx Virtual FIQ),
;;;;     arms TMR1 one-shot (50 us), signals tmr-req=1, and spins until
;;;;     el3-pirq-cnt == 1 (physical IRQ bypasses EL1/EL2 directly to EL3).
;;;;   - EL3 physical IRQ handler at VBAR_EL3+0x480 reads GICC_IAR
;;;;     (spurious check CMP w11, #1023; B.EQ), acks TMR1_PCR bit 30,
;;;;     writes GICC_EOIR, increments el3-pirq-cnt, and ERETs to EL1.
;;;;   - EL1 calls HVC #1 so EL2 injects Virtual FIQ (HCR_EL2.VF=1);
;;;;     EL1 takes Virtual FIQ at VBAR_EL1+0x300, increments el1-vfiq-cnt,
;;;;     calls HVC #2 so EL2 clears HCR_EL2.VF=0, writes #xD1580000, parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +lic+             #x60004000)
(defconstant +tmr+             #x60005000)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +vbar-el3-pa+     #x7C011000)
(defconstant +el3-pirq-pa+     #x7C011C00)
(defconstant +sp-el3-c0+       #x7C013800)

;; Physical DRAM layout
(defconstant +el2-boot-pa+     #x80008000)
(defconstant +el2-sync-pa+     #x80008800)
(defconstant +vbar-el2-pa+     #x8000A000)
(defconstant +sp-el2-pa+       #x8000B800)

(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-vfiq-pa+     #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +scr-el3-irq+     #x00000503) ; RW=1 | HCE=1 | IRQ=1 | NS=1
(defconstant +hcr-el2-fmo+     #x80000008) ; RW | FMO
(defconstant +hcr-el2-fmo-vf+  #x80000048) ; RW | VF | FMO
(defconstant +spsr-el2h+       #x000003C9) ; EL2h, DAIF masked
(defconstant +spsr-el1h-unmk+  #x00000005) ; EL1h, PSTATE.I=0, PSTATE.F=0 unmasked

;; Timer / GIC constants
(defconstant +tmr1-intid+      32)
(defconstant +tmr1-oneshot-50+ (logior (ash 1 31) 50))
(defconstant +tmr1-w1c+        (ash 1 30))

;; Sentinels
(defconstant +done-mark+       #xD1580000)

;; Shared RAM mailbox offsets
(defconstant +off-el3-cur+       #x00)
(defconstant +off-el2-cur+       #x04)
(defconstant +off-el1-cur+       #x08)
(defconstant +off-tmr-req+       #x0C)
(defconstant +off-el3-pirq-cnt+  #x10)
(defconstant +off-pirq-intid+    #x14)
(defconstant +off-el1-vfiq-cnt+  #x18)
(defconstant +off-el2-hvc-cnt+   #x1C)
(defconstant +off-hvc-esr+       #x20)
(defconstant +off-fault-cnt+     #x24)
(defconstant +off-fault-esr+     #x28)
(defconstant +off-done+          #x2C)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-ubfx-w-0-16 (rd rn)
  (declare (type u32 rd rn))
  (logior #x53003C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-hvc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)   (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-currentel (rt)    (declare (type u32 rt)) (logior #xD5384240 rt))

(defun a64-msr-scr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-vbar-el3 (rt)     (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-spsr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)      (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-mrs-esr-el3 (rt)      (declare (type u32 rt)) (logior #xD53E5200 rt))

(defun a64-msr-hcr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-vbar-el2 (rt)     (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-spsr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)      (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-esr-el2 (rt)      (declare (type u32 rt)) (logior #xD53C5200 rt))

(defun a64-msr-vbar-el1 (rt)     (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-mrs-esr-el1 (rt)      (declare (type u32 rt)) (logior #xD5385200 rt))

(defconstant +insn-dsb-ish+      #xD5033B9F)
(defconstant +insn-isb+          #xD5033FDF)
(defconstant +insn-eret+         #xD69F03E0)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (declare (type u32 w1 w2 w3))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-eq (ash (- target-pa branch-pa) -2))))

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

(defun emit-fault-park (shared-pa esr-insn)
  (declare (type u64 shared-pa) (type u32 esr-insn))
  (emit-imm64 10 shared-pa)
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit esr-insn)
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun emit-el3 ()
  ;; Core 0 Secure EL3 entry at +tzram-c0+
  (emit-at +tzram-c0+)
  (emit-imm64 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +shared-pa+)
  (emit (a64-mrs-currentel 11))
  (emit (a64-strw 11 10 +off-el3-cur+))

  ;; Configure GICv2 Group 1 (Non-Secure) and enable Distributor + CPU 0 interface
  (emit-imm64 10 +gicd+)
  (emit-imm32 11 +all+)
  (emit (a64-strw 11 10 #x080)) ; GICD_IGROUPR0
  (emit (a64-strw 11 10 #x084)) ; GICD_IGROUPR1
  (emit (a64-strw 11 10 #x088)) ; GICD_IGROUPR2
  (emit (a64-strw 11 10 #x08C)) ; GICD_IGROUPR3
  (emit-imm32 11 #x3)
  (emit (a64-strw 11 10 #x000)) ; GICD_CTLR = EnableGrp0 | EnableGrp1

  (emit-imm64 10 +gicc+)
  (emit-imm32 11 #xFF)
  (emit (a64-strw 11 10 #x004)) ; GICC_PMR = #xFF
  (emit-imm32 11 #x7)
  (emit (a64-strw 11 10 #x000)) ; GICC_CTLR = EnableGrp0 | EnableGrp1 | AckCtl

  ;; Timer frequency, VBAR_EL3, SCR_EL3=#x503 (RW|HCE|IRQ|NS), ERET to NS EL2h
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm64 10 +vbar-el3-pa+)
  (emit (a64-msr-vbar-el3 10))
  (emit-imm32 10 +scr-el3-irq+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el2h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm64 10 +el2-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; Unexpected EL3 lower-EL64 sync parks cleanly
  (emit-at (+ +vbar-el3-pa+ #x400))
  (emit-fault-park +shared-pa+ (a64-mrs-esr-el3 11))

  ;; VBAR_EL3 +0x480: lower-EL64 physical IRQ (SCR_EL3.IRQ=1) -> +el3-pirq-pa+
  (emit-at (+ +vbar-el3-pa+ #x480))
  (emit-imm64 10 +el3-pirq-pa+)
  (emit (a64-br 10))

  ;; EL3 physical IRQ handler: ack GIC/TMR1, increment el3-pirq-cnt, ERET
  (emit-at +el3-pirq-pa+)
  (let ((b-spurious 0))
    (declare (type u64 b-spurious))
    (emit-imm64 10 +gicc+)
    (emit (a64-ldrw 11 10 #x00C)) ; GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))
    (setq b-spurious *emit-pc*)
    (emit (a64-b-eq 0))

    (emit-imm64 12 +shared-pa+)
    (emit (a64-strw 11 12 +off-pirq-intid+))

    ;; Ack TMR1_PCR bit 30 (W1C) and write GICC_EOIR
    (emit-imm64 13 +tmr+)
    (emit-imm32 14 +tmr1-w1c+)
    (emit (a64-strw 14 13 #x04))
    (emit (a64-strw 11 10 #x010)) ; GICC_EOIR

    ;; Increment el3-pirq-cnt
    (emit (a64-ldrw 14 12 +off-el3-pirq-cnt+))
    (emit (a64-addw-imm 14 14 1))
    (emit (a64-strw 14 12 +off-el3-pirq-cnt+))
    (emit +insn-dsb-ish+)

    (patch-b-eq b-spurious *emit-pc*)
    (emit +insn-eret+)))

(defun emit-el2 ()
  ;; NS EL2h entry at +el2-boot-pa+
  (emit-at +el2-boot-pa+)
  (emit-imm64 10 +sp-el2-pa+)
  (emit (a64-mov-sp 10))
  (emit-imm64 10 +shared-pa+)
  (emit (a64-mrs-currentel 11))
  (emit (a64-strw 11 10 +off-el2-cur+))

  ;; Install VBAR_EL2
  (emit-imm64 10 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 10))

  ;; Enable GICv2 SPI 0 (INTID=32, TMR1) via LIC0 + GICD
  (emit-imm64 10 +lic+)
  (emit-imm32 11 1)
  (emit (a64-strw 11 10 #x024)) ; ICTLR0 IER_SET bit 0 (TMR1)
  (emit-imm64 10 +gicd+)
  (emit-imm32 11 1)
  (emit (a64-strw 11 10 #x104)) ; GICD_ISENABLER1 bit 0 (SPI 32)
  (emit (a64-strw 11 10 #x820)) ; GICD_ITARGETSR[32] -> core 0
  (emit-imm32 11 #x40)
  (emit (a64-strw 11 10 #x420)) ; GICD_IPRIORITYR[32] = #x40

  ;; Set HCR_EL2 = RW | FMO (#x80000008) and ERET to NS EL1h with I=0, F=0
  (emit-imm32 10 +hcr-el2-fmo+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +spsr-el1h-unmk+)
  (emit (a64-msr-spsr-el2 10))
  (emit-imm64 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL2 +0x200: unexpected current-EL sync parks cleanly
  (emit-at (+ +vbar-el2-pa+ #x200))
  (emit-fault-park +shared-pa+ (a64-mrs-esr-el2 11))

  ;; VBAR_EL2 +0x400: lower-EL64 sync (HVC #1 / HVC #2) -> +el2-sync-pa+
  (emit-at (+ +vbar-el2-pa+ #x400))
  (emit-imm64 10 +el2-sync-pa+)
  (emit (a64-br 10))

  ;; VBAR_EL2 +0x480: unexpected lower-EL64 IRQ parks cleanly (should route to EL3)
  (emit-at (+ +vbar-el2-pa+ #x480))
  (emit-fault-park +shared-pa+ (a64-mrs-esr-el2 11))

  ;; EL2 sync handler: HVC #1 sets HCR_EL2.VF=1, HVC #2 clears HCR_EL2.VF=0
  (emit-at +el2-sync-pa+)
  (let ((b-not-hvc 0)
        (b-not-hvc1 0)
        (b-not-hvc2 0))
    (declare (type u64 b-not-hvc b-not-hvc1 b-not-hvc2))
    (emit (a64-mrs-esr-el2 11))
    (emit (a64-lsr-w-26 12 11))
    (emit (a64-cmp-w-imm 12 #x16))
    (setq b-not-hvc *emit-pc*)
    (emit (a64-b-ne 0))

    (emit-imm64 10 +shared-pa+)
    (emit (a64-strw 11 10 +off-hvc-esr+))
    (emit (a64-ldrw 13 10 +off-el2-hvc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 10 +off-el2-hvc-cnt+))

    ;; Extract ISS (HVC imm16) from ESR_EL2[15:0]
    (emit (a64-ubfx-w-0-16 13 11))
    (emit (a64-cmp-w-imm 13 1))
    (setq b-not-hvc1 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; HVC #1: inject Virtual FIQ (HCR_EL2 = RW | VF | FMO = #x80000048)
    (emit-imm32 14 +hcr-el2-fmo-vf+)
    (emit (a64-msr-hcr-el2 14))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-ne b-not-hvc1 *emit-pc*)
    (emit (a64-cmp-w-imm 13 2))
    (setq b-not-hvc2 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; HVC #2: clear Virtual FIQ (HCR_EL2 = RW | FMO = #x80000008)
    (emit-imm32 14 +hcr-el2-fmo+)
    (emit (a64-msr-hcr-el2 14))
    (emit +insn-dsb-ish+)
    (emit +insn-isb+)
    (emit +insn-eret+)

    (patch-b-ne b-not-hvc *emit-pc*)
    (patch-b-ne b-not-hvc2 *emit-pc*)
    (emit-fault-park +shared-pa+ (a64-mrs-esr-el2 11))))

(defun emit-el1 ()
  ;; NS EL1h entry at +el1-boot-pa+
  (emit-at +el1-boot-pa+)
  (let ((spin-pirq 0)
        (spin-vfiq 0))
    (declare (type u64 spin-pirq spin-vfiq))
    (emit-imm64 10 +sp-el1-pa+)
    (emit (a64-mov-sp 10))
    (emit-imm64 10 +vbar-el1-pa+)
    (emit (a64-msr-vbar-el1 10))
    (emit-imm64 19 +shared-pa+)
    (emit (a64-mrs-currentel 11))
    (emit (a64-strw 11 19 +off-el1-cur+))

    ;; Arm TMR1 one-shot timer (50 us) and signal host loop to advance SoC time
    (emit-imm64 10 +tmr+)
    (emit-imm32 11 +tmr1-oneshot-50+)
    (emit (a64-strw 11 10 #x00))
    (emit-imm32 11 1)
    (emit (a64-strw 11 19 +off-tmr-req+))
    (emit +insn-dsb-ish+)

    ;; Spin until EL3 physical IRQ handler increments el3-pirq-cnt to 1
    (setq spin-pirq *emit-pc*)
    (emit (a64-ldrw 11 19 +off-el3-pirq-cnt+))
    (emit (a64-cmp-w-imm 11 1))
    (emit (a64-b-ne (ash (- spin-pirq *emit-pc*) -2)))

    ;; Request EL2 to inject Virtual FIQ via HCR_EL2.VF=1
    (emit (a64-hvc 1))

    ;; Spin until EL1 Virtual FIQ handler increments el1-vfiq-cnt to 1
    (setq spin-vfiq *emit-pc*)
    (emit (a64-ldrw 11 19 +off-el1-vfiq-cnt+))
    (emit (a64-cmp-w-imm 11 1))
    (emit (a64-b-ne (ash (- spin-vfiq *emit-pc*) -2)))

    ;; Write done marker and park
    (emit-imm32 10 +done-mark+)
    (emit (a64-strw 10 19 +off-done+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0)))

  ;; VBAR_EL1 +0x200: unexpected current-EL sync parks cleanly
  (emit-at (+ +vbar-el1-pa+ #x200))
  (emit-fault-park +shared-pa+ (a64-mrs-esr-el1 11))

  ;; VBAR_EL1 +0x280: unexpected current-EL IRQ parks cleanly
  (emit-at (+ +vbar-el1-pa+ #x280))
  (emit-fault-park +shared-pa+ (a64-mrs-esr-el1 11))

  ;; VBAR_EL1 +0x300: current-EL SPx Virtual FIQ -> +el1-vfiq-pa+
  (emit-at (+ +vbar-el1-pa+ #x300))
  (emit-imm64 10 +el1-vfiq-pa+)
  (emit (a64-br 10))

  ;; EL1 Virtual FIQ handler: increment count, call HVC #2 to clear HCR_EL2.VF
  (emit-at +el1-vfiq-pa+)
  (emit-imm64 10 +shared-pa+)
  (emit (a64-ldrw 11 10 +off-el1-vfiq-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-el1-vfiq-cnt+))
  (emit +insn-dsb-ish+)
  (emit (a64-hvc 2))
  (emit +insn-eret+))

(defun test-horizon-scr-el3-irq-vfiq ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (emit-el3)
  (emit-el2)
  (emit-el1)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc-base+ #x30) (logior #x100 0))
  (w32 (+ +pmc-base+ #x30) (logior #x100 15))
  (w32 (+ +pmc-base+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0)
        (tmr-fired 0))
    (declare (type u32 steps tmr-fired))
    (loop while (and (< steps 10000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (when (and (= tmr-fired 0)
                        (= (r32 (+ +shared-pa+ +off-tmr-req+)) 1))
               (soc-advance 100)
               (sys.nx.soc::soc-irqs)
               (setq tmr-fired 1))
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+)))
         '(12 8 4))
  (check "SCR_EL3.IRQ routed TMR1 physical IRQ to EL3 (cnt=1, INTID=32)"
         (list (r32 (+ +shared-pa+ +off-el3-pirq-cnt+))
               (r32 (+ +shared-pa+ +off-pirq-intid+)))
         (list 1 +tmr1-intid+))
  (check "HCR_EL2.VF injected Virtual FIQ into EL1 (cnt=1)"
         (r32 (+ +shared-pa+ +off-el1-vfiq-cnt+)) 1)
  (check "EL2 handled HVC #1 and HVC #2 (cnt=2, EC=#x16)"
         (list (r32 (+ +shared-pa+ +off-el2-hvc-cnt+))
               (ash (r32 (+ +shared-pa+ +off-hvc-esr+)) -26))
         '(2 #x16))
  (check "GIC IRQ line deasserted on core 0"
         (gic-irq *gic* 0) 0)
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-scr-el3-irq-vfiq)
(format t "nx_ccplex_horizon_scr_el3_irq_vfiq: all passed~%")
