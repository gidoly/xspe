;;;; Switch/NX LLE Slice 259:
;;;; Live 4-Core SMP Cold-Boot EL2 -> EL1 Virtual IRQ & Virtual FIQ Injection Suite
;;;; (BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t):
;;;;
;;;;   1) EL2 -> EL1 Virtual IRQ (HCR_EL2.IMO=1 | VI=1) across all 4 cores:
;;;;      - EL2h sets HCR_EL2 = #x80000018 (RW | IMO | FMO) and drops to EL1h
;;;;        (SPSR_EL2 = #x3C5, D/A/I/F masked).
;;;;      - EL1h installs VBAR_EL1 handlers at +0x280 (EL1h IRQ -> increments
;;;;        virq_cnt, calls HVC #0x59 to clear HCR_EL2.VI, returns via ERET)
;;;;        and +0x300 (EL1h FIQ -> increments vfiq_cnt, calls HVC #0x5A to
;;;;        clear HCR_EL2.VF, returns via ERET).
;;;;      - EL1h calls HVC #0x58 -> EL2 sets HCR_EL2.VI = 1 (bit 7) -> ERET to
;;;;        EL1h -> EL1h unmasks IRQ (DAIFClr #2) -> takes live virtual IRQ at
;;;;        VBAR_EL1+0x280 -> HVC #0x59 clears HCR_EL2.VI -> ERET -> ERET.
;;;;      - Mask IRQ (DAIFSet #2) and verify virq_cnt == 1 on all 4 cores.
;;;;   2) EL2 -> EL1 Virtual FIQ (HCR_EL2.FMO=1 | VF=1) across all 4 cores:
;;;;      - EL1h calls HVC #0x5B -> EL2 sets HCR_EL2.VF = 1 (bit 6) -> ERET to
;;;;        EL1h -> EL1h unmasks FIQ (DAIFClr #1) -> takes live virtual FIQ at
;;;;        VBAR_EL1+0x300 -> HVC #0x5A clears HCR_EL2.VF -> ERET -> ERET.
;;;;      - Mask FIQ (DAIFSet #1) and verify vfiq_cnt == 1 on all 4 cores.
;;;;   3) Clean EL0t drop (no MPIDR_EL1 read in EL0) -> SVC #0x7F completion,
;;;;      PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2590000, zero unexpected faults,
;;;;      zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-el2-virq-vfiq-injection-slice259
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-el2-virq-vfiq-injection-slice259)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice259 check failed"))))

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
(defconstant +el1-irq-el1h+  #x80014800)
(defconstant +el1-fiq-el1h+  #x80014980)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-sync-low+  #x80050A00)
(defconstant +el2-unexp+     #x80050E00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Boot / HCR / HVC / completion constants
(defconstant +scr-el3-init+  #x505)       ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +hcr-el2-init+  #x80000018)  ; RW(31) | IMO(4) | FMO(3)
(defconstant +hcr-vi-bit+    #x80)        ; VI(7)
(defconstant +hcr-vf-bit+    #x40)        ; VF(6)
(defconstant +rel-sec-mask+  #x200E000E)  ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2590004)
(defconstant +done-mark+     #xD2590000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)
(defconstant +hvc-set-vi+    #x58)
(defconstant +hvc-clr-vi+    #x59)
(defconstant +hvc-clr-vf+    #x5A)
(defconstant +hvc-set-vf+    #x5B)
(defconstant +esr-hvc-set-vi+ #x5A000058)
(defconstant +esr-hvc-clr-vi+ #x5A000059)
(defconstant +esr-hvc-clr-vf+ #x5A00005A)
(defconstant +esr-hvc-set-vf+ #x5A00005B)

;; Shared mailbox offsets relative to +shared+ (#x80020000)
(defconstant +mb-el3-cur+    #x000) ; 4 x u32
(defconstant +mb-el2-cur+    #x010) ; 4 x u32
(defconstant +mb-el1-cur+    #x020) ; 4 x u32
(defconstant +mb-el0-seen+   #x030) ; 4 x u32
(defconstant +mb-el0-spsr+   #x040) ; 4 x u32
(defconstant +mb-done-esr+   #x050) ; 4 x u32
(defconstant +mb-unexp-cnt+  #x060) ; u32
(defconstant +mb-unexp-esr+  #x064) ; u32
(defconstant +mb-done-cnt+   #x068) ; u32
(defconstant +mb-done-flag+  #x06C) ; u32
(defconstant +mb-bar-virq+   #x070) ; u32
(defconstant +mb-bar-vfiq+   #x074) ; u32
(defconstant +mb-virq-cnt+   #x080) ; 4 x u32
(defconstant +mb-vfiq-cnt+   #x090) ; 4 x u32
(defconstant +mb-hvc-set-vi+ #x0A0) ; 4 x u32
(defconstant +mb-hvc-clr-vi+ #x0B0) ; 4 x u32
(defconstant +mb-hvc-set-vf+ #x0C0) ; 4 x u32
(defconstant +mb-hvc-clr-vf+ #x0D0) ; 4 x u32
(defconstant +mb-hcr-after+  #x0E0) ; 4 x u32

;; Low-level SoC helpers
(defconstant +arm-b-self+ #xEAFFFFFE)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa (logand v #xFFFFFFFF) +all+))

(defun r32 (pa)
  (declare (type u32 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

(defun r32-range (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

;; ARM32 (BPMP) helpers
(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 helpers
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)            (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-daifset (imm)          (logior #xD50340DF (ash (logand imm #xF) 8)))
(defun a64-daifclr (imm)          (logior #xD50340FF (ash (logand imm #xF) 8)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-orr-x-reg (rd rn rm)   (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-bic-x-reg (rd rn rm)   (logior #x8A200000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm)      (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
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

;; Stage 2b: 4-Core CCPLEX EL2h (VBAR_EL2+0x400 handles HVC #0x58..#0x5B for VI/VF)
(defun emit-ccplex-el2 ()
  (emit-unexp-handler +el2-unexp+ 4)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-vec-branch +vbar-el2+ #x400 +el2-sync-low+)

  ;; EL2 Lower-EL AArch64 Sync Handler (VBAR_EL2 + 0x400)
  ;; Clobbers only X10..X13 so X9/X19..X21 stay intact.
  (emit-at +el2-sync-low+)
  (emit (a64-mrs 3 4 5 2 0 10))                         ; W10 = ESR_EL2
  (emit (a64-mrs 3 4 1 1 0 11))                         ; X11 = HCR_EL2

  ;; HVC #0x58: set HCR_EL2.VI (bit 7)
  (emit-imm32 12 +esr-hvc-set-vi+)
  (emit (a64-cmp-w-reg 10 12))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit-imm32 13 +hcr-vi-bit+)
    (emit (a64-orr-x-reg 11 11 13))
    (emit (a64-msr 3 4 1 1 0 11))                       ; HCR_EL2 |= VI
    (emit (a64-ldrw 12 21 +mb-hvc-set-vi+))
    (emit (a64-add-w-imm 12 12 1))
    (emit (a64-strw 12 21 +mb-hvc-set-vi+))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; HVC #0x59: clear HCR_EL2.VI (bit 7)
  (emit-imm32 12 +esr-hvc-clr-vi+)
  (emit (a64-cmp-w-reg 10 12))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit-imm32 13 +hcr-vi-bit+)
    (emit (a64-bic-x-reg 11 11 13))
    (emit (a64-msr 3 4 1 1 0 11))                       ; HCR_EL2 &= ~VI
    (emit (a64-ldrw 12 21 +mb-hvc-clr-vi+))
    (emit (a64-add-w-imm 12 12 1))
    (emit (a64-strw 12 21 +mb-hvc-clr-vi+))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; HVC #0x5B: set HCR_EL2.VF (bit 6)
  (emit-imm32 12 +esr-hvc-set-vf+)
  (emit (a64-cmp-w-reg 10 12))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit-imm32 13 +hcr-vf-bit+)
    (emit (a64-orr-x-reg 11 11 13))
    (emit (a64-msr 3 4 1 1 0 11))                       ; HCR_EL2 |= VF
    (emit (a64-ldrw 12 21 +mb-hvc-set-vf+))
    (emit (a64-add-w-imm 12 12 1))
    (emit (a64-strw 12 21 +mb-hvc-set-vf+))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; HVC #0x5A: clear HCR_EL2.VF (bit 6)
  (emit-imm32 12 +esr-hvc-clr-vf+)
  (emit (a64-cmp-w-reg 10 12))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit-imm32 13 +hcr-vf-bit+)
    (emit (a64-bic-x-reg 11 11 13))
    (emit (a64-msr 3 4 1 1 0 11))                       ; HCR_EL2 &= ~VF
    (emit (a64-strw 11 21 +mb-hcr-after+))
    (emit (a64-ldrw 12 21 +mb-hvc-clr-vf+))
    (emit (a64-add-w-imm 12 12 1))
    (emit (a64-strw 12 21 +mb-hvc-clr-vf+))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  (emit (a64-b (ash (- +el2-unexp+ *emit-pc*) -2)))

  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))                     ; X21 = +shared+ + 4 * core_id
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +hcr-el2-init+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW | IMO | FMO
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  ;; Drop to EL1h (D/A/I/F masked via SPSR_EL2)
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

;; Stage 2c: 4-Core EL1h (vIRQ via +0x280, vFIQ via +0x300, then EL0t)
(defun emit-ccplex-el1 ()
  (emit-unexp-handler +el1-unexp+ 0)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-el1h+)
  (emit-vec-branch +vbar-el1+ #x300 +el1-fiq-el1h+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)

  ;; EL1h Virtual IRQ Handler (VBAR_EL1 + 0x280)
  ;; HVC #0x59 clears HCR_EL2.VI without disturbing ELR_EL1/SPSR_EL1.
  (emit-at +el1-irq-el1h+)
  (emit (a64-ldrw 14 21 +mb-virq-cnt+))
  (emit (a64-add-w-imm 14 14 1))
  (emit (a64-strw 14 21 +mb-virq-cnt+))
  (emit (a64-dsb-ish))
  (emit (a64-hvc +hvc-clr-vi+))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL1h Virtual FIQ Handler (VBAR_EL1 + 0x300)
  ;; HVC #0x5A clears HCR_EL2.VF without disturbing ELR_EL1/SPSR_EL1.
  (emit-at +el1-fiq-el1h+)
  (emit (a64-ldrw 14 21 +mb-vfiq-cnt+))
  (emit (a64-add-w-imm 14 14 1))
  (emit (a64-strw 14 21 +mb-vfiq-cnt+))
  (emit (a64-dsb-ish))
  (emit (a64-hvc +hvc-clr-vf+))
  (emit (a64-isb))
  (emit (a64-eret))

  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))                     ; X21 = +shared+ + 4 * core_id
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  (emit (a64-isb))

  ;; 1) Live EL2 -> EL1 Virtual IRQ delivery via HCR_EL2.VI (bit 7)
  (emit (a64-hvc +hvc-set-vi+))
  (emit (a64-daifclr 2))                                ; unmask IRQ -> fires VBAR_EL1+0x280
  (emit (a64-isb))
  (emit (a64-daifset 2))                                ; re-mask IRQ
  (emit-wait-eq 21 +mb-virq-cnt+ 1)
  (emit-barrier +mb-bar-virq+)

  ;; 2) Live EL2 -> EL1 Virtual FIQ delivery via HCR_EL2.VF (bit 6)
  (emit (a64-hvc +hvc-set-vf+))
  (emit (a64-daifclr 1))                                ; unmask FIQ -> fires VBAR_EL1+0x300
  (emit (a64-isb))
  (emit (a64-daifset 1))                                ; re-mask FIQ
  (emit-wait-eq 21 +mb-vfiq-cnt+ 1)
  (emit-barrier +mb-bar-vfiq+)

  ;; Drop cleanly to EL0t (X19 carries core_id; never read MPIDR_EL1 in EL0)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL0t Synchronous Handler (VBAR_EL1 + 0x400): expects SVC #0x7F
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 9))                          ; W9 = ESR_EL1
  (emit-imm32 10 +esr-svc-done+)
  (emit (a64-cmp-w-reg 9 10))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit (a64-strw 9 21 +mb-done-esr+))
    (emit (a64-mrs 3 0 4 0 0 10))                       ; SPSR_EL1
    (emit (a64-strw 10 21 +mb-el0-spsr+))
    (emit (a64-dsb-ish))
    (emit-imm32 24 (+ +shared+ +mb-done-cnt+))
    (emit-atomic-inc 24 25 26)
    (emit-wait-eq 20 +mb-done-cnt+ 4)
    ;; Core 0 stamps PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2590000
    (emit (a64-cmp-w-imm 19 0))
    (let ((b-done-sec *emit-pc*))
      (emit 0)
      (emit-imm32 11 +pmc+)
      (emit-imm32 12 4)
      (emit (a64-strw 12 11 #x05C))                     ; PMC_SCRATCH3 = 4
      (emit-imm32 12 +done-mark+)
      (emit (a64-strw 12 11 #x060))                     ; PMC_SCRATCH4 = #xD2590000
      (emit-imm32 12 1)
      (emit (a64-strw 12 20 +mb-done-flag+))
      (let ((lbl *emit-pc*)) (patch32 b-done-sec (a64-b-ne (ash (- lbl b-done-sec) -2)))))
    (emit (a64-b 0))
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))

  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 256) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 400000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h -> EL0t and returned via SVC #0x7F"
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

  (check "EL2 -> EL1 virtual IRQ (IMO=1, VI=1) fired once per core and cleared via HVC #0x59"
         (list (r32-range (+ +shared+ +mb-hvc-set-vi+) 4)
               (r32-range (+ +shared+ +mb-virq-cnt+) 4)
               (r32-range (+ +shared+ +mb-hvc-clr-vi+) 4))
         (list '(1 1 1 1) '(1 1 1 1) '(1 1 1 1)))

  (check "EL2 -> EL1 virtual FIQ (FMO=1, VF=1) fired once per core and cleared via HVC #0x5A"
         (list (r32-range (+ +shared+ +mb-hvc-set-vf+) 4)
               (r32-range (+ +shared+ +mb-vfiq-cnt+) 4)
               (r32-range (+ +shared+ +mb-hvc-clr-vf+) 4)
               (r32-range (+ +shared+ +mb-hcr-after+) 4))
         (list '(1 1 1 1) '(1 1 1 1) '(1 1 1 1)
               (list +hcr-el2-init+ +hcr-el2-init+ +hcr-el2-init+ +hcr-el2-init+)))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_el2_virq_vfiq_injection_slice259: all passed~%"))

(run-test)
