;;;; coldboot_el2_s2_virq_vfiq_cntp_slice233.lisp - Slice 233:
;;;;   AArch64 EL2 Hypervisor Physical Timer (CNTHP PPI 26) + HCR_EL2.IMO/FMO
;;;;   + Virtual Interrupt Injection (HCR_EL2.VI/VF -> vIRQ/vFIQ into EL1h)
;;;;   under Live Stage-2 MMU (HCR_EL2.VM=1)
;;;;   BPMP ARM7TDMI -> CCPLEX Secure EL3 SecMon -> NS EL2 Hypervisor
;;;;   -> NS EL1h Guest OS -> NS EL0t User Process
;;;;
;;;;   - Context 1 (BPMP ARM7TDMI at +iram-code+ = #x40010000):
;;;;     1) Writes boot seed #xB2330001 to PMC_SCRATCH0 (#x7000E450).
;;;;     2) Brings up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR, then halts COP.
;;;;   - Context 2 (CCPLEX Secure EL3 SecMon at +tzram+ = #x7C010000):
;;;;     1) Records CurrentEL (12), sets CPTR_EL3=0, CNTFRQ_EL0=19.2MHz, CNTHCTL_EL2=3.
;;;;     2) Configures GICv2 Group 1 NS for PPI 26 (CNTHP), PPI 27 (CNTV), PPI 30 (CNTP),
;;;;        SCR_EL3=NS|RW|HCE, ERETs to NS EL2.
;;;;   - Context 3 (CCPLEX NS EL2 Hypervisor at +el2-entry+ = #x80052000):
;;;;     1) Records CurrentEL (8), sets CPTR_EL2=0, VBAR_EL2=+vbar-el2+.
;;;;     2) Configures Stage-2 VTCR_EL2 (4 KiB granule, T0SZ=25, SL0=1, PS=2),
;;;;        VTTBR_EL2 (VMID=1, +s2-vm1-l1+), and HCR_EL2 = RW | IMO | VM (#x80000011).
;;;;     3) VBAR_EL2+0x480 physical IRQ handler (under live Stage-2 MMU):
;;;;        - PPI 30 (CNTP): disables CNTP_CTL_EL0, acks GICC_EOIR, records count/IAR,
;;;;          injects vIRQ (HCR_EL2.VI=1 | IMO=1 | RW | VM), ERETs to EL1h.
;;;;        - PPI 26 (CNTHP): disables CNTHP_CTL_EL2, acks GICC_EOIR, records count/IAR,
;;;;          injects vFIQ (HCR_EL2.VF=1 | FMO=1 | IMO=1 | RW | VM), ERETs to EL1h.
;;;;     4) VBAR_EL2+0x400 sync handler:
;;;;        - HVC #0x233 -> clears HCR_EL2.VI=0, restores RW|IMO|VM, ERETs.
;;;;        - HVC #0x234 -> clears HCR_EL2.VF=0 and FMO=0, restores RW|IMO|VM, ERETs.
;;;;        - HVC #0x235 -> arms CNTHP_TVAL_EL2=20, CNTHP_CTL_EL2=1, ERETs.
;;;;   - Context 4 (CCPLEX NS EL1h Guest OS at +el1-entry+ = #x80010000):
;;;;     1) Records CurrentEL (4), enables 4 KiB split Stage-1 MMU (TTBR0 ASID=1, TTBR1).
;;;;     2) Phase 1: arms CNTP PPI 30 (TVAL=20, CTL=1), unmasks PSTATE.I=0, waits for
;;;;        physical IRQ -> EL2 +0x480 -> injected vIRQ -> VBAR_EL1+0x280 -> HVC #0x233.
;;;;     3) Phase 2: masks I, unmasks PSTATE.F=0, calls HVC #0x235 to arm CNTHP PPI 26,
;;;;        waits for physical IRQ -> EL2 +0x480 -> injected vFIQ -> VBAR_EL1+0x300
;;;;        -> HVC #0x234.
;;;;     4) Reads +ipa-data+ under VMID=1 (#x11112222) and ERETs to NS EL0t.
;;;;   - Context 5 (CCPLEX NS EL0t User Process at +el0-entry+ = #x80201000):
;;;;     1) Reads +ipa-data+ under VMID=1 (#x11112222) and stores it to +el0-mb+.
;;;;     2) Issues SVC #0x7F -> EL1 writes #xD2330000 to PMC_SCRATCH4 and spins.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-el2-s2-virq-vfiq-cntp-slice233
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-el2-s2-virq-vfiq-cntp-slice233)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-page+      #x7000E000)
(defconstant +sysctr+        #x700F0000)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)

;; DRAM layout
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +sp3+           #x80018000)
(defconstant +sp1+           #x8001A000)
(defconstant +sp2+           #x8001C000)
(defconstant +shared+        #x80020000)
(defconstant +pmc-va+        #x80030000) ; Stage-1 L3[48] -> PA +pmc-page+
(defconstant +gicc-va+       #x80031000) ; Stage-1 L3[49] -> PA +gicc+
(defconstant +pt-l1+         #x80040000)
(defconstant +pt-l2+         #x80041000)
(defconstant +pt-l3-el1+     #x80042000)
(defconstant +pt-l3-el0+     #x80043000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-entry+     #x80052000)

;; Stage-2 test IPA (identity-mapped through Stage-1)
(defconstant +ipa-data+      #x80060000) ; L3[96]: S1 EL0/EL1 RW; VM1->+pa-data-1+
(defconstant +pa-data-1+     #x80070000)

;; Stage-2 page tables (4 KiB granule, SL0=1 start at L1)
(defconstant +s2-vm1-l1+     #x80080000)
(defconstant +s2-vm1-l2+     #x80081000)
(defconstant +s2-vm1-l3+     #x80082000)

;; EL0 layout
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0+           #x80213000)
(defconstant +el0-mb+        #x80224000)

;; Stage-1 descriptors (4 KiB, T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-base+      #x0000000080190019)
(defconstant +pte-table+     #x3)
(defconstant +pte-el1-attr+  #x703) ; AF=1, SH=3, AP=00 (EL1 RW)
(defconstant +pte-el0-attr+  #x743) ; AF=1, SH=3, AP=01 (EL1/EL0 RW)
(defconstant +asid-1+        1)

;; Stage-2 descriptors (4 KiB granule, VTCR_EL2: T0SZ=25, SL0=1, TG0=0, PS=2)
(defconstant +vtcr-val+      #x00020059)
(defconstant +s2-table+      #x3)
(defconstant +s2-dev-blk+    #x4C1) ; Block (01), MemAttr=0 (Device), S2AP=11 (RW), AF=1
(defconstant +s2-norm-blk+   #x4FD) ; Block (01), MemAttr=0xF (Normal), S2AP=11 (RW), AF=1
(defconstant +s2-norm-rw+    #x4FF) ; Page (11), MemAttr=0xF (Normal), S2AP=11 (RW), AF=1

;; Control register constants
(defconstant +sctlr-on+          #x01005)    ; M(0) | C(2) | I(12)
(defconstant +scr-ns-rw-hce+     #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +hcr-rw-imo-vm+     #x80000011) ; RW(31) | IMO(4) | VM(0)
(defconstant +hcr-rw-vi-imo-vm+  #x80000091) ; RW(31) | VI(7) | IMO(4) | VM(0)
(defconstant +hcr-rw-vf-fmo-imo-vm+ #x80000059) ; RW(31) | VF(6) | IMO(4) | FMO(3) | VM(0)
(defconstant +cpacr-fpen3+       #x00300000) ; FPEN(21:20) = 3

;; Protocol constants & tokens
(defconstant +boot-seed+     #xB2330001)
(defconstant +vm1-magic+     #x11112222)
(defconstant +done-mark+     #xD2330000)

(defconstant +hvc-clr-vi+    #x233)
(defconstant +hvc-clr-vf+    #x234)
(defconstant +hvc-arm-cnthp+ #x235)
(defconstant +svc-imm-done+  #x7F)

(defconstant +esr-hvc-233+   #x5A000233) ; EC=0x16, IL=1, ISS=0x233
(defconstant +esr-hvc-234+   #x5A000234) ; EC=0x16, IL=1, ISS=0x234
(defconstant +esr-hvc-235+   #x5A000235) ; EC=0x16, IL=1, ISS=0x235
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, ISS=0x07F

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x00)
(defconstant +mb-el2-cur+        #x04)
(defconstant +mb-el1-cur+        #x08)
(defconstant +mb-el0-spsr+       #x0C)
(defconstant +mb-vm1-val+        #x10)
(defconstant +mb-el2-pirq-cnt+   #x14)
(defconstant +mb-cntp-cnt+       #x18)
(defconstant +mb-cntp-iar+       #x1C)
(defconstant +mb-cnthp-cnt+      #x20)
(defconstant +mb-cnthp-iar+      #x24)
(defconstant +mb-virq-cnt+       #x28)
(defconstant +mb-vfiq-cnt+       #x2C)
(defconstant +mb-hvc233-cnt+     #x30)
(defconstant +mb-hvc234-cnt+     #x34)
(defconstant +mb-hvc235-cnt+     #x38)
(defconstant +mb-done-cnt+       #x3C)
(defconstant +mb-done-esr+       #x40)
(defconstant +mb-done-flag+      #x44)
(defconstant +mb-unexp-cnt+      #x48)
(defconstant +mb-unexp-esr+      #x4C)

;; EL0 mailbox offsets (+el0-mb+)
(defconstant +mb0-vm1-val+       #x00)
(defconstant +mb0-done+          #x04)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun w64 (pa v)
  (declare (type u64 pa) (type u64 v))
  (w32 pa (logand v #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash v -32) #xFFFFFFFF)))

;; ARM7TDMI encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 encoders
(defun a64-dsb-sy ()            #xD5033F9F)
(defun a64-isb ()               #xD5033FDF)
(defun a64-eret ()              #xD69F03E0)
(defun a64-svc (imm16)          (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)          (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)        (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)     (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)     (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-movz (rd imm16 hw)   (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)   (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)        (logior #x91000000 (ash rn 5) 31))
(defun a64-add-w-imm (rd rn im) (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-f (rd rn)      (logior #x12000C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xF
(defun a64-cmp-x (rn rm)        (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w-imm (rn imm)   (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)     (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)     (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-msr-daifset (imm4)   (logior #xD50340DF (ash (logand imm4 #xF) 8)))
(defun a64-msr-daifclr (imm4)   (logior #xD50340FF (ash (logand imm4 #xF) 8)))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u64 addr) (type u32 insn))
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
  (let ((w0 (logand val #xFFFF))
        (w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd w0 0))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun emit-cmp-branch-at (reg want tmp)
  (emit-imm64 tmp want)
  (emit (a64-cmp-x reg tmp))
  (let ((br-pos *emit-pc*))
    (emit 0)
    br-pos))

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

;; Build Stage-1 4 KiB split page tables
(defun build-stage1-tables ()
  (dotimes (i 512)
    (w64 (+ +pt-l1+ (* i 8)) 0)
    (w64 (+ +pt-l2+ (* i 8)) 0)
    (w64 (+ +pt-l3-el1+ (* i 8)) 0)
    (w64 (+ +pt-l3-el0+ (* i 8)) 0))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64 (+ +pt-l2+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  ;; 0x80010000..0x8002FFFF: EL1 code, VBAR_EL1, stacks, +shared+
  (loop for idx from 16 to 47
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64 (+ +pt-l3-el1+ (* idx 8)) (logior pa +pte-el1-attr+)))
  ;; L3[48] -> PMC page (#x7000E000), L3[49] -> GICC (#x50042000)
  (w64 (+ +pt-l3-el1+ (* 48 8)) (logior +pmc-page+ +pte-el1-attr+))
  (w64 (+ +pt-l3-el1+ (* 49 8)) (logior +gicc+ +pte-el1-attr+))
  ;; L3[96] -> Stage-2 test IPA (EL1/EL0 RW in Stage-1)
  (w64 (+ +pt-l3-el1+ (* 96 8)) (logior +ipa-data+ +pte-el0-attr+))
  ;; L1[2] -> L2[1] -> L3_el0: 0x80200000..0x8023FFFF
  (w64 (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64 (+ +pt-l3-el0+ (* idx 8)) (logior pa +pte-el0-attr+))))

;; Build Stage-2 4 KiB tables for VMID=1 (SL0=1, start at L1)
(defun build-stage2-tables ()
  (dotimes (i 512)
    (w64 (+ +s2-vm1-l1+ (* i 8)) 0)
    (w64 (+ +s2-vm1-l2+ (* i 8)) 0)
    (w64 (+ +s2-vm1-l3+ (* i 8)) 0))
  ;; L1[1]: 1 GiB Device RW block for 0x40000000..0x7FFFFFFF (GICC, PMC, etc.)
  (w64 (+ +s2-vm1-l1+ (* 1 8)) (logior #x40000000 +s2-dev-blk+))
  ;; L1[2] -> L2
  (w64 (+ +s2-vm1-l1+ (* 2 8)) (logior +s2-vm1-l2+ +s2-table+))
  ;; L2[0] -> L3 (0x80000000..0x801FFFFF)
  (w64 (+ +s2-vm1-l2+ (* 0 8)) (logior +s2-vm1-l3+ +s2-table+))
  ;; L2[1]: 2 MiB Normal RW block for 0x80200000..0x803FFFFF (EL0 code, stack, mailbox)
  (w64 (+ +s2-vm1-l2+ (* 1 8)) (logior #x80200000 +s2-norm-blk+))
  ;; Identity-map 0x80000000..0x8005FFFF (L3[0..95]) as Normal RW
  (loop for idx from 0 to 95
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64 (+ +s2-vm1-l3+ (* idx 8)) (logior pa +s2-norm-rw+)))
  ;; L3[96] (+ipa-data+) -> +pa-data-1+
  (w64 (+ +s2-vm1-l3+ (* 96 8)) (logior +pa-data-1+ +s2-norm-rw+)))

;; Context 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       (+ +pmc+ #x30)                   ; 4: PMC_PWRGATE_TOGGLE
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

;; Context 2: CCPLEX Secure EL3 SecMon (+tzram+)
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 20 +mb-el3-cur+))
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 = all Group 1 NS
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))                           ; GICD_CTLR
  (emit-imm32 9 (logior (ash 1 26) (ash 1 27) (ash 1 30))) ; PPI 26 (CNTHP), 27 (CNTV), 30 (CNTP)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 +scr-ns-rw-hce+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Context 3: CCPLEX NS EL2 Hypervisor (+el2-entry+ & +vbar-el2+)
;; Uses X26..X29 in exception handlers so EL1 registers X0..X25 remain intact.
(defun emit-core0-el2 ()
  (emit-at +el2-entry+)
  (emit-imm64 0 +sp2+)
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 20 +mb-el2-cur+))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  ;; Configure Stage-2: VTCR_EL2, VTTBR_EL2 (VMID=1), HCR_EL2 = RW | IMO | VM
  (emit-imm64 9 +vtcr-val+)
  (emit (a64-msr 3 4 2 1 2 9))                          ; VTCR_EL2
  (emit-imm64 9 (logior (ash 1 48) +s2-vm1-l1+))
  (emit (a64-msr 3 4 2 1 0 9))                          ; VTTBR_EL2 (VMID=1)
  (emit-imm64 9 +hcr-rw-imo-vm+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW | IMO | VM
  (emit (a64-isb))
  ;; Drop to NS EL1h
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL2: 1-insn B stubs:
  ;;   +0x400 Lower-EL AArch64 Sync -> +0x800
  ;;   +0x480 Lower-EL AArch64 IRQ  -> +0xA00
  (patch32 (+ +vbar-el2+ #x400) (a64-b (ash #x400 -2)))
  (patch32 (+ +vbar-el2+ #x480) (a64-b (ash #x580 -2)))

  ;; +0x800: EL2 Sync handler (HVC #0x233, #0x234, #0x235)
  (emit-at (+ +vbar-el2+ #x800))
  (emit-imm32 26 +shared+)
  (emit (a64-mrs 3 4 5 2 0 27))                         ; X27 = ESR_EL2
  (let ((b-233 (emit-cmp-branch-at 27 +esr-hvc-233+ 28))
        (b-234 (emit-cmp-branch-at 27 +esr-hvc-234+ 28))
        (b-235 (emit-cmp-branch-at 27 +esr-hvc-235+ 28)))
    ;; Unexpected EL2 sync exception
    (emit (a64-ldrw 28 26 +mb-unexp-cnt+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 26 +mb-unexp-cnt+))
    (emit (a64-strw 27 26 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; HVC #0x233: clear HCR_EL2.VI=0 (restore RW | IMO | VM)
    (let ((lbl *emit-pc*))
      (patch32 b-233 (a64-b-eq (ash (- lbl b-233) -2)))
      (emit-imm64 28 +hcr-rw-imo-vm+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldrw 28 26 +mb-hvc233-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-hvc233-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; HVC #0x234: clear HCR_EL2.VF=0 and FMO=0 (restore RW | IMO | VM)
    (let ((lbl *emit-pc*))
      (patch32 b-234 (a64-b-eq (ash (- lbl b-234) -2)))
      (emit-imm64 28 +hcr-rw-imo-vm+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldrw 28 26 +mb-hvc234-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-hvc234-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; HVC #0x235: arm CNTHP (PPI 26) hypervisor physical timer
    (let ((lbl *emit-pc*))
      (patch32 b-235 (a64-b-eq (ash (- lbl b-235) -2)))
      (emit-imm32 28 20)
      (emit (a64-msr 3 4 14 2 0 28))                    ; CNTHP_TVAL_EL2 = 20
      (emit-imm32 28 1)
      (emit (a64-msr 3 4 14 2 1 28))                    ; CNTHP_CTL_EL2 = 1 (ENABLE=1, IMASK=0)
      (emit (a64-ldrw 28 26 +mb-hvc235-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-hvc235-cnt+))
      (emit (a64-dsb-sy))
      (emit (a64-isb))
      (emit (a64-eret))))

  ;; +0xA00: EL2 Physical IRQ handler (HCR_EL2.IMO=1 under live Stage-2 MMU)
  (emit-at (+ +vbar-el2+ #xA00))
  (emit-imm32 26 +shared+)
  (emit-imm32 27 +gicc+)
  (emit (a64-ldrw 28 27 #x00C))                         ; W28 = GICC_IAR
  (emit (a64-cmp-w-imm 28 30))
  (let ((b-not-30 *emit-pc*))
    (emit 0)
    ;; PPI 30 (CNTP): disable timer, ack EOIR, inject vIRQ (HCR_EL2.VI=1)
    (emit (a64-msr 3 3 14 2 1 31))                      ; CNTP_CTL_EL0 = 0
    (emit (a64-strw 28 27 #x010))                       ; GICC_EOIR = W28
    (emit (a64-strw 28 26 +mb-cntp-iar+))
    (emit (a64-ldrw 29 26 +mb-cntp-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-cntp-cnt+))
    (emit (a64-ldrw 29 26 +mb-el2-pirq-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-el2-pirq-cnt+))
    (emit-imm64 29 +hcr-rw-vi-imo-vm+)
    (emit (a64-msr 3 4 1 1 0 29))                       ; HCR_EL2 = RW | VI | IMO | VM
    (emit (a64-isb))
    (emit (a64-eret))
    ;; Check PPI 26 (CNTHP)
    (let ((chk-26 *emit-pc*))
      (patch32 b-not-30 (a64-b-ne (ash (- chk-26 b-not-30) -2)))
      (emit (a64-cmp-w-imm 28 26))
      (let ((b-bad *emit-pc*))
        (emit 0)
        ;; PPI 26 (CNTHP): disable timer, ack EOIR, inject vFIQ (FMO=1, VF=1)
        (emit (a64-msr 3 4 14 2 1 31))                  ; CNTHP_CTL_EL2 = 0
        (emit (a64-strw 28 27 #x010))                   ; GICC_EOIR = W28
        (emit (a64-strw 28 26 +mb-cnthp-iar+))
        (emit (a64-ldrw 29 26 +mb-cnthp-cnt+))
        (emit (a64-add-w-imm 29 29 1))
        (emit (a64-strw 29 26 +mb-cnthp-cnt+))
        (emit (a64-ldrw 29 26 +mb-el2-pirq-cnt+))
        (emit (a64-add-w-imm 29 29 1))
        (emit (a64-strw 29 26 +mb-el2-pirq-cnt+))
        (emit-imm64 29 +hcr-rw-vf-fmo-imo-vm+)
        (emit (a64-msr 3 4 1 1 0 29))                   ; HCR_EL2 = RW | VF | IMO | FMO | VM
        (emit (a64-isb))
        (emit (a64-eret))
        ;; Unexpected INTID
        (let ((bad *emit-pc*))
          (patch32 b-bad (a64-b-ne (ash (- bad b-bad) -2)))
          (emit (a64-ldrw 29 26 +mb-unexp-cnt+))
          (emit (a64-add-w-imm 29 29 1))
          (emit (a64-strw 29 26 +mb-unexp-cnt+))
          (emit (a64-strw 28 26 +mb-unexp-esr+))
          (emit (a64-b 0)))))))

;; Context 4: CCPLEX NS EL1h Guest OS (+el1-entry+ & +vbar-el1+)
(defun emit-core0-el1 ()
  (emit-at +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 20 +shared+)
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 20 +mb-el1-cur+))
  (emit-imm32 0 +cpacr-fpen3+)
  (emit (a64-msr 3 0 1 0 2 0))                          ; CPACR_EL1
  (emit-imm32 0 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 0))                         ; VBAR_EL1
  ;; Enable 4 KiB split Stage-1 MMU (TTBR0 ASID=1, TTBR1)
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))                         ; MAIR_EL1
  (emit-imm64 0 +tcr-base+)
  (emit (a64-msr 3 0 2 0 2 0))                          ; TCR_EL1
  (emit-imm64 0 (logior (ash +asid-1+ 48) +pt-l1+))
  (emit (a64-msr 3 0 2 0 0 0))                          ; TTBR0_EL1
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 1 0))                          ; TTBR1_EL1
  (emit (a64-isb))
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 0))                          ; SCTLR_EL1
  (emit (a64-isb))

  ;; Phase 1: arm CNTP PPI 30 -> traps to EL2 +0x480 -> injects vIRQ -> VBAR_EL1+0x280 -> HVC #0x233
  (emit-imm32 1 20)
  (emit (a64-msr 3 3 14 2 0 1))                         ; CNTP_TVAL_EL0 = 20
  (emit-imm32 1 1)
  (emit (a64-msr 3 3 14 2 1 1))                         ; CNTP_CTL_EL0 = 1 (ENABLE=1, IMASK=0)
  (emit (a64-dsb-sy))
  (emit (a64-msr-daifclr 2))                            ; PSTATE.I = 0
  (let ((spin1 *emit-pc*))
    (emit (a64-ldrw 2 20 +mb-virq-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin1 *emit-pc*) -2))))
  (emit (a64-msr-daifset 2))                            ; mask I before Phase 2

  ;; Phase 2: arm CNTHP PPI 26 via HVC #0x235 -> traps to EL2 +0x480 -> injects vFIQ -> VBAR_EL1+0x300 -> HVC #0x234
  (emit (a64-msr-daifclr 1))                            ; PSTATE.F = 0
  (emit (a64-hvc +hvc-arm-cnthp+))
  (let ((spin2 *emit-pc*))
    (emit (a64-ldrw 2 20 +mb-vfiq-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin2 *emit-pc*) -2))))
  (emit (a64-msr-daifset 3))                            ; mask I & F

  ;; Read +ipa-data+ under Stage-2 VMID=1 (#x11112222)
  (emit-imm32 10 +ipa-data+)
  (emit (a64-ldrw 11 10 0))
  (emit (a64-strw 11 20 +mb-vm1-val+))
  ;; Drop to NS EL0t
  (emit-imm32 0 0)
  (emit (a64-msr 3 0 4 0 0 0))                          ; SPSR_EL1 = EL0t
  (emit-imm32 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1: 1-insn B stubs:
  ;;   +0x280 EL1h IRQ           -> +0x800 (vIRQ)
  ;;   +0x300 EL1h FIQ           -> +0x8C0 (vFIQ)
  ;;   +0x400 Lower-EL Sync      -> +0x940 (SVC #0x7F)
  (patch32 (+ +vbar-el1+ #x280) (a64-b (ash #x580 -2)))
  (patch32 (+ +vbar-el1+ #x300) (a64-b (ash #x5C0 -2)))
  (patch32 (+ +vbar-el1+ #x400) (a64-b (ash #x540 -2)))

  ;; +0x800: EL1h vIRQ handler (uses X24, X25)
  (emit-at (+ +vbar-el1+ #x800))
  (emit-imm32 24 +shared+)
  (emit (a64-ldrw 25 24 +mb-virq-cnt+))
  (emit (a64-add-w-imm 25 25 1))
  (emit (a64-strw 25 24 +mb-virq-cnt+))
  (emit (a64-hvc +hvc-clr-vi+))                         ; clear HCR_EL2.VI=0
  (emit (a64-isb))
  (emit (a64-eret))

  ;; +0x8C0: EL1h vFIQ handler (uses X24, X25)
  (emit-at (+ +vbar-el1+ #x8C0))
  (emit-imm32 24 +shared+)
  (emit (a64-ldrw 25 24 +mb-vfiq-cnt+))
  (emit (a64-add-w-imm 25 25 1))
  (emit (a64-strw 25 24 +mb-vfiq-cnt+))
  (emit (a64-hvc +hvc-clr-vf+))                         ; clear HCR_EL2.VF=0, FMO=0
  (emit (a64-isb))
  (emit (a64-eret))

  ;; +0x940: Lower-EL AArch64 Sync handler (SVC #0x7F completion)
  (emit-at (+ +vbar-el1+ #x940))
  (emit-imm32 16 +shared+)
  (emit (a64-mrs 3 0 5 2 0 17))                         ; X17 = ESR_EL1
  (let ((b-done (emit-cmp-branch-at 17 +esr-svc-done+ 18)))
    (emit (a64-ldrw 18 16 +mb-unexp-cnt+))
    (emit (a64-add-w-imm 18 18 1))
    (emit (a64-strw 18 16 +mb-unexp-cnt+))
    (emit (a64-strw 17 16 +mb-unexp-esr+))
    (emit (a64-b 0))
    (let ((lbl *emit-pc*))
      (patch32 b-done (a64-b-eq (ash (- lbl b-done) -2)))
      (emit (a64-mrs 3 0 4 0 0 18))                     ; SPSR_EL1
      (emit (a64-and-w-f 18 18))                        ; mode bits [3:0] (EL0t == 0)
      (emit (a64-strw 18 16 +mb-el0-spsr+))
      (emit (a64-strw 17 16 +mb-done-esr+))
      (emit (a64-ldrw 18 16 +mb-done-cnt+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-strw 18 16 +mb-done-cnt+))
      (emit-imm32 19 +pmc-va+)
      (emit-imm32 18 +done-mark+)
      (emit (a64-strw 18 19 #x460))                     ; PMC_SCRATCH4 = #xD2330000
      (emit-imm32 18 1)
      (emit (a64-strw 18 16 +mb-done-flag+))
      (emit (a64-b 0)))))

;; Context 5: CCPLEX NS EL0t User Process (+el0-entry+)
(defun emit-core0-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 1 +el0-mb+)
  (emit-imm32 2 +ipa-data+)
  (emit (a64-ldrw 3 2 0))
  (emit (a64-strw 3 1 +mb0-vm1-val+))
  (emit-imm32 4 1)
  (emit (a64-strw 4 1 +mb0-done+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (w32 +sysctr+ 1)                                      ; enable SYSCTR so CNTPCT_EL0 ticks
  (build-stage1-tables)
  (build-stage2-tables)
  (w32 +pa-data-1+ +vm1-magic+)
  ;; Sentinel so +mb-el0-spsr+ == 0 is proven written live by SVC #0x7F
  (w32 (+ +shared+ +mb-el0-spsr+) #xDEAD)
  (emit-bpmp-program)
  (emit-core0-el3)
  (emit-core0-el2)
  (emit-core0-el1)
  (emit-core0-el0)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 3000)
  (let ((c0 (aref *ccplex* 0)))
    (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
           (list (> *bpmp-insns* 0)
                 (> (isa.a64::a64-pc c0) +tzram+)
                 (flow-cop-halted-p)
                 (r32 (+ +pmc+ #x050)))
           (list t t 1 +boot-seed+))
    (check "All 4 AArch64 ELs visited (EL3=12, EL2=8, EL1=4, EL0=0)"
           (list (r32 (+ +shared+ +mb-el3-cur+))
                 (r32 (+ +shared+ +mb-el2-cur+))
                 (r32 (+ +shared+ +mb-el1-cur+))
                 (r32 (+ +shared+ +mb-el0-spsr+)))
           '(12 8 4 0))
    (check "HCR_EL2.IMO physical IRQs (CNTP PPI 30 & CNTHP PPI 26) trapped to VBAR_EL2+0x480"
           (list (r32 (+ +shared+ +mb-el2-pirq-cnt+))
                 (r32 (+ +shared+ +mb-cntp-cnt+))
                 (r32 (+ +shared+ +mb-cntp-iar+))
                 (r32 (+ +shared+ +mb-cnthp-cnt+))
                 (r32 (+ +shared+ +mb-cnthp-iar+))
                 (r32 (+ +shared+ +mb-hvc235-cnt+)))
           (list 2 1 30 1 26 1))
    (check "EL2 vIRQ (HCR_EL2.VI) & vFIQ (HCR_EL2.FMO/VF) delivered into Stage-2 EL1h and cleared via HVC"
           (list (r32 (+ +shared+ +mb-virq-cnt+))
                 (r32 (+ +shared+ +mb-hvc233-cnt+))
                 (r32 (+ +shared+ +mb-vfiq-cnt+))
                 (r32 (+ +shared+ +mb-hvc234-cnt+))
                 (r32 (+ +shared+ +mb-vm1-val+))
                 (r32 (+ +el0-mb+ +mb0-vm1-val+))
                 (r32 (+ +el0-mb+ +mb0-done+)))
           (list 1 1 1 1 +vm1-magic+ +vm1-magic+ 1))
    (check "PMC_SCRATCH4 completion marker, zero unexpected faults, and no unmapped SoC"
           (list (r32 (+ +pmc+ #x060))
                 (r32 (+ +shared+ +mb-done-cnt+))
                 (r32 (+ +shared+ +mb-done-esr+))
                 (r32 (+ +shared+ +mb-done-flag+))
                 (r32 (+ +shared+ +mb-unexp-cnt+))
                 (r32 (+ +shared+ +mb-unexp-esr+))
                 sys.nx.soc::*soc-unmapped*)
           (list +done-mark+ 1 +esr-svc-done+ 1 0 0 0)))
  (format t "nx_coldboot_el2_s2_virq_vfiq_cntp_slice233: all passed~%"))

(run-test)
