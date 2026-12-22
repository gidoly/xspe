;;;; coldboot_5ctx_bpmp_el3_el2_el1_el0_slice221.lisp - Slice 221:
;;;;   Full 5-Context Switch Cold-Boot Chain:
;;;;   BPMP ARM7TDMI -> CCPLEX Secure EL3 SecMon -> NS EL2 Hypervisor
;;;;   -> NS EL1 Horizon Kernel -> NS EL0t User Process
;;;;
;;;;   - Context 1 (BPMP ARM7TDMI at +iram-code+ = #x40010000):
;;;;     1) Writes boot seed #xB2210001 to PMC_SCRATCH0 (#x7000E450).
;;;;     2) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH to +tzram+ | 1, releases CCPLEX Core 0 via
;;;;        CAR RST_CPUG_CMPLX_CLR, and halts COP via FLOW_CTLR_HALT_COP_EVENTS.
;;;;   - Context 2 (CCPLEX Secure EL3 SecMon at +tzram+ = #x7C010000):
;;;;     1) Records CurrentEL (12) in +shared+, configures CNTFRQ_EL0, GICv2 Group 1 NS,
;;;;        and CPTR_EL3 = 0.
;;;;     2) Installs VBAR_EL3 (#x7C011000) with a 1-insn B stub at +0x400 routing SMC #0x221
;;;;        to +0x800 (reads PMC_SCRATCH0, returns seed ^ #xE1300000 in X0).
;;;;     3) Configures SCR_EL3 = NS | RW | HCE (#x501), CNTHCTL_EL2 = 3, SPSR_EL3 = #x3C9
;;;;        (EL2h), and ERETs to NS EL2.
;;;;   - Context 3 (CCPLEX NS EL2 Hypervisor at +el2-entry+ = #x80052000):
;;;;     1) Records CurrentEL (8) in +shared+, sets HCR_EL2.RW = 1 and CPTR_EL2 = 0.
;;;;     2) Installs VBAR_EL2 (#x80050000) with a 1-insn B stub at +0x400 routing HVC #0x221
;;;;        to +0x800 (forwards to SMC #0x221 in EL3 and XORs #x00E20000 into X0).
;;;;     3) Configures SPSR_EL2 = #x3C5 (EL1h) and ERETs to NS EL1h.
;;;;   - Context 4 (CCPLEX NS EL1h Horizon Kernel at +el1-entry+ = #x80010000):
;;;;     1) Records CurrentEL (4) in +shared+, sets CPACR_EL1.FPEN = 3, builds & enables
;;;;        4 KiB split MMU (TTBR0_EL1 ASID=1 + TTBR1_EL1, mapping PMC + GICC).
;;;;     2) Installs VBAR_EL1 (#x80014000) with a 1-insn B stub at +0x400 routing:
;;;;        - SVC #0x221 -> calls HVC #0x221, XORs #x00010000 into X0, returns to EL0t.
;;;;        - SVC #0x7F  -> stores final token to PMC_SCRATCH3 and #xD2210000 to
;;;;                        PMC_SCRATCH4, marks done, and spins cleanly.
;;;;     3) Configures SPSR_EL1 = 0 (EL0t) and ERETs to NS EL0t.
;;;;   - Context 5 (CCPLEX NS EL0t User Process at +el0-entry+ = #x80201000):
;;;;     1) Executes SVC #0x221 (EL0t -> EL1h -> EL2h -> EL3 -> EL2h -> EL1h -> EL0t).
;;;;     2) Verifies composite token (seed ^ #xE1300000 ^ #x00E20000 ^ #x00010000),
;;;;        stores it in shared DRAM (+el0-mb+), and issues SVC #0x7F.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-5ctx-bpmp-el3-el2-el1-el0-slice221
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-5ctx-bpmp-el3-el2-el1-el0-slice221)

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
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)

;; DRAM layout
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +sp3+           #x80018000)
(defconstant +sp1+           #x8001A000)
(defconstant +sp2+           #x8001C000)
(defconstant +shared+        #x80020000)
(defconstant +pmc-va+        #x80030000) ; L3[48] -> PA +pmc-page+ (#x7000E000)
(defconstant +gicc-va+       #x80031000) ; L3[49] -> PA +gicc+ (#x50042000)
(defconstant +pt-l1+         #x80040000)
(defconstant +pt-l2+         #x80041000)
(defconstant +pt-l3-el1+     #x80042000)
(defconstant +pt-l3-el0+     #x80043000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-entry+     #x80052000)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0+           #x80213000)
(defconstant +el0-mb+        #x80224000)

;; MMU descriptors (4 KiB, T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-base+      #x0000000080190019)
(defconstant +pte-table+     #x3)
(defconstant +pte-el1-attr+  #x703) ; AF=1, SH=3, AP=00 (EL1 RW)
(defconstant +pte-el0-attr+  #x743) ; AF=1, SH=3, AP=01 (EL1/EL0 RW)
(defconstant +asid-1+        1)

;; Control register constants
(defconstant +sctlr-on+      #x01005)    ; M(0) | C(2) | I(12)
(defconstant +scr-ns-rw-hce+ #x501)      ; RW(10) | HCE(8) | NS(0) (SMD=0 so SMC traps to EL3)
(defconstant +hcr-rw+        #x80000000) ; RW(31)
(defconstant +cpacr-fpen3+   #x00300000) ; FPEN(21:20) = 3

;; Protocol constants & tokens
(defconstant +boot-seed+     #xB2210001)
(defconstant +el3-xor+       #xE1300000)
(defconstant +el2-xor+       #x00E20000)
(defconstant +el1-xor+       #x00010000)
(defconstant +done-mark+     #xD2210000)
(defconstant +svc-imm-rt+    #x221)
(defconstant +svc-imm-done+  #x7F)
(defconstant +hvc-imm-rt+    #x221)
(defconstant +smc-imm-rt+    #x221)
(defconstant +esr-svc-rt+    #x56000221) ; EC=0x15, ISS=0x221
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, ISS=0x07F
(defconstant +esr-hvc-rt+    #x5A000221) ; EC=0x16, ISS=0x221
(defconstant +esr-smc-rt+    #x5E000221) ; EC=0x17, ISS=0x221

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+      #x00)
(defconstant +mb-el2-cur+      #x04)
(defconstant +mb-el1-cur+      #x08)
(defconstant +mb-el3-smc-cnt+  #x0C)
(defconstant +mb-el3-smc-esr+  #x10)
(defconstant +mb-el2-hvc-cnt+  #x14)
(defconstant +mb-el2-hvc-esr+  #x18)
(defconstant +mb-el1-svc-cnt+  #x1C)
(defconstant +mb-el1-svc-esr+  #x20)
(defconstant +mb-el1-done-cnt+ #x24)
(defconstant +mb-el1-done-esr+ #x28)
(defconstant +mb-unexp-cnt+    #x2C)
(defconstant +mb-unexp-esr+    #x30)
(defconstant +mb-el1-token+    #x34)
(defconstant +mb-done-flag+    #x38)
(defconstant +mb-el3-token+    #x3C)
(defconstant +mb-el2-token+    #x40)
(defconstant +mb-el0-spsr+     #x44)

;; EL0 mailbox offsets (+el0-mb+)
(defconstant +mb0-token+       #x00)
(defconstant +mb0-match+       #x04)
(defconstant +mb0-done+        #x08)

(defun expected-el3-token () (logxor +boot-seed+ +el3-xor+))
(defun expected-el2-token () (logxor (expected-el3-token) +el2-xor+))
(defun expected-final-token () (logxor (expected-el2-token) +el1-xor+))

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

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-isb ()               #xD5033FDF)
(defun a64-eret ()              #xD69F03E0)
(defun a64-svc (imm16)          (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)          (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)          (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)        (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)     (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)     (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-movz (rd imm16 hw)   (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)   (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)        (logior #x91000000 (ash rn 5) 31))
(defun a64-add-w-imm (rd rn im) (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-f (rd rn)      (logior #x12000C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xF
(defun a64-eor-w (rd rn rm)     (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-x (rn rm)        (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w (rn rm)        (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cset-eq (rd)         (logior #x1A9F17E0 rd))
(defun a64-ldrw (rt rn off)     (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)     (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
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

;; Build 4 KiB split page tables (TTBR0_EL1 ASID=1 + TTBR1_EL1)
(defun build-page-tables ()
  (dotimes (i 512)
    (w64 (+ +pt-l1+ (* i 8)) 0)
    (w64 (+ +pt-l2+ (* i 8)) 0)
    (w64 (+ +pt-l3-el1+ (* i 8)) 0)
    (w64 (+ +pt-l3-el0+ (* i 8)) 0))
  ;; L1[2] -> L2[0] -> L3_el1: 0x80010000..0x8002FFFF (EL1 code, VBAR_EL1, stacks, +shared+)
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64 (+ +pt-l2+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  (loop for idx from 16 to 47
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64 (+ +pt-l3-el1+ (* idx 8)) (logior pa +pte-el1-attr+)))
  ;; L3[48] -> PMC page (#x7000E000), L3[49] -> GICC (#x50042000)
  (w64 (+ +pt-l3-el1+ (* 48 8)) (logior +pmc-page+ +pte-el1-attr+))
  (w64 (+ +pt-l3-el1+ (* 49 8)) (logior +gicc+ +pte-el1-attr+))
  ;; L1[2] -> L2[1] -> L3_el0: 0x80200000..0x8023FFFF (EL0t code, stack, +el0-mb+)
  (w64 (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64 (+ +pt-l3-el0+ (* idx 8)) (logior pa +pte-el0-attr+))))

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
  ;; R0 = +iram-lit+ (#x40010800)
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
  ;; Write boot seed to PMC_SCRATCH0
  (emit-bpmp-store-lit 0 1)
  ;; Bring up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  ;; Halt COP via FLOW_CTLR_HALT_COP_EVENTS
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Context 2: CCPLEX Secure EL3 SecMon (+tzram+ & +vbar-el3+)
(defun emit-core0-el3 ()
  (emit-at +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  ;; Record CurrentEL (expected 12)
  (emit-imm32 20 +shared+)
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 20 +mb-el3-cur+))
  ;; Enable FP/SIMD at EL3 (CPTR_EL3 = 0), CNTFRQ_EL0 = 19.2 MHz, CNTHCTL_EL2 = 3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2
  ;; Configure GICv2 Group 1 NS distributor & CPU interface
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 #xFFFFFFFF)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 = all Group 1 NS
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))                           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Install VBAR_EL3, SCR_EL3 = NS | RW | HCE, SPSR_EL3 = #x3C9 (EL2h), ERET to NS EL2
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 +scr-ns-rw-hce+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h, DAIF masked
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL3: 1-insn B stub at +0x400 (Lower-EL AArch64 Sync) -> handler at +0x800
  (patch32 (+ +vbar-el3+ #x400) (a64-b (ash #x400 -2)))
  (emit-at (+ +vbar-el3+ #x800))
  (emit-imm32 26 +shared+)
  (emit (a64-mrs 3 6 5 2 0 25))                         ; X25 = ESR_EL3
  (let ((b-bad (emit-cmp-branch-at 25 +esr-smc-rt+ 27)))
    ;; SMC #0x221: read PMC_SCRATCH0, return seed ^ #xE1300000 in X0
    (emit-imm32 28 (+ +pmc+ #x050))
    (emit (a64-ldrw 0 28 0))
    (emit-imm32 28 +el3-xor+)
    (emit (a64-eor-w 0 0 28))
    (emit (a64-strw 0 26 +mb-el3-token+))
    (emit (a64-strw 25 26 +mb-el3-smc-esr+))
    (emit (a64-ldrw 28 26 +mb-el3-smc-cnt+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 26 +mb-el3-smc-cnt+))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((bad *emit-pc*))
      (patch32 b-bad (a64-b-ne (ash (- bad b-bad) -2)))
      (emit (a64-ldrw 28 26 +mb-unexp-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-unexp-cnt+))
      (emit (a64-strw 25 26 +mb-unexp-esr+))
      (emit (a64-b 0)))))

;; Context 3: CCPLEX NS EL2 Hypervisor (+el2-entry+ & +vbar-el2+)
(defun emit-core0-el2 ()
  (emit-at +el2-entry+)
  (emit-imm64 0 +sp2+)
  (emit (a64-mov-sp-x 0))
  ;; Record CurrentEL (expected 8)
  (emit-imm32 20 +shared+)
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 20 +mb-el2-cur+))
  ;; Configure HCR_EL2.RW = 1, CPTR_EL2 = 0, VBAR_EL2
  (emit-imm32 9 +hcr-rw+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  ;; Drop to NS EL1h (SPSR_EL2 = #x3C5)
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL2: 1-insn B stub at +0x400 (Lower-EL AArch64 Sync) -> handler at +0x800
  (patch32 (+ +vbar-el2+ #x400) (a64-b (ash #x400 -2)))
  (emit-at (+ +vbar-el2+ #x800))
  (emit-imm32 22 +shared+)
  (emit (a64-mrs 3 4 5 2 0 21))                         ; X21 = ESR_EL2
  (let ((b-bad (emit-cmp-branch-at 21 +esr-hvc-rt+ 23)))
    ;; HVC #0x221: forward to SMC #0x221 in EL3, then XOR #x00E20000
    (emit (a64-smc +smc-imm-rt+))
    (emit-imm32 24 +el2-xor+)
    (emit (a64-eor-w 0 0 24))
    (emit (a64-strw 0 22 +mb-el2-token+))
    (emit (a64-strw 21 22 +mb-el2-hvc-esr+))
    (emit (a64-ldrw 24 22 +mb-el2-hvc-cnt+))
    (emit (a64-add-w-imm 24 24 1))
    (emit (a64-strw 24 22 +mb-el2-hvc-cnt+))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((bad *emit-pc*))
      (patch32 b-bad (a64-b-ne (ash (- bad b-bad) -2)))
      (emit (a64-ldrw 24 22 +mb-unexp-cnt+))
      (emit (a64-add-w-imm 24 24 1))
      (emit (a64-strw 24 22 +mb-unexp-cnt+))
      (emit (a64-strw 21 22 +mb-unexp-esr+))
      (emit (a64-b 0)))))

;; Context 4: CCPLEX NS EL1h Horizon Kernel (+el1-entry+ & +vbar-el1+)
(defun emit-core0-el1 ()
  (emit-at +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  ;; Record CurrentEL (expected 4)
  (emit-imm32 20 +shared+)
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 20 +mb-el1-cur+))
  ;; Enable FP/SIMD in EL1/EL0 (CPACR_EL1.FPEN = 3), install VBAR_EL1
  (emit-imm32 0 +cpacr-fpen3+)
  (emit (a64-msr 3 0 1 0 2 0))                          ; CPACR_EL1
  (emit-imm32 0 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 0))                         ; VBAR_EL1
  ;; Configure and enable 4 KiB split MMU (TTBR0_EL1 ASID=1 + TTBR1_EL1)
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))                         ; MAIR_EL1
  (emit-imm64 0 +tcr-base+)
  (emit (a64-msr 3 0 2 0 2 0))                          ; TCR_EL1
  (emit-imm64 0 (logior (ash +asid-1+ 48) +pt-l1+))
  (emit (a64-msr 3 0 2 0 0 0))                          ; TTBR0_EL1 (ASID=1)
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 1 0))                          ; TTBR1_EL1
  (emit (a64-isb))
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 0))                          ; SCTLR_EL1: M | C | I
  (emit (a64-isb))
  ;; Drop to NS EL0t (SPSR_EL1 = 0)
  (emit-imm32 0 0)
  (emit (a64-msr 3 0 4 0 0 0))                          ; SPSR_EL1 = EL0t
  (emit-imm32 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1: 1-insn B stub at +0x400 (Lower-EL AArch64 Sync) -> handler at +0x800
  (patch32 (+ +vbar-el1+ #x400) (a64-b (ash #x400 -2)))
  (emit-at (+ +vbar-el1+ #x800))
  (emit-imm32 16 +shared+)
  (emit (a64-mrs 3 0 5 2 0 17))                         ; X17 = ESR_EL1
  (let ((b-rt   (emit-cmp-branch-at 17 +esr-svc-rt+   18))
        (b-done (emit-cmp-branch-at 17 +esr-svc-done+ 18)))
    ;; Unexpected EL1 exception
    (emit (a64-ldrw 18 16 +mb-unexp-cnt+))
    (emit (a64-add-w-imm 18 18 1))
    (emit (a64-strw 18 16 +mb-unexp-cnt+))
    (emit (a64-strw 17 16 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; SVC #0x221: record EL0t mode from SPSR_EL1[3:0], call HVC #0x221, XOR #x00010000
    (let ((lbl *emit-pc*))
      (patch32 b-rt (a64-b-eq (ash (- lbl b-rt) -2)))
      (emit (a64-mrs 3 0 4 0 0 18))                     ; SPSR_EL1
      (emit (a64-and-w-f 18 18))                        ; mode bits [3:0] (EL0t == 0)
      (emit (a64-strw 18 16 +mb-el0-spsr+))
      (emit (a64-strw 17 16 +mb-el1-svc-esr+))
      (emit (a64-ldrw 18 16 +mb-el1-svc-cnt+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-strw 18 16 +mb-el1-svc-cnt+))
      (emit (a64-hvc +hvc-imm-rt+))
      (emit-imm32 19 +el1-xor+)
      (emit (a64-eor-w 0 0 19))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; SVC #0x7F: write token to PMC_SCRATCH3 and #xD2210000 to PMC_SCRATCH4, spin
    (let ((lbl *emit-pc*))
      (patch32 b-done (a64-b-eq (ash (- lbl b-done) -2)))
      (emit (a64-strw 17 16 +mb-el1-done-esr+))
      (emit (a64-ldrw 18 16 +mb-el1-done-cnt+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-strw 18 16 +mb-el1-done-cnt+))
      (emit (a64-strw 0 16 +mb-el1-token+))
      (emit-imm32 19 +pmc-va+)
      (emit (a64-strw 0 19 #x45C))                      ; PMC_SCRATCH3 = final token
      (emit-imm32 18 +done-mark+)
      (emit (a64-strw 18 19 #x460))                     ; PMC_SCRATCH4 = done marker
      (emit-imm32 18 1)
      (emit (a64-strw 18 16 +mb-done-flag+))
      (emit (a64-b 0)))))

;; Context 5: CCPLEX NS EL0t User Process (+el0-entry+)
(defun emit-core0-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 1 +el0-mb+)
  ;; Execute SVC #0x221: EL0t -> EL1h -> EL2h -> EL3 -> EL2h -> EL1h -> EL0t
  (emit-imm32 0 0)
  (emit (a64-svc +svc-imm-rt+))
  ;; Store returned composite token to shared DRAM and verify against expected value
  (emit (a64-strw 0 1 +mb0-token+))
  (emit-imm32 2 (expected-final-token))
  (emit (a64-cmp-w 0 2))
  (emit (a64-cset-eq 3))
  (emit (a64-strw 3 1 +mb0-match+))
  (emit-imm32 4 1)
  (emit (a64-strw 4 1 +mb0-done+))
  ;; Issue SVC #0x7F with final composite token in X0
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (build-page-tables)
  (emit-bpmp-program)
  (emit-core0-el3)
  (emit-core0-el2)
  (emit-core0-el1)
  (emit-core0-el0)
  ;; Sentinel values so +mb-el0-spsr+ == 0 is proven written by live SVC #0x221
  (w32 (+ +shared+ +mb-el0-spsr+) #xDEAD)
  ;; Reset CPUs and run coupled lockstep execution
  (nx-cpu-direct-reset)
  (bpmp-run-frame 1500)
  (let* ((want-el3 (expected-el3-token))
         (want-el2 (expected-el2-token))
         (want-tok (expected-final-token))
         (c0 (aref *ccplex* 0)))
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
    (check "EL0t -> EL1h -> EL2h -> EL3 -> EL2h -> EL1h -> EL0t round-trip verified"
           (list (r32 (+ +shared+ +mb-el1-svc-cnt+))
                 (r32 (+ +shared+ +mb-el1-svc-esr+))
                 (r32 (+ +shared+ +mb-el2-hvc-cnt+))
                 (r32 (+ +shared+ +mb-el2-hvc-esr+))
                 (r32 (+ +shared+ +mb-el3-smc-cnt+))
                 (r32 (+ +shared+ +mb-el3-smc-esr+))
                 (r32 (+ +shared+ +mb-el1-done-cnt+))
                 (r32 (+ +shared+ +mb-el1-done-esr+)))
           (list 1 +esr-svc-rt+ 1 +esr-hvc-rt+ 1 +esr-smc-rt+ 1 +esr-svc-done+))
    (check "Exact composite token returned to EL0t and stored in DRAM"
           (list (r32 (+ +shared+ +mb-el3-token+))
                 (r32 (+ +shared+ +mb-el2-token+))
                 (r32 (+ +el0-mb+ +mb0-token+))
                 (r32 (+ +el0-mb+ +mb0-match+))
                 (r32 (+ +el0-mb+ +mb0-done+))
                 (r32 (+ +shared+ +mb-el1-token+)))
           (list want-el3 want-el2 want-tok 1 1 want-tok))
    (check "PMC_SCRATCH0/3/4 completion marker and GICv2 setup verified"
           (list (r32 (+ +pmc+ #x050))
                 (r32 (+ +pmc+ #x05C))
                 (r32 (+ +pmc+ #x060))
                 (r32 (+ +shared+ +mb-done-flag+))
                 (r32 (+ +gicd+ #x000))
                 (r32 (+ +gicc+ #x000)))
           (list +boot-seed+ want-tok +done-mark+ 1 3 3))
    (check "Zero unexpected faults and no unmapped SoC accesses"
           (list (r32 (+ +shared+ +mb-unexp-cnt+))
                 (r32 (+ +shared+ +mb-unexp-esr+))
                 sys.nx.soc::*soc-unmapped*)
           '(0 0 0)))
  (format t "nx_coldboot_5ctx_bpmp_el3_el2_el1_el0_slice221: all passed~%"))

(run-test)
