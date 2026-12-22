;;;; coldboot_bpmp_smp4_el3_el1_el0_slice222.lisp - Slice 222:
;;;;   BPMP -> 4-Core SMP CCPLEX Cold-Boot (EL3 SecMon -> NS EL1h -> NS EL0t)
;;;;   + Cross-Core GICv2 SGI Broadcast + Per-Core TPIDR_EL1/CNTV + Atomic Barrier
;;;;
;;;;   - Stage 1 (BPMP ARM7TDMI at +iram-code+ = #x40010000):
;;;;     1) Writes SMP boot seed #xB2220004 to PMC_SCRATCH0 (#x7000E450).
;;;;     2) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH to +tzram+, releases CCPLEX Core 0 via
;;;;        CAR RST_CPUG_CMPLX_CLR, and halts COP via FLOW_CTLR_HALT_COP_EVENTS.
;;;;   - Stage 2 (CCPLEX Core 0 + Secondary Cores 1..3 EL3 -> NS EL1h -> NS EL0t):
;;;;     1) Core 0 configures GICD_IGROUPR0/1 = #xFFFFFFFF, GICD_CTLR = 3, and
;;;;        SYSCTR (#x700F0000 = 1), powers on CE1..CE3 (9..11) via PMC_PWRGATE_TOGGLE,
;;;;        and releases Cores 1, 2, 3 via CAR RST_CPUG_CMPLX_CLR (#x200E000E).
;;;;     2) All 4 cores read MPIDR_EL1[1:0], set per-core SP_EL3/VBAR_EL3/CNTFRQ_EL0,
;;;;        configure banked GICD_IGROUPR0, GICC_PMR = #xFF, GICC_CTLR = 3, set
;;;;        SCR_EL3 = NS | RW | HCE (#x501), and ERET to NS EL1h (SPSR_EL3 = #x3C5).
;;;;     3) In NS EL1h, each core sets per-core SP_EL1/SP_EL0, TPIDR_EL1 = core_id,
;;;;        reads CNTVCT_EL0, installs VBAR_EL1 (1-insn B stubs at +0x280, +0x400,
;;;;        +0x480 to +0x800/+0x900), enables banked SGIs 0..15 in GICD_ISENABLER0,
;;;;        and ERETs to NS EL0t (SPSR_EL1 = 0, IRQs unmasked).
;;;;   - Stage 3 (4-Core Live EL0t + Atomic Barrier + Cross-Core GICv2 SGI):
;;;;     1) All 4 cores mark EL0 entry and execute an atomic LDAXR/STLXR increment
;;;;        on the shared barrier counter (0 -> 4).
;;;;     2) Core 0 waits for atomic counter == 4, then issues SVC #0x222 so EL1h
;;;;        broadcasts GICv2 SGI #3 (filter=01 all-except-self, NSATT=1).
;;;;     3) Cores 1, 2, 3 handle SGI #3 in their EL1 IRQ handler (VBAR_EL1 + 0x480
;;;;        -> +0x800), increment their per-core SGI counter, record GICC_IAR, write
;;;;        GICC_EOIR, ERET to EL0t, and atomically increment +mb-sgi-ack-cnt+ (0 -> 3).
;;;;     4) Core 0 waits for +mb-sgi-ack-cnt+ == 3, issues SVC #0x7F, writes
;;;;        PMC_SCRATCH3 = atomic counter (4) and PMC_SCRATCH4 = #xD2220000, and spins.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-bpmp-smp4-el3-el1-el0-slice222
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-bpmp-smp4-el3-el1-el0-slice222)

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
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +sysctr+        #x700F0000)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (flat PA, MMU off)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq+       (+ +vbar-el1+ #x800))
(defconstant +el1-sync+      (+ +vbar-el1+ #x900))
(defconstant +sp1-base+      #x8001A000)
(defconstant +shared+        #x80020000)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80210000)

;; Control register & GIC constants
(defconstant +cntfrq-19m2+   19200000)
(defconstant +scr-ns-rw-hce+ #x501)       ; RW(10) | HCE(8) | NS(0)
(defconstant +hcr-rw+        #x80000000)  ; RW(31)
(defconstant +cpacr-fpen3+   #x00300000)  ; FPEN(21:20) = 3
(defconstant +sgi-en-all+    #x0000FFFF)  ; Banked SGIs 0..15
(defconstant +sgir-bcast-3+  #x01008003)  ; filter=01 (all-except-self) | NSATT=1 | INTID=3
(defconstant +iar-sgi3+      #x003)       ; INTID=3, CPUID=0
(defconstant +rel-sec-mask+  #x200E000E)  ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; Protocol constants & markers
(defconstant +boot-seed+     #xB2220004)
(defconstant +done-mark+     #xD2220000)
(defconstant +svc-imm-sgi+   #x222)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-sgi+   #x56000222)  ; EC=0x15, ISS=0x222
(defconstant +esr-svc-done+  #x5600007F)  ; EC=0x15, ISS=0x07F

;; Shared mailbox offsets (+shared+, zeroed before run)
(defconstant +mb-atomic-cnt+   #x00) ; shared LDAXR/STLXR counter (0 -> 4)
(defconstant +mb-sgi-ack-cnt+  #x04) ; secondary cores ACK after SGI IRQ in EL0t (0 -> 3)
(defconstant +mb-svc-sgi-cnt+  #x08) ; Core 0 SVC #0x222 count (1)
(defconstant +mb-svc-done-cnt+ #x0C) ; Core 0 SVC #0x7F count (1)
(defconstant +mb-el0-spsr+     #x10) ; SPSR_EL1[3:0] saved on SVC #0x222 (0 = EL0t)
(defconstant +mb-done-flag+    #x14) ; Core 0 finished flag (1)
(defconstant +mb-unexp-cnt+    #x18) ; unexpected fault/exception count (0)
(defconstant +mb-unexp-esr+    #x1C) ; unexpected ESR (0)
(defconstant +mb-unexp-iar-c+  #x20) ; unexpected IRQ IAR count (0)
(defconstant +mb-unexp-iar+    #x24) ; unexpected IRQ IAR (0)
(defconstant +mb-el3-cur+      #x30) ; per-core CurrentEL at EL3 (4 words)
(defconstant +mb-el1-cur+      #x40) ; per-core CurrentEL at EL1 (4 words)
(defconstant +mb-tpidr+        #x50) ; per-core TPIDR_EL1 readback (4 words)
(defconstant +mb-cntv+         #x60) ; per-core CNTVCT_EL0 low 32 bits (4 words)
(defconstant +mb-el0-seen+     #x70) ; per-core EL0t entry flag (4 words)
(defconstant +mb-sgi-cnt+      #x80) ; per-core SGI #3 IRQ handler count (4 words)
(defconstant +mb-sgi-iar+      #x90) ; per-core SGI #3 GICC_IAR value (4 words)
(defconstant +mb-core-done+    #xA0) ; per-core completion marker (4 words)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-dsb-ish ()           #xD5033B9F)
(defun a64-isb ()               #xD5033FDF)
(defun a64-eret ()              #xD69F03E0)
(defun a64-b (off-words)        (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)     (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)     (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)    (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)   (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)   (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)        (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm sh)
  (logior #x8B000000 (ash (logand rm 31) 16) (ash (logand sh 63) 10) (ash (logand rn 31) 5) rd))
(defun a64-add-w-imm (rd rn im) (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)      (logior #x12000400 (ash rn 5) rd)) ; AND Wd, Wn, #3
(defun a64-and-w-f (rd rn)      (logior #x12000C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xF
(defun a64-and-w-3ff (rd rn)    (logior #x12002400 (ash rn 5) rd)) ; AND Wd, Wn, #0x3FF
(defun a64-orr-w (rd rn rm)     (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-x (rn rm)        (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w-imm (rn im)    (logior #x7100001F (ash (logand im #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)     (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)     (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)      (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)   (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-svc (imm16)          (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))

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

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: SMP boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       +tzram+                          ; 9: TZRAM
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
  ;; Write SMP boot seed to PMC_SCRATCH0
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

;; Stage 2a: Unified CCPLEX Secure EL3 SecMon (+tzram+ = #x7C010000) for all 4 cores
(defun emit-ccplex-el3 ()
  (emit-at +tzram+)
  ;; X19 = core_id = MPIDR_EL1[1:0]
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  ;; SP_EL3 = +sp3-base+ + (core_id << 12)
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  ;; Record CurrentEL (expected 12) in +mb-el3-cur+[core_id]
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))
  ;; Common timer/EL3 setup
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +cntfrq-19m2+)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0 = 19.2 MHz
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit-imm32 9 +hcr-rw+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2.RW = 1
  (emit-imm32 9 +scr-ns-rw-hce+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = NS | RW | HCE
  ;; Banked GICv2 Group 1 NS & CPU interface setup (all cores)
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 = all Group 1 NS (banked)
  (emit-imm32 10 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 10 #x004))                          ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))                          ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Core 0 only: GICD global setup, SYSCTR enable, and release Cores 1, 2, 3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    ;; GICD_IGROUPR1 = #xFFFFFFFF, GICD_CTLR = 3
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x084))
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))
    ;; Enable SYSCTR (#x700F0000 = 1)
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))
    ;; Power on CE1 (9), CE2 (10), CE3 (11) via PMC_PWRGATE_TOGGLE
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109)
    (emit (a64-strw 9 11 0))
    (emit-imm32 9 #x10A)
    (emit (a64-strw 9 11 0))
    (emit-imm32 9 #x10B)
    (emit (a64-strw 9 11 0))
    ;; Program SB_AA64_RESET_LOW/HIGH = +tzram+ and release Cores 1, 2, 3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+)
    (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)
    (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+)
    (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    ;; Secondary cores join here
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  ;; Install VBAR_EL3 and ERET to NS EL1h (SPSR_EL3 = #x3C5)
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL1h, DAIF masked
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: Unified NS EL1h kernel (+el1-entry+) and VBAR_EL1 (+vbar-el1+)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  ;; X19 = core_id = MPIDR_EL1[1:0]
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  ;; Per-core SP_EL1 and SP_EL0
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  ;; Per-core shared mailbox slot base: X20 = +shared+, X21 = +shared+ + (core_id << 2)
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  ;; Record CurrentEL (expected 4)
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))
  ;; Set TPIDR_EL1 = core_id, read back and record
  (emit (a64-msr 3 0 13 0 4 19))                        ; TPIDR_EL1 = core_id
  (emit (a64-mrs 3 0 13 0 4 9))
  (emit (a64-strw 9 21 +mb-tpidr+))
  ;; Read CNTVCT_EL0 and record low 32 bits
  (emit (a64-mrs 3 3 14 0 2 9))                         ; CNTVCT_EL0
  (emit (a64-strw 9 21 +mb-cntv+))
  ;; Enable FP/SIMD and install VBAR_EL1
  (emit-imm32 0 +cpacr-fpen3+)
  (emit (a64-msr 3 0 1 0 2 0))                          ; CPACR_EL1
  (emit-imm32 0 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 0))                         ; VBAR_EL1
  ;; Enable banked SGIs 0..15 in GICD_ISENABLER0
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +sgi-en-all+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 (banked)
  (emit (a64-dsb-ish))
  ;; Drop to NS EL0t (SPSR_EL1 = 0, IRQs unmasked)
  (emit-imm32 0 0)
  (emit (a64-msr 3 0 4 0 0 0))                          ; SPSR_EL1 = EL0t
  (emit-imm32 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1: 1-insn B stubs to +0x800 (IRQ) and +0x900 (Sync from EL0t)
  (patch32 (+ +vbar-el1+ #x280) (a64-b (ash (- +el1-irq+ (+ +vbar-el1+ #x280)) -2)))
  (patch32 (+ +vbar-el1+ #x400) (a64-b (ash (- +el1-sync+ (+ +vbar-el1+ #x400)) -2)))
  (patch32 (+ +vbar-el1+ #x480) (a64-b (ash (- +el1-irq+ (+ +vbar-el1+ #x480)) -2)))

  ;; EL1 IRQ handler at +0x800 (uses X10..X15 only, disjoint from EL0t X0..X9)
  (emit-at +el1-irq+)
  (emit (a64-mrs 3 0 0 0 5 10))                         ; X10 = core_id
  (emit (a64-and-w-3 10 10))
  (emit-imm32 11 +shared+)
  (emit (a64-add-x-lsl 12 11 10 2))                     ; X12 = +shared+ + (core_id << 2)
  (emit-imm32 13 +gicc+)
  (emit (a64-ldrw 14 13 #x00C))                         ; W14 = GICC_IAR
  (emit (a64-and-w-3ff 15 14))                          ; W15 = INTID
  (emit (a64-cmp-w-imm 15 3))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    ;; SGI #3: record GICC_IAR and increment per-core SGI counter
    (emit (a64-strw 14 12 +mb-sgi-iar+))
    (emit (a64-ldrw 15 12 +mb-sgi-cnt+))
    (emit (a64-add-w-imm 15 15 1))
    (emit (a64-strw 15 12 +mb-sgi-cnt+))
    (let ((b-eoi *emit-pc*))
      (emit 0)
      ;; Unexpected IRQ
      (let ((lbl *emit-pc*))
        (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2))))
      (emit (a64-strw 14 11 +mb-unexp-iar+))
      (emit (a64-ldrw 15 11 +mb-unexp-iar-c+))
      (emit (a64-add-w-imm 15 15 1))
      (emit (a64-strw 15 11 +mb-unexp-iar-c+))
      ;; EOI and return
      (let ((lbl *emit-pc*))
        (patch32 b-eoi (a64-b (ash (- lbl b-eoi) -2))))))
  (emit (a64-strw 14 13 #x010))                         ; GICC_EOIR = IAR
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL1 Sync handler at +0x900 (uses X16..X19 only)
  (emit-at +el1-sync+)
  (emit-imm32 16 +shared+)
  (emit (a64-mrs 3 0 5 2 0 17))                         ; X17 = ESR_EL1
  (let ((b-sgi  (emit-cmp-branch-at 17 +esr-svc-sgi+  18))
        (b-done (emit-cmp-branch-at 17 +esr-svc-done+ 18)))
    ;; Unexpected EL1 Sync exception
    (emit (a64-ldrw 18 16 +mb-unexp-cnt+))
    (emit (a64-add-w-imm 18 18 1))
    (emit (a64-strw 18 16 +mb-unexp-cnt+))
    (emit (a64-strw 17 16 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; SVC #0x222: record EL0t mode from SPSR_EL1[3:0] and broadcast SGI #3
    (let ((lbl *emit-pc*))
      (patch32 b-sgi (a64-b-eq (ash (- lbl b-sgi) -2)))
      (emit (a64-mrs 3 0 4 0 0 18))                     ; SPSR_EL1
      (emit (a64-and-w-f 18 18))                        ; mode bits [3:0] (EL0t == 0)
      (emit (a64-strw 18 16 +mb-el0-spsr+))
      (emit (a64-ldrw 18 16 +mb-svc-sgi-cnt+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-strw 18 16 +mb-svc-sgi-cnt+))
      (emit-imm32 18 +gicd+)
      (emit-imm32 19 +sgir-bcast-3+)
      (emit (a64-strw 19 18 #xF00))                     ; GICD_SGIR = filter=01 | NSATT=1 | 3
      (emit (a64-dsb-ish))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; SVC #0x7F: write summary + completion marker to PMC_SCRATCH3/4 and spin
    (let ((lbl *emit-pc*))
      (patch32 b-done (a64-b-eq (ash (- lbl b-done) -2)))
      (emit (a64-ldrw 18 16 +mb-svc-done-cnt+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-strw 18 16 +mb-svc-done-cnt+))
      (emit (a64-ldrw 19 16 +mb-atomic-cnt+))
      (emit-imm32 18 +pmc+)
      (emit (a64-strw 19 18 #x05C))                     ; PMC_SCRATCH3 = atomic count (4)
      (emit-imm32 19 +done-mark+)
      (emit (a64-strw 19 18 #x060))                     ; PMC_SCRATCH4 = #xD2220000
      (emit (a64-strw 19 16 +mb-core-done+))            ; core_done[0] = #xD2220000
      (emit-imm32 18 1)
      (emit (a64-strw 18 16 +mb-done-flag+))
      (emit (a64-b 0)))))

;; Stage 3: Live 4-Core NS EL0t (+el0-entry+, uses X0..X9 only)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  ;; X1 = core_id = TPIDR_EL1? No, TPIDR_EL1 is EL1-only!
  ;; Read core_id from MPIDR_EL1[1:0]? No, MPIDR_EL1 is EL1-only too!
  ;; So pass core_id from EL1? We can just put it in X19 before ERET!
  ;; (EL1 already set X19 = core_id, and ERET preserves X19!)
  ;; Use X1 = +shared+, X2 = +shared+ + (X19 << 2)
  (emit-imm32 1 +shared+)
  (emit (a64-add-x-lsl 2 1 19 2))
  ;; Mark EL0t entry for this core
  (emit-imm32 3 1)
  (emit (a64-strw 3 2 +mb-el0-seen+))
  ;; Atomic LDAXR/STLXR increment on shared barrier counter (0 -> 4)
  (emit-imm32 4 (+ +shared+ +mb-atomic-cnt+))
  (emit-atomic-inc 4 5 6)
  ;; Branch Core 0 vs Secondary Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    ;; Core 0: wait for all 4 cores to finish atomic increment, send SGI via SVC #0x222
    (emit-wait-eq 1 +mb-atomic-cnt+ 4)
    (emit (a64-svc +svc-imm-sgi+))
    ;; Wait for all 3 secondary cores to handle SGI #3 and ACK in EL0t
    (emit-wait-eq 1 +mb-sgi-ack-cnt+ 3)
    ;; Issue SVC #0x7F to write PMC_SCRATCH3/4 and finish
    (emit (a64-svc +svc-imm-done+))
    (emit (a64-b 0))
    ;; Secondary Cores 1, 2, 3: wait in EL0t for SGI #3 IRQ handler to run
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2))))
    (emit-wait-eq 2 +mb-sgi-cnt+ 1)
    ;; Atomically increment +mb-sgi-ack-cnt+ (0 -> 3)
    (emit-imm32 4 (+ +shared+ +mb-sgi-ack-cnt+))
    (emit-atomic-inc 4 5 6)
    ;; Mark per-core completion (#xD2220000 | core_id) and spin cleanly
    (emit-imm32 3 +done-mark+)
    (emit (a64-orr-w 3 3 19))
    (emit (a64-strw 3 2 +mb-core-done+))
    (emit (a64-b 0))))

(defun run-test ()
  (soc-reset)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el1)
  (emit-ccplex-el0)
  ;; Zero shared mailbox and plant sentinel so EL0t SPSR == 0 is proven live
  (dotimes (i 64)
    (w32 (+ +shared+ (* i 4)) 0))
  (w32 (+ +shared+ +mb-el0-spsr+) #xDEAD)
  ;; Reset CPUs and run coupled lockstep execution
  (nx-cpu-direct-reset)
  (bpmp-run-frame 3000)
  (check "BPMP wrote SMP boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> NS EL1h -> NS EL0t with TPIDR_EL1 and SYSCTR/CNTV"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0))
               (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8))
               (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0))
               (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8))
               (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-tpidr+ 0))
               (r32 (+ +shared+ +mb-tpidr+ 4))
               (r32 (+ +shared+ +mb-tpidr+ 8))
               (r32 (+ +shared+ +mb-tpidr+ 12))
               (r32 (+ +shared+ +mb-el0-seen+ 0))
               (r32 (+ +shared+ +mb-el0-seen+ 4))
               (r32 (+ +shared+ +mb-el0-seen+ 8))
               (r32 (+ +shared+ +mb-el0-seen+ 12))
               (r32 (+ +shared+ +mb-el0-spsr+))
               (r32 +sysctr+))
         '(12 12 12 12
           4 4 4 4
           0 1 2 3
           1 1 1 1
           0 1))
  (check "Shared atomic barrier (LDAXR/STLXR) reached 4 across all 4 EL0t cores"
         (list (r32 (+ +shared+ +mb-atomic-cnt+))
               (r32 (+ +shared+ +mb-core-done+ 0))
               (r32 (+ +shared+ +mb-core-done+ 4))
               (r32 (+ +shared+ +mb-core-done+ 8))
               (r32 (+ +shared+ +mb-core-done+ 12)))
         (list 4
               +done-mark+
               (logior +done-mark+ 1)
               (logior +done-mark+ 2)
               (logior +done-mark+ 3)))
  (check "GICv2 SGI broadcast (filter=01) handled on Cores 1, 2, 3 and EL0t verified"
         (list (r32 (+ +shared+ +mb-svc-sgi-cnt+))
               (r32 (+ +shared+ +mb-sgi-cnt+ 0))
               (r32 (+ +shared+ +mb-sgi-cnt+ 4))
               (r32 (+ +shared+ +mb-sgi-cnt+ 8))
               (r32 (+ +shared+ +mb-sgi-cnt+ 12))
               (r32 (+ +shared+ +mb-sgi-iar+ 4))
               (r32 (+ +shared+ +mb-sgi-iar+ 8))
               (r32 (+ +shared+ +mb-sgi-iar+ 12))
               (r32 (+ +shared+ +mb-sgi-ack-cnt+)))
         (list 1 0 1 1 1 +iar-sgi3+ +iar-sgi3+ +iar-sgi3+ 3))
  (check "PMC_SCRATCH0/3/4 completion marker and GICv2 setup verified"
         (list (r32 (+ +pmc+ #x050))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +gicd+ #x000))
               (r32 (+ +gicc+ #x000)))
         (list +boot-seed+ 4 +done-mark+ 1 1 3 3))
  (check "Zero unexpected faults/IARs and no unmapped SoC accesses"
         (list (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               (r32 (+ +shared+ +mb-unexp-iar-c+))
               (r32 (+ +shared+ +mb-unexp-iar+))
               sys.nx.soc::*soc-unmapped*)
         '(0 0 0 0 0))
  (format t "nx_coldboot_bpmp_smp4_el3_el1_el0_slice222: all passed~%"))

(run-test)
