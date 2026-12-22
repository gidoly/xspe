;;;; coldboot_smp4_dual_vm_stage2_slice234.lisp - Slice 234:
;;;;   4-Core SMP Dual-VM EL2 Stage-2 Virtualization
;;;;   (VMID=1 on Cores 0 & 1 vs VMID=2 on Cores 2 & 3)
;;;;   Two simultaneous isolated 2-core VMs sharing the same guest IPA space
;;;;   mapped to disjoint PAs + cross-core TLBI VMALLS12E1IS shootdown.
;;;;   BPMP ARM7TDMI -> 4-Core CCPLEX EL3 -> NS EL2 -> NS EL1h -> NS EL0t
;;;;
;;;;   - BPMP ARM7TDMI (+iram-code+ = #x40010000):
;;;;     1) Writes boot seed #xB2340004 to PMC_SCRATCH0 (#x7000E450).
;;;;     2) Brings up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, CAR, then halts COP.
;;;;   - 4-Core EL3 SecMon (+tzram+ = #x7C010000):
;;;;     1) Records CurrentEL (12), configures CNTFRQ_EL0, CNTHCTL_EL2, SCR_EL3, GICv2.
;;;;     2) Core 0 powers on CE1..CE3 and releases Cores 1..3.
;;;;     3) All 4 cores ERET to NS EL2h.
;;;;   - 4-Core NS EL2 Hypervisor (+el2-entry+ = #x80052000, +vbar-el2+ = #x80050000):
;;;;     1) Records CurrentEL (8), sets VTCR_EL2 (4 KiB, T0SZ=25, SL0=1, PS=2).
;;;;     2) Cores 0 & 1 load VTTBR_EL2(VMID=1, +s2-vm1-l1+): IPA #x80060000 -> PA #x80070000.
;;;;     3) Cores 2 & 3 load VTTBR_EL2(VMID=2, +s2-vm2-l1+): IPA #x80060000 -> PA #x80071000.
;;;;     4) All 4 cores enable HCR_EL2 = RW | VM (#x80000001) and ERET to NS EL1h.
;;;;     5) VBAR_EL2+0x400 sync handler: HVC #0x234 remaps VM1 IPA #x80060000 -> PA #x80072000
;;;;        (#x99992340) + DSB ISH + TLBI VMALLS12E1IS + DSB ISH + ISB.
;;;;   - 4-Core NS EL1h -> NS EL0t:
;;;;     1) Enables 4 KiB split Stage-1 MMU (ASIDs 1..4) and drops to NS EL0t.
;;;;     2) Phase 1: Core 0 (VM1) writes #x11112340 to IPA #x80060000, Core 1 (VM1) reads
;;;;        #x11112340; Core 2 (VM2) writes #x22222340 to the SAME IPA #x80060000, Core 3
;;;;        (VM2) reads #x22222340. Zero cross-VM leakage.
;;;;     3) Phase 2: Core 0 issues SVC #0x234 -> HVC #0x234 remapping VM1 to PA #x80072000
;;;;        (#x99992340) + TLBI VMALLS12E1IS. Core 1 immediately re-reads #x99992340 while
;;;;        VM2 (Cores 2 & 3) still reads #x22222340.
;;;;     4) All 4 cores issue SVC #0x7F proving EL0t; Core 0 writes PMC_SCRATCH3 = 4 (#x45C)
;;;;        and PMC_SCRATCH4 = #xD2340000 (#x460).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-dual-vm-stage2-slice234
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-dual-vm-stage2-slice234)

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
(defconstant +pmc-page+      #x7000E000)
(defconstant +sysctr+        #x700F0000)
(defconstant +tzram+         #x7C010000)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (4 KiB aligned)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000) ; identity-mapped EL0/EL1 RW in S1 & S2
(defconstant +pmc-va+        #x80030000) ; Stage-1 L3[48] -> PA +pmc-page+
(defconstant +pt-l1+         #x80040000)
(defconstant +pt-l2+         #x80041000)
(defconstant +pt-l3-el1+     #x80042000)
(defconstant +pt-l3-el0+     #x80043000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800

;; Stage-2 test IPA (identity-mapped through Stage-1, remapped per VM in Stage-2)
(defconstant +ipa-data+      #x80060000) ; L3[96]
(defconstant +pa-vm1-a+      #x80070000) ; VM1 initial backing PA
(defconstant +pa-vm2+        #x80071000) ; VM2 backing PA
(defconstant +pa-vm1-b+      #x80072000) ; VM1 remapped backing PA after HVC #0x234

;; Dual Stage-2 page tables (4 KiB granule, SL0=1 start at L1)
(defconstant +s2-vm1-l1+     #x80080000)
(defconstant +s2-vm1-l2+     #x80081000)
(defconstant +s2-vm1-l3+     #x80082000)
(defconstant +s2-vm2-l1+     #x80084000)
(defconstant +s2-vm2-l2+     #x80085000)
(defconstant +s2-vm2-l3+     #x80086000)

;; EL0 layout
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Stage-1 descriptors (4 KiB, T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-base+      #x0000000080190019)
(defconstant +pte-table+     #x3)
(defconstant +pte-el1-attr+  #x703) ; AF=1, SH=3, AP=00 (EL1 RW)
(defconstant +pte-el0-attr+  #x743) ; AF=1, SH=3, AP=01 (EL1/EL0 RW)

;; Stage-2 descriptors (4 KiB granule, VTCR_EL2: T0SZ=25, SL0=1, TG0=0, PS=2)
(defconstant +vtcr-val+      #x00020059)
(defconstant +s2-table+      #x3)
(defconstant +s2-dev-blk+    #x4C1) ; Block (01), MemAttr=0 (Device), S2AP=11 (RW), AF=1
(defconstant +s2-norm-blk+   #x4FD) ; Block (01), MemAttr=0xF (Normal), S2AP=11 (RW), AF=1
(defconstant +s2-norm-rw+    #x4FF) ; Page (11), MemAttr=0xF (Normal), S2AP=11 (RW), AF=1

;; Control register constants
(defconstant +sctlr-on+      #x01005)    ; M(0) | C(2) | I(12)
(defconstant +scr-ns-rw-hce+ #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +hcr-rw-vm+     #x80000001) ; RW(31) | VM(0)
(defconstant +cpacr-fpen3+   #x00300000) ; FPEN(21:20) = 3
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; Protocol constants & tokens
(defconstant +boot-seed+     #xB2340004)
(defconstant +vm1-magic+     #x11112340)
(defconstant +vm2-magic+     #x22222340)
(defconstant +vm1-new-magic+ #x99992340)
(defconstant +done-mark+     #xD2340000)

(defconstant +hvc-remap-vm1+ #x234)
(defconstant +svc-remap-vm1+ #x234)
(defconstant +svc-imm-done+  #x7F)

(defconstant +esr-hvc-234+   #x5A000234) ; EC=0x16, IL=1, ISS=0x234
(defconstant +esr-svc-234+   #x56000234) ; EC=0x15, IL=1, ISS=0x234
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, ISS=0x07F

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+      #x000) ; 4 words
(defconstant +mb-el2-cur+      #x010) ; 4 words
(defconstant +mb-el1-cur+      #x020) ; 4 words
(defconstant +mb-el0-seen+     #x030) ; 4 words
(defconstant +mb-vmid+         #x040) ; 4 words
(defconstant +mb-el0-spsr+     #x050) ; 4 words
(defconstant +mb-done-esr+     #x060) ; 4 words
(defconstant +mb-vm1-wrote+    #x070)
(defconstant +mb-vm1-r1-val+   #x074)
(defconstant +mb-vm1-r1-done+  #x078)
(defconstant +mb-vm2-wrote+    #x07C)
(defconstant +mb-vm2-r3-val+   #x080)
(defconstant +mb-vm2-r3-done+  #x084)
(defconstant +mb-hvc234-cnt+   #x088)
(defconstant +mb-hvc234-esr+   #x08C)
(defconstant +mb-svc234-cnt+   #x090)
(defconstant +mb-sd-done+      #x094)
(defconstant +mb-vm1-r0b-val+  #x098)
(defconstant +mb-vm1-r2-val+   #x09C)
(defconstant +mb-vm1-r2-done+  #x0A0)
(defconstant +mb-vm2-r2-val+   #x0A4)
(defconstant +mb-vm2-r2-done+  #x0A8)
(defconstant +mb-vm2-r3b-val+  #x0AC)
(defconstant +mb-vm2-r3b-done+ #x0B0)
(defconstant +mb-svc-done-cnt+ #x0B4)
(defconstant +mb-done-flag+    #x0B8)
(defconstant +mb-unexp-cnt+    #x0BC)
(defconstant +mb-unexp-esr+    #x0C0)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun w64 (pa v)
  (declare (type u64 pa v))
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
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-tlbi-vmalls12e1is ()   #xD50C83DF) ; SYS #4, C8, C3, #6, XZR
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)            (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hs (off-words)       (logior #x54000002 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd)) ; AND Wd, Wn, #3
(defun a64-and-w-f (rd rn)        (logior #x12000C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xF
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-x (rd rn sh)       (logior #xD340FC00 (ash (logand sh #x3F) 16) (ash rn 5) rd))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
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

;; Build Stage-1 4 KiB split page tables (shared across all 4 cores with ASIDs 1..4)
(defun build-stage1-tables ()
  (dotimes (i 512)
    (w64 (+ +pt-l1+ (* i 8)) 0)
    (w64 (+ +pt-l2+ (* i 8)) 0)
    (w64 (+ +pt-l3-el1+ (* i 8)) 0)
    (w64 (+ +pt-l3-el0+ (* i 8)) 0))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64 (+ +pt-l2+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  ;; 0x80010000..0x8002FFFF: EL1 code, VBAR_EL1, per-core SP1, +shared+
  (loop for idx from 16 to 47
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64 (+ +pt-l3-el1+ (* idx 8)) (logior pa +pte-el1-attr+)))
  ;; L3[32] (+shared+) must be EL0/EL1 RW for dual-VM mailbox sync
  (w64 (+ +pt-l3-el1+ (* 32 8)) (logior +shared+ +pte-el0-attr+))
  ;; L3[48] -> PMC page (#x7000E000)
  (w64 (+ +pt-l3-el1+ (* 48 8)) (logior +pmc-page+ +pte-el1-attr+))
  ;; L3[96] -> Stage-2 test IPA (EL1/EL0 RW in Stage-1)
  (w64 (+ +pt-l3-el1+ (* 96 8)) (logior +ipa-data+ +pte-el0-attr+))
  ;; L1[2] -> L2[1] -> L3_el0: 0x80200000..0x8023FFFF
  (w64 (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64 (+ +pt-l3-el0+ (* idx 8)) (logior pa +pte-el0-attr+))))

;; Build one Stage-2 4 KiB page table (SL0=1, start at L1) mapping +ipa-data+ -> data-pa
(defun build-one-s2 (l1 l2 l3 data-pa)
  (dotimes (i 512)
    (w64 (+ l1 (* i 8)) 0)
    (w64 (+ l2 (* i 8)) 0)
    (w64 (+ l3 (* i 8)) 0))
  ;; L1[1]: 1 GiB Device RW block for 0x40000000..0x7FFFFFFF (GIC, PMC, etc.)
  (w64 (+ l1 (* 1 8)) (logior #x40000000 +s2-dev-blk+))
  ;; L1[2] -> L2
  (w64 (+ l1 (* 2 8)) (logior l2 +s2-table+))
  ;; L2[0] -> L3 (0x80000000..0x801FFFFF)
  (w64 (+ l2 (* 0 8)) (logior l3 +s2-table+))
  ;; L2[1]: 2 MiB Normal RW block for 0x80200000..0x803FFFFF (EL0 code & stacks)
  (w64 (+ l2 (* 1 8)) (logior #x80200000 +s2-norm-blk+))
  ;; Identity-map 0x80000000..0x8005FFFF (L3[0..95]) as Normal RW
  (loop for idx from 0 to 95
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64 (+ l3 (* idx 8)) (logior pa +s2-norm-rw+)))
  ;; L3[96] (+ipa-data+) -> VM-specific backing PA
  (w64 (+ l3 (* 96 8)) (logior data-pa +s2-norm-rw+)))

(defun build-stage2-tables ()
  (build-one-s2 +s2-vm1-l1+ +s2-vm1-l2+ +s2-vm1-l3+ +pa-vm1-a+)
  (build-one-s2 +s2-vm2-l1+ +s2-vm2-l2+ +s2-vm2-l3+ +pa-vm2+))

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
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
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

;; Stage 2a: 4-Core CCPLEX Secure EL3 SecMon (+tzram+)
(defun emit-ccplex-el3 ()
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit-imm32 9 +scr-ns-rw-hce+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = NS | RW | HCE
  ;; Core 0 releases Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))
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
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: 4-Core NS EL2 Hypervisor (+el2-entry+ & +vbar-el2+)
;; Cores 0 & 1 load VMID=1 (+s2-vm1-l1+); Cores 2 & 3 load VMID=2 (+s2-vm2-l1+).
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit-imm64 9 +vtcr-val+)
  (emit (a64-msr 3 4 2 1 2 9))                          ; VTCR_EL2
  ;; Select VMID=1 (Cores 0..1) vs VMID=2 (Cores 2..3)
  (emit (a64-cmp-w-imm 19 2))
  (let ((b-vm2 *emit-pc*))
    (emit 0)
    (emit-imm64 9 (logior (ash 1 48) +s2-vm1-l1+))
    (let ((b-set *emit-pc*))
      (emit 0)
      (let ((lbl-vm2 *emit-pc*))
        (patch32 b-vm2 (a64-b-hs (ash (- lbl-vm2 b-vm2) -2))))
      (emit-imm64 9 (logior (ash 2 48) +s2-vm2-l1+))
      (let ((lbl-set *emit-pc*))
        (patch32 b-set (a64-b (ash (- lbl-set b-set) -2))))))
  (emit (a64-msr 3 4 2 1 0 9))                          ; VTTBR_EL2
  (emit (a64-lsr-x 10 9 48))
  (emit (a64-strw 10 21 +mb-vmid+))
  (emit-imm64 9 +hcr-rw-vm+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW | VM
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL2+0x400 Lower-EL AArch64 Sync -> +0x800 (HVC #0x234 remap + TLBI VMALLS12E1IS)
  ;; Uses X26..X28 so EL1/EL0 registers stay intact.
  (patch32 (+ +vbar-el2+ #x400) (a64-b (ash #x400 -2)))
  (emit-at (+ +vbar-el2+ #x800))
  (emit-imm32 26 +shared+)
  (emit (a64-mrs 3 4 5 2 0 27))                         ; X27 = ESR_EL2
  (let ((b-bad (emit-cmp-branch-at 27 +esr-hvc-234+ 28)))
    ;; Remap VM1 Stage-2 L3[96] (+s2-vm1-l3+ + 96*8) -> +pa-vm1-b+
    (emit-imm32 28 (+ +s2-vm1-l3+ (* 96 8)))
    (emit-imm64 27 (logior +pa-vm1-b+ +s2-norm-rw+))
    (emit (a64-strx 27 28 0))
    (emit (a64-dsb-ish))
    (emit (a64-tlbi-vmalls12e1is))
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-mrs 3 4 5 2 0 27))
    (emit (a64-strw 27 26 +mb-hvc234-esr+))
    (emit (a64-ldrw 28 26 +mb-hvc234-cnt+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 26 +mb-hvc234-cnt+))
    (emit (a64-eret))
    (let ((bad *emit-pc*))
      (patch32 b-bad (a64-b-ne (ash (- bad b-bad) -2)))
      (emit-imm32 28 (+ +shared+ +mb-unexp-cnt+))
      (emit-atomic-inc 28 26 27)
      (emit-imm32 26 +shared+)
      (emit (a64-mrs 3 4 5 2 0 27))
      (emit (a64-strw 27 26 +mb-unexp-esr+))
      (emit (a64-b 0)))))

;; Stage 2c: 4-Core NS EL1h Guest OS (+el1-entry+ & +vbar-el1+)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))
  (emit-imm32 0 +cpacr-fpen3+)
  (emit (a64-msr 3 0 1 0 2 0))                          ; CPACR_EL1
  (emit-imm32 0 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 0))                         ; VBAR_EL1
  ;; Enable 4 KiB split Stage-1 MMU (ASID = core_id + 1)
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))                         ; MAIR_EL1
  (emit-imm64 0 +tcr-base+)
  (emit (a64-msr 3 0 2 0 2 0))                          ; TCR_EL1
  (emit (a64-add-w-imm 10 19 1))                        ; ASID = core_id + 1
  (emit (a64-add-x-lsl 11 31 10 48))
  (emit-imm64 12 +pt-l1+)
  (emit (a64-orr-x 11 11 12))
  (emit (a64-msr 3 0 2 0 0 11))                         ; TTBR0_EL1
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 1 0))                          ; TTBR1_EL1
  (emit (a64-isb))
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 0))                          ; SCTLR_EL1
  (emit (a64-isb))
  ;; Drop to NS EL0t
  (emit-imm32 0 0)
  (emit (a64-msr 3 0 4 0 0 0))                          ; SPSR_EL1 = EL0t
  (emit-imm32 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1+0x400 Lower-EL AArch64 Sync -> +0x800 (SVC #0x234, SVC #0x7F)
  ;; Uses X15..X18 so EL0 registers X0..X10 stay intact.
  (patch32 (+ +vbar-el1+ #x400) (a64-b (ash #x400 -2)))
  (emit-at (+ +vbar-el1+ #x800))
  (emit-imm32 16 +shared+)
  (emit (a64-add-x-lsl 15 16 19 2))
  (emit (a64-mrs 3 0 5 2 0 17))                         ; X17 = ESR_EL1
  (let ((b-234  (emit-cmp-branch-at 17 +esr-svc-234+ 18))
        (b-done (emit-cmp-branch-at 17 +esr-svc-done+ 18)))
    ;; Unexpected EL1 sync exception
    (emit-imm32 18 (+ +shared+ +mb-unexp-cnt+))
    (emit-atomic-inc 18 16 15)
    (emit-imm32 16 +shared+)
    (emit (a64-strw 17 16 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; SVC #0x234 -> forward to EL2 HVC #0x234
    (let ((lbl *emit-pc*))
      (patch32 b-234 (a64-b-eq (ash (- lbl b-234) -2)))
      (emit (a64-hvc +hvc-remap-vm1+))
      (emit (a64-ldrw 18 16 +mb-svc234-cnt+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-strw 18 16 +mb-svc234-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; SVC #0x7F -> record EL0t SPSR & ESR; Core 0 writes PMC_SCRATCH3/4
    (let ((lbl *emit-pc*))
      (patch32 b-done (a64-b-eq (ash (- lbl b-done) -2)))
      (emit (a64-mrs 3 0 4 0 0 18))                     ; SPSR_EL1
      (emit (a64-and-w-f 18 18))                        ; mode bits [3:0] (EL0t == 0)
      (emit (a64-strw 18 15 +mb-el0-spsr+))
      (emit (a64-strw 17 15 +mb-done-esr+))
      (emit-imm32 18 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 18 17 15)
      (emit (a64-cmp-w-imm 19 0))
      (let ((b-sec *emit-pc*))
        (emit 0)
        (emit-imm32 15 +pmc-va+)
        (emit-imm32 18 4)
        (emit (a64-strw 18 15 #x45C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 18 +done-mark+)
        (emit (a64-strw 18 15 #x460))                   ; PMC_SCRATCH4 = #xD2340000
        (emit-imm32 18 1)
        (emit (a64-strw 18 16 +mb-done-flag+))
        (let ((lbl-done *emit-pc*))
          (patch32 b-sec (a64-b-ne (ash (- lbl-done b-sec) -2)))))
      (emit (a64-b 0)))))

;; Stage 3: 4-Core NS EL0t Dual-VM Workload (+el0-entry+)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 1 +shared+)
  (emit (a64-add-x-lsl 2 1 19 2))
  (emit-imm32 3 1)
  (emit (a64-strw 3 2 +mb-el0-seen+))
  (emit-imm32 4 +ipa-data+)
  ;; Dispatch on core_id (X19 = 0..3)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    ;; --- Core 0 (VM1) ---
    (emit-imm32 3 +vm1-magic+)
    (emit (a64-strw 3 4 0))                             ; IPA #x80060000 = #x11112340
    (emit (a64-dsb-ish))
    (emit-imm32 3 1)
    (emit (a64-strw 3 1 +mb-vm1-wrote+))
    (emit-wait-eq 1 +mb-vm1-r1-done+ 1)
    (emit-wait-eq 1 +mb-vm2-r3-done+ 1)
    ;; Remap VM1 IPA #x80060000 -> PA #x80072000 + TLBI VMALLS12E1IS
    (emit (a64-svc +svc-remap-vm1+))
    (emit (a64-ldrw 3 4 0))                             ; expect #x99992340
    (emit (a64-strw 3 1 +mb-vm1-r0b-val+))
    (emit-imm32 3 1)
    (emit (a64-strw 3 1 +mb-sd-done+))
    (emit-wait-eq 1 +mb-vm1-r2-done+ 1)
    (emit-wait-eq 1 +mb-vm2-r2-done+ 1)
    (emit-wait-eq 1 +mb-vm2-r3b-done+ 1)
    (emit-wait-eq 1 +mb-svc-done-cnt+ 3)
    (emit (a64-svc +svc-imm-done+))
    (emit (a64-b 0))
    ;; --- Core 1 (VM1) ---
    (let ((lbl1 *emit-pc*))
      (patch32 b-not0 (a64-b-ne (ash (- lbl1 b-not0) -2))))
    (emit (a64-cmp-w-imm 19 1))
    (let ((b-not1 *emit-pc*))
      (emit 0)
      (emit-wait-eq 1 +mb-vm1-wrote+ 1)
      (emit (a64-ldrw 3 4 0))                           ; expect #x11112340 (warms TLB)
      (emit (a64-strw 3 1 +mb-vm1-r1-val+))
      (emit-imm32 3 1)
      (emit (a64-strw 3 1 +mb-vm1-r1-done+))
      (emit-wait-eq 1 +mb-sd-done+ 1)
      (emit (a64-ldrw 3 4 0))                           ; expect #x99992340 after shootdown
      (emit (a64-strw 3 1 +mb-vm1-r2-val+))
      (emit-imm32 3 1)
      (emit (a64-strw 3 1 +mb-vm1-r2-done+))
      (emit (a64-svc +svc-imm-done+))
      (emit (a64-b 0))
      ;; --- Core 2 (VM2) ---
      (let ((lbl2 *emit-pc*))
        (patch32 b-not1 (a64-b-ne (ash (- lbl2 b-not1) -2))))
      (emit (a64-cmp-w-imm 19 2))
      (let ((b-not2 *emit-pc*))
        (emit 0)
        (emit-imm32 3 +vm2-magic+)
        (emit (a64-strw 3 4 0))                         ; IPA #x80060000 = #x22222340
        (emit (a64-dsb-ish))
        (emit-imm32 3 1)
        (emit (a64-strw 3 1 +mb-vm2-wrote+))
        (emit-wait-eq 1 +mb-sd-done+ 1)
        (emit (a64-ldrw 3 4 0))                         ; still #x22222340
        (emit (a64-strw 3 1 +mb-vm2-r2-val+))
        (emit-imm32 3 1)
        (emit (a64-strw 3 1 +mb-vm2-r2-done+))
        (emit (a64-svc +svc-imm-done+))
        (emit (a64-b 0))
        ;; --- Core 3 (VM2) ---
        (let ((lbl3 *emit-pc*))
          (patch32 b-not2 (a64-b-ne (ash (- lbl3 b-not2) -2))))
        (emit-wait-eq 1 +mb-vm2-wrote+ 1)
        (emit (a64-ldrw 3 4 0))                         ; expect #x22222340
        (emit (a64-strw 3 1 +mb-vm2-r3-val+))
        (emit-imm32 3 1)
        (emit (a64-strw 3 1 +mb-vm2-r3-done+))
        (emit-wait-eq 1 +mb-sd-done+ 1)
        (emit (a64-ldrw 3 4 0))                         ; still #x22222340
        (emit (a64-strw 3 1 +mb-vm2-r3b-val+))
        (emit-imm32 3 1)
        (emit (a64-strw 3 1 +mb-vm2-r3b-done+))
        (emit (a64-svc +svc-imm-done+))
        (emit (a64-b 0))))))

(defun run-test ()
  (soc-reset)
  (build-stage1-tables)
  (build-stage2-tables)
  (w32 +pa-vm1-a+ 0)
  (w32 +pa-vm2+   0)
  (w32 +pa-vm1-b+ +vm1-new-magic+)
  (dotimes (i 64)
    (w32 (+ +shared+ (* i 4)) 0))
  ;; Sentinels so EL0t SPSR == 0 is proven written live by SVC #0x7F
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el1)
  (emit-ccplex-el0)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 12000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> EL2 (VMIDs 1,1,2,2) -> EL1h -> EL0t"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0))
               (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8))
               (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0))
               (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8))
               (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-vmid+ 0))
               (r32 (+ +shared+ +mb-vmid+ 4))
               (r32 (+ +shared+ +mb-vmid+ 8))
               (r32 (+ +shared+ +mb-vmid+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0))
               (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8))
               (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el0-seen+ 0))
               (r32 (+ +shared+ +mb-el0-seen+ 4))
               (r32 (+ +shared+ +mb-el0-seen+ 8))
               (r32 (+ +shared+ +mb-el0-seen+ 12)))
         '(12 12 12 12
           8 8 8 8
           1 1 2 2
           4 4 4 4
           1 1 1 1))
  (check "Simultaneous dual-VM Stage-2 isolation (same IPA -> disjoint PAs)"
         (list (r32 (+ +shared+ +mb-vm1-r1-val+))
               (r32 (+ +shared+ +mb-vm2-r3-val+))
               (r32 +pa-vm1-a+)
               (r32 +pa-vm2+))
         (list +vm1-magic+ +vm2-magic+ +vm1-magic+ +vm2-magic+))
  (check "HVC #0x234 remapped VM1 + TLBI VMALLS12E1IS shootdown isolated from VM2"
         (list (r32 (+ +shared+ +mb-svc234-cnt+))
               (r32 (+ +shared+ +mb-hvc234-cnt+))
               (r32 (+ +shared+ +mb-hvc234-esr+))
               (r32 (+ +shared+ +mb-vm1-r0b-val+))
               (r32 (+ +shared+ +mb-vm1-r2-val+))
               (r32 (+ +shared+ +mb-vm2-r2-val+))
               (r32 (+ +shared+ +mb-vm2-r3b-val+))
               (r32 +pa-vm1-a+)
               (r32 +pa-vm2+)
               (r32 +pa-vm1-b+))
         (list 1 1 +esr-hvc-234+
               +vm1-new-magic+ +vm1-new-magic+
               +vm2-magic+ +vm2-magic+
               +vm1-magic+ +vm2-magic+ +vm1-new-magic+))
  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-el0-spsr+ 0))
               (r32 (+ +shared+ +mb-el0-spsr+ 4))
               (r32 (+ +shared+ +mb-el0-spsr+ 8))
               (r32 (+ +shared+ +mb-el0-spsr+ 12))
               (r32 (+ +shared+ +mb-done-esr+ 0))
               (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8))
               (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               sys.nx.soc::*soc-unmapped*)
         (list 0 0 0 0
               +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+
               4 4 +done-mark+ 1 0 0 0))
  (format t "nx_coldboot_smp4_dual_vm_stage2_slice234: all passed~%"))

(run-test)
