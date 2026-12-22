;;;; coldboot_smp4_el2_virt_grand_milestone_slice235.lisp - Slice 235:
;;;;   Grand Milestone: Unified 4-Core SMP AArch64 EL2 Hypervisor & Stage-2 Virtualization
;;;;   Combines Slices 231-234 in a single live BPMP -> 4-Core CCPLEX cold-boot run:
;;;;   - Pillar 1 (Slice 234): Dual-VM 4-core isolation (VMID=1 Cores 0,1 vs VMID=2
;;;;     Cores 2,3) sharing IPA #x80060000 mapped to disjoint PAs + HVC #0x234 remap
;;;;     + cross-core TLBI VMALLS12E1IS shootdown isolated from VM2.
;;;;   - Pillar 2 (Slice 231): Stage-2 translation fault (DFSC=#x07), permission fault
;;;;     (DFSC=#x0F) with HPFAR_EL2/FAR_EL2, and CNTVOFF_EL2 = #x10000 offset.
;;;;   - Pillar 3 (Slice 232): Stage-2 XN IABT (EC=#x20, IFSC=#x0F), AT S12E1R/S12E0R
;;;;     two-stage address translation, and HCR_EL2 TWI/TWE/TVM hypervisor traps.
;;;;   - Pillar 4 (Slice 233): CNTP PPI 30 & CNTHP PPI 26 physical IRQs trapped via
;;;;     HCR_EL2.IMO to VBAR_EL2+0x480 -> vIRQ/vFIQ injection into Stage-2 EL1h.
;;;;   Verification: BPMP halted, all 4 cores visited EL3->EL2->EL1h->EL0t, all 4
;;;;   pillars verified, PMC_SCRATCH3/4 == (4 #xD2350000), zero unexpected faults,
;;;;   sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-el2-virt-grand-milestone-slice235
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-el2-virt-grand-milestone-slice235)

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
(defconstant +vbar-el2+      #x80050000) ; +0x400 Sync->+0x800, +0x480 IRQ->+0xC00
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800

;; Stage-2 test IPAs (identity-mapped through Stage-1 L3[96..99])
(defconstant +ipa-data+      #x80060000) ; L3[96]: S1 EL0/EL1 RW; VM1->pa-vm1-a/b, VM2->pa-vm2
(defconstant +ipa-unmap+     #x80061000) ; L3[97]: S1 EL0/EL1 RW; unmapped in VM1 (DFSC=#x07)
(defconstant +ipa-ro+        #x80062000) ; L3[98]: S1 EL0/EL1 RW; S2AP=01 RO in VM1 (DFSC=#x0F)
(defconstant +ipa-xn+        #x80063000) ; L3[99]: S1 EL1-only RWX; Stage-2 XN=1 in VM1 (IFSC=#x0F)

;; Backing physical pages
(defconstant +pa-vm1-a+      #x80070000) ; VM1 initial backing PA
(defconstant +pa-vm2+        #x80071000) ; VM2 backing PA
(defconstant +pa-vm1-b+      #x80072000) ; VM1 remapped backing PA after HVC #0x234
(defconstant +pa-ro+         #x80073000) ; RO page backing PA
(defconstant +pa-xn+         #x80074000) ; XN page backing PA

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
(defconstant +s2-norm-ro+    #x47F) ; Page (11), MemAttr=0xF (Normal), S2AP=01 (RO), AF=1
(defconstant +s2-norm-xn+    #x00400000000004FF) ; Page (11), XN=1 (bit 54), S2AP=11, AF=1

;; Control register constants
(defconstant +sctlr-on+             #x01005)    ; M(0) | C(2) | I(12)
(defconstant +scr-ns-rw-hce+        #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +hcr-rw-imo-vm+        #x80000011) ; RW(31) | IMO(4) | VM(0)
(defconstant +hcr-traps+            #x84006011) ; RW(31) | TVM(26) | TWE(14) | TWI(13) | IMO(4) | VM(0)
(defconstant +hcr-rw-vi-imo-vm+     #x80000091) ; RW(31) | VI(7) | IMO(4) | VM(0)
(defconstant +hcr-rw-vf-fmo-imo-vm+ #x80000059) ; RW(31) | VF(6) | IMO(4) | FMO(3) | VM(0)
(defconstant +cpacr-fpen3+          #x00300000) ; FPEN(21:20) = 3
(defconstant +rel-sec-mask+         #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; Protocol constants & tokens
(defconstant +boot-seed+     #xB2350004)
(defconstant +vm1-magic+     #x11112350)
(defconstant +vm2-magic+     #x22222350)
(defconstant +vm1-new-magic+ #x99992350)
(defconstant +ro-magic+      #x55556666)
(defconstant +cntvoff-val+   #x00010000)
(defconstant +done-mark+     #xD2350000)

;; Hypervisor / supervisor call immediates
(defconstant +hvc-at-traps+  #x232)
(defconstant +hvc-clr-vi+    #x233)
(defconstant +hvc-remap-vm1+ #x234)
(defconstant +hvc-arm-cnthp+ #x235)
(defconstant +hvc-clr-vf+    #x236)
(defconstant +svc-remap-vm1+ #x234)
(defconstant +svc-imm-done+  #x7F)

;; Expected ESR_EL2 / ESR_EL1 / HPFAR_EL2 / PAR_EL1 values
(defconstant +esr-s2-trans+  #x92000047) ; EC=0x24, IL=1, WnR=1, DFSC=0x07
(defconstant +esr-s2-perm+   #x9200004F) ; EC=0x24, IL=1, WnR=1, DFSC=0x0F
(defconstant +esr-s2-xn+     #x8200000F) ; EC=0x20, IL=1, IFSC=0x0F
(defconstant +esr-hvc-232+   #x5A000232) ; EC=0x16, IL=1, ISS=0x232
(defconstant +esr-hvc-233+   #x5A000233) ; EC=0x16, IL=1, ISS=0x233
(defconstant +esr-hvc-234+   #x5A000234) ; EC=0x16, IL=1, ISS=0x234
(defconstant +esr-hvc-235+   #x5A000235) ; EC=0x16, IL=1, ISS=0x235
(defconstant +esr-hvc-236+   #x5A000236) ; EC=0x16, IL=1, ISS=0x236
(defconstant +esr-twi+       #x07E00000) ; EC=0x01, IL=1, CV=1, COND=0xE, TI=0
(defconstant +esr-twe+       #x07E00001) ; EC=0x01, IL=1, CV=1, COND=0xE, TI=1
(defconstant +esr-tvm+       #x62300560) ; EC=0x18, IL=1, MSR SCTLR_EL1, X11
(defconstant +esr-svc-234+   #x56000234) ; EC=0x15, IL=1, ISS=0x234
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, ISS=0x07F
(defconstant +hpfar-unmap+   #x00800610)
(defconstant +hpfar-ro+      #x00800620)
(defconstant +hpfar-xn+      #x00800630)
(defconstant +par-vm1-data+  #xFF00000080070B80) ; PA=+pa-vm1-a+, Attr=#xFF, SH=3, NS=1, F=0
(defconstant +par-vm1-unmap+ #x0000000000000A0F) ; F=1, FST=#x07 (L3 trans), S=1
(defconstant +par-vm1-el0f+  #x000000000000081F) ; F=1, FST=#x0F (L3 S1 perm), S=0

;; Shared mailbox offsets (+shared+)
;; Common / 4-core boot & Pillar 1 (Slice 234)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el0-seen+       #x030) ; 4 words
(defconstant +mb-vmid+           #x040) ; 4 words
(defconstant +mb-el0-spsr+       #x050) ; 4 words
(defconstant +mb-done-esr+       #x060) ; 4 words
(defconstant +mb-vm1-wrote+      #x070)
(defconstant +mb-vm1-r1-val+     #x074)
(defconstant +mb-vm1-r1-done+    #x078)
(defconstant +mb-vm2-wrote+      #x07C)
(defconstant +mb-vm2-r3-val+     #x080)
(defconstant +mb-vm2-r3-done+    #x084)
(defconstant +mb-hvc234-cnt+     #x088)
(defconstant +mb-hvc234-esr+     #x08C)
(defconstant +mb-svc234-cnt+     #x090)
(defconstant +mb-sd-done+        #x094)
(defconstant +mb-vm1-r0b-val+    #x098)
(defconstant +mb-vm1-r2-val+     #x09C)
(defconstant +mb-vm1-r2-done+    #x0A0)
(defconstant +mb-vm2-r2-val+     #x0A4)
(defconstant +mb-vm2-r2-done+    #x0A8)
(defconstant +mb-vm2-r3b-val+    #x0AC)
(defconstant +mb-vm2-r3b-done+   #x0B0)
(defconstant +mb-svc-done-cnt+   #x0B4)
(defconstant +mb-done-flag+      #x0B8)
(defconstant +mb-unexp-cnt+      #x0BC)
(defconstant +mb-unexp-esr+      #x0C0)
;; Pillar 2 (Slice 231): Stage-2 faults & CNTVOFF_EL2
(defconstant +mb-ro-read+        #x0C4)
(defconstant +mb-cntv-delta+     #x0C8)
(defconstant +mb-s2-trans-cnt+   #x0CC)
(defconstant +mb-s2-trans-esr+   #x0D0)
(defconstant +mb-s2-trans-hpfar+ #x0D4)
(defconstant +mb-s2-trans-far+   #x0D8)
(defconstant +mb-s2-perm-cnt+    #x0DC)
(defconstant +mb-s2-perm-esr+    #x0E0)
(defconstant +mb-s2-perm-hpfar+  #x0E4)
(defconstant +mb-s2-perm-far+    #x0E8)
;; Pillar 3 (Slice 232): Stage-2 XN, AT S12E1R/S12E0R, HCR_EL2 traps
(defconstant +mb-s2-xn-cnt+      #x0EC)
(defconstant +mb-s2-xn-esr+      #x0F0)
(defconstant +mb-s2-xn-hpfar+    #x0F4)
(defconstant +mb-s2-xn-far+      #x0F8)
(defconstant +mb-hvc232-cnt+     #x0FC)
(defconstant +mb-hvc232-esr+     #x100)
(defconstant +mb-twi-cnt+        #x104)
(defconstant +mb-twi-esr+        #x108)
(defconstant +mb-twe-cnt+        #x10C)
(defconstant +mb-twe-esr+        #x110)
(defconstant +mb-tvm-cnt+        #x114)
(defconstant +mb-tvm-esr+        #x118)
;; Pillar 4 (Slice 233): CNTP/CNTHP -> EL2 + vIRQ/vFIQ
(defconstant +mb-el2-pirq-cnt+   #x11C)
(defconstant +mb-cntp-cnt+       #x120)
(defconstant +mb-cntp-iar+       #x124)
(defconstant +mb-cnthp-cnt+      #x128)
(defconstant +mb-cnthp-iar+      #x12C)
(defconstant +mb-virq-cnt+       #x130)
(defconstant +mb-vfiq-cnt+       #x134)
(defconstant +mb-hvc233-cnt+     #x138)
(defconstant +mb-hvc235-cnt+     #x13C)
(defconstant +mb-hvc236-cnt+     #x140)
;; 8-byte aligned PAR_EL1 snapshots
(defconstant +mb-par-vm1-data+   #x150)
(defconstant +mb-par-vm1-unmap+  #x158)
(defconstant +mb-par-vm1-el0f+   #x160)
(defconstant +mb-par-vm1-e0r+    #x168)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun r64 (pa)
  (declare (type u64 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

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
(defun a64-dsb-sy ()              #xD5033F9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfe ()                 #xD503205F)
(defun a64-wfi ()                 #xD503207F)
(defun a64-ret ()                 #xD65F03C0)
(defun a64-blr (rn)               (logior #xD63F0000 (ash rn 5)))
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
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-w (rd rn rm)       (logior #x4B000000 (ash rm 16) (ash rn 5) rd))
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
(defun a64-msr-daifset (imm4)     (logior #xD50340DF (ash (logand imm4 #xF) 8)))
(defun a64-msr-daifclr (imm4)     (logior #xD50340FF (ash (logand imm4 #xF) 8)))
(defun a64-sys (op1 crn crm op2 rt)
  (logior #xD5080000 (ash (logand op1 7) 16) (ash (logand crn 15) 12)
          (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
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
  ;; L3[32] (+shared+) EL0/EL1 RW for dual-VM mailbox sync
  (w64 (+ +pt-l3-el1+ (* 32 8)) (logior +shared+ +pte-el0-attr+))
  ;; L3[48] -> PMC page (#x7000E000)
  (w64 (+ +pt-l3-el1+ (* 48 8)) (logior +pmc-page+ +pte-el1-attr+))
  ;; L3[96] (+ipa-data+), L3[97] (+ipa-unmap+), L3[98] (+ipa-ro+): EL0/EL1 RW
  (w64 (+ +pt-l3-el1+ (* 96 8)) (logior +ipa-data+ +pte-el0-attr+))
  (w64 (+ +pt-l3-el1+ (* 97 8)) (logior +ipa-unmap+ +pte-el0-attr+))
  (w64 (+ +pt-l3-el1+ (* 98 8)) (logior +ipa-ro+ +pte-el0-attr+))
  ;; L3[99] (+ipa-xn+): EL1-only RWX (so AT S12E0R triggers S1 EL0 perm fault)
  (w64 (+ +pt-l3-el1+ (* 99 8)) (logior +ipa-xn+ +pte-el1-attr+))
  ;; L1[2] -> L2[1] -> L3_el0: 0x80200000..0x8023FFFF
  (w64 (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64 (+ +pt-l3-el0+ (* idx 8)) (logior pa +pte-el0-attr+))))

;; Build one Stage-2 4 KiB page table (SL0=1, start at L1)
(defun build-one-s2 (l1 l2 l3 data-pa vm1-extras-p)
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
  (w64 (+ l3 (* 96 8)) (logior data-pa +s2-norm-rw+))
  (when vm1-extras-p
    ;; L3[97] (+ipa-unmap+) stays 0 -> Stage-2 translation fault (DFSC=#x07)
    ;; L3[98] (+ipa-ro+) -> +pa-ro+ with S2AP=01 RO (DFSC=#x0F on write)
    (w64 (+ l3 (* 98 8)) (logior +pa-ro+ +s2-norm-ro+))
    ;; L3[99] (+ipa-xn+) -> +pa-xn+ with XN=1 (EC=#x20, IFSC=#x0F on exec)
    (w64 (+ l3 (* 99 8)) (logior +pa-xn+ +s2-norm-xn+))))

(defun build-stage2-tables ()
  (build-one-s2 +s2-vm1-l1+ +s2-vm1-l2+ +s2-vm1-l3+ +pa-vm1-a+ t)
  (build-one-s2 +s2-vm2-l1+ +s2-vm2-l2+ +s2-vm2-l3+ +pa-vm2+ nil))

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
  ;; Core 0 configures GICv2 (PPI 26/27/30) and releases Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 #xFFFFFFFF)
    (emit (a64-strw 9 8 #x080))                         ; GICD_IGROUPR0 = all Group 1 NS
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR
    (emit-imm32 9 (logior (ash 1 26) (ash 1 27) (ash 1 30))) ; PPI 26/27/30
    (emit (a64-strw 9 8 #x100))                         ; GICD_ISENABLER0
    (emit-imm32 8 +gicc+)
    (emit-imm32 9 #xFF)
    (emit (a64-strw 9 8 #x004))                         ; GICC_PMR
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICC_CTLR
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
;; Uses X26..X29 in exception handlers so EL1/EL0 registers stay intact.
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
  (emit-imm64 9 +cntvoff-val+)
  (emit (a64-msr 3 4 14 0 3 9))                         ; CNTVOFF_EL2 = #x10000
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
  (emit-imm64 9 +hcr-rw-imo-vm+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW | IMO | VM
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL2 vector stubs:
  ;;   +0x400 Lower-EL AArch64 Sync -> +0x800
  ;;   +0x480 Lower-EL AArch64 IRQ  -> +0xC00
  (patch32 (+ +vbar-el2+ #x400) (a64-b (ash #x400 -2)))
  (patch32 (+ +vbar-el2+ #x480) (a64-b (ash #x780 -2)))

  ;; +0x800: EL2 Sync handler (Pillars 1, 2, 3, 4)
  (emit-at (+ +vbar-el2+ #x800))
  (emit-imm32 26 +shared+)
  (emit (a64-mrs 3 4 5 2 0 27))                         ; X27 = ESR_EL2
  (let ((b-trans (emit-cmp-branch-at 27 +esr-s2-trans+ 28))
        (b-perm  (emit-cmp-branch-at 27 +esr-s2-perm+  28))
        (b-xn    (emit-cmp-branch-at 27 +esr-s2-xn+    28))
        (b-232   (emit-cmp-branch-at 27 +esr-hvc-232+  28))
        (b-twi   (emit-cmp-branch-at 27 +esr-twi+      28))
        (b-twe   (emit-cmp-branch-at 27 +esr-twe+      28))
        (b-tvm   (emit-cmp-branch-at 27 +esr-tvm+      28))
        (b-233   (emit-cmp-branch-at 27 +esr-hvc-233+  28))
        (b-234   (emit-cmp-branch-at 27 +esr-hvc-234+  28))
        (b-235   (emit-cmp-branch-at 27 +esr-hvc-235+  28))
        (b-236   (emit-cmp-branch-at 27 +esr-hvc-236+  28)))
    ;; Unexpected EL2 sync exception
    (emit-imm32 28 (+ +shared+ +mb-unexp-cnt+))
    (emit-atomic-inc 28 26 29)
    (emit-imm32 26 +shared+)
    (emit (a64-strw 27 26 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; Pillar 2: Stage-2 Translation Fault (DFSC=#x07)
    (let ((lbl *emit-pc*))
      (patch32 b-trans (a64-b-eq (ash (- lbl b-trans) -2)))
      (emit (a64-mrs 3 4 6 0 4 29))
      (emit (a64-strw 27 26 +mb-s2-trans-esr+))
      (emit (a64-strw 29 26 +mb-s2-trans-hpfar+))
      (emit (a64-mrs 3 4 6 0 0 29))
      (emit (a64-strw 29 26 +mb-s2-trans-far+))
      (emit (a64-ldrw 28 26 +mb-s2-trans-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-s2-trans-cnt+))
      (emit (a64-mrs 3 4 4 0 1 29))
      (emit (a64-add-x-imm 29 29 4))
      (emit (a64-msr 3 4 4 0 1 29))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Pillar 2: Stage-2 Permission Fault (DFSC=#x0F)
    (let ((lbl *emit-pc*))
      (patch32 b-perm (a64-b-eq (ash (- lbl b-perm) -2)))
      (emit (a64-mrs 3 4 6 0 4 29))
      (emit (a64-strw 27 26 +mb-s2-perm-esr+))
      (emit (a64-strw 29 26 +mb-s2-perm-hpfar+))
      (emit (a64-mrs 3 4 6 0 0 29))
      (emit (a64-strw 29 26 +mb-s2-perm-far+))
      (emit (a64-ldrw 28 26 +mb-s2-perm-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-s2-perm-cnt+))
      (emit (a64-mrs 3 4 4 0 1 29))
      (emit (a64-add-x-imm 29 29 4))
      (emit (a64-msr 3 4 4 0 1 29))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Pillar 3: Stage-2 XN Instruction Abort (EC=#x20, IFSC=#x0F)
    (let ((lbl *emit-pc*))
      (patch32 b-xn (a64-b-eq (ash (- lbl b-xn) -2)))
      (emit (a64-mrs 3 4 6 0 4 29))
      (emit (a64-strw 27 26 +mb-s2-xn-esr+))
      (emit (a64-strw 29 26 +mb-s2-xn-hpfar+))
      (emit (a64-mrs 3 4 6 0 0 29))
      (emit (a64-strw 29 26 +mb-s2-xn-far+))
      (emit (a64-ldrw 28 26 +mb-s2-xn-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-s2-xn-cnt+))
      (emit (a64-msr 3 4 4 0 1 30))                     ; return to caller via X30
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Pillar 3: HVC #0x232 -> AT S12E1R/S12E0R (VMID=1) + enable HCR traps
    (let ((lbl *emit-pc*))
      (patch32 b-232 (a64-b-eq (ash (- lbl b-232) -2)))
      (emit-imm32 29 +ipa-data+)
      (emit (a64-sys 4 7 8 4 29))                       ; AT S12E1R +ipa-data+
      (emit (a64-mrs 3 0 7 4 0 28))
      (emit (a64-strx 28 26 +mb-par-vm1-data+))
      (emit-imm32 29 +ipa-unmap+)
      (emit (a64-sys 4 7 8 4 29))                       ; AT S12E1R +ipa-unmap+
      (emit (a64-mrs 3 0 7 4 0 28))
      (emit (a64-strx 28 26 +mb-par-vm1-unmap+))
      (emit-imm32 29 +ipa-xn+)
      (emit (a64-sys 4 7 8 6 29))                       ; AT S12E0R +ipa-xn+
      (emit (a64-mrs 3 0 7 4 0 28))
      (emit (a64-strx 28 26 +mb-par-vm1-el0f+))
      (emit-imm32 29 +ipa-data+)
      (emit (a64-sys 4 7 8 6 29))                       ; AT S12E0R +ipa-data+
      (emit (a64-mrs 3 0 7 4 0 28))
      (emit (a64-strx 28 26 +mb-par-vm1-e0r+))
      (emit-imm64 28 +hcr-traps+)
      (emit (a64-msr 3 4 1 1 0 28))                     ; enable TVM | TWE | TWI
      (emit (a64-strw 27 26 +mb-hvc232-esr+))
      (emit (a64-ldrw 28 26 +mb-hvc232-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-hvc232-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Pillar 3: HCR_EL2.TWI trap (WFI)
    (let ((lbl *emit-pc*))
      (patch32 b-twi (a64-b-eq (ash (- lbl b-twi) -2)))
      (emit (a64-strw 27 26 +mb-twi-esr+))
      (emit (a64-ldrw 28 26 +mb-twi-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-twi-cnt+))
      (emit (a64-mrs 3 4 4 0 1 29))
      (emit (a64-add-x-imm 29 29 4))
      (emit (a64-msr 3 4 4 0 1 29))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Pillar 3: HCR_EL2.TWE trap (WFE)
    (let ((lbl *emit-pc*))
      (patch32 b-twe (a64-b-eq (ash (- lbl b-twe) -2)))
      (emit (a64-strw 27 26 +mb-twe-esr+))
      (emit (a64-ldrw 28 26 +mb-twe-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-twe-cnt+))
      (emit (a64-mrs 3 4 4 0 1 29))
      (emit (a64-add-x-imm 29 29 4))
      (emit (a64-msr 3 4 4 0 1 29))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Pillar 3: HCR_EL2.TVM trap (MSR SCTLR_EL1, X11) -> restore HCR_EL2 = RW|IMO|VM
    (let ((lbl *emit-pc*))
      (patch32 b-tvm (a64-b-eq (ash (- lbl b-tvm) -2)))
      (emit (a64-strw 27 26 +mb-tvm-esr+))
      (emit (a64-ldrw 28 26 +mb-tvm-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-tvm-cnt+))
      (emit-imm64 28 +hcr-rw-imo-vm+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-mrs 3 4 4 0 1 29))
      (emit (a64-add-x-imm 29 29 4))
      (emit (a64-msr 3 4 4 0 1 29))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Pillar 4: HVC #0x233 -> clear HCR_EL2.VI=0
    (let ((lbl *emit-pc*))
      (patch32 b-233 (a64-b-eq (ash (- lbl b-233) -2)))
      (emit-imm64 28 +hcr-rw-imo-vm+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldrw 28 26 +mb-hvc233-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-hvc233-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Pillar 1: HVC #0x234 -> remap VM1 L3[96] -> +pa-vm1-b+ + TLBI VMALLS12E1IS
    (let ((lbl *emit-pc*))
      (patch32 b-234 (a64-b-eq (ash (- lbl b-234) -2)))
      (emit-imm32 28 (+ +s2-vm1-l3+ (* 96 8)))
      (emit-imm64 29 (logior +pa-vm1-b+ +s2-norm-rw+))
      (emit (a64-strx 29 28 0))
      (emit (a64-dsb-ish))
      (emit (a64-tlbi-vmalls12e1is))
      (emit (a64-dsb-ish))
      (emit (a64-isb))
      (emit (a64-strw 27 26 +mb-hvc234-esr+))
      (emit (a64-ldrw 28 26 +mb-hvc234-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-hvc234-cnt+))
      (emit (a64-eret)))
    ;; Pillar 4: HVC #0x235 -> arm CNTHP (PPI 26)
    (let ((lbl *emit-pc*))
      (patch32 b-235 (a64-b-eq (ash (- lbl b-235) -2)))
      (emit-imm32 28 20)
      (emit (a64-msr 3 4 14 2 0 28))                    ; CNTHP_TVAL_EL2 = 20
      (emit-imm32 28 1)
      (emit (a64-msr 3 4 14 2 1 28))                    ; CNTHP_CTL_EL2 = 1
      (emit (a64-ldrw 28 26 +mb-hvc235-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-hvc235-cnt+))
      (emit (a64-dsb-sy))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Pillar 4: HVC #0x236 -> clear HCR_EL2.VF=0, FMO=0
    (let ((lbl *emit-pc*))
      (patch32 b-236 (a64-b-eq (ash (- lbl b-236) -2)))
      (emit-imm64 28 +hcr-rw-imo-vm+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldrw 28 26 +mb-hvc236-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-strw 28 26 +mb-hvc236-cnt+))
      (emit (a64-isb))
      (emit (a64-eret))))
  (when (>= *emit-pc* (+ +vbar-el2+ #xC00))
    (error "VBAR_EL2 sync handler overflowed into +0xC00: ~X" *emit-pc*))

  ;; +0xC00: EL2 Physical IRQ handler (HCR_EL2.IMO=1 under live Stage-2 MMU)
  (emit-at (+ +vbar-el2+ #xC00))
  (emit-imm32 26 +shared+)
  (emit-imm32 27 +gicc+)
  (emit (a64-ldrw 28 27 #x00C))                         ; W28 = GICC_IAR
  (emit (a64-cmp-w-imm 28 30))
  (let ((b-not-30 *emit-pc*))
    (emit 0)
    ;; PPI 30 (CNTP): disable timer, ack EOIR, inject vIRQ (HCR_EL2.VI=1)
    (emit (a64-msr 3 3 14 2 1 31))                      ; CNTP_CTL_EL0 = 0
    (emit (a64-strw 28 27 #x010))                       ; GICC_EOIR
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
        (emit (a64-strw 28 27 #x010))                   ; GICC_EOIR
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
        (let ((bad *emit-pc*))
          (patch32 b-bad (a64-b-ne (ash (- bad b-bad) -2)))
          (emit-imm32 29 (+ +shared+ +mb-unexp-cnt+))
          (emit-atomic-inc 29 26 27)
          (emit-imm32 26 +shared+)
          (emit (a64-strw 28 26 +mb-unexp-esr+))
          (emit (a64-b 0)))))))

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

  ;; Core 0 runs Pillars 2, 3, and 4 in EL1h before dropping to EL0t
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-to-el0 *emit-pc*))
    (emit 0)
    ;; --- Pillar 2 (Slice 231): Stage-2 faults & CNTVOFF_EL2 ---
    (emit-imm32 12 +ipa-ro+)
    (emit (a64-ldrw 13 12 0))                           ; expect +ro-magic+
    (emit (a64-strw 13 20 +mb-ro-read+))
    (emit-imm32 14 +ipa-unmap+)
    (emit-imm32 15 #xBAD00007)
    (emit (a64-strw 15 14 0))                           ; S2 trans fault (DFSC=#x07)
    (emit-imm32 15 #xBAD0000F)
    (emit (a64-strw 15 12 0))                           ; S2 perm fault (DFSC=#x0F)
    (emit (a64-mrs 3 3 14 0 1 11))                      ; CNTPCT_EL0
    (emit (a64-mrs 3 3 14 0 2 12))                      ; CNTVCT_EL0
    (emit (a64-sub-w 13 11 12))
    (emit (a64-strw 13 20 +mb-cntv-delta+))
    ;; --- Pillar 3 (Slice 232): Stage-2 XN IABT, AT S12E1R/S12E0R, HCR traps ---
    (emit-imm32 10 +ipa-xn+)
    (emit (a64-blr 10))                                 ; S2 XN IABT (EC=#x20, IFSC=#x0F)
    (emit (a64-hvc +hvc-at-traps+))                     ; AT S12E1R/S12E0R + enable traps
    (emit (a64-wfi))                                    ; TWI trap
    (emit (a64-wfe))                                    ; consumes event register
    (emit (a64-wfe))                                    ; TWE trap
    (emit-imm32 11 +sctlr-on+)
    (emit (a64-msr 3 0 1 0 0 11))                       ; TVM trap (Rt=11 matches #x62300560)
    ;; --- Pillar 4 (Slice 233): CNTP/CNTHP -> EL2 -> vIRQ/vFIQ ---
    (emit-imm32 1 20)
    (emit (a64-msr 3 3 14 2 0 1))                       ; CNTP_TVAL_EL0 = 20
    (emit-imm32 1 1)
    (emit (a64-msr 3 3 14 2 1 1))                       ; CNTP_CTL_EL0 = 1
    (emit (a64-dsb-sy))
    (emit (a64-msr-daifclr 2))                          ; PSTATE.I = 0
    (let ((spin1 *emit-pc*))
      (emit (a64-ldrw 2 20 +mb-virq-cnt+))
      (emit (a64-cmp-w-imm 2 1))
      (emit (a64-b-ne (ash (- spin1 *emit-pc*) -2))))
    (emit (a64-msr-daifset 2))                          ; mask I
    (emit (a64-msr-daifclr 1))                          ; PSTATE.F = 0
    (emit (a64-hvc +hvc-arm-cnthp+))                    ; arm CNTHP PPI 26
    (let ((spin2 *emit-pc*))
      (emit (a64-ldrw 2 20 +mb-vfiq-cnt+))
      (emit (a64-cmp-w-imm 2 1))
      (emit (a64-b-ne (ash (- spin2 *emit-pc*) -2))))
    (emit (a64-msr-daifset 3))                          ; mask I & F
    (let ((lbl *emit-pc*))
      (patch32 b-to-el0 (a64-b-ne (ash (- lbl b-to-el0) -2)))))

  ;; Drop to NS EL0t (all 4 cores)
  (emit-imm32 0 0)
  (emit (a64-msr 3 0 4 0 0 0))                          ; SPSR_EL1 = EL0t
  (emit-imm32 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vector stubs:
  ;;   +0x280 EL1h IRQ      -> +0x800 (vIRQ)
  ;;   +0x300 EL1h FIQ      -> +0x8C0 (vFIQ)
  ;;   +0x400 Lower-EL Sync -> +0x940 (SVC #0x234, SVC #0x7F)
  (patch32 (+ +vbar-el1+ #x280) (a64-b (ash #x580 -2)))
  (patch32 (+ +vbar-el1+ #x300) (a64-b (ash #x5C0 -2)))
  (patch32 (+ +vbar-el1+ #x400) (a64-b (ash #x540 -2)))

  ;; +0x800: EL1h vIRQ handler (uses X24, X25)
  (emit-at (+ +vbar-el1+ #x800))
  (emit-imm32 24 +shared+)
  (emit (a64-ldrw 25 24 +mb-virq-cnt+))
  (emit (a64-add-w-imm 25 25 1))
  (emit (a64-strw 25 24 +mb-virq-cnt+))
  (emit (a64-hvc +hvc-clr-vi+))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; +0x8C0: EL1h vFIQ handler (uses X24, X25)
  (emit-at (+ +vbar-el1+ #x8C0))
  (emit-imm32 24 +shared+)
  (emit (a64-ldrw 25 24 +mb-vfiq-cnt+))
  (emit (a64-add-w-imm 25 25 1))
  (emit (a64-strw 25 24 +mb-vfiq-cnt+))
  (emit (a64-hvc +hvc-clr-vf+))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; +0x940: Lower-EL AArch64 Sync handler (SVC #0x234, SVC #0x7F)
  (emit-at (+ +vbar-el1+ #x940))
  (emit-imm32 16 +shared+)
  (emit (a64-add-x-lsl 15 16 19 2))
  (emit (a64-mrs 3 0 5 2 0 17))                         ; X17 = ESR_EL1
  (let ((b-234  (emit-cmp-branch-at 17 +esr-svc-234+ 18))
        (b-done (emit-cmp-branch-at 17 +esr-svc-done+ 18)))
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
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-and-w-f 18 18))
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
        (emit (a64-strw 18 15 #x460))                   ; PMC_SCRATCH4 = #xD2350000
        (emit-imm32 18 1)
        (emit (a64-strw 18 16 +mb-done-flag+))
        (let ((lbl-done *emit-pc*))
          (patch32 b-sec (a64-b-ne (ash (- lbl-done b-sec) -2)))))
      (emit (a64-b 0)))))

;; Stage 3: Pillar 1 (Slice 234) - 4-Core NS EL0t Dual-VM Workload (+el0-entry+)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 1 +shared+)
  (emit (a64-add-x-lsl 2 1 19 2))
  (emit-imm32 3 1)
  (emit (a64-strw 3 2 +mb-el0-seen+))
  (emit-imm32 4 +ipa-data+)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    ;; --- Core 0 (VM1) ---
    (emit-imm32 3 +vm1-magic+)
    (emit (a64-strw 3 4 0))
    (emit (a64-dsb-ish))
    (emit-imm32 3 1)
    (emit (a64-strw 3 1 +mb-vm1-wrote+))
    (emit-wait-eq 1 +mb-vm1-r1-done+ 1)
    (emit-wait-eq 1 +mb-vm2-r3-done+ 1)
    (emit (a64-svc +svc-remap-vm1+))                    ; remap VM1 + TLBI VMALLS12E1IS
    (emit (a64-ldrw 3 4 0))                             ; expect +vm1-new-magic+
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
      (emit (a64-ldrw 3 4 0))                           ; expect +vm1-magic+ (warms TLB)
      (emit (a64-strw 3 1 +mb-vm1-r1-val+))
      (emit-imm32 3 1)
      (emit (a64-strw 3 1 +mb-vm1-r1-done+))
      (emit-wait-eq 1 +mb-sd-done+ 1)
      (emit (a64-ldrw 3 4 0))                           ; expect +vm1-new-magic+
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
        (emit (a64-strw 3 4 0))
        (emit (a64-dsb-ish))
        (emit-imm32 3 1)
        (emit (a64-strw 3 1 +mb-vm2-wrote+))
        (emit-wait-eq 1 +mb-sd-done+ 1)
        (emit (a64-ldrw 3 4 0))                         ; still +vm2-magic+
        (emit (a64-strw 3 1 +mb-vm2-r2-val+))
        (emit-imm32 3 1)
        (emit (a64-strw 3 1 +mb-vm2-r2-done+))
        (emit (a64-svc +svc-imm-done+))
        (emit (a64-b 0))
        ;; --- Core 3 (VM2) ---
        (let ((lbl3 *emit-pc*))
          (patch32 b-not2 (a64-b-ne (ash (- lbl3 b-not2) -2))))
        (emit-wait-eq 1 +mb-vm2-wrote+ 1)
        (emit (a64-ldrw 3 4 0))                         ; expect +vm2-magic+
        (emit (a64-strw 3 1 +mb-vm2-r3-val+))
        (emit-imm32 3 1)
        (emit (a64-strw 3 1 +mb-vm2-r3-done+))
        (emit-wait-eq 1 +mb-sd-done+ 1)
        (emit (a64-ldrw 3 4 0))                         ; still +vm2-magic+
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
  (w32 +pa-ro+    +ro-magic+)
  (w32 +pa-xn+    (a64-ret))
  (dotimes (i 96)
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
  (bpmp-run-frame 20000)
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
  (check "Pillar 1: Dual-VM 4-core isolation + HVC #0x234 remap & TLBI VMALLS12E1IS"
         (list (r32 (+ +shared+ +mb-vm1-r1-val+))
               (r32 (+ +shared+ +mb-vm2-r3-val+))
               (r32 (+ +shared+ +mb-svc234-cnt+))
               (r32 (+ +shared+ +mb-hvc234-cnt+))
               (r32 (+ +shared+ +mb-hvc234-esr+))
               (r32 (+ +shared+ +mb-vm1-r0b-val+))
               (r32 (+ +shared+ +mb-vm1-r2-val+))
               (r32 (+ +shared+ +mb-vm2-r2-val+))
               (r32 (+ +shared+ +mb-vm2-r3b-val+))
               (r32 +pa-vm1-a+)
               (r32 +pa-vm2+)
               (r32 +pa-vm1-b+))
         (list +vm1-magic+ +vm2-magic+
               1 1 +esr-hvc-234+
               +vm1-new-magic+ +vm1-new-magic+
               +vm2-magic+ +vm2-magic+
               +vm1-magic+ +vm2-magic+ +vm1-new-magic+))
  (check "Pillar 2: Stage-2 DFSC=#x07/#x0F faults + HPFAR_EL2 & CNTVOFF_EL2=#x10000"
         (list (r32 (+ +shared+ +mb-ro-read+))
               (r32 (+ +shared+ +mb-s2-trans-cnt+))
               (r32 (+ +shared+ +mb-s2-trans-esr+))
               (r32 (+ +shared+ +mb-s2-trans-hpfar+))
               (r32 (+ +shared+ +mb-s2-trans-far+))
               (r32 (+ +shared+ +mb-s2-perm-cnt+))
               (r32 (+ +shared+ +mb-s2-perm-esr+))
               (r32 (+ +shared+ +mb-s2-perm-hpfar+))
               (r32 (+ +shared+ +mb-s2-perm-far+))
               (r32 +pa-ro+)
               (r32 (+ +shared+ +mb-cntv-delta+)))
         (list +ro-magic+
               1 +esr-s2-trans+ +hpfar-unmap+ +ipa-unmap+
               1 +esr-s2-perm+  +hpfar-ro+    +ipa-ro+
               +ro-magic+
               +cntvoff-val+))
  (check "Pillar 3: Stage-2 XN IABT, AT S12E1R/S12E0R & HCR_EL2 TWI/TWE/TVM traps"
         (list (r32 (+ +shared+ +mb-s2-xn-cnt+))
               (r32 (+ +shared+ +mb-s2-xn-esr+))
               (r32 (+ +shared+ +mb-s2-xn-hpfar+))
               (r32 (+ +shared+ +mb-s2-xn-far+))
               (r32 (+ +shared+ +mb-hvc232-cnt+))
               (r32 (+ +shared+ +mb-hvc232-esr+))
               (r64 (+ +shared+ +mb-par-vm1-data+))
               (r64 (+ +shared+ +mb-par-vm1-unmap+))
               (r64 (+ +shared+ +mb-par-vm1-el0f+))
               (r64 (+ +shared+ +mb-par-vm1-e0r+))
               (r32 (+ +shared+ +mb-twi-cnt+))
               (r32 (+ +shared+ +mb-twi-esr+))
               (r32 (+ +shared+ +mb-twe-cnt+))
               (r32 (+ +shared+ +mb-twe-esr+))
               (r32 (+ +shared+ +mb-tvm-cnt+))
               (r32 (+ +shared+ +mb-tvm-esr+)))
         (list 1 +esr-s2-xn+ +hpfar-xn+ +ipa-xn+
               1 +esr-hvc-232+
               +par-vm1-data+ +par-vm1-unmap+ +par-vm1-el0f+ +par-vm1-data+
               1 +esr-twi+
               1 +esr-twe+
               1 +esr-tvm+))
  (check "Pillar 4: CNTP PPI 30 & CNTHP PPI 26 -> EL2 -> vIRQ/vFIQ injection"
         (list (r32 (+ +shared+ +mb-el2-pirq-cnt+))
               (r32 (+ +shared+ +mb-cntp-cnt+))
               (r32 (+ +shared+ +mb-cntp-iar+))
               (r32 (+ +shared+ +mb-cnthp-cnt+))
               (r32 (+ +shared+ +mb-cnthp-iar+))
               (r32 (+ +shared+ +mb-virq-cnt+))
               (r32 (+ +shared+ +mb-vfiq-cnt+))
               (r32 (+ +shared+ +mb-hvc233-cnt+))
               (r32 (+ +shared+ +mb-hvc235-cnt+))
               (r32 (+ +shared+ +mb-hvc236-cnt+)))
         '(2 1 30 1 26 1 1 1 1 1))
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
  (format t "nx_coldboot_smp4_el2_virt_grand_milestone_slice235: all passed~%"))

(run-test)
