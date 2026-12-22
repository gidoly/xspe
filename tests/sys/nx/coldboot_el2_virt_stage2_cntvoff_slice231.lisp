;;;; coldboot_el2_virt_stage2_cntvoff_slice231.lisp - Slice 231:
;;;;   AArch64 EL2 Stage-2 Virtualization & CNTVOFF_EL2 Offset
;;;;   BPMP ARM7TDMI -> CCPLEX Secure EL3 SecMon -> NS EL2 Hypervisor
;;;;   -> NS EL1h Guest OS -> NS EL0t User Process
;;;;
;;;;   - Context 1 (BPMP ARM7TDMI at +iram-code+ = #x40010000):
;;;;     1) Writes boot seed #xB2310001 to PMC_SCRATCH0 (#x7000E450).
;;;;     2) Brings up CCPLEX Core 0 via FLOW_CTLR, PMC, SB, and CAR, then halts COP.
;;;;   - Context 2 (CCPLEX Secure EL3 SecMon at +tzram+ = #x7C010000):
;;;;     1) Records CurrentEL (12), sets CPTR_EL3=0, CNTFRQ_EL0=19.2MHz, CNTHCTL_EL2=3.
;;;;     2) Configures GICv2 Group 1 NS, SCR_EL3=NS|RW|HCE, ERETs to NS EL2.
;;;;   - Context 3 (CCPLEX NS EL2 Hypervisor at +el2-entry+ = #x80052000):
;;;;     1) Records CurrentEL (8), sets CPTR_EL2=0, VBAR_EL2=+vbar-el2+.
;;;;     2) Programs CNTVOFF_EL2 = #x10000.
;;;;     3) Configures Stage-2 VTCR_EL2 (4 KiB granule, T0SZ=25, SL0=1, PS=2),
;;;;        VTTBR_EL2 (VMID=1, +s2-vm1-l1+), and HCR_EL2 = RW | VM (#x80000001).
;;;;     4) Installs VBAR_EL2+0x400 handler dispatching:
;;;;        - HVC #0x231 -> switches VTTBR_EL2 to VMID=2 (+s2-vm2-l1+) and ERETs.
;;;;        - Stage-2 Translation Fault (EC=#x24, WnR=1, DFSC=#x07) -> records
;;;;          ESR_EL2, HPFAR_EL2, FAR_EL2, advances ELR_EL2+=4, ERETs.
;;;;        - Stage-2 Permission Fault (EC=#x24, WnR=1, DFSC=#x0F) -> records
;;;;          ESR_EL2, HPFAR_EL2, FAR_EL2, advances ELR_EL2+=4, ERETs.
;;;;     5) ERETs to NS EL1h.
;;;;   - Context 4 (CCPLEX NS EL1h Guest OS at +el1-entry+ = #x80010000):
;;;;     1) Records CurrentEL (4), enables 4 KiB split Stage-1 MMU (TTBR0 ASID=1, TTBR1).
;;;;     2) Under VMID=1: reads +ipa-data+ (#x80060000 -> +pa-data-1+ = #x11112222).
;;;;     3) Under VMID=1: reads +ipa-ro+ (#x80062000 -> +pa-ro+ = #x55556666).
;;;;     4) Under VMID=1: writes unmapped +ipa-unmap+ (#x80061000) -> Stage-2 DFSC=#x07.
;;;;     5) Under VMID=1: writes RO +ipa-ro+ (#x80062000) -> Stage-2 DFSC=#x0F.
;;;;     6) Calls HVC #0x231 to switch VTTBR_EL2 to VMID=2.
;;;;     7) Under VMID=2: reads same +ipa-data+ (#x80060000 -> +pa-data-2+ = #x33334444).
;;;;     8) Measures CNTPCT_EL0 - CNTVCT_EL0 delta to verify CNTVOFF_EL2 = #x10000.
;;;;     9) ERETs to NS EL0t.
;;;;   - Context 5 (CCPLEX NS EL0t User Process at +el0-entry+ = #x80201000):
;;;;     1) Reads +ipa-data+ under VMID=2 (#x33334444) and stores it to +el0-mb+.
;;;;     2) Issues SVC #0x7F -> EL1 writes #xD2310000 to PMC_SCRATCH4 and spins.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-el2-virt-stage2-cntvoff-slice231
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-el2-virt-stage2-cntvoff-slice231)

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
(defconstant +pmc-va+        #x80030000) ; Stage-1 L3[48] -> PA +pmc-page+
(defconstant +gicc-va+       #x80031000) ; Stage-1 L3[49] -> PA +gicc+
(defconstant +pt-l1+         #x80040000)
(defconstant +pt-l2+         #x80041000)
(defconstant +pt-l3-el1+     #x80042000)
(defconstant +pt-l3-el0+     #x80043000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-entry+     #x80052000)

;; Stage-2 test IPAs (identity-mapped through Stage-1 as EL1/EL0 RW)
(defconstant +ipa-data+      #x80060000) ; L3[96]: VMID=1 -> +pa-data-1+, VMID=2 -> +pa-data-2+
(defconstant +ipa-unmap+     #x80061000) ; L3[97]: unmapped in VMID=1 (DFSC=#x07)
(defconstant +ipa-ro+        #x80062000) ; L3[98]: S2AP=01 RO in VMID=1 (DFSC=#x0F on write)

;; Stage-2 target backing PAs
(defconstant +pa-data-1+     #x80070000)
(defconstant +pa-data-2+     #x80071000)
(defconstant +pa-ro+         #x80072000)

;; Stage-2 page tables (4 KiB granule, SL0=1 start at L1)
(defconstant +s2-vm1-l1+     #x80080000)
(defconstant +s2-vm1-l2+     #x80081000)
(defconstant +s2-vm1-l3+     #x80082000)
(defconstant +s2-vm2-l1+     #x80084000)
(defconstant +s2-vm2-l2+     #x80085000)
(defconstant +s2-vm2-l3+     #x80086000)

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
(defconstant +s2-norm-ro+    #x47F) ; Page (11), MemAttr=0xF (Normal), S2AP=01 (RO), AF=1

;; Control register constants
(defconstant +sctlr-on+      #x01005)    ; M(0) | C(2) | I(12)
(defconstant +scr-ns-rw-hce+ #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +hcr-rw-vm+     #x80000001) ; RW(31) | VM(0)
(defconstant +cpacr-fpen3+   #x00300000) ; FPEN(21:20) = 3

;; Protocol constants & tokens
(defconstant +boot-seed+     #xB2310001)
(defconstant +vm1-magic+     #x11112222)
(defconstant +vm2-magic+     #x33334444)
(defconstant +ro-magic+      #x55556666)
(defconstant +cntvoff-val+   #x00010000)
(defconstant +done-mark+     #xD2310000)

(defconstant +hvc-imm-vmid2+ #x231)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-hvc-vmid2+ #x5A000231) ; EC=0x16, IL=1, ISS=0x231
(defconstant +esr-s2-trans+  #x92000047) ; EC=0x24, IL=1, WnR=1, DFSC=0x07 (L3 trans)
(defconstant +esr-s2-perm+   #x9200004F) ; EC=0x24, IL=1, WnR=1, DFSC=0x0F (L3 perm)
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, ISS=0x07F
(defconstant +hpfar-unmap+   #x00800610) ; (IPA #x80061000 >> 12) << 4
(defconstant +hpfar-ro+      #x00800620) ; (IPA #x80062000 >> 12) << 4

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x00)
(defconstant +mb-el2-cur+        #x04)
(defconstant +mb-el1-cur+        #x08)
(defconstant +mb-el0-spsr+       #x0C)
(defconstant +mb-vm1-val+        #x10)
(defconstant +mb-vm2-val+        #x14)
(defconstant +mb-ro-read+        #x18)
(defconstant +mb-cntv-delta+     #x1C)
(defconstant +mb-hvc-vmid-cnt+   #x20)
(defconstant +mb-hvc-vmid-esr+   #x24)
(defconstant +mb-s2-trans-cnt+   #x28)
(defconstant +mb-s2-trans-esr+   #x2C)
(defconstant +mb-s2-trans-hpfar+ #x30)
(defconstant +mb-s2-trans-far+   #x34)
(defconstant +mb-s2-perm-cnt+    #x38)
(defconstant +mb-s2-perm-esr+    #x3C)
(defconstant +mb-s2-perm-hpfar+  #x40)
(defconstant +mb-s2-perm-far+    #x44)
(defconstant +mb-done-cnt+       #x48)
(defconstant +mb-done-esr+       #x4C)
(defconstant +mb-done-flag+      #x50)
(defconstant +mb-unexp-cnt+      #x54)
(defconstant +mb-unexp-esr+      #x58)

;; EL0 mailbox offsets (+el0-mb+)
(defconstant +mb0-vm2-val+       #x00)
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
(defun a64-isb ()               #xD5033FDF)
(defun a64-eret ()              #xD69F03E0)
(defun a64-svc (imm16)          (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)          (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)        (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)     (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-movz (rd imm16 hw)   (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)   (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)        (logior #x91000000 (ash rn 5) 31))
(defun a64-add-w-imm (rd rn im) (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn im) (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-w (rd rn rm)     (logior #x4B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-f (rd rn)      (logior #x12000C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xF
(defun a64-cmp-x (rn rm)        (logior #xEB00001F (ash rm 16) (ash rn 5)))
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
  ;; L3[96..98] -> Stage-2 test IPAs (#x80060000..#x80062FFF), EL1/EL0 RW in Stage-1
  (w64 (+ +pt-l3-el1+ (* 96 8)) (logior +ipa-data+  +pte-el0-attr+))
  (w64 (+ +pt-l3-el1+ (* 97 8)) (logior +ipa-unmap+ +pte-el0-attr+))
  (w64 (+ +pt-l3-el1+ (* 98 8)) (logior +ipa-ro+    +pte-el0-attr+))
  ;; L1[2] -> L2[1] -> L3_el0: 0x80200000..0x8023FFFF
  (w64 (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64 (+ +pt-l3-el0+ (* idx 8)) (logior pa +pte-el0-attr+))))

;; Build Stage-2 4 KiB tables for VMID=1 and VMID=2 (SL0=1, start at L1)
(defun build-stage2-tables (l1 l2 l3 data-pa map-unmap-and-ro-p)
  (dotimes (i 512)
    (w64 (+ l1 (* i 8)) 0)
    (w64 (+ l2 (* i 8)) 0)
    (w64 (+ l3 (* i 8)) 0))
  ;; L1[1]: 1 GiB Device RW block for 0x40000000..0x7FFFFFFF (GICC, PMC, etc.)
  (w64 (+ l1 (* 1 8)) (logior #x40000000 +s2-dev-blk+))
  ;; L1[2] -> L2
  (w64 (+ l1 (* 2 8)) (logior l2 +s2-table+))
  ;; L2[0] -> L3 (0x80000000..0x801FFFFF)
  (w64 (+ l2 (* 0 8)) (logior l3 +s2-table+))
  ;; L2[1]: 2 MiB Normal RW block for 0x80200000..0x803FFFFF (EL0 code, stack, mailbox)
  (w64 (+ l2 (* 1 8)) (logior #x80200000 +s2-norm-blk+))
  ;; Identity-map 0x80000000..0x8005FFFF (L3[0..95]) as Normal RW
  (loop for idx from 0 to 95
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64 (+ l3 (* idx 8)) (logior pa +s2-norm-rw+)))
  ;; L3[96] (+ipa-data+ = #x80060000) -> VM-specific backing PA
  (w64 (+ l3 (* 96 8)) (logior data-pa +s2-norm-rw+))
  (if map-unmap-and-ro-p
      (progn
        ;; VMID=2 maps both normally
        (w64 (+ l3 (* 97 8)) (logior +ipa-unmap+ +s2-norm-rw+))
        (w64 (+ l3 (* 98 8)) (logior +pa-ro+ +s2-norm-rw+)))
      (progn
        ;; VMID=1 leaves L3[97] unmapped (DFSC=#x07) and L3[98] RO (DFSC=#x0F)
        (w64 (+ l3 (* 97 8)) 0)
        (w64 (+ l3 (* 98 8)) (logior +pa-ro+ +s2-norm-ro+)))))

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
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))                           ; GICD_CTLR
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
  ;; Program CNTVOFF_EL2 = #x10000
  (emit-imm64 9 +cntvoff-val+)
  (emit (a64-msr 3 4 14 0 3 9))                         ; CNTVOFF_EL2
  ;; Configure Stage-2: VTCR_EL2, VTTBR_EL2 (VMID=1), HCR_EL2 = RW | VM
  (emit-imm64 9 +vtcr-val+)
  (emit (a64-msr 3 4 2 1 2 9))                          ; VTCR_EL2
  (emit-imm64 9 (logior (ash 1 48) +s2-vm1-l1+))
  (emit (a64-msr 3 4 2 1 0 9))                          ; VTTBR_EL2 (VMID=1)
  (emit-imm64 9 +hcr-rw-vm+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW | VM
  (emit (a64-isb))
  ;; Drop to NS EL1h
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL2: 1-insn B stub at +0x400 (Lower-EL AArch64 Sync) -> handler at +0x800
  (patch32 (+ +vbar-el2+ #x400) (a64-b (ash #x400 -2)))
  (emit-at (+ +vbar-el2+ #x800))
  (emit-imm32 22 +shared+)
  (emit (a64-mrs 3 4 5 2 0 21))                         ; X21 = ESR_EL2
  (let ((b-hvc   (emit-cmp-branch-at 21 +esr-hvc-vmid2+ 24))
        (b-trans (emit-cmp-branch-at 21 +esr-s2-trans+  24))
        (b-perm  (emit-cmp-branch-at 21 +esr-s2-perm+   24)))
    ;; Unexpected EL2 exception
    (emit (a64-ldrw 24 22 +mb-unexp-cnt+))
    (emit (a64-add-w-imm 24 24 1))
    (emit (a64-strw 24 22 +mb-unexp-cnt+))
    (emit (a64-strw 21 22 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; HVC #0x231: switch VTTBR_EL2 to VMID=2 (+s2-vm2-l1+)
    (let ((lbl *emit-pc*))
      (patch32 b-hvc (a64-b-eq (ash (- lbl b-hvc) -2)))
      (emit-imm64 24 (logior (ash 2 48) +s2-vm2-l1+))
      (emit (a64-msr 3 4 2 1 0 24))                     ; VTTBR_EL2 (VMID=2, auto TLB flush)
      (emit (a64-strw 21 22 +mb-hvc-vmid-esr+))
      (emit (a64-ldrw 24 22 +mb-hvc-vmid-cnt+))
      (emit (a64-add-w-imm 24 24 1))
      (emit (a64-strw 24 22 +mb-hvc-vmid-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Stage-2 L3 Translation Fault (DFSC=#x07, WnR=1)
    (let ((lbl *emit-pc*))
      (patch32 b-trans (a64-b-eq (ash (- lbl b-trans) -2)))
      (emit (a64-mrs 3 4 6 0 4 23))                     ; X23 = HPFAR_EL2
      (emit (a64-strw 21 22 +mb-s2-trans-esr+))
      (emit (a64-strw 23 22 +mb-s2-trans-hpfar+))
      (emit (a64-mrs 3 4 6 0 0 23))                     ; X23 = FAR_EL2
      (emit (a64-strw 23 22 +mb-s2-trans-far+))
      (emit (a64-ldrw 24 22 +mb-s2-trans-cnt+))
      (emit (a64-add-w-imm 24 24 1))
      (emit (a64-strw 24 22 +mb-s2-trans-cnt+))
      (emit (a64-mrs 3 4 4 0 1 23))                     ; ELR_EL2 += 4
      (emit (a64-add-x-imm 23 23 4))
      (emit (a64-msr 3 4 4 0 1 23))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Stage-2 L3 Permission Fault (DFSC=#x0F, WnR=1)
    (let ((lbl *emit-pc*))
      (patch32 b-perm (a64-b-eq (ash (- lbl b-perm) -2)))
      (emit (a64-mrs 3 4 6 0 4 23))                     ; X23 = HPFAR_EL2
      (emit (a64-strw 21 22 +mb-s2-perm-esr+))
      (emit (a64-strw 23 22 +mb-s2-perm-hpfar+))
      (emit (a64-mrs 3 4 6 0 0 23))                     ; X23 = FAR_EL2
      (emit (a64-strw 23 22 +mb-s2-perm-far+))
      (emit (a64-ldrw 24 22 +mb-s2-perm-cnt+))
      (emit (a64-add-w-imm 24 24 1))
      (emit (a64-strw 24 22 +mb-s2-perm-cnt+))
      (emit (a64-mrs 3 4 4 0 1 23))                     ; ELR_EL2 += 4
      (emit (a64-add-x-imm 23 23 4))
      (emit (a64-msr 3 4 4 0 1 23))
      (emit (a64-isb))
      (emit (a64-eret)))))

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
  ;; VMID=1: read +ipa-data+ -> +pa-data-1+ (#x11112222)
  (emit-imm32 10 +ipa-data+)
  (emit (a64-ldrw 11 10 0))
  (emit (a64-strw 11 20 +mb-vm1-val+))
  ;; VMID=1: read +ipa-ro+ -> +pa-ro+ (#x55556666)
  (emit-imm32 12 +ipa-ro+)
  (emit (a64-ldrw 13 12 0))
  (emit (a64-strw 13 20 +mb-ro-read+))
  ;; VMID=1: write unmapped +ipa-unmap+ -> Stage-2 Translation Fault (DFSC=#x07)
  (emit-imm32 14 +ipa-unmap+)
  (emit-imm32 15 #xBAD00007)
  (emit (a64-strw 15 14 0))
  ;; VMID=1: write RO +ipa-ro+ -> Stage-2 Permission Fault (DFSC=#x0F)
  (emit-imm32 15 #xBAD0000F)
  (emit (a64-strw 15 12 0))
  ;; Switch Stage-2 to VMID=2 via HVC #0x231
  (emit (a64-hvc +hvc-imm-vmid2+))
  ;; VMID=2: read SAME +ipa-data+ -> +pa-data-2+ (#x33334444)
  (emit (a64-ldrw 11 10 0))
  (emit (a64-strw 11 20 +mb-vm2-val+))
  ;; Verify CNTVOFF_EL2 = #x10000 via CNTPCT_EL0 - CNTVCT_EL0
  (emit (a64-mrs 3 3 14 0 1 11))                        ; CNTPCT_EL0
  (emit (a64-mrs 3 3 14 0 2 12))                        ; CNTVCT_EL0
  (emit (a64-sub-w 13 11 12))
  (emit (a64-strw 13 20 +mb-cntv-delta+))
  ;; Drop to NS EL0t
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
      (emit (a64-strw 18 19 #x460))                     ; PMC_SCRATCH4 = #xD2310000
      (emit-imm32 18 1)
      (emit (a64-strw 18 16 +mb-done-flag+))
      (emit (a64-b 0)))))

;; Context 5: CCPLEX NS EL0t User Process (+el0-entry+)
(defun emit-core0-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 1 +el0-mb+)
  ;; Read +ipa-data+ under VMID=2 (#x33334444) from EL0t
  (emit-imm32 2 +ipa-data+)
  (emit (a64-ldrw 3 2 0))
  (emit (a64-strw 3 1 +mb0-vm2-val+))
  (emit-imm32 4 1)
  (emit (a64-strw 4 1 +mb0-done+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (build-stage1-tables)
  (build-stage2-tables +s2-vm1-l1+ +s2-vm1-l2+ +s2-vm1-l3+ +pa-data-1+ nil)
  (build-stage2-tables +s2-vm2-l1+ +s2-vm2-l2+ +s2-vm2-l3+ +pa-data-2+ t)
  ;; Populate backing physical pages
  (w32 +pa-data-1+ +vm1-magic+)
  (w32 +pa-data-2+ +vm2-magic+)
  (w32 +pa-ro+     +ro-magic+)
  ;; Sentinel so +mb-el0-spsr+ == 0 is proven written live by SVC #0x7F
  (w32 (+ +shared+ +mb-el0-spsr+) #xDEAD)
  (emit-bpmp-program)
  (emit-core0-el3)
  (emit-core0-el2)
  (emit-core0-el1)
  (emit-core0-el0)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 2000)
  (let ((c0 (aref *ccplex* 0))
        (delta (r32 (+ +shared+ +mb-cntv-delta+))))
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
    (check "Stage-2 VMID=1 vs VMID=2 IPA->PA remap verified"
           (list (r32 (+ +shared+ +mb-vm1-val+))
                 (r32 (+ +shared+ +mb-ro-read+))
                 (r32 (+ +shared+ +mb-hvc-vmid-cnt+))
                 (r32 (+ +shared+ +mb-hvc-vmid-esr+))
                 (r32 (+ +shared+ +mb-vm2-val+))
                 (r32 (+ +el0-mb+ +mb0-vm2-val+))
                 (r32 (+ +el0-mb+ +mb0-done+)))
           (list +vm1-magic+ +ro-magic+ 1 +esr-hvc-vmid2+ +vm2-magic+ +vm2-magic+ 1))
    (check "Stage-2 translation fault (DFSC=#x07) trapped to EL2 and recovered"
           (list (r32 (+ +shared+ +mb-s2-trans-cnt+))
                 (r32 (+ +shared+ +mb-s2-trans-esr+))
                 (r32 (+ +shared+ +mb-s2-trans-hpfar+))
                 (r32 (+ +shared+ +mb-s2-trans-far+)))
           (list 1 +esr-s2-trans+ +hpfar-unmap+ +ipa-unmap+))
    (check "Stage-2 permission fault (DFSC=#x0F) trapped to EL2 and recovered"
           (list (r32 (+ +shared+ +mb-s2-perm-cnt+))
                 (r32 (+ +shared+ +mb-s2-perm-esr+))
                 (r32 (+ +shared+ +mb-s2-perm-hpfar+))
                 (r32 (+ +shared+ +mb-s2-perm-far+))
                 (r32 +pa-ro+))
           (list 1 +esr-s2-perm+ +hpfar-ro+ +ipa-ro+ +ro-magic+))
    (check "CNTVOFF_EL2 virtual timer offset verified"
           (and (>= delta +cntvoff-val+) (<= delta (+ +cntvoff-val+ 16)))
           t)
    (check "PMC_SCRATCH4 completion marker, zero unexpected faults, and no unmapped SoC"
           (list (r32 (+ +pmc+ #x060))
                 (r32 (+ +shared+ +mb-done-cnt+))
                 (r32 (+ +shared+ +mb-done-esr+))
                 (r32 (+ +shared+ +mb-done-flag+))
                 (r32 (+ +shared+ +mb-unexp-cnt+))
                 (r32 (+ +shared+ +mb-unexp-esr+))
                 sys.nx.soc::*soc-unmapped*)
           (list +done-mark+ 1 +esr-svc-done+ 1 0 0 0)))
  (format t "nx_coldboot_el2_virt_stage2_cntvoff_slice231: all passed~%"))

(run-test)
