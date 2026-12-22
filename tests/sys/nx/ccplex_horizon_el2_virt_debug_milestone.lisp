;;;; ccplex_horizon_el2_virt_debug_milestone.lisp - Milestone Slice 185:
;;;;   Unified AArch64 EL2 Hypervisor Virtualization + Debug Milestone:
;;;;   - Host enables SYSCTR0_CNTCR=1 (#x700F0000) and advances SoC timer
;;;;     each step via (sys.nx.soc::soc-advance 1).
;;;;   - Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2=RW|IMO (#x80000010),
;;;;       SCR_EL3=#x501 (RW|HCE|NS), GICv2 Group 1 IRQ for PPI 26 (CNTHP).
;;;;     - ERETs to NS EL2h.
;;;;   - NS EL2h (+el2-boot-pa+ = #x80008000, MMU off):
;;;;     - Installs VBAR_EL2 (+vbar-el2-pa+): slot 5 (+0x280) handles CNTHP PPI 26,
;;;;       slot 8 (+0x400) routes Lower-EL Sync traps to +el2-sync-pa+.
;;;;     - Programs CNTVOFF_EL2=#x1000, verifies CNTVCT_EL0 == CNTPCT_EL0 - CNTVOFF_EL2.
;;;;     - Arms CNTHP_TVAL_EL2=4, CNTHP_CTL_EL2=1 and waits for PPI 26 IRQ.
;;;;     - Enables Stage-2 MMU (VTCR_EL2 4K granule, VTTBR_EL2 VMID=1,
;;;;       HCR_EL2=RW|VM clearing IMO=0), remapping guest IPA #x80030000 -> Host PA #x80050000
;;;;       (with all Stage-1 page table pages identity-mapped in Stage-2).
;;;;     - Arms MDCR_EL2 = #x340 (TDA=1 | TDE=1 | TPM=1), MDSCR_EL1.MDE=1 (#x8000),
;;;;       PMU (PMCR_EL0=5, PMCNTENSET_EL0=#x80000000, PMUSERENR_EL0=1),
;;;;       DBGBVR0_EL1=+va-el0-bp-pc+ / DBGBCR0_EL1=#x1E5,
;;;;       DBGWVR0_EL1=+va-el0-wp-addr+ / DBGWCR0_EL1=#x1F5.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split Stage-1 MMU (TTBR0 ASID=1 + TTBR1).
;;;;     - Installs VBAR_EL1 (every slot increments +off-el1-cnt+ and parks).
;;;;     - Executes MRS x10, MDSCR_EL1 -> traps to EL2 (TDA, EC=#x18, ESR=#x62240145).
;;;;       EL2 clears TDA (keeps TDE|TPM=#x140), advances ELR_EL2+=4, ERETs.
;;;;     - ERETs to NS EL0t.
;;;;   - NS EL0t (never executes MRS CurrentEL at EL0):
;;;;     - Executes MRS x20, PMCCNTR_EL0 -> traps to EL2 (TPM, EC=#x18, ESR=#x6230E69B).
;;;;       EL2 clears TPM (keeps TDE=#x100), does NOT advance ELR_EL2, retries cleanly (> 0).
;;;;     - Hits HW Breakpoint at ADD x24, x24, #20 -> EL2 (EC=#x30, ESR=#xC2000022).
;;;;     - Hits HW Store Watchpoint at STR w22, [x23, #0x80] (VA=#x406080 -> IPA=#x80030080
;;;;       -> Host PA=#x80050080) -> EL2 (EC=#x34, ESR=#xD2000062, FAR_EL2=VA,
;;;;       Host PA #x80050080 still 0 inside EL2 handler!).
;;;;     - Retries STR w22, [x23, #0x80] (lands at Host PA #x80050080) -> EL2 SW Step
;;;;       (EC=#x32, ESR=#xCB000022, ELR_EL2=+va-el0-sw-pc+).
;;;;     - Computes CRC32CX over #x0123456789ABCDEF (seed #xFFFFFFFF -> #x9A4F27DC).
;;;;     - Performs 128-bit LDAXP/STLXP to Stage-2 remapped VA #x406000 -> Host PA #x80050000.
;;;;     - Verifies guest IPA #x80030000..#x80030080 stays 0, Host PA receives all writes,
;;;;       EL1 saw ZERO traps (el1_cnt=0), zero unexpected faults, and
;;;;       sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun wrap64 (x)
  (logand x #xFFFFFFFFFFFFFFFF))

(defconstant +all+             #xFFFFFFFF)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)
(defconstant +sysctr0-cntcr+   #x700F0000)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (NS EL2h, MMU off)
(defconstant +el2-boot-pa+     #x80008000)
(defconstant +el2-sync-pa+     #x80008800)
(defconstant +vbar-el2-pa+     #x8000C000)
(defconstant +sp-el2-pa+       #x8000E800)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; Stage-2 remapped guest IPA -> Host PA
(defconstant +ipa-iso+         #x80030000)
(defconstant +pa-vm1-host+     #x80050000)

;; EL0 backing physical pages (identity IPA == Host PA in Stage-2)
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-stk-pa+      #x80034000)

;; Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0-l1+          #x80040000)
(defconstant +pt0-l2-lo+       #x80041000)
(defconstant +pt0-l3-lo+       #x80042000)
(defconstant +pt0-l2-id+       #x80043000)
(defconstant +pt0-l3-id+       #x80044000)
(defconstant +pt1-l1+          #x80060000)
(defconstant +pt1-l2+          #x80061000)
(defconstant +pt1-l3+          #x80062000)
(defconstant +ttbr0-asid1+     #x0001000080040000)

;; Stage-2 MMU page tables (4 KiB granule, VMID=1)
(defconstant +s2-l1+           #x80200000)
(defconstant +s2-l2+           #x80201000)
(defconstant +s2-l3+           #x80202000)
(defconstant +vttbr-vm1+       #x0001000080200000)

;; Virtual addresses (unique (va >> 12) & #x3F TLB slots:
;;   EL0: #x02 (code), #x04 (stack), #x05 (shared), #x06 (Stage-2 remapped iso)
;;   EL1: #x10 (boot/high), #x14 (VBAR_EL1), #x16 (SP_EL1), #x20 (shared))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)
(defconstant +va-el0-iso+      #x0000000000406000)

;; Exact EL0 PCs for HW Breakpoint, HW Store Watchpoint, and SW Step
(defconstant +va-el0-bp-pc+    (+ +va-el0-code+ #x1C))
(defconstant +va-el0-wp-str+   (+ +va-el0-code+ #x2C))
(defconstant +va-el0-sw-pc+    (+ +va-el0-code+ #x30))
(defconstant +off-wp-data+     #x80)
(defconstant +va-el0-wp-addr+  (+ +va-el0-iso+ +off-wp-data+))

;; Test vectors & sentinels
(defconstant +wp-magic+        #x12345678)
(defconstant +crc-seed+        #xFFFFFFFF)
(defconstant +crc-dword+       #x0123456789ABCDEF)
(defconstant +want-crc32cx+    #x9A4F27DC)
(defconstant +pair-lo+         #x1122334455667788)
(defconstant +pair-hi+         #x99AABBCCDDEEFF00)
(defconstant +done-mark+       #xD1850000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el0-rw-ng+   #xF43)
(defconstant +s2-rw+           #x7FF)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +cntvoff-val+     #x0000000000001000)
(defconstant +ppi-cnthp+       26)
(defconstant +vtcr-el2-4k+     #x0000000000043059) ; PS=4, TG0=0(4K), SH0=3, SL0=1(L1), T0SZ=25
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005)         ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+      #x00000501)         ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw-imo+  #x80000010)         ; RW=1 | IMO=1 (CNTHP PPI 26)
(defconstant +hcr-el2-rw-vm+   #x80000001)         ; RW=1 | VM=1 (Stage-2 on, IMO=0)
(defconstant +mdcr-tda-tde-tpm+ #x00000340)        ; TDA(9) | TDE(8) | TPM(6)
(defconstant +mdcr-tde-tpm+    #x00000140)         ; TDE(8) | TPM(6)
(defconstant +mdcr-tde+        #x00000100)         ; TDE(8)
(defconstant +mdscr-mde+       #x00008000)         ; MDSCR_EL1.MDE (bit 15)
(defconstant +mdscr-ss+        #x00000001)         ; MDSCR_EL1.SS  (bit 0)
(defconstant +dbgbcr-el0-en+   #x000001E5)         ; BAS=#xF | PMC=#b10 | E=1
(defconstant +dbgwcr-el0-str+  #x000001F5)         ; BAS=#xF | LSC=#b10 | PAC=#b10 | E=1
(defconstant +pmcr-en-rst+     #x00000005)         ; E=1 | C=1
(defconstant +pmcnten-cy+      #x80000000)         ; cycle counter enable
(defconstant +spsr-el2h-unmk+  #x00000009)         ; EL2h, DAIF clear
(defconstant +spsr-el1h+       #x000003C5)         ; EL1h, DAIF masked
(defconstant +spsr-el0t+       #x00000000)         ; EL0t
(defconstant +spsr-el0t-ss+    #x00200000)         ; EL0t | PSTATE.SS (bit 21)

;; Expected ESR_EL2 values
(defconstant +want-tda-esr+     #x62240145) ; EC=#x18 MRS x10, MDSCR_EL1
(defconstant +want-tpm-el0-esr+ #x6230E69B) ; EC=#x18 MRS x20, PMCCNTR_EL0
(defconstant +want-bp-esr+      #xC2000022) ; EC=#x30 HW Breakpoint
(defconstant +want-wp-str-esr+  #xD2000062) ; EC=#x34 HW Store Watchpoint
(defconstant +want-ss-esr+      #xCB000022) ; EC=#x32 SW Step

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+      #x00)
(defconstant +off-el2-cur+      #x04)
(defconstant +off-el1-cur+      #x08)
(defconstant +off-mdcr-read+    #x0C)
(defconstant +off-cntvoff-rd+   #x10) ; u64
(defconstant +off-cntpct-1+     #x18) ; u64
(defconstant +off-cntvct-el2+   #x20) ; u64
(defconstant +off-cntpct-2+     #x28) ; u64
(defconstant +off-hp-irq-cnt+   #x30)
(defconstant +off-hp-intid+     #x34)
(defconstant +off-hp-ctl+       #x38)
(defconstant +off-tda-cnt+      #x3C)
(defconstant +off-tda-esr+      #x40)
(defconstant +off-tpm-cnt+      #x44)
(defconstant +off-tpm-esr+      #x48)
(defconstant +off-pmccntr+      #x4C)
(defconstant +off-bp-cnt+       #x50)
(defconstant +off-bp-esr+       #x54)
(defconstant +off-bp-elr+       #x58)
(defconstant +off-wp-cnt+       #x5C)
(defconstant +off-wp-esr+       #x60)
(defconstant +off-wp-far+       #x64)
(defconstant +off-wp-elr+       #x68)
(defconstant +off-wp-pre+       #x6C)
(defconstant +off-ss-cnt+       #x70)
(defconstant +off-ss-esr+       #x74)
(defconstant +off-ss-elr+       #x78)
(defconstant +off-el1-cnt+      #x7C)
(defconstant +off-el1-esr+      #x80)
(defconstant +off-el0-x24+      #x84)
(defconstant +off-el0-x21+      #x88)
(defconstant +off-el0-crc+      #x8C)
(defconstant +off-el0-stlx+     #x90)
(defconstant +off-fault-cnt+    #x94)
(defconstant +off-fault-esr+    #x98)
(defconstant +off-done+         #x9C)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun w64 (pa v)
  (declare (type u64 pa v))
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

(defun r64 (pa)
  (declare (type u64 pa))
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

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
(defun a64-addx-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-crc32cx (wd wn xm)
  (declare (type u32 wd wn xm))
  (logior #x9AC05C00 (ash xm 16) (ash wn 5) wd))
(defun a64-ldaxp-64 (rt rt2 rn)
  (declare (type u32 rt rt2 rn))
  (logior #xC87F8000 (ash rt2 10) (ash rn 5) rt))
(defun a64-stlxp-64 (rs rt rt2 rn)
  (declare (type u32 rs rt rt2 rn))
  (logior #xC8208000 (ash rs 16) (ash rt2 10) (ash rn 5) rt))

;; System register encoders
(defun a64-mrs-currentel (rt)       (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)          (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-cntfrq-el0 (rt)      (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-cntpct-el0 (rt)      (declare (type u32 rt)) (logior #xD53BE020 rt))
(defun a64-mrs-cntvct-el0 (rt)      (declare (type u32 rt)) (logior #xD53BE040 rt))
(defun a64-msr-cntvoff-el2 (rt)     (declare (type u32 rt)) (logior #xD51CE060 rt))
(defun a64-mrs-cntvoff-el2 (rt)     (declare (type u32 rt)) (logior #xD53CE060 rt))
(defun a64-msr-cnthp-tval-el2 (rt)  (declare (type u32 rt)) (logior #xD51CE200 rt))
(defun a64-msr-cnthp-ctl-el2 (rt)   (declare (type u32 rt)) (logior #xD51CE220 rt))
(defun a64-mrs-cnthp-ctl-el2 (rt)   (declare (type u32 rt)) (logior #xD53CE220 rt))

(defun a64-msr-scr-el3 (rt)         (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)        (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)         (declare (type u32 rt)) (logior #xD51E4020 rt))

(defun a64-msr-hcr-el2 (rt)         (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-mdcr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C1120 rt))
(defun a64-mrs-mdcr-el2 (rt)        (declare (type u32 rt)) (logior #xD53C1120 rt))
(defun a64-msr-vttbr-el2 (rt)       (declare (type u32 rt)) (logior #xD51C2100 rt))
(defun a64-msr-vtcr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C2140 rt))
(defun a64-msr-vbar-el2 (rt)        (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-spsr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)         (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-elr-el2 (rt)         (declare (type u32 rt)) (logior #xD53C4020 rt))
(defun a64-mrs-esr-el2 (rt)         (declare (type u32 rt)) (logior #xD53C5200 rt))
(defun a64-mrs-far-el2 (rt)         (declare (type u32 rt)) (logior #xD53C6000 rt))

(defun a64-msr-mdscr-el1 (rt)       (declare (type u32 rt)) (logior #xD5100240 rt))
(defun a64-mrs-mdscr-el1 (rt)       (declare (type u32 rt)) (logior #xD5300240 rt))
(defun a64-msr-dbgbvr0-el1 (rt)     (declare (type u32 rt)) (logior #xD5100080 rt))
(defun a64-msr-dbgbcr0-el1 (rt)     (declare (type u32 rt)) (logior #xD51000A0 rt))
(defun a64-msr-dbgwvr0-el1 (rt)     (declare (type u32 rt)) (logior #xD51000C0 rt))
(defun a64-msr-dbgwcr0-el1 (rt)     (declare (type u32 rt)) (logior #xD51000E0 rt))

(defun a64-msr-pmcr-el0 (rt)        (declare (type u32 rt)) (logior #xD51B9C00 rt))
(defun a64-msr-pmcntenset-el0 (rt)  (declare (type u32 rt)) (logior #xD51B9C20 rt))
(defun a64-msr-pmuserenr-el0 (rt)   (declare (type u32 rt)) (logior #xD51B9E00 rt))
(defun a64-mrs-pmccntr-el0 (rt)     (declare (type u32 rt)) (logior #xD53B9D00 rt))

(defun a64-msr-vbar-el1 (rt)        (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)        (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)         (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)         (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)        (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)       (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)       (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)         (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)       (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-tlbi-vmalls12e1is+ #xD50C83DF)
(defconstant +insn-wfi+               #xD503207F)
(defconstant +insn-dsb-ish+           #xD5033B9F)
(defconstant +insn-isb+               #xD5033FDF)
(defconstant +insn-eret+              #xD69F03E0)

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
  (dolist (hw '(1 2 3))
    (let ((chunk (logand (ash val (* -16 hw)) #xFFFF)))
      (when (/= chunk 0)
        (emit (a64-movk rd chunk hw))))))

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

(defun emit-park-count (shared-va off-cnt off-esr esr-insn)
  (declare (type u64 shared-va) (type u32 off-cnt off-esr esr-insn))
  (emit-imm64 10 shared-va)
  (emit (a64-ldrw 11 10 off-cnt))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 off-cnt))
  (emit esr-insn)
  (emit (a64-strw 11 10 off-esr))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

(defun clear-table (base)
  (declare (type u64 base))
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ base (* i 8)) 0)))

(defun build-page-tables ()
  ;; Stage-1 split tables
  (dolist (tbl (list +pt0-l1+ +pt0-l2-lo+ +pt0-l3-lo+ +pt0-l2-id+ +pt0-l3-id+
                     +pt1-l1+ +pt1-l2+ +pt1-l3+
                     +s2-l1+ +s2-l2+ +s2-l3+))
    (clear-table tbl))

  ;; TTBR0_EL1 (ASID=1): EL0 code, stack, shared, Stage-2 remapped iso, ID stub
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+  +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+  +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 6 8))    (logior +ipa-iso+     +pte-el0-rw-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+  +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+  +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))

  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+      +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+      +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+   +pte-el1-rw+))

  ;; Stage-2 (VMID=1): L1[2] -> L2 -> L3 covering #x80000000..#x801FFFFF
  (w64 (+ +s2-l1+ (* 2 8)) (logior +s2-l2+ +pte-table+))
  (w64 (+ +s2-l2+ (* 0 8)) (logior +s2-l3+ +pte-table+))
  ;; Identity-map EL1 pages (#x10..#x20), EL0 code/stk (#x32, #x34), and ALL Stage-1 page tables
  (loop for pg from #x10 to #x20 do
    (w64 (+ +s2-l3+ (* pg 8)) (logior #x80000000 (ash pg 12) +s2-rw+)))
  (dolist (pg '(#x32 #x34 #x40 #x41 #x42 #x43 #x44 #x60 #x61 #x62))
    (w64 (+ +s2-l3+ (* pg 8)) (logior #x80000000 (ash pg 12) +s2-rw+)))
  ;; Remap guest IPA #x80030000 -> Host PA #x80050000
  (w64 (+ +s2-l3+ (* #x30 8)) (logior +pa-vm1-host+ +s2-rw+)))

(defun emit-el3 ()
  ;; Secure EL3 entry at +tzram-c0+
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))

  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +hcr-el2-rw-imo+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))

  ;; Configure GICv2 Group 1 IRQ delivery for PPI 26 (CNTHP)
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))           ; GICD_IGROUPR0
  (emit-imm32 9 (ash 1 +ppi-cnthp+))
  (emit (a64-strw 9 8 #x100))           ; GICD_ISENABLER0
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICD_CTLR
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR
  (emit +insn-isb+)

  ;; ERET to NS EL2h (DAIF unmasked for CNTHP PPI 26)
  (emit-imm32 10 +spsr-el2h-unmk+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el2-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el2 ()
  ;; NS EL2h entry (MMU off)
  (emit-at +el2-boot-pa+)
  (emit-imm32 10 +sp-el2-pa+)
  (emit (a64-mov-sp 10))
  (emit-imm32 12 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 12 +off-el2-cur+))
  (emit-imm32 10 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 10))
  (emit +insn-isb+)

  ;; 1. Verify CNTVOFF_EL2 subtraction & CNTHP_EL2 PPI 26 IRQ
  (emit-imm64 11 +cntvoff-val+)
  (emit (a64-msr-cntvoff-el2 11))
  (emit +insn-isb+)
  (emit (a64-mrs-cntvoff-el2 11))
  (emit (a64-strx 11 12 +off-cntvoff-rd+))
  (emit (a64-mrs-cntpct-el0 11))
  (emit (a64-mrs-cntvct-el0 13))
  (emit (a64-mrs-cntpct-el0 14))
  (emit (a64-strx 11 12 +off-cntpct-1+))
  (emit (a64-strx 13 12 +off-cntvct-el2+))
  (emit (a64-strx 14 12 +off-cntpct-2+))

  (emit-imm32 11 4)
  (emit (a64-msr-cnthp-tval-el2 11))
  (emit-imm32 11 1)
  (emit (a64-msr-cnthp-ctl-el2 11))
  (emit +insn-isb+)
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 11 12 +off-hp-irq-cnt+))
    (emit (a64-cmp-w-imm 11 1))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2))))

  ;; 2. Enable Stage-2 MMU (VMID=1, HCR_EL2=RW|VM, clears IMO=0)
  (emit-imm64 10 +vtcr-el2-4k+)
  (emit (a64-msr-vtcr-el2 10))
  (emit-imm64 10 +vttbr-vm1+)
  (emit (a64-msr-vttbr-el2 10))
  (emit-imm32 10 +hcr-el2-rw-vm+)
  (emit (a64-msr-hcr-el2 10))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-vmalls12e1is+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)

  ;; 3. Arm MDCR_EL2 = TDA|TDE|TPM (#x340), MDSCR_EL1.MDE, PMU, HW BP & WP
  (emit-imm32 10 +mdcr-tda-tde-tpm+)
  (emit (a64-msr-mdcr-el2 10))
  (emit +insn-isb+)
  (emit (a64-mrs-mdcr-el2 11))
  (emit (a64-strw 11 12 +off-mdcr-read+))

  (emit-imm32 10 +mdscr-mde+)
  (emit (a64-msr-mdscr-el1 10))
  (emit-imm32 10 +pmcr-en-rst+)
  (emit (a64-msr-pmcr-el0 10))
  (emit-imm32 10 +pmcnten-cy+)
  (emit (a64-msr-pmcntenset-el0 10))
  (emit-imm32 10 1)
  (emit (a64-msr-pmuserenr-el0 10))

  (emit-imm64 10 +va-el0-bp-pc+)
  (emit (a64-msr-dbgbvr0-el1 10))
  (emit-imm32 10 +dbgbcr-el0-en+)
  (emit (a64-msr-dbgbcr0-el1 10))

  (emit-imm64 10 +va-el0-wp-addr+)
  (emit (a64-msr-dbgwvr0-el1 10))
  (emit-imm32 10 +dbgwcr-el0-str+)
  (emit (a64-msr-dbgwcr0-el1 10))
  (emit +insn-isb+)

  ;; Drop to NS EL1h
  (emit-imm32 10 +spsr-el1h+)
  (emit (a64-msr-spsr-el2 10))
  (emit-imm32 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL2 vector table at +vbar-el2-pa+
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el2-pa+ (* slot #x80)))
    (cond
      ((= slot 5) ; +0x280: EL2h IRQ (CNTHP PPI 26) — preserve x12!
       (emit-imm64 10 +shared-pa+)
       (emit-imm64 14 +gicc+)
       (emit (a64-ldrw 11 14 #x00C))         ; GICC_IAR
       (emit (a64-strw 11 10 +off-hp-intid+))
       (emit (a64-mrs-cnthp-ctl-el2 13))
       (emit (a64-strw 13 10 +off-hp-ctl+))
       (emit-imm32 13 2)                     ; disable & mask CNTHP
       (emit (a64-msr-cnthp-ctl-el2 13))
       (emit +insn-isb+)
       (emit (a64-strw 11 14 #x010))         ; GICC_EOIR
       (emit (a64-ldrw 13 10 +off-hp-irq-cnt+))
       (emit (a64-addw-imm 13 13 1))
       (emit (a64-strw 13 10 +off-hp-irq-cnt+))
       (emit +insn-dsb-ish+)
       (emit +insn-eret+))
      ((= slot 8) ; +0x400: Lower-EL AArch64 Sync
       (emit-imm32 10 +el2-sync-pa+)
       (emit (a64-br 10)))
      (t
       (emit-park-count +shared-pa+ +off-fault-cnt+ +off-fault-esr+ (a64-mrs-esr-el2 11)))))

  ;; Unified EL2 synchronous trap & debug handler (uses x10..x14 only)
  (emit-at +el2-sync-pa+)
  (let ((b-not-tda 0)
        (b-not-tpm 0)
        (b-not-bp  0)
        (b-not-wp  0)
        (b-not-ss  0)
        (b-ret-tda 0)
        (b-ret-tpm 0)
        (b-ret-bp  0)
        (b-ret-wp  0))
    (declare (type u64 b-not-tda b-not-tpm b-not-bp b-not-wp b-not-ss
                   b-ret-tda b-ret-tpm b-ret-bp b-ret-wp))
    (emit (a64-mrs-esr-el2 10))
    (emit-imm32 13 +shared-pa+)

    ;; Case 1: EL1 MRS x10, MDSCR_EL1 (TDA, EC=#x18, ESR=#x62240145)
    (emit-imm32 11 +want-tda-esr+)
    (emit (a64-cmp-w-reg 10 11))
    (setq b-not-tda *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-tda-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-tda-cnt+))
    (emit (a64-strw 10 13 +off-tda-esr+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-addx-imm 14 14 4))
    (emit (a64-msr-elr-el2 14))
    (emit-imm32 14 +mdcr-tde-tpm+) ; clear TDA, keep TDE|TPM
    (emit (a64-msr-mdcr-el2 14))
    (setq b-ret-tda *emit-pc*)
    (emit (a64-b 0))

    ;; Case 2: EL0 MRS x20, PMCCNTR_EL0 (TPM, EC=#x18, ESR=#x6230E69B)
    (patch-b-ne b-not-tda *emit-pc*)
    (emit-imm32 11 +want-tpm-el0-esr+)
    (emit (a64-cmp-w-reg 10 11))
    (setq b-not-tpm *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-tpm-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-tpm-cnt+))
    (emit (a64-strw 10 13 +off-tpm-esr+))
    (emit-imm32 14 +mdcr-tde+) ; clear TPM, keep TDE; do NOT advance ELR_EL2
    (emit (a64-msr-mdcr-el2 14))
    (setq b-ret-tpm *emit-pc*)
    (emit (a64-b 0))

    ;; Extract EC = ESR_EL2 >> 26
    (patch-b-ne b-not-tpm *emit-pc*)
    (emit (a64-lsr-w-26 11 10))

    ;; Case 3: HW Breakpoint (EC=#x30)
    (emit (a64-cmp-w-imm 11 #x30))
    (setq b-not-bp *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-bp-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-bp-cnt+))
    (emit (a64-strw 10 13 +off-bp-esr+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-strw 14 13 +off-bp-elr+))
    (emit (a64-movz 14 0 0))
    (emit (a64-msr-dbgbcr0-el1 14))
    (setq b-ret-bp *emit-pc*)
    (emit (a64-b 0))

    ;; Case 4: HW Store Watchpoint (EC=#x34)
    (patch-b-ne b-not-bp *emit-pc*)
    (emit (a64-cmp-w-imm 11 #x34))
    (setq b-not-wp *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-wp-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-wp-cnt+))
    (emit (a64-strw 10 13 +off-wp-esr+))
    (emit (a64-mrs-far-el2 14))
    (emit (a64-strw 14 13 +off-wp-far+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-strw 14 13 +off-wp-elr+))
    ;; Verify Host PA #x80050080 is STILL 0 inside EL2 handler
    (emit-imm32 14 +pa-vm1-host+)
    (emit (a64-ldrw 14 14 +off-wp-data+))
    (emit (a64-strw 14 13 +off-wp-pre+))
    (emit (a64-movz 14 0 0))
    (emit (a64-msr-dbgwcr0-el1 14))
    (emit-imm32 14 +mdscr-ss+)
    (emit (a64-msr-mdscr-el1 14))
    (emit-imm32 14 +spsr-el0t-ss+)
    (emit (a64-msr-spsr-el2 14))
    (setq b-ret-wp *emit-pc*)
    (emit (a64-b 0))

    ;; Case 5: Software Step (EC=#x32)
    (patch-b-ne b-not-wp *emit-pc*)
    (emit (a64-cmp-w-imm 11 #x32))
    (setq b-not-ss *emit-pc*)
    (emit (a64-b-ne 0))
    (emit (a64-ldrw 12 13 +off-ss-cnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 13 +off-ss-cnt+))
    (emit (a64-strw 10 13 +off-ss-esr+))
    (emit (a64-mrs-elr-el2 14))
    (emit (a64-strw 14 13 +off-ss-elr+))
    (emit (a64-movz 14 0 0))
    (emit (a64-msr-mdscr-el1 14))

    (let ((ret-pa *emit-pc*))
      (declare (type u64 ret-pa))
      (patch-b b-ret-tda ret-pa)
      (patch-b b-ret-tpm ret-pa)
      (patch-b b-ret-bp  ret-pa)
      (patch-b b-ret-wp  ret-pa)
      (emit +insn-isb+)
      (emit +insn-eret+))

    (patch-b-ne b-not-ss *emit-pc*)
    (emit-park-count +shared-pa+ +off-fault-cnt+ +off-fault-esr+ (a64-mrs-esr-el2 11))))

(defun emit-el1 ()
  ;; Identity boot stub: record CurrentEL, enable split Stage-1 MMU
  (emit-at +el1-boot-pa+)
  (emit (a64-mrs-currentel 10))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-strw 10 11 +off-el1-cur+))
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 0 +va-el1-high+)
  (emit (a64-br 0))

  ;; High-VA EL1 setup: stack, VBAR_EL1, trigger TDA trap, drop to NS EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  ;; Trigger MDCR_EL2.TDA trap (EL1 -> EL2, EC=#x18, ESR=#x62240145)
  (emit (a64-mrs-mdscr-el1 10))

  (emit-imm64 0 +va-el0-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 +va-el0-code+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1 vector table: every slot must remain untouched (el1_cnt == 0)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (emit-park-count +va-shared+ +off-el1-cnt+ +off-el1-esr+ (a64-mrs-esr-el1 11))))

(defun emit-el0 ()
  ;; +0x00: x19 = +va-el0-shared+ (2 insns)
  (emit-at +el0-code-pa+)
  (emit-imm64 19 +va-el0-shared+)
  ;; +0x08: x23 = +va-el0-iso+ (2 insns) -> Stage-2 remaps IPA #x80030000 -> Host PA #x80050000
  (emit-imm64 23 +va-el0-iso+)
  ;; +0x10: MRS x20, PMCCNTR_EL0 -> traps to EL2 (TPM, EC=#x18), retried cleanly (> 0)
  (emit (a64-mrs-pmccntr-el0 20))
  ;; +0x14: STR w20, [x19, #off-pmccntr]
  (emit (a64-strw 20 19 +off-pmccntr+))
  ;; +0x18: MOV x24, #10
  (emit (a64-movz 24 10 0))
  ;; +0x1C: ADD x24, x24, #20 <-- HW Breakpoint (+va-el0-bp-pc+)
  (when (/= (- *emit-pc* +el0-code-pa+) #x1C)
    (error "BP offset mismatch: #x~X" (- *emit-pc* +el0-code-pa+)))
  (emit (a64-addx-imm 24 24 20))
  ;; +0x20: ADD x24, x24, #30
  (emit (a64-addx-imm 24 24 30))
  ;; +0x24: w22 = +wp-magic+ (2 insns)
  (emit-imm32 22 +wp-magic+)
  ;; +0x2C: STR w22, [x23, #0x80] <-- HW Store Watchpoint (+va-el0-wp-str+)
  (when (/= (- *emit-pc* +el0-code-pa+) #x2C)
    (error "WP offset mismatch: #x~X" (- *emit-pc* +el0-code-pa+)))
  (emit (a64-strw 22 23 +off-wp-data+))
  ;; +0x30: LDR w21, [x23, #0x80] <-- SW Step ELR (+va-el0-sw-pc+)
  (when (/= (- *emit-pc* +el0-code-pa+) #x30)
    (error "SW-step offset mismatch: #x~X" (- *emit-pc* +el0-code-pa+)))
  (emit (a64-ldrw 21 23 +off-wp-data+))
  ;; CRC32CX over +crc-dword+ with seed +crc-seed+
  (emit-imm32 26 +crc-seed+)
  (emit-imm64 25 +crc-dword+)
  (emit (a64-crc32cx 26 26 25))
  ;; 128-bit LDAXP/STLXP through Stage-2 remapped page (+va-el0-iso+ -> Host PA #x80050000)
  (emit (a64-ldaxp-64 27 28 23))
  (emit-imm64 27 +pair-lo+)
  (emit-imm64 28 +pair-hi+)
  (emit (a64-stlxp-64 25 27 28 23))
  ;; Store results & +done-mark+, then park
  (emit (a64-strw 24 19 +off-el0-x24+))
  (emit (a64-strw 21 19 +off-el0-x21+))
  (emit (a64-strw 26 19 +off-el0-crc+))
  (emit (a64-strw 25 19 +off-el0-stlx+))
  (emit-imm32 10 +done-mark+)
  (emit (a64-strw 10 19 +off-done+))
  (emit (a64-b 0)))

(defun test-horizon-el2-virt-debug-milestone ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (w32 +sysctr0-cntcr+ 1)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0)
    (w32 (+ +ipa-iso+ (* i 4)) 0)
    (w32 (+ +pa-vm1-host+ (* i 4)) 0))
  (build-page-tables)
  (emit-el3)
  (emit-el2)
  (emit-el1)
  (emit-el0)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc-base+ #x30) (logior #x100 0))
  (w32 (+ +pmc-base+ #x30) (logior #x100 15))
  (w32 (+ +pmc-base+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 16000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (sys.nx.soc::soc-advance 1)
             (ccplex-step)
             (setq steps (+ steps 1))))

  (when (/= (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
    (format t "DIAG el3=~D el2=~D el1=~D hp=~D tda=~D tpm=~D bp=~D wp=~D ss=~D el1c=~D el1e=#x~X fc=~D fe=#x~X mdcr=#x~X~%"
            (r32 (+ +shared-pa+ +off-el3-cur+))
            (r32 (+ +shared-pa+ +off-el2-cur+))
            (r32 (+ +shared-pa+ +off-el1-cur+))
            (r32 (+ +shared-pa+ +off-hp-irq-cnt+))
            (r32 (+ +shared-pa+ +off-tda-cnt+))
            (r32 (+ +shared-pa+ +off-tpm-cnt+))
            (r32 (+ +shared-pa+ +off-bp-cnt+))
            (r32 (+ +shared-pa+ +off-wp-cnt+))
            (r32 (+ +shared-pa+ +off-ss-cnt+))
            (r32 (+ +shared-pa+ +off-el1-cnt+))
            (r32 (+ +shared-pa+ +off-el1-esr+))
            (r32 (+ +shared-pa+ +off-fault-cnt+))
            (r32 (+ +shared-pa+ +off-fault-esr+))
            (r32 (+ +shared-pa+ +off-mdcr-read+))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+)))
         '(12 8 4))
  (let ((off (r64 (+ +shared-pa+ +off-cntvoff-rd+)))
        (p1  (r64 (+ +shared-pa+ +off-cntpct-1+)))
        (v   (r64 (+ +shared-pa+ +off-cntvct-el2+)))
        (p2  (r64 (+ +shared-pa+ +off-cntpct-2+))))
    (check "CNTVOFF_EL2 offset subtraction"
           (and (= off +cntvoff-val+)
                (<= (wrap64 (- p1 off)) v)
                (<= v (wrap64 (- p2 off))))
           t))
  (check "CNTHP_EL2 PPI 26 IRQ delivered in EL2h"
         (list (r32 (+ +shared-pa+ +off-hp-irq-cnt+))
               (r32 (+ +shared-pa+ +off-hp-intid+))
               (r32 (+ +shared-pa+ +off-hp-ctl+)))
         (list 1 +ppi-cnthp+ 5))
  (check "MDCR_EL2.TDA|TDE|TPM armed (#x340)"
         (r32 (+ +shared-pa+ +off-mdcr-read+)) +mdcr-tda-tde-tpm+)
  (check "EL1->EL2 TDA trap on MDSCR_EL1 (EC=#x18, ESR=#x62240145)"
         (list (r32 (+ +shared-pa+ +off-tda-cnt+))
               (r32 (+ +shared-pa+ +off-tda-esr+)))
         (list 1 +want-tda-esr+))
  (check "EL0->EL2 TPM trap on PMCCNTR_EL0 (EC=#x18, ESR=#x6230E69B)"
         (list (r32 (+ +shared-pa+ +off-tpm-cnt+))
               (r32 (+ +shared-pa+ +off-tpm-esr+))
               (> (r32 (+ +shared-pa+ +off-pmccntr+)) 0))
         (list 1 +want-tpm-el0-esr+ t))
  (check "EL2 HW Breakpoint trap (EC=#x30, ESR=#xC2000022, ELR=+0x1C)"
         (list (r32 (+ +shared-pa+ +off-bp-cnt+))
               (r32 (+ +shared-pa+ +off-bp-esr+))
               (r32 (+ +shared-pa+ +off-bp-elr+)))
         (list 1 +want-bp-esr+ +va-el0-bp-pc+))
  (check "EL2 HW Store Watchpoint trap (EC=#x34, FAR=VA, Host PA pre=0)"
         (list (r32 (+ +shared-pa+ +off-wp-cnt+))
               (r32 (+ +shared-pa+ +off-wp-esr+))
               (r32 (+ +shared-pa+ +off-wp-far+))
               (r32 (+ +shared-pa+ +off-wp-elr+))
               (r32 (+ +shared-pa+ +off-wp-pre+)))
         (list 1 +want-wp-str-esr+ +va-el0-wp-addr+ +va-el0-wp-str+ 0))
  (check "EL2 SW Step trap (EC=#x32, ESR=#xCB000022, ELR=+0x30)"
         (list (r32 (+ +shared-pa+ +off-ss-cnt+))
               (r32 (+ +shared-pa+ +off-ss-esr+))
               (r32 (+ +shared-pa+ +off-ss-elr+)))
         (list 1 +want-ss-esr+ +va-el0-sw-pc+))
  (check "EL1 received ZERO traps (el1_cnt=0, el1_esr=0)"
         (list (r32 (+ +shared-pa+ +off-el1-cnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0))
  (check "EL0 CRC32CX & arithmetic results"
         (list (r32 (+ +shared-pa+ +off-el0-x24+))
               (r32 (+ +shared-pa+ +off-el0-x21+))
               (r32 (+ +shared-pa+ +off-el0-crc+))
               (r32 (+ +shared-pa+ +off-el0-stlx+)))
         (list 60 +wp-magic+ +want-crc32cx+ 0))
  (check "Stage-2 remapped Host PA received writes, guest IPA stayed 0"
         (list (r32 (+ +ipa-iso+ 0))
               (r32 (+ +ipa-iso+ +off-wp-data+))
               (r32 (+ +pa-vm1-host+ +off-wp-data+))
               (r64 (+ +pa-vm1-host+ 0))
               (r64 (+ +pa-vm1-host+ 8)))
         (list 0 0 +wp-magic+ +pair-lo+ +pair-hi+))
  (check "zero unexpected EL2 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el2-virt-debug-milestone)
(format t "nx_ccplex_horizon_el2_virt_debug_milestone: all passed~%")
