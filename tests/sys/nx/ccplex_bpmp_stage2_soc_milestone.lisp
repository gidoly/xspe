;;;; ccplex_bpmp_stage2_soc_milestone.lisp - Milestone Slice 170: Unified
;;;;   Full-System Tegra X1 LLE Cold-Boot Milestone:
;;;;   1. BPMP (ARM7TDMI at IRAM #x40010000):
;;;;      - Writes handoff magic #xB1700001 to IRAM mailbox #x40020000.
;;;;      - Verifies IPATCH_SELECT (#x6001DC00) masks to #x00000FFF.
;;;;      - Runs FLOW_CTLR_RAM_REPAIR, powers up CRAIL/C0NC/CE0/CE1 via PMC.
;;;;      - Programs SB_AA64_RESET_LOW/HIGH and releases Dual-Core CCPLEX
;;;;        (Core 0 at #x7C010000, then Core 1 at #x7C010400 after Core 0
;;;;        signals #xC0E30170 in IRAM mailbox #x40020010).
;;;;      - Polls IRAM mailbox #x40020004 until #xD1700000, writes #xB170D00E
;;;;        to #x40020008, halts via FLOW_CTLR_HALT_COP_EVENTS, and parks.
;;;;   2. Dual-Core CCPLEX Secure EL3 -> NS EL2 Hypervisor (Stage-2 VMID=1 vs 2):
;;;;      - Core 0 reads BPMP handoff magic; both cores configure CNTFRQ_EL0,
;;;;        HCR_EL2.RW=1, SCR_EL3=#x501, banked GICv2 Group 1, and ERET to
;;;;        NS EL2h.
;;;;      - Core 0 (VMID=1) and Core 1 (VMID=2) map the EXACT SAME guest IPA
;;;;        #x80030000 to different Host PAs (#x80050000 vs #x80060000), plus
;;;;        shared Stage-2 Device RW mappings for IRAM, GICD/GICC, DC-A, TSEC,
;;;;        and GM20B.
;;;;   3. NS EL1 Horizon Kernel (4K Split MMU) -> NS EL0 Userland:
;;;;      - Core 0 & Core 1 EL0 write distinct markers (#xCAFE0170 vs #xBEEF0170)
;;;;        to the exact same VA #x80030000 (proving VMID isolation under BPMP
;;;;        cold-boot while guest IPA #x80030000 stays 0).
;;;;      - Core 0 EL0 invokes SVC #1 -> EL1 driver probes GM20B NV_PMC_BOOT_0
;;;;        (#x12B000A1), DC-A WINBUF_START_ADDR + DC_CMD_GENERAL_INCR_SYNCPT
;;;;        (Host1x syncpt 5), and TSEC FALCON_IDLESTATE (0) through BOTH
;;;;        Stage-1 (TTBR1) AND Stage-2 (VTTBR_EL2) translation.
;;;;      - Core 0 and Core 1 exchange a bidirectional GICv2 SGI IPI (SGI #1 /
;;;;        SGI #2), Core 0 releases BPMP via SVC #4, and both park cleanly.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-bpmp-stage2-soc-milestone
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-ccplex-bpmp-stage2-soc-milestone)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +iram-code+       #x40010000)
(defconstant +iram-lit+        #x40010800)
(defconstant +iram-mbox+       #x40020000)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)
(defconstant +dc-pa0+          #x54200000)
(defconstant +dc-pa2+          #x54202000)
(defconstant +tsec-pa1+        #x54501000)
(defconstant +gm20b-p0-pa+     #x57000000)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C200)
(defconstant +ipatch-sel+      #x6001DC00)
(defconstant +pmc-base+        #x7000E400)

;; TZRAM boot entries (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +tzram-c1+        #x7C010400)

;; EL2 pages (identity PA, MMU off in EL2)
(defconstant +el2-c0-entry+    #x80001000)
(defconstant +el2-c1-entry+    #x80001400)
(defconstant +vbar-el2-pa+     #x80002000)
(defconstant +sp-el2-c0+       #x80004000)
(defconstant +sp-el2-c1+       #x80004800)

;; Guest RAM pages (VA == IPA in TTBR0; identity IPA == Host PA except +ipa-iso+)
(defconstant +shared-pa+       #x80010000)
(defconstant +el1-c0-boot+     #x80011000)
(defconstant +el1-c1-boot+     #x80011400)
(defconstant +vbar-el1-pa+     #x80012000)
(defconstant +el1-svc-pa+      #x80013000)
(defconstant +sp-el1-c0+       #x80013800)
(defconstant +sp-el1-c1+       #x80014000)
(defconstant +el1-irq-pa+      #x80014400)
(defconstant +el0-c0-code+     #x80015000)
(defconstant +el0-c1-code+     #x80015400)
(defconstant +el0-c0-stk+      #x80016000)
(defconstant +el0-c0-stk-top+  #x80016800)
(defconstant +el0-c1-stk-top+  #x80017000)

;; Stage-1 4K split page tables (TTBR0_EL1 + TTBR1_EL1)
(defconstant +s1-t0-l1+        #x80020000)
(defconstant +s1-t0-l2-dev+    #x80021000)
(defconstant +s1-t0-l3-dev+    #x80022000)
(defconstant +s1-t0-l2-ram+    #x80023000)
(defconstant +s1-t0-l3-ram+    #x80024000)
(defconstant +s1-t1-l1+        #x80028000)
(defconstant +s1-t1-l2+        #x80029000)
(defconstant +s1-t1-l3+        #x8002A000)

;; Shared guest IPA & distinct per-VMID Host PAs
(defconstant +ipa-iso+         #x80030000)
(defconstant +pa-vm1-host+     #x80050000)
(defconstant +pa-vm2-host+     #x80060000)

;; Stage-2 page tables for VMID 1 (Core 0) and VMID 2 (Core 1)
(defconstant +s2-vm1-l1+       #x80200000)
(defconstant +s2-vm1-l2+       #x80201000)
(defconstant +s2-vm1-l3+       #x80202000)
(defconstant +s2-vm2-l1+       #x80210000)
(defconstant +s2-vm2-l2+       #x80211000)
(defconstant +s2-vm2-l3+       #x80212000)

;; Shared Stage-2 L2/L3 device tables covering #x40000000..#x7FFFFFFF
(defconstant +s2-l2-dev+       #x80230000)
(defconstant +s2-l3-iram+      #x80231000) ; L2[#x00] -> #x40020000 (L3[#x20])
(defconstant +s2-l3-gic+       #x80232000) ; L2[#x80] -> #x50041000/42000 (L3[#x41/#x42])
(defconstant +s2-l3-dca+       #x80233000) ; L2[#xA1] -> #x54200000/2000 (L3[#x00/#x02])
(defconstant +s2-l3-tsec+      #x80234000) ; L2[#xA2] -> #x54501000 (L3[#x101])
(defconstant +s2-l3-gpu+       #x80235000) ; L2[#xB8] -> #x57000000 (L3[#x00])

;; VTTBR_EL2 values: VMID in bits [55:48] | BADDR
(defconstant +vttbr-vm1+       #x0001000080200000)
(defconstant +vttbr-vm2+       #x0002000080210000)

;; TTBR1_EL1 virtual addresses for Stage-1 -> Stage-2 SoC MMIO (unique slots #x21..#x25)
(defconstant +va-gm20b-p0+     #xFFFFFFFF80021000)
(defconstant +va-dc0+          #xFFFFFFFF80022000)
(defconstant +va-dc2+          #xFFFFFFFF80023000)
(defconstant +va-tsec+         #xFFFFFFFF80024000)
(defconstant +va-iram-mbox+    #xFFFFFFFF80025000)

;; Descriptor attributes (4 KiB granule)
(defconstant +pte-table+       #x003)
(defconstant +s1-priv-rw+      #x703) ; AF=1, SH=3, AP=00, AttrIndx=0 (Normal WB)
(defconstant +s1-priv-dev+     #x707) ; AF=1, SH=3, AP=00, AttrIndx=1 (Device)
(defconstant +s1-el0-rw+       #x743) ; AF=1, SH=3, AP=01, AttrIndx=0 (Normal WB)
(defconstant +s2-rw+           #x7FF) ; AF=1, SH=3, S2AP=11, MemAttr=#xF (Normal WB)
(defconstant +s2-dev-rw+       #x7C3) ; AF=1, SH=3, S2AP=11, MemAttr=#x0 (Device)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +scr-el3-ns+      #x00000501)         ; RW | HCE | NS
(defconstant +hcr-el2-rw+      #x80000000)         ; RW=1
(defconstant +hcr-el2-rw-vm+   #x80000001)         ; RW=1 | VM=1
(defconstant +vtcr-el2-4k+     #x0000000000043059) ; PS=4, TG0=0(4K), SH0=3, SL0=1(L1), T0SZ=25
(defconstant +tcr-el1-split+   #x0000000480190019) ; IPS=4, TG1=2(4K), TG0=0(4K), T0SZ=25, T1SZ=25
(defconstant +mair-el1-val+    #x00000000000000FF) ; Attr0=#xFF (WBWA), Attr1=#x00 (Device)
(defconstant +sctlr-on+        #x00001005)         ; M=1 | C=1 | I=1
(defconstant +spsr-el2h-unmk+  #x00000009)         ; EL2h, DAIF clear
(defconstant +spsr-el1h-unmk+  #x00000005)         ; EL1h, DAIF clear
(defconstant +spsr-el0t-unmk+  #x00000000)         ; EL0t, DAIF clear

;; SoC register offsets
(defconstant +dc-gen-syncpt+   #x000)
(defconstant +dc-win-hdr+      #x108)
(defconstant +dc2-winbuf-addr+ #x000)
(defconstant +flc-idlestate+   #x04C)

;; GICv2 SGI IDs
(defconstant +sgi-1+           1)
(defconstant +sgi-2+           2)

;; Sentinels
(defconstant +bpmp-handoff+    #xB1700001)
(defconstant +bpmp-done+       #xB170D00E)
(defconstant +c0-el3-rdy+      #xC0E30170)
(defconstant +el0-done-mbox+   #xD1700000)
(defconstant +val-vm1+         #xCAFE0170)
(defconstant +val-vm2+         #xBEEF0170)
(defconstant +want-gm20b-boot0+     #x12B000A1)
(defconstant +dc-winbuf-val+   #x82000000)
(defconstant +done-c0+         #xD1700001)
(defconstant +done-c1+         #xD1700002)

;; Shared RAM mailbox offsets
(defconstant +off-el3-handoff+ #x00)
(defconstant +off-c0-el2-cur+  #x04)
(defconstant +off-c1-el2-cur+  #x08)
(defconstant +off-c0-el1-cur+  #x0C)
(defconstant +off-c1-el1-cur+  #x10)
(defconstant +off-c0-p1-rdy+   #x14)
(defconstant +off-c1-p1-rdy+   #x18)
(defconstant +off-c0-vm1-rd+   #x1C)
(defconstant +off-c1-vm2-rd+   #x20)
(defconstant +off-gpu-boot0+   #x24)
(defconstant +off-dc-winbuf+   #x28)
(defconstant +off-tsec-idle+   #x2C)
(defconstant +off-soc-svc-cnt+ #x30)
(defconstant +off-c1-sgi1+     #x34)
(defconstant +off-c1-sgi1-iar+ #x38)
(defconstant +off-c0-sgi2+     #x3C)
(defconstant +off-c0-sgi2-iar+ #x40)
(defconstant +off-c0-done+     #x44)
(defconstant +off-c1-done+     #x48)
(defconstant +off-el2-fcnt+    #x4C)
(defconstant +off-el2-esr+     #x50)
(defconstant +off-el1-fcnt+    #x54)
(defconstant +off-el1-esr+     #x58)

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

;; ARM7TDMI instruction encoders (BPMP)
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-cmp (rn rm)
  (declare (type u32 rn rm))
  (logior #xE1500000 (ash rn 16) rm))
(defun arm-b-ne-to (from target)
  (declare (type u64 from target))
  (logior #x1A000000 (logand (ash (- target (+ from 8)) -2) #xFFFFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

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
(defun a64-cmpw-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmpw-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-lsrw-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-andw-ffff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12003C00 (ash rn 5) rd))
(defun a64-andw-3ff (rd rn)
  (declare (type u32 rd rn))
  (logior #x12002400 (ash rn 5) rd))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt) (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-currentel (rt)  (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)     (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-scr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)   (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-vbar-el2 (rt)   (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-vttbr-el2 (rt)  (declare (type u32 rt)) (logior #xD51C2100 rt))
(defun a64-msr-vtcr-el2 (rt)   (declare (type u32 rt)) (logior #xD51C2140 rt))
(defun a64-msr-spsr-el2 (rt)   (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-esr-el2 (rt)    (declare (type u32 rt)) (logior #xD53C5200 rt))
(defun a64-msr-vbar-el1 (rt)   (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)   (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)    (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)   (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)  (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)    (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)  (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-tlbi-vmalls12e1is+ #xD50C83DF)
(defconstant +insn-tlbi-vmalle1+      #xD508871F)
(defconstant +insn-dsb-ish+           #xD5033B9F)
(defconstant +insn-isb+               #xD5033FDF)
(defconstant +insn-eret+              #xD69F03E0)
(defconstant +insn-svc-1+             #xD4000021)
(defconstant +insn-svc-2+             #xD4000041)
(defconstant +insn-svc-3+             #xD4000061)
(defconstant +insn-svc-4+             #xD4000081)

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

(defun patch-b-eq (at target)
  (declare (type u64 at target))
  (w32 at (a64-b-eq (ash (- target at) -2))))

(defun patch-b-ne (at target)
  (declare (type u64 at target))
  (w32 at (a64-b-ne (ash (- target at) -2))))

(defun emit-wait-eq (base-reg off want)
  "Spin until *(u32*)(base-reg + off) == want using x22 (and x20 if want > #xFFF)."
  (declare (type u32 base-reg off want))
  (when (> want #xFFF)
    (emit-imm32 20 want))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 22 base-reg off))
    (if (> want #xFFF)
        (emit (a64-cmpw-reg 22 20))
        (emit (a64-cmpw-imm 22 want)))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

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

;; Stage 1: BPMP ARM7TDMI cold-boot in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list +iram-mbox+                      ; 0: IRAM mbox +0 (handoff)
                       +bpmp-handoff+                   ; 1: #xB1700001
                       +ipatch-sel+                     ; 2: IPATCH_SELECT (#x6001DC00)
                       #x0000FFFF                       ; 3: mask probe write
                       (+ +iram-mbox+ #x0C)             ; 4: IRAM mbox +C (IPATCH readback)
                       (+ +flow+ #x40)                  ; 5: FLOW_CTLR_RAM_REPAIR
                       1                                ; 6: 1
                       (+ +pmc-base+ #x30)              ; 7: PMC_PWRGATE_TOGGLE
                       #x100                            ; 8: CRAIL
                       #x10F                            ; 9: C0NC
                       #x10E                            ; 10: CE0
                       #x109                            ; 11: CE1
                       (+ +sb+ #x30)                    ; 12: SB_AA64_RESET_LOW
                       (logior +tzram-c0+ 1)            ; 13: Core 0 TZRAM | 1
                       (+ +sb+ #x34)                    ; 14: SB_AA64_RESET_HIGH
                       0                                ; 15: 0
                       (+ +car+ #x454)                  ; 16: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 17: release CPU0
                       (+ +iram-mbox+ #x10)             ; 18: IRAM mbox +10 (Core 0 EL3 ready)
                       +c0-el3-rdy+                     ; 19: #xC0E30170
                       (logior +tzram-c1+ 1)            ; 20: Core 1 TZRAM | 1
                       (logior 2 (ash 1 17) (ash 1 29)) ; 21: release CPU1
                       (+ +iram-mbox+ #x04)             ; 22: IRAM mbox +4 (EL0 done)
                       +el0-done-mbox+                  ; 23: #xD1700000
                       (+ +iram-mbox+ #x08)             ; 24: IRAM mbox +8 (BPMP done)
                       +bpmp-done+                      ; 25: #xB170D00E
                       (+ +flow+ #x04)                  ; 26: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 27: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800)
  (emit #xE3A00101)                     ; MOV R0, #0x40000000
  (emit #xE3800801)                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                     ; ORR R0, R0, #0x00000800
  ;; Publish BPMP handoff magic
  (emit-bpmp-store-lit 0 1)             ; *#x40020000 = #xB1700001
  ;; Verify IPATCH_SELECT masks to 12 slots (#x00000FFF)
  (emit-bpmp-store-lit 2 3)             ; IPATCH_SELECT = #x0000FFFF
  (emit (arm-ldr 1 0 (* 4 2)))
  (emit (arm-ldr 2 1 0))                ; read back IPATCH_SELECT
  (emit (arm-ldr 3 0 (* 4 4)))
  (emit (arm-str 2 3 0))                ; *#x4002000C = IPATCH_SELECT readback
  ;; RAM repair & powergate CRAIL/C0NC/CE0/CE1
  (emit-bpmp-store-lit 5 6)             ; FLOW_CTLR_RAM_REPAIR = 1
  (emit-bpmp-store-lit 7 8)             ; CRAIL
  (emit-bpmp-store-lit 7 9)             ; C0NC
  (emit-bpmp-store-lit 7 10)            ; CE0
  (emit-bpmp-store-lit 7 11)            ; CE1
  ;; Release CCPLEX Core 0
  (emit-bpmp-store-lit 12 13)           ; SB_AA64_RESET_LOW = +tzram-c0+ | 1
  (emit-bpmp-store-lit 14 15)           ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 16 17)           ; CAR release Core 0
  ;; Wait until Core 0 finishes EL3 setup (avoids SB_AA64_RESET_LOW race)
  (emit (arm-ldr 1 0 (* 4 18)))         ; R1 = #x40020010
  (emit (arm-ldr 3 0 (* 4 19)))         ; R3 = #xC0E30170
  (let ((wait-c0 *emit-pc*))
    (declare (type u64 wait-c0))
    (emit (arm-ldr 2 1 0))
    (emit (arm-cmp 2 3))
    (emit (arm-b-ne-to *emit-pc* wait-c0)))
  ;; Release CCPLEX Core 1
  (emit-bpmp-store-lit 12 20)           ; SB_AA64_RESET_LOW = +tzram-c1+ | 1
  (emit-bpmp-store-lit 14 15)           ; SB_AA64_RESET_HIGH = 0
  (emit-bpmp-store-lit 16 21)           ; CAR release Core 1
  ;; Poll IRAM mailbox +4 until CCPLEX signals completion (#xD1700000)
  (emit (arm-ldr 1 0 (* 4 22)))         ; R1 = #x40020004
  (emit (arm-ldr 3 0 (* 4 23)))         ; R3 = #xD1700000
  (let ((poll-done *emit-pc*))
    (declare (type u64 poll-done))
    (emit (arm-ldr 2 1 0))
    (emit (arm-cmp 2 3))
    (emit (arm-b-ne-to *emit-pc* poll-done)))
  ;; Write BPMP completion marker, halt COP, park
  (emit-bpmp-store-lit 24 25)           ; *#x40020008 = #xB170D00E
  (emit-bpmp-store-lit 26 27)           ; FLOW_CTLR_HALT_COP_EVENTS = #x40000000
  (emit +arm-b-self+))

(defun clear-table (base)
  (declare (type u64 base))
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ base (* i 8)) 0)))

(defun build-s2-vm-tables (l1 l2 l3 host-pa)
  (declare (type u64 l1 l2 l3 host-pa))
  (clear-table l1)
  (clear-table l2)
  (clear-table l3)
  ;; L1[1] -> shared SoC device L2; L1[2] -> VM RAM L2 -> L3
  (w64 (+ l1 (* 1 8)) (logior +s2-l2-dev+ +pte-table+))
  (w64 (+ l1 (* 2 8)) (logior l2 +pte-table+))
  (w64 (+ l2 (* 0 8)) (logior l3 +pte-table+))
  ;; Identity-map guest RAM & Stage-1 page tables (#x80010000..#x8002AFFF)
  (loop for pg from #x10 to #x2A do
    (w64 (+ l3 (* pg 8)) (logior #x80000000 (ash pg 12) +s2-rw+)))
  ;; Remap shared guest IPA #x80030000 -> VM-specific Host PA
  (w64 (+ l3 (* #x30 8)) (logior host-pa +s2-rw+)))

(defun build-tables ()
  (dolist (tb (list +s1-t0-l1+ +s1-t0-l2-dev+ +s1-t0-l3-dev+ +s1-t0-l2-ram+ +s1-t0-l3-ram+
                    +s1-t1-l1+ +s1-t1-l2+ +s1-t1-l3+
                    +s2-l2-dev+ +s2-l3-iram+ +s2-l3-gic+ +s2-l3-dca+ +s2-l3-tsec+ +s2-l3-gpu+))
    (clear-table tb))

  ;; Stage-1 TTBR0: L1[1] -> GICv2 device L2[#x80] -> L3[#x41/#x42] (slots #x01/#x02)
  (w64 (+ +s1-t0-l1+ (* 1 8)) (logior +s1-t0-l2-dev+ +pte-table+))
  (w64 (+ +s1-t0-l2-dev+ (* #x80 8)) (logior +s1-t0-l3-dev+ +pte-table+))
  (w64 (+ +s1-t0-l3-dev+ (* #x41 8)) (logior +gicd+ +s1-priv-dev+))
  (w64 (+ +s1-t0-l3-dev+ (* #x42 8)) (logior +gicc+ +s1-priv-dev+))

  ;; Stage-1 TTBR0: L1[2] -> RAM L2[0] -> L3 (slots #x10..#x16, #x30)
  (w64 (+ +s1-t0-l1+ (* 2 8)) (logior +s1-t0-l2-ram+ +pte-table+))
  (w64 (+ +s1-t0-l2-ram+ (* 0 8)) (logior +s1-t0-l3-ram+ +pte-table+))
  (w64 (+ +s1-t0-l3-ram+ (* #x10 8)) (logior +shared-pa+ +s1-el0-rw+))
  (w64 (+ +s1-t0-l3-ram+ (* #x11 8)) (logior +el1-c0-boot+ +s1-priv-rw+))
  (w64 (+ +s1-t0-l3-ram+ (* #x12 8)) (logior +vbar-el1-pa+ +s1-priv-rw+))
  (w64 (+ +s1-t0-l3-ram+ (* #x13 8)) (logior +el1-svc-pa+ +s1-priv-rw+))
  (w64 (+ +s1-t0-l3-ram+ (* #x14 8)) (logior #x80014000 +s1-priv-rw+))
  (w64 (+ +s1-t0-l3-ram+ (* #x15 8)) (logior +el0-c0-code+ +s1-el0-rw+))
  (w64 (+ +s1-t0-l3-ram+ (* #x16 8)) (logior +el0-c0-stk+ +s1-el0-rw+))
  ;; Both cores map the exact same VA #x80030000 -> IPA #x80030000 (EL0 RW)
  (w64 (+ +s1-t0-l3-ram+ (* #x30 8)) (logior +ipa-iso+ +s1-el0-rw+))

  ;; Stage-1 TTBR1: VA #xFFFFFFFF_80021000..#xFFFFFFFF_80025000 (unique slots #x21..#x25)
  ;; Output of Stage-1 is guest IPA, translated again by Stage-2 VTTBR_EL2.
  (w64 (+ +s1-t1-l1+ (* #x1FE 8)) (logior +s1-t1-l2+ +pte-table+))
  (w64 (+ +s1-t1-l2+ (* 0 8))     (logior +s1-t1-l3+ +pte-table+))
  (w64 (+ +s1-t1-l3+ (* #x21 8))  (logior +gm20b-p0-pa+ +s1-priv-dev+))
  (w64 (+ +s1-t1-l3+ (* #x22 8))  (logior +dc-pa0+      +s1-priv-dev+))
  (w64 (+ +s1-t1-l3+ (* #x23 8))  (logior +dc-pa2+      +s1-priv-dev+))
  (w64 (+ +s1-t1-l3+ (* #x24 8))  (logior +tsec-pa1+    +s1-priv-dev+))
  (w64 (+ +s1-t1-l3+ (* #x25 8))  (logior +iram-mbox+   +s1-priv-dev+))

  ;; Shared Stage-2 Device RW tables (#x40000000..#x7FFFFFFF)
  (w64 (+ +s2-l2-dev+ (* #x00 8)) (logior +s2-l3-iram+ +pte-table+))
  (w64 (+ +s2-l3-iram+ (* #x20 8)) (logior +iram-mbox+ +s2-dev-rw+))
  (w64 (+ +s2-l2-dev+ (* #x80 8)) (logior +s2-l3-gic+ +pte-table+))
  (w64 (+ +s2-l3-gic+ (* #x41 8)) (logior +gicd+ +s2-dev-rw+))
  (w64 (+ +s2-l3-gic+ (* #x42 8)) (logior +gicc+ +s2-dev-rw+))
  (w64 (+ +s2-l2-dev+ (* #xA1 8)) (logior +s2-l3-dca+ +pte-table+))
  (w64 (+ +s2-l3-dca+ (* #x00 8)) (logior +dc-pa0+ +s2-dev-rw+))
  (w64 (+ +s2-l3-dca+ (* #x02 8)) (logior +dc-pa2+ +s2-dev-rw+))
  (w64 (+ +s2-l2-dev+ (* #xA2 8)) (logior +s2-l3-tsec+ +pte-table+))
  (w64 (+ +s2-l3-tsec+ (* #x101 8)) (logior +tsec-pa1+ +s2-dev-rw+))
  (w64 (+ +s2-l2-dev+ (* #xB8 8)) (logior +s2-l3-gpu+ +pte-table+))
  (w64 (+ +s2-l3-gpu+ (* #x00 8)) (logior +gm20b-p0-pa+ +s2-dev-rw+))

  ;; Distinct Stage-2 tables for VMID 1 (Core 0) and VMID 2 (Core 1)
  (build-s2-vm-tables +s2-vm1-l1+ +s2-vm1-l2+ +s2-vm1-l3+ +pa-vm1-host+)
  (build-s2-vm-tables +s2-vm2-l1+ +s2-vm2-l2+ +s2-vm2-l3+ +pa-vm2-host+))

(defun emit-el3-core (entry-pa el2-entry-pa is-core0)
  (declare (type u64 entry-pa el2-entry-pa) (type boolean is-core0))
  (emit-at entry-pa)
  (when is-core0
    ;; Save BPMP handoff magic from IRAM mailbox #x40020000
    (emit-imm32 8 +iram-mbox+)
    (emit (a64-ldrw 9 8 0))
    (emit-imm32 10 +shared-pa+)
    (emit (a64-strw 9 10 +off-el3-handoff+)))
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  ;; Configure banked GICv2 Group 1 so NS EL1h can enable/send SGIs
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))           ; GICD_IGROUPR0 = 0xFFFFFFFF
  (when is-core0
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000)))        ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 8 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  (when is-core0
    ;; Signal BPMP that Core 0 EL3 setup is done so BPMP releases Core 1
    (emit-imm32 8 (+ +iram-mbox+ #x10))
    (emit-imm32 9 +c0-el3-rdy+)
    (emit (a64-strw 9 8 0))
    (emit +insn-dsb-ish+))
  (emit +insn-isb+)
  ;; Drop to NS EL2h
  (emit-imm32 0 +spsr-el2h-unmk+)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 el2-entry-pa)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-eret+))

(defun emit-el2-core (entry-pa sp-pa vttbr-val el2-off el1-entry-pa)
  (declare (type u64 entry-pa sp-pa vttbr-val el1-entry-pa) (type u32 el2-off))
  (emit-at entry-pa)
  (emit-imm32 0 sp-pa)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 0))
  ;; Record EL2 CurrentEL (= 8)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 1 el2-off))
  ;; Configure per-core Stage-2 MMU with distinct VMID & table
  (emit-imm64 0 +vtcr-el2-4k+)
  (emit (a64-msr-vtcr-el2 0))
  (emit-imm64 0 vttbr-val)
  (emit (a64-msr-vttbr-el2 0))
  (emit-imm32 0 +hcr-el2-rw-vm+)
  (emit (a64-msr-hcr-el2 0))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-vmalls12e1is+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  ;; Drop to NS EL1h
  (emit-imm32 0 +spsr-el1h-unmk+)
  (emit (a64-msr-spsr-el2 0))
  (emit-imm32 0 el1-entry-pa)
  (emit (a64-msr-elr-el2 0))
  (emit +insn-eret+))

(defun emit-el2-vectors ()
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el2-pa+ (* slot #x80)))
    (emit-imm32 10 +shared-pa+)
    (emit (a64-ldrw 11 10 +off-el2-fcnt+))
    (emit (a64-addw-imm 11 11 1))
    (emit (a64-strw 11 10 +off-el2-fcnt+))
    (emit (a64-mrs-esr-el2 11))
    (emit (a64-strw 11 10 +off-el2-esr+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))))

(defun emit-el1-core (entry-pa sp-pa el1-off el0-stk-top el0-entry-pa)
  (declare (type u64 entry-pa sp-pa el0-stk-top el0-entry-pa) (type u32 el1-off))
  (emit-at entry-pa)
  (emit-imm32 0 sp-pa)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-el1-pa+)
  (emit (a64-msr-vbar-el1 0))
  ;; Enable banked SGI #1 and SGI #2 in GICD_ISENABLER0
  (emit-imm32 1 +gicd+)
  (emit-imm32 0 (logior (ash 1 +sgi-1+) (ash 1 +sgi-2+)))
  (emit (a64-strw 0 1 #x100))
  ;; Record EL1 CurrentEL (= 4)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-mrs-currentel 0))
  (emit (a64-strw 0 1 el1-off))
  ;; Enable 4K split Stage-1 MMU (TTBR0_EL1 + TTBR1_EL1)
  (emit-imm64 0 +mair-el1-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-el1-split+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm32 0 +s1-t0-l1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm32 0 +s1-t1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-vmalle1+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  ;; Drop to NS EL0t with IRQ unmasked
  (emit-imm32 0 el0-stk-top)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 +spsr-el0t-unmk+)
  (emit (a64-msr-spsr-el1 0))
  (emit-imm32 0 el0-entry-pa)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-eret+))

(defun emit-el1-vectors-and-handlers ()
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (cond ((= slot 8)                   ; +0x400: Lower-EL AArch64 Sync (SVC)
           (emit (a64-b (ash (- +el1-svc-pa+ *emit-pc*) -2))))
          ((or (= slot 5) (= slot 9))   ; +0x280 / +0x480: IRQ
           (emit (a64-b (ash (- +el1-irq-pa+ *emit-pc*) -2))))
          (t
           (emit-imm32 10 +shared-pa+)
           (emit (a64-ldrw 11 10 +off-el1-fcnt+))
           (emit (a64-addw-imm 11 11 1))
           (emit (a64-strw 11 10 +off-el1-fcnt+))
           (emit (a64-mrs-esr-el1 11))
           (emit (a64-strw 11 10 +off-el1-esr+))
           (emit +insn-dsb-ish+)
           (emit (a64-b 0)))))

  ;; EL1 SVC handler (uses x10..x15; never unmasks IRQ before ERET)
  (let (br-bad br-svc1 br-svc2 br-svc3 br-svc4
        lbl-fault lbl-svc1 lbl-svc2 lbl-svc3 lbl-svc4)
    (emit-at +el1-svc-pa+)
    (emit-imm32 10 +shared-pa+)
    (emit-imm32 14 +gicd+)
    (emit (a64-mrs-esr-el1 11))
    (emit (a64-lsrw-26 12 11))
    (emit (a64-cmpw-imm 12 #x15))       ; EC = SVC from AArch64
    (setq br-bad *emit-pc*) (emit 0)
    (emit (a64-andw-ffff 12 11))
    (emit (a64-cmpw-imm 12 1))
    (setq br-svc1 *emit-pc*) (emit 0)
    (emit (a64-cmpw-imm 12 2))
    (setq br-svc2 *emit-pc*) (emit 0)
    (emit (a64-cmpw-imm 12 3))
    (setq br-svc3 *emit-pc*) (emit 0)
    (emit (a64-cmpw-imm 12 4))
    (setq br-svc4 *emit-pc*) (emit 0)
    ;; Unexpected sync exception
    (setq lbl-fault *emit-pc*)
    (emit (a64-ldrw 12 10 +off-el1-fcnt+))
    (emit (a64-addw-imm 12 12 1))
    (emit (a64-strw 12 10 +off-el1-fcnt+))
    (emit (a64-strw 11 10 +off-el1-esr+))
    (emit +insn-dsb-ish+)
    (emit (a64-b 0))
    ;; SVC #1 (Core 0): probe GM20B, DC-A, and TSEC via Stage-1 TTBR1 + Stage-2
    (setq lbl-svc1 *emit-pc*)
    ;; GM20B NV_PMC_BOOT_0 (#x12B000A1)
    (emit-imm64 15 +va-gm20b-p0+)
    (emit (a64-ldrw 13 15 0))
    (emit (a64-strw 13 10 +off-gpu-boot0+))
    ;; DC-A WIN_HEADER (#x10), WINBUF_START_ADDR (#x82000000), GENERAL_INCR_SYNCPT (5)
    (emit-imm64 15 +va-dc0+)
    (emit-imm32 13 #x10)
    (emit (a64-strw 13 15 +dc-win-hdr+))
    (emit-imm64 15 +va-dc2+)
    (emit-imm32 13 +dc-winbuf-val+)
    (emit (a64-strw 13 15 +dc2-winbuf-addr+))
    (emit (a64-ldrw 13 15 +dc2-winbuf-addr+))
    (emit (a64-strw 13 10 +off-dc-winbuf+))
    (emit-imm64 15 +va-dc0+)
    (emit-imm32 13 5)
    (emit (a64-strw 13 15 +dc-gen-syncpt+))
    ;; TSEC FALCON_IDLESTATE (0)
    (emit-imm64 15 +va-tsec+)
    (emit (a64-ldrw 13 15 +flc-idlestate+))
    (emit (a64-strw 13 10 +off-tsec-idle+))
    (emit (a64-ldrw 13 10 +off-soc-svc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 10 +off-soc-svc-cnt+))
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)
    ;; SVC #2 (Core 0): send GICv2 SGI #1 to Core 1
    (setq lbl-svc2 *emit-pc*)
    (emit-imm32 13 (logior (ash 2 16) +sgi-1+))
    (emit (a64-strw 13 14 #xF00))       ; GICD_SGIR
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)
    ;; SVC #3 (Core 1): send GICv2 SGI #2 back to Core 0
    (setq lbl-svc3 *emit-pc*)
    (emit-imm32 13 (logior (ash 1 16) +sgi-2+))
    (emit (a64-strw 13 14 #xF00))       ; GICD_SGIR
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)
    ;; SVC #4 (Core 0): write #xD1700000 to IRAM mailbox +4 via TTBR1+Stage-2
    (setq lbl-svc4 *emit-pc*)
    (emit-imm64 15 +va-iram-mbox+)
    (emit-imm32 13 +el0-done-mbox+)
    (emit (a64-strw 13 15 #x04))
    (emit +insn-dsb-ish+)
    (emit +insn-eret+)
    (patch-b-ne br-bad lbl-fault)
    (patch-b-eq br-svc1 lbl-svc1)
    (patch-b-eq br-svc2 lbl-svc2)
    (patch-b-eq br-svc3 lbl-svc3)
    (patch-b-eq br-svc4 lbl-svc4))

  ;; EL1 IRQ handler (uses x10..x14)
  (let (br-spur br-sgi1 br-sgi2 br-eoir1 br-eoir2 lbl-sgi1 lbl-sgi2 lbl-eoir lbl-done)
    (emit-at +el1-irq-pa+)
    (emit-imm32 10 +gicc+)
    (emit-imm32 14 +shared-pa+)
    (emit (a64-ldrw 11 10 #x00C))       ; GICC_IAR
    (emit (a64-cmpw-imm 11 1023))       ; spurious check
    (setq br-spur *emit-pc*) (emit 0)
    (emit (a64-andw-3ff 12 11))
    (emit (a64-cmpw-imm 12 +sgi-1+))
    (setq br-sgi1 *emit-pc*) (emit 0)
    (emit (a64-cmpw-imm 12 +sgi-2+))
    (setq br-sgi2 *emit-pc*) (emit 0)
    (setq br-eoir1 *emit-pc*) (emit 0)
    ;; SGI #1 on Core 1
    (setq lbl-sgi1 *emit-pc*)
    (emit (a64-strw 11 14 +off-c1-sgi1-iar+))
    (emit (a64-ldrw 13 14 +off-c1-sgi1+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 14 +off-c1-sgi1+))
    (setq br-eoir2 *emit-pc*) (emit 0)
    ;; SGI #2 on Core 0
    (setq lbl-sgi2 *emit-pc*)
    (emit (a64-strw 11 14 +off-c0-sgi2-iar+))
    (emit (a64-ldrw 13 14 +off-c0-sgi2+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 14 +off-c0-sgi2+))
    ;; EOIR & return
    (setq lbl-eoir *emit-pc*)
    (emit (a64-strw 11 10 #x010))       ; GICC_EOIR
    (emit +insn-dsb-ish+)
    (setq lbl-done *emit-pc*)
    (emit +insn-eret+)
    (patch-b-eq br-spur lbl-done)
    (patch-b-eq br-sgi1 lbl-sgi1)
    (patch-b-eq br-sgi2 lbl-sgi2)
    (patch-b-eq br-eoir1 lbl-eoir)
    (patch-b-eq br-eoir2 lbl-eoir)))

(defun emit-el0-c0 ()
  ;; Uses only x19..x22 (never MRS CurrentEL at EL0)
  (emit-at +el0-c0-code+)
  (emit-imm32 19 +shared-pa+)
  (emit-imm32 21 +ipa-iso+)
  ;; Phase 1: write VMID=1 marker to VA #x80030000 (-> Host PA #x80050000)
  (emit-imm32 20 +val-vm1+)
  (emit (a64-strw 20 21 0))
  (emit +insn-dsb-ish+)
  (emit-imm32 20 1)
  (emit (a64-strw 20 19 +off-c0-p1-rdy+))
  (emit +insn-dsb-ish+)
  (emit-wait-eq 19 +off-c1-p1-rdy+ 1)
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-c0-vm1-rd+))
  ;; Phase 2: invoke SVC #1 -> EL1 probes GM20B, DC-A, TSEC through Stage-1 + Stage-2
  (emit +insn-svc-1+)
  ;; Phase 3: send SGI #1 to Core 1 via SVC #2, wait for SGI #2 reply
  (emit +insn-svc-2+)
  (emit-wait-eq 19 +off-c0-sgi2+ 1)
  ;; Phase 4: mark Core 0 done, wait for Core 1 done, release BPMP via SVC #4
  (emit-imm32 20 +done-c0+)
  (emit (a64-strw 20 19 +off-c0-done+))
  (emit +insn-dsb-ish+)
  (emit-wait-eq 19 +off-c1-done+ +done-c1+)
  (emit +insn-svc-4+)
  (emit (a64-b 0)))

(defun emit-el0-c1 ()
  ;; Uses only x19..x22 (never MRS CurrentEL at EL0)
  (emit-at +el0-c1-code+)
  (emit-imm32 19 +shared-pa+)
  (emit-imm32 21 +ipa-iso+)
  ;; Phase 1: write VMID=2 marker to exact same VA #x80030000 (-> Host PA #x80060000)
  (emit-imm32 20 +val-vm2+)
  (emit (a64-strw 20 21 0))
  (emit +insn-dsb-ish+)
  (emit-imm32 20 1)
  (emit (a64-strw 20 19 +off-c1-p1-rdy+))
  (emit +insn-dsb-ish+)
  (emit-wait-eq 19 +off-c0-p1-rdy+ 1)
  (emit (a64-ldrw 20 21 0))
  (emit (a64-strw 20 19 +off-c1-vm2-rd+))
  ;; Phase 3: wait for SGI #1 from Core 0, reply with SGI #2 via SVC #3, park
  (emit-wait-eq 19 +off-c1-sgi1+ 1)
  (emit +insn-svc-3+)
  (emit-imm32 20 +done-c1+)
  (emit (a64-strw 20 19 +off-c1-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (dotimes (i 8)
    (declare (type u32 i))
    (w32 (+ +iram-mbox+ (* i 4)) 0))
  (w32 +ipa-iso+ 0)
  (w32 +pa-vm1-host+ 0)
  (w32 +pa-vm2-host+ 0)
  (build-tables)
  (emit-bpmp-program)
  (emit-el3-core +tzram-c0+ +el2-c0-entry+ t)
  (emit-el3-core +tzram-c1+ +el2-c1-entry+ nil)
  (emit-el2-core +el2-c0-entry+ +sp-el2-c0+ +vttbr-vm1+ +off-c0-el2-cur+ +el1-c0-boot+)
  (emit-el2-core +el2-c1-entry+ +sp-el2-c1+ +vttbr-vm2+ +off-c1-el2-cur+ +el1-c1-boot+)
  (emit-el2-vectors)
  (emit-el1-core +el1-c0-boot+ +sp-el1-c0+ +off-c0-el1-cur+ +el0-c0-stk-top+ +el0-c0-code+)
  (emit-el1-core +el1-c1-boot+ +sp-el1-c1+ +off-c1-el1-cur+ +el0-c1-stk-top+ +el0-c1-code+)
  (emit-el1-vectors-and-handlers)
  (emit-el0-c0)
  (emit-el0-c1)
  (bpmp-reset +iram-code+)

  ;; Coupled bounded stepping loop: BPMP ARM7TDMI + Dual-Core CCPLEX
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 20000)
                     (not (and (= (r32 (+ +iram-mbox+ #x08)) +bpmp-done+)
                               (= (sys.nx.soc::flow-cop-halted-p) 1)
                               (= (r32 (+ +shared-pa+ +off-c0-done+)) +done-c0+)
                               (= (r32 (+ +shared-pa+ +off-c1-done+)) +done-c1+))))
          do (sys.nx.bpmp:bpmp-sync-lines)
             (when (= (sys.nx.soc::flow-cop-halted-p) 0)
               (isa.a32::arm-step-of isa.a32::arm7tdmi sys.nx.bpmp::*bpmp*))
             (sys.nx.ccplex::ccplex-step)
             (sys.nx.soc::soc-advance 1)
             (setq steps (+ steps 1))))

  (check "BPMP cold-boot handoff, IPATCH mask, and halt"
         (list (r32 +iram-mbox+)
               (r32 (+ +shared-pa+ +off-el3-handoff+))
               (r32 (+ +iram-mbox+ #x0C))
               (r32 (+ +iram-mbox+ #x04))
               (r32 (+ +iram-mbox+ #x08))
               (sys.nx.soc::flow-cop-halted-p))
         (list +bpmp-handoff+ +bpmp-handoff+ #x00000FFF +el0-done-mbox+ +bpmp-done+ 1))
  (check "dual-core CCPLEX visited EL2 (8), EL1 (4), and EL0 completion"
         (list (r32 (+ +shared-pa+ +off-c0-el2-cur+))
               (r32 (+ +shared-pa+ +off-c1-el2-cur+))
               (r32 (+ +shared-pa+ +off-c0-el1-cur+))
               (r32 (+ +shared-pa+ +off-c1-el1-cur+))
               (r32 (+ +shared-pa+ +off-c0-done+))
               (r32 (+ +shared-pa+ +off-c1-done+)))
         (list 8 8 4 4 +done-c0+ +done-c1+))
  (check "Stage-2 VMID=1 vs VMID=2 isolation on VA/IPA #x80030000 (IPA stays 0)"
         (list (r32 (+ +shared-pa+ +off-c0-vm1-rd+))
               (r32 (+ +shared-pa+ +off-c1-vm2-rd+))
               (r32 +pa-vm1-host+)
               (r32 +pa-vm2-host+)
               (r32 +ipa-iso+))
         (list +val-vm1+ +val-vm2+ +val-vm1+ +val-vm2+ 0))
  (check "GM20B, DC-A, and TSEC probed through Stage-1 TTBR1 + Stage-2"
         (list (r32 (+ +shared-pa+ +off-soc-svc-cnt+))
               (r32 (+ +shared-pa+ +off-gpu-boot0+))
               (r32 (+ +shared-pa+ +off-dc-winbuf+))
               (aref (dev.soc.tegra::th1x-syncpt sys.nx.soc::*host1x*) 5)
               (r32 (+ +shared-pa+ +off-tsec-idle+)))
         (list 1 +want-gm20b-boot0+ +dc-winbuf-val+ 1 0))
  (check "bidirectional GICv2 SGI IPI (SGI #1 -> Core 1, SGI #2 -> Core 0)"
         (list (r32 (+ +shared-pa+ +off-c1-sgi1+))
               (logand (r32 (+ +shared-pa+ +off-c1-sgi1-iar+)) #x3FF)
               (r32 (+ +shared-pa+ +off-c0-sgi2+))
               (logand (r32 (+ +shared-pa+ +off-c0-sgi2-iar+)) #x3FF))
         (list 1 +sgi-1+ 1 +sgi-2+))
  (check "zero unexpected EL2 and EL1 faults"
         (list (r32 (+ +shared-pa+ +off-el2-fcnt+))
               (r32 (+ +shared-pa+ +off-el2-esr+))
               (r32 (+ +shared-pa+ +off-el1-fcnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         (list 0 0 0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(run-test)
(format t "nx_ccplex_bpmp_stage2_soc_milestone: all passed~%")
