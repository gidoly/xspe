;;;; ccplex_horizon_soc_gpu_dp_therm.lisp - Slice 168: Horizon Kernel
;;;;   Live EL0 SVC -> EL1 Tegra X1 GM20B, SOR1/DPAUX1, SOCTHERM & KFUSE Driver Service.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots). Maps GM20B BAR0 pages (#x57000000,
;;;;       #x57009000, #x57022000, #x57137000), SOR1 (#x54580000), DPAUX1
;;;;       (#x545C0000), SOCTHERM (#x700E2000), and KFUSE (#x7000F000) as
;;;;       Device-nGnRnE (AttrIndx=1) in TTBR1.
;;;;     - Installs VBAR_EL1 with SVC handler (EC == #x15, IRQ stays masked
;;;;       before ERET):
;;;;       - SVC #1 (GM20B): verifies NV_PMC_BOOT_0 (#x12B000A1, RO), asserts
;;;;         NV_PMC_INTR_0 bit 12 + INTR_EN_SET_0 bit 12 (SPI 157 / INTID 189
;;;;         pending in GICD_ISPENDR5), reads PTIMER_TIME_0/1 (ticks +1000),
;;;;         reads PTOP geometry counts, enables GPCPLL_CFG (LOCK=1) and
;;;;         GPCPLL_DVFS1 (DFS_CAL_DONE=1).
;;;;       - SVC #2 (SOR1 + DPAUX1): verifies SOR_PWR & SOR_LANE_SEQ_CTL
;;;;         self-clear SETTING_NEW (bit 31), R/W DP_SPARE0 & HDCP BKSV0,
;;;;         verifies DP_AUXCTL self-clears TRANSACTREQ (bit 8), DP_AUXSTAT
;;;;         RO idle (0), and INTR_AUX W1C (0).
;;;;       - SVC #3 (SOCTHERM): verifies SENSOR_TEMP1/2 reset defaults
;;;;         (#x04600460, RO), TSENSOR_STATUS0 VALID toggles with CONFIG0.STOP,
;;;;         reads pre-seeded THERMCTL_INTR_STATUS (1), enables
;;;;         THERMCTL_INTR_ENABLE (1) -> SPI 48 / INTID 80 pending in
;;;;         GICD_ISPENDR2.
;;;;       - SVC #4 (KFUSE): verifies KFUSE_STATE (DONE|CRCPASS = #x30000)
;;;;         and KFUSE_ERRCOUNT (0), writes KEYADDR with AUTOINC (bit 16),
;;;;         reads 4 pre-seeded HDCP key words and verifies KEYADDR advances
;;;;         to #x10004.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001680).
;;;;   - NS EL0t:
;;;;     - Invokes SVC #1..#4, verifies return values (0,0,0,0), writes
;;;;       done marker #xD1680000, and parks.
;;;;   - Host post-check: verifies all MMIO results, GIC ISPENDR reflects
;;;;     SPI 48 (SOCTHERM=1) and SPI 157 (GM20B=1), TPIDRRO_EL0 preserved,
;;;;     zero unexpected faults, and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +gm20b-p0-pa+     #x57000000) ; NV_PMC_BOOT_0 / NV_PMC_INTR_0
(defconstant +gm20b-p9-pa+     #x57009000) ; NV_PTIMER_TIME_0/1 (+400h/+410h)
(defconstant +gm20b-p22-pa+    #x57022000) ; PTOP (+430h..+45Ch)
(defconstant +gm20b-p137-pa+   #x57137000) ; GPCPLL_CFG (+000h) / DVFS1 (+014h)
(defconstant +sor1-pa+         #x54580000) ; T210 SOR1
(defconstant +dpaux1-pa+       #x545C0000) ; T210 DPAUX1
(defconstant +soctherm-pa+     #x700E2000) ; T210 SOCTHERM
(defconstant +kfuse-page-pa+   #x7000F000) ; T210 KFUSE at +C80h..+C8Ch
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)
(defconstant +gicd-ispendr2+   #x50041208) ; INTID 64..95  (SPI 48 = INTID 80, bit 16)
(defconstant +gicd-ispendr5+   #x50041214) ; INTID 160..191 (SPI 157 = INTID 189, bit 29)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-svc-pa+      #x80010800)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages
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

;; Virtual addresses (unique (va >> 12) & #x3F TLB slots:
;;   EL0: #x02 (code), #x04 (stack), #x05 (shared)
;;   EL1: #x10 (boot/high/svc), #x14 (VBAR_EL1), #x16 (SP_EL1),
;;        #x20 (shared), #x21 (GM20B p0), #x22 (GM20B p9), #x23 (GM20B p22),
;;        #x24 (GM20B p137), #x25 (SOR1), #x26 (DPAUX1), #x27 (SOCTHERM),
;;        #x28 (KFUSE page))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-svc+      #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-gm20b-p0+     #xFFFFFFFF80021000)
(defconstant +va-gm20b-p9+     #xFFFFFFFF80022000)
(defconstant +va-gm20b-p22+    #xFFFFFFFF80023000)
(defconstant +va-gm20b-p137+   #xFFFFFFFF80024000)
(defconstant +va-sor1+         #xFFFFFFFF80025000)
(defconstant +va-dpaux1+       #xFFFFFFFF80026000)
(defconstant +va-soctherm+     #xFFFFFFFF80027000)
(defconstant +va-kfuse+        #xFFFFFFFF80028000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+       #x003)
(defconstant +pte-el1-rw+      #x703)
(defconstant +pte-el1-ro+      #x783)
(defconstant +pte-el1-dev+     #x707) ; AttrIndx=1 Device-nGnRnE, AP=00, SH=3, AF=1
(defconstant +pte-el0-rw-ng+   #xF43)

;; System register constants
(defconstant +cntfrq-19m2+     19200000)
(defconstant +tcr-val+         #x0000000080190019)
(defconstant +mair-val+        #x00000000000000FF)
(defconstant +sctlr-on+        #x00001005)
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +scr-el3-ns+      #x00000501)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; Test markers and constants
(defconstant +done-mark+       #xD1680000)
(defconstant +tpidrro-tag+     #xC0001680)
(defconstant +gm20b-boot0+     #x12B000A1)
(defconstant +sor1-spare0+     #x00000105)
(defconstant +sor1-bksv0+      #xA1B2C3D4)
(defconstant +kfuse-k0+        #x11223344)
(defconstant +kfuse-k1+        #x55667788)
(defconstant +kfuse-k2+        #x99AABBCC)
(defconstant +kfuse-k3+        #xDDEEFF00)

;; Shared-page offsets
(defconstant +off-done+          #x000)
(defconstant +off-el3-cur+       #x004)
(defconstant +off-el1-cur+       #x008)
(defconstant +off-el0-cur+       #x00C)
(defconstant +off-esr-el1+       #x010)
(defconstant +off-fault-cnt+     #x014)
(defconstant +off-fault-esr+     #x018)
(defconstant +off-el0-tpidrro+   #x01C)

(defconstant +off-svc-gpu-cnt+   #x020)
(defconstant +off-svc-dp-cnt+    #x024)
(defconstant +off-svc-thm-cnt+   #x028)
(defconstant +off-svc-kfu-cnt+   #x02C)
(defconstant +off-gpu-ret+       #x030)
(defconstant +off-dp-ret+        #x034)
(defconstant +off-thm-ret+       #x038)
(defconstant +off-kfu-ret+       #x03C)

;; GM20B results
(defconstant +off-gpu-boot0+     #x040)
(defconstant +off-gpu-intr+      #x044)
(defconstant +off-gpu-intren+    #x048)
(defconstant +off-gpu-t0a+       #x04C)
(defconstant +off-gpu-t0b+       #x050)
(defconstant +off-gpu-t1+        #x054)
(defconstant +off-gpu-gpcs+      #x058)
(defconstant +off-gpu-tpc+       #x05C)
(defconstant +off-gpu-fbps+      #x060)
(defconstant +off-gpu-ltcs+      #x064)
(defconstant +off-gpu-slices+    #x068)
(defconstant +off-gpu-pll-cfg+   #x06C)
(defconstant +off-gpu-pll-dvfs+  #x070)

;; SOR1 + DPAUX1 results
(defconstant +off-sor1-pwr+      #x080)
(defconstant +off-sor1-seq+      #x084)
(defconstant +off-sor1-spare+    #x088)
(defconstant +off-sor1-bksv0+    #x08C)
(defconstant +off-dpaux-ctl+     #x090)
(defconstant +off-dpaux-stat+    #x094)
(defconstant +off-dpaux-intr+    #x098)

;; SOCTHERM results
(defconstant +off-thm-temp1+     #x0A0)
(defconstant +off-thm-temp2+     #x0A4)
(defconstant +off-thm-st-run+    #x0A8)
(defconstant +off-thm-st-stop+   #x0AC)
(defconstant +off-thm-st-res+    #x0B0)
(defconstant +off-thm-ist+       #x0B4)
(defconstant +off-thm-ien+       #x0B8)

;; KFUSE results
(defconstant +off-kfu-state+     #x0C0)
(defconstant +off-kfu-errcnt+    #x0C4)
(defconstant +off-kfu-k0+        #x0C8)
(defconstant +off-kfu-k1+        #x0CC)
(defconstant +off-kfu-k2+        #x0D0)
(defconstant +off-kfu-k3+        #x0D4)
(defconstant +off-kfu-addr+      #x0D8)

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
(defun a64-and-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-w-26 (rd rn)
  (declare (type u32 rd rn))
  (logior #x531A7C00 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-mrs-currentel (rt)   (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))

(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))

(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-dsb-ish+ #xD5033B9F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)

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

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 13 val)
  (emit (a64-strw 13 base-reg off)))

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-ne (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-ne (ash (- target-pa branch-pa) -2))))

(defun emit-fault-park (shared-va esr-insn)
  (declare (type u64 shared-va) (type u32 esr-insn))
  (emit-imm64 10 shared-va)
  (emit (a64-ldrw 11 10 +off-fault-cnt+))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 10 +off-fault-cnt+))
  (emit esr-insn)
  (emit (a64-strw 11 10 +off-fault-esr+))
  (emit +insn-dsb-ish+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; TTBR0_EL1 (ASID=1): EL0 code/stack/shared + temp EL1 identity page
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+   +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+   +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+   +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+   +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): kernel high VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+        +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+        +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-boot-pa+   +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+   +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))  (logior #x80016000      +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+     +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +gm20b-p0-pa+   +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +gm20b-p9-pa+   +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x23 8))  (logior +gm20b-p22-pa+  +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x24 8))  (logior +gm20b-p137-pa+ +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x25 8))  (logior +sor1-pa+       +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x26 8))  (logior +dpaux1-pa+     +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x27 8))  (logior +soctherm-pa+   +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x28 8))  (logior +kfuse-page-pa+ +pte-el1-dev+)))

(defun emit-el3 ()
  ;; Secure EL3 entry at +tzram-c0+
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))

  ;; Configure timer, HCR_EL2.RW=1, SCR_EL3=#x501, and ERET to NS EL1h
  (emit-imm32 10 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 10))
  (emit-imm32 10 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 10))
  (emit-imm32 10 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 10))
  (emit-imm32 10 +spsr-el1h+)
  (emit (a64-msr-spsr-el3 10))
  (emit-imm32 10 +el1-boot-pa+)
  (emit (a64-msr-elr-el3 10))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el1 ()
  ;; Identity boot stub: record CurrentEL, enable split MMU, jump to high VA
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
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5))

  ;; High-VA EL1h setup: install VBAR_EL1/SP_EL1, drop to NS EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit +insn-isb+)
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +tpidrro-tag+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 +spsr-el0t+)
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1: slot 8 (+0x400) -> SVC handler; all other slots fault-park
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 10 +va-el1-svc+)
          (emit (a64-br 10)))
        (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

  ;; EL1 SVC handler: regs x10..x16 only, IRQ stays masked before ERET
  (emit-at +el1-svc-pa+)
  (emit-imm64 10 +va-shared+)
  (emit (a64-mrs-esr-el1 14))
  (emit (a64-strw 14 10 +off-esr-el1+))
  (emit (a64-lsr-w-26 11 14))
  (emit (a64-cmp-w-imm 11 #x15))
  (let ((b-bad-ec *emit-pc*))
    (emit (a64-b-ne 0))
    (emit-imm32 13 #xFFFF)
    (emit (a64-and-w-reg 15 14 13))

    ;; Dispatch SVC #1 (GM20B), #2 (SOR1/DPAUX1), #3 (SOCTHERM), #4 (KFUSE)
    (emit (a64-cmp-w-imm 15 1))
    (let ((b-not1 *emit-pc*))
      (emit (a64-b-ne 0))

      ;; --- SVC #1: GM20B BAR0 (PMC_BOOT_0, INTR, PTIMER, PTOP, GPCPLL) ---
      (emit (a64-ldrw 11 10 +off-svc-gpu-cnt+))
      (emit (a64-addw-imm 11 11 1))
      (emit (a64-strw 11 10 +off-svc-gpu-cnt+))

      (emit-imm64 12 +va-gm20b-p0+)
      ;; Write to RO NV_PMC_BOOT_0 (+000h) must be dropped
      (emit-mmio-w32 12 #x000 #xDEADBEEF)
      (emit (a64-ldrw 13 12 #x000))
      (emit (a64-strw 13 10 +off-gpu-boot0+))
      ;; Assert PGRAPH intr bit 12 in NV_PMC_INTR_0 (+100h) & enable via SET (+144h)
      (emit-mmio-w32 12 #x100 #x00001000)
      (emit-mmio-w32 12 #x144 #x00001000)
      (emit (a64-ldrw 13 12 #x110))
      (emit (a64-strw 13 10 +off-gpu-intr+))
      (emit (a64-ldrw 13 12 #x140))
      (emit (a64-strw 13 10 +off-gpu-intren+))

      ;; NV_PTIMER_TIME_0 (+400h ticks +1000 per read) & TIME_1 (+410h)
      (emit-imm64 12 +va-gm20b-p9+)
      (emit (a64-ldrw 13 12 #x400))
      (emit (a64-strw 13 10 +off-gpu-t0a+))
      (emit (a64-ldrw 13 12 #x400))
      (emit (a64-strw 13 10 +off-gpu-t0b+))
      (emit (a64-ldrw 13 12 #x410))
      (emit (a64-strw 13 10 +off-gpu-t1+))

      ;; PTOP geometry counts (+430h..+45Ch)
      (emit-imm64 12 +va-gm20b-p22+)
      (emit (a64-ldrw 13 12 #x430))
      (emit (a64-strw 13 10 +off-gpu-gpcs+))
      (emit (a64-ldrw 13 12 #x434))
      (emit (a64-strw 13 10 +off-gpu-tpc+))
      (emit (a64-ldrw 13 12 #x438))
      (emit (a64-strw 13 10 +off-gpu-fbps+))
      (emit (a64-ldrw 13 12 #x454))
      (emit (a64-strw 13 10 +off-gpu-ltcs+))
      (emit (a64-ldrw 13 12 #x45C))
      (emit (a64-strw 13 10 +off-gpu-slices+))

      ;; GPCPLL_CFG (+000h): ENABLE=1 -> LOCK (bit 17)=1
      ;; GPCPLL_DVFS1 (+014h): EN_DFS_CAL=1 (bit 30) -> DFS_CAL_DONE (bit 31)=1
      (emit-imm64 12 +va-gm20b-p137+)
      (emit-mmio-w32 12 #x000 #x00000001)
      (emit (a64-ldrw 13 12 #x000))
      (emit (a64-strw 13 10 +off-gpu-pll-cfg+))
      (emit-mmio-w32 12 #x014 #x40000000)
      (emit (a64-ldrw 13 12 #x014))
      (emit (a64-strw 13 10 +off-gpu-pll-dvfs+))

      (emit (a64-movz 0 0 0))
      (emit +insn-dsb-ish+)
      (emit +insn-eret+)

      ;; --- SVC #2: SOR1 + DPAUX1 ---
      (patch-b-ne b-not1 *emit-pc*)
      (emit (a64-cmp-w-imm 15 2))
      (let ((b-not2 *emit-pc*))
        (emit (a64-b-ne 0))
        (emit (a64-ldrw 11 10 +off-svc-dp-cnt+))
        (emit (a64-addw-imm 11 11 1))
        (emit (a64-strw 11 10 +off-svc-dp-cnt+))

        (emit-imm64 12 +va-sor1+)
        ;; SOR_PWR (+550h) & SOR_LANE_SEQ_CTL (+554h) self-clear SETTING_NEW (bit 31)
        (emit-mmio-w32 12 #x550 #x80000001)
        (emit (a64-ldrw 13 12 #x550))
        (emit (a64-strw 13 10 +off-sor1-pwr+))
        (emit-mmio-w32 12 #x554 #x80010005)
        (emit (a64-ldrw 13 12 #x554))
        (emit (a64-strw 13 10 +off-sor1-seq+))
        ;; DP_SPARE0 (+590h) & HDCP BKSV0 (+7A0h) R/W
        (emit-mmio-w32 12 #x590 +sor1-spare0+)
        (emit (a64-ldrw 13 12 #x590))
        (emit (a64-strw 13 10 +off-sor1-spare+))
        (emit-mmio-w32 12 #x7A0 +sor1-bksv0+)
        (emit (a64-ldrw 13 12 #x7A0))
        (emit (a64-strw 13 10 +off-sor1-bksv0+))

        (emit-imm64 12 +va-dpaux1+)
        ;; DP_AUXCTL (+038h) self-clears TRANSACTREQ (bit 8)
        (emit-mmio-w32 12 #x038 #x00000103)
        (emit (a64-ldrw 13 12 #x038))
        (emit (a64-strw 13 10 +off-dpaux-ctl+))
        ;; DP_AUXSTAT (+03Ch) RO idle (0)
        (emit-mmio-w32 12 #x03C #xDEADBEEF)
        (emit (a64-ldrw 13 12 #x03C))
        (emit (a64-strw 13 10 +off-dpaux-stat+))
        ;; INTR_AUX (+058h) W1C
        (emit-mmio-w32 12 #x058 #x00000001)
        (emit (a64-ldrw 13 12 #x058))
        (emit (a64-strw 13 10 +off-dpaux-intr+))

        (emit (a64-movz 0 0 0))
        (emit +insn-dsb-ish+)
        (emit +insn-eret+)

        ;; --- SVC #3: SOCTHERM ---
        (patch-b-ne b-not2 *emit-pc*)
        (emit (a64-cmp-w-imm 15 3))
        (let ((b-not3 *emit-pc*))
          (emit (a64-b-ne 0))
          (emit (a64-ldrw 11 10 +off-svc-thm-cnt+))
          (emit (a64-addw-imm 11 11 1))
          (emit (a64-strw 11 10 +off-svc-thm-cnt+))

          (emit-imm64 12 +va-soctherm+)
          ;; SENSOR_TEMP1 (+088h) & TEMP2 (+08Ch) RO reset #x04600460
          (emit-mmio-w32 12 #x088 #xDEADBEEF)
          (emit (a64-ldrw 13 12 #x088))
          (emit (a64-strw 13 10 +off-thm-temp1+))
          (emit (a64-ldrw 13 12 #x08C))
          (emit (a64-strw 13 10 +off-thm-temp2+))
          ;; TSENSOR_STATUS0 (+00Ch) VALID (bit 31) toggles with CONFIG0.STOP (bit 0)
          (emit (a64-ldrw 13 12 #x00C))
          (emit (a64-strw 13 10 +off-thm-st-run+))
          (emit-mmio-w32 12 #x000 #x00000001)
          (emit (a64-ldrw 13 12 #x00C))
          (emit (a64-strw 13 10 +off-thm-st-stop+))
          (emit-mmio-w32 12 #x000 #x00000000)
          (emit (a64-ldrw 13 12 #x00C))
          (emit (a64-strw 13 10 +off-thm-st-res+))
          ;; Read pre-seeded THERMCTL_INTR_STATUS (+0E0h) & enable (+0E4h -> SPI 48)
          (emit (a64-ldrw 13 12 #x0E0))
          (emit (a64-strw 13 10 +off-thm-ist+))
          (emit-mmio-w32 12 #x0E4 #x00000001)
          (emit (a64-ldrw 13 12 #x0E4))
          (emit (a64-strw 13 10 +off-thm-ien+))

          (emit (a64-movz 0 0 0))
          (emit +insn-dsb-ish+)
          (emit +insn-eret+)

          ;; --- SVC #4: KFUSE (HDCP keyfuse) ---
          (patch-b-ne b-not3 *emit-pc*)
          (emit (a64-cmp-w-imm 15 4))
          (let ((b-bad-svc *emit-pc*))
            (emit (a64-b-ne 0))
            (emit (a64-ldrw 11 10 +off-svc-kfu-cnt+))
            (emit (a64-addw-imm 11 11 1))
            (emit (a64-strw 11 10 +off-svc-kfu-cnt+))

            (emit-imm64 12 +va-kfuse+)
            (emit (a64-ldrw 13 12 #xC80))
            (emit (a64-strw 13 10 +off-kfu-state+))
            (emit (a64-ldrw 13 12 #xC84))
            (emit (a64-strw 13 10 +off-kfu-errcnt+))
            ;; KEYADDR = AUTOINC (bit 16) | addr 0
            (emit-mmio-w32 12 #xC88 #x00010000)
            (emit (a64-ldrw 13 12 #xC8C))
            (emit (a64-strw 13 10 +off-kfu-k0+))
            (emit (a64-ldrw 13 12 #xC8C))
            (emit (a64-strw 13 10 +off-kfu-k1+))
            (emit (a64-ldrw 13 12 #xC8C))
            (emit (a64-strw 13 10 +off-kfu-k2+))
            (emit (a64-ldrw 13 12 #xC8C))
            (emit (a64-strw 13 10 +off-kfu-k3+))
            (emit (a64-ldrw 13 12 #xC88))
            (emit (a64-strw 13 10 +off-kfu-addr+))

            (emit (a64-movz 0 0 0))
            (emit +insn-dsb-ish+)
            (emit +insn-eret+)

            (let ((park-pa *emit-pc*))
              (patch-b-ne b-bad-ec park-pa)
              (patch-b-ne b-bad-svc park-pa)
              (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11)))))))))

(defun emit-el0 ()
  ;; EL0t uses x19..x21 only; never executes MRS CurrentEL
  (emit-at +el0-code-pa+)
  (emit-imm64 19 +va-el0-shared+)
  (emit (a64-strw 31 19 +off-el0-cur+))
  (emit (a64-mrs-tpidrro-el0 20))
  (emit (a64-strw 20 19 +off-el0-tpidrro+))

  (emit (a64-svc 1))
  (emit (a64-strw 0 19 +off-gpu-ret+))
  (emit (a64-svc 2))
  (emit (a64-strw 0 19 +off-dp-ret+))
  (emit (a64-svc 3))
  (emit (a64-strw 0 19 +off-thm-ret+))
  (emit (a64-svc 4))
  (emit (a64-strw 0 19 +off-kfu-ret+))

  (emit-imm32 21 +done-mark+)
  (emit (a64-strw 21 19 +off-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-soc-gpu-dp-therm ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))

  ;; Pre-seed pending SOCTHERM threshold status bit 0 and 4 HDCP KFUSE words
  (setf (dev-reg sys.nx.soc::*soctherm* #x0E0) 1)
  (setf (aref sys.nx.soc::*kfuse-keys* 0) +kfuse-k0+)
  (setf (aref sys.nx.soc::*kfuse-keys* 1) +kfuse-k1+)
  (setf (aref sys.nx.soc::*kfuse-keys* 2) +kfuse-k2+)
  (setf (aref sys.nx.soc::*kfuse-keys* 3) +kfuse-k3+)

  (build-page-tables)
  (emit-el3)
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
          do (ccplex-step)
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 4 0))
  (check "SVC counts and EC (gpu=1, dp=1, thm=1, kfu=1, EC=#x15, ret=0,0,0,0)"
         (list (r32 (+ +shared-pa+ +off-svc-gpu-cnt+))
               (r32 (+ +shared-pa+ +off-svc-dp-cnt+))
               (r32 (+ +shared-pa+ +off-svc-thm-cnt+))
               (r32 (+ +shared-pa+ +off-svc-kfu-cnt+))
               (ash (r32 (+ +shared-pa+ +off-esr-el1+)) -26)
               (r32 (+ +shared-pa+ +off-gpu-ret+))
               (r32 (+ +shared-pa+ +off-dp-ret+))
               (r32 (+ +shared-pa+ +off-thm-ret+))
               (r32 (+ +shared-pa+ +off-kfu-ret+)))
         '(1 1 1 1 #x15 0 0 0 0))
  (check "GM20B PMC_BOOT_0, INTR, PTIMER, PTOP & GPCPLL"
         (list (r32 (+ +shared-pa+ +off-gpu-boot0+))
               (r32 (+ +shared-pa+ +off-gpu-intr+))
               (r32 (+ +shared-pa+ +off-gpu-intren+))
               (r32 (+ +shared-pa+ +off-gpu-t0a+))
               (r32 (+ +shared-pa+ +off-gpu-t0b+))
               (r32 (+ +shared-pa+ +off-gpu-t1+))
               (r32 (+ +shared-pa+ +off-gpu-gpcs+))
               (r32 (+ +shared-pa+ +off-gpu-tpc+))
               (r32 (+ +shared-pa+ +off-gpu-fbps+))
               (r32 (+ +shared-pa+ +off-gpu-ltcs+))
               (r32 (+ +shared-pa+ +off-gpu-slices+))
               (r32 (+ +shared-pa+ +off-gpu-pll-cfg+))
               (r32 (+ +shared-pa+ +off-gpu-pll-dvfs+)))
         (list +gm20b-boot0+ #x00001000 #x00001000
               1000 2000 0
               1 2 1 1 2
               #x00020001 #xC0000000))
  (check "SOR1 PWR/SEQ/SPARE/BKSV & DPAUX1 AUXCTL/AUXSTAT/INTR_AUX"
         (list (r32 (+ +shared-pa+ +off-sor1-pwr+))
               (r32 (+ +shared-pa+ +off-sor1-seq+))
               (r32 (+ +shared-pa+ +off-sor1-spare+))
               (r32 (+ +shared-pa+ +off-sor1-bksv0+))
               (r32 (+ +shared-pa+ +off-dpaux-ctl+))
               (r32 (+ +shared-pa+ +off-dpaux-stat+))
               (r32 (+ +shared-pa+ +off-dpaux-intr+)))
         (list #x00000001 #x00010005 +sor1-spare0+ +sor1-bksv0+
               #x00000003 0 0))
  (check "SOCTHERM SENSOR_TEMP1/2, STATUS0 VALID & THERMCTL IRQ"
         (list (r32 (+ +shared-pa+ +off-thm-temp1+))
               (r32 (+ +shared-pa+ +off-thm-temp2+))
               (r32 (+ +shared-pa+ +off-thm-st-run+))
               (r32 (+ +shared-pa+ +off-thm-st-stop+))
               (r32 (+ +shared-pa+ +off-thm-st-res+))
               (r32 (+ +shared-pa+ +off-thm-ist+))
               (r32 (+ +shared-pa+ +off-thm-ien+)))
         '(#x04600460 #x04600460 #x80000000 0 #x80000000 1 1))
  (check "KFUSE STATE, ERRCOUNT, HDCP keys & KEYADDR auto-increment"
         (list (r32 (+ +shared-pa+ +off-kfu-state+))
               (r32 (+ +shared-pa+ +off-kfu-errcnt+))
               (r32 (+ +shared-pa+ +off-kfu-k0+))
               (r32 (+ +shared-pa+ +off-kfu-k1+))
               (r32 (+ +shared-pa+ +off-kfu-k2+))
               (r32 (+ +shared-pa+ +off-kfu-k3+))
               (r32 (+ +shared-pa+ +off-kfu-addr+)))
         (list #x00030000 0 +kfuse-k0+ +kfuse-k1+ +kfuse-k2+ +kfuse-k3+ #x00010004))
  (check "GIC ISPENDR reflects SPI 48 (SOCTHERM=1) and SPI 157 (GM20B=1)"
         (let ((sys.nx.soc::*soc-ns* 0))
           (list (logand (r32 +gicd-ispendr2+) #x00010000)
                 (logand (r32 +gicd-ispendr5+) #x20000000)))
         '(#x00010000 #x20000000))
  (check "TPIDRRO_EL0 preserved in EL0"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-soc-gpu-dp-therm)
(format t "nx_ccplex_horizon_soc_gpu_dp_therm: all passed~%")
