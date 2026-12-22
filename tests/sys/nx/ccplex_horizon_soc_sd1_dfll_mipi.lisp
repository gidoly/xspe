;;;; ccplex_horizon_soc_sd1_dfll_mipi.lisp - Slice 169: Horizon Kernel
;;;;   Live EL0 SVC -> EL1 Tegra X1 SDMMC1, DFLL, MIPI_CAL & ARB_SEMA/IPATCH Driver Service.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots). Maps SDMMC1 (#x700B0000), DFLL
;;;;       (#x70110000), MIPI_CAL (#x700E3000), ARB_SEMA (#x60002000), and
;;;;       IPATCH page (#x6001D000, regs at +C00h) as Device-nGnRnE (AttrIndx=1)
;;;;       in TTBR1.
;;;;     - Installs VBAR_EL1 with SVC handler (EC == #x15, IRQ stays masked
;;;;       before ERET):
;;;;       - SVC #1 (SDMMC1): verifies CAPABILITIES (#x376CD08C), CAPABILITIES_HI
;;;;         (#x10002F73), VERSION (#x03030000); DLLCAL_CFG (+1B0h) self-clears
;;;;         bit 31 & DLLCAL_CFG_STA (+1BCh) ACTIVE=0; AUTO_CAL_CONFIG (+1E4h)
;;;;         self-clears bit 31 & AUTO_CAL_STATUS (+1ECh) reads #x1010; enables
;;;;         INT_STAT_EN/INT_SIG_EN and issues CMD0 with power off -> ERR_CMD_TIMEOUT
;;;;         + INT_ERROR (#x00018000) -> GIC SPI 14 / INTID 46 pending in GICD_ISPENDR1.
;;;;       - SVC #2 (DFLL): verifies reset defaults (CONFIG=#x6, FREQ_REQ=#xFF40,
;;;;         OUTPUT_CFG=#x50200000); enables closed loop with OUTPUT_FORCE=#x52
;;;;         (VALUE=#x12) -> I2C_STS (#x24); clears OUTPUT_FORCE and sets
;;;;         OUTPUT_CFG MIN=#x0A -> I2C_STS (#x14); sets FREQ_REQ=#xA5 and
;;;;         MONITOR_CTRL=6 and verifies readbacks.
;;;;       - SVC #3 (MIPI_CAL): verifies initial STATUS=0 and RO drop on write;
;;;;         writes STARTCAL (bit 0) + bit 2 to CTRL (+00h) -> bit 0 self-clears
;;;;         (#x4) and STATUS (+08h) sets CAL_DONE (1); R/W DSIA config (+38h).
;;;;       - SVC #4 (ARB_SEMA + IPATCH): verifies ARB_SEMA SMP_GNT_ST RO,
;;;;         SMP_GET W1S, SMP_PUT W1C, and SMP_REQ_ST RO=0; verifies IPATCH_SELECT
;;;;         masks to 12 slots (#xFFF) and IPATCH_REGS[0]/[11] R/W.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001690).
;;;;   - NS EL0t:
;;;;     - Invokes SVC #1..#4, verifies return values (0,0,0,0), writes
;;;;       done marker #xD1690000, and parks.
;;;;   - Host post-check: verifies all MMIO results, GIC ISPENDR1 reflects
;;;;     SPI 14 (SDMMC1=1), IPATCH live iROM halfword patching via soc-irom-read32,
;;;;     TPIDRRO_EL0 preserved, zero unexpected faults, and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +sdmmc1-pa+       #x700B0000) ; T210 SDMMC1
(defconstant +dfll-pa+         #x70110000) ; T210 DFLL (CL-DVFS)
(defconstant +mipi-cal-pa+     #x700E3000) ; T210 MIPI_CAL
(defconstant +arb-sema-pa+     #x60002000) ; T210 ARB_SEMA
(defconstant +ipatch-page-pa+  #x6001D000) ; T210 IPATCH at +C00h..+C30h
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)
(defconstant +gicd-ispendr1+   #x50041204) ; INTID 32..63 (SPI 14 = INTID 46, bit 14)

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
;;        #x20 (shared), #x21 (SDMMC1), #x22 (DFLL), #x23 (MIPI_CAL),
;;        #x24 (ARB_SEMA), #x25 (IPATCH page))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-svc+      #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-sdmmc1+       #xFFFFFFFF80021000)
(defconstant +va-dfll+         #xFFFFFFFF80022000)
(defconstant +va-mipi-cal+     #xFFFFFFFF80023000)
(defconstant +va-arb-sema+     #xFFFFFFFF80024000)
(defconstant +va-ipatch-page+  #xFFFFFFFF80025000)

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
(defconstant +done-mark+       #xD1690000)
(defconstant +tpidrro-tag+     #xC0001690)
(defconstant +sd1-caps+        #x376CD08C)
(defconstant +sd1-caps-hi+     #x10002F73)
(defconstant +sd1-ver+         #x03030000)
(defconstant +mipi-dsia-cfg+   #x00110203)
(defconstant +ipatch-r0+       #x0002CAFE) ; halfword 2 (byte +04h low 16) -> #xCAFE
(defconstant +ipatch-r11+      #x0004BABE) ; halfword 4 (byte +08h low 16) -> #xBABE

;; Shared-page offsets
(defconstant +off-done+          #x000)
(defconstant +off-el3-cur+       #x004)
(defconstant +off-el1-cur+       #x008)
(defconstant +off-el0-cur+       #x00C)
(defconstant +off-esr-el1+       #x010)
(defconstant +off-fault-cnt+     #x014)
(defconstant +off-fault-esr+     #x018)
(defconstant +off-el0-tpidrro+   #x01C)

(defconstant +off-svc-sd1-cnt+   #x020)
(defconstant +off-svc-dfll-cnt+  #x024)
(defconstant +off-svc-mipi-cnt+  #x028)
(defconstant +off-svc-arb-cnt+   #x02C)
(defconstant +off-sd1-ret+       #x030)
(defconstant +off-dfll-ret+      #x034)
(defconstant +off-mipi-ret+      #x038)
(defconstant +off-arb-ret+       #x03C)

;; SDMMC1 results
(defconstant +off-sd1-caps+      #x040)
(defconstant +off-sd1-caps-hi+   #x044)
(defconstant +off-sd1-ver+       #x048)
(defconstant +off-sd1-dllcfg+    #x04C)
(defconstant +off-sd1-dllsta+    #x050)
(defconstant +off-sd1-acalcfg+   #x054)
(defconstant +off-sd1-acalsta+   #x058)
(defconstant +off-sd1-intstat+   #x05C)

;; DFLL results
(defconstant +off-dfll-cfg+      #x060)
(defconstant +off-dfll-freq-rst+ #x064)
(defconstant +off-dfll-out-rst+  #x068)
(defconstant +off-dfll-i2c-frc+  #x06C)
(defconstant +off-dfll-i2c-min+  #x070)
(defconstant +off-dfll-ctrl+     #x074)
(defconstant +off-dfll-freq+     #x078)
(defconstant +off-dfll-monctrl+  #x07C)

;; MIPI_CAL results
(defconstant +off-mipi-st-init+  #x080)
(defconstant +off-mipi-st-ro+    #x084)
(defconstant +off-mipi-ctrl+     #x088)
(defconstant +off-mipi-st-done+  #x08C)
(defconstant +off-mipi-dsia+     #x090)

;; ARB_SEMA + IPATCH results
(defconstant +off-arb-init+      #x0A0)
(defconstant +off-arb-gnt-set+   #x0A4)
(defconstant +off-arb-get-rd+    #x0A8)
(defconstant +off-arb-gnt-ro+    #x0AC)
(defconstant +off-arb-gnt-clr+   #x0B0)
(defconstant +off-arb-req-ro+    #x0B4)
(defconstant +off-ipatch-sel+    #x0B8)
(defconstant +off-ipatch-r0+     #x0BC)
(defconstant +off-ipatch-r11+    #x0C0)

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
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +sdmmc1-pa+     +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +dfll-pa+       +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x23 8))  (logior +mipi-cal-pa+   +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x24 8))  (logior +arb-sema-pa+   +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x25 8))  (logior +ipatch-page-pa+ +pte-el1-dev+)))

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

    ;; --- SVC #1: SDMMC1 (caps, version, DLL/AUTO cal, CMD0 timeout -> SPI 14) ---
    (emit (a64-cmp-w-imm 15 1))
    (let ((b-not1 *emit-pc*))
      (emit (a64-b-ne 0))
      (emit (a64-ldrw 11 10 +off-svc-sd1-cnt+))
      (emit (a64-addw-imm 11 11 1))
      (emit (a64-strw 11 10 +off-svc-sd1-cnt+))

      (emit-imm64 12 +va-sdmmc1+)
      (emit (a64-ldrw 13 12 #x040))
      (emit (a64-strw 13 10 +off-sd1-caps+))
      (emit (a64-ldrw 13 12 #x044))
      (emit (a64-strw 13 10 +off-sd1-caps-hi+))
      (emit (a64-ldrw 13 12 #x0FC))
      (emit (a64-strw 13 10 +off-sd1-ver+))
      ;; DLLCAL_CFG (+1B0h) self-clears bit 31; DLLCAL_CFG_STA (+1BCh) ACTIVE=0
      (emit-mmio-w32 12 #x1B0 #x80000055)
      (emit (a64-ldrw 13 12 #x1B0))
      (emit (a64-strw 13 10 +off-sd1-dllcfg+))
      (emit (a64-ldrw 13 12 #x1BC))
      (emit (a64-strw 13 10 +off-sd1-dllsta+))
      ;; AUTO_CAL_CONFIG (+1E4h) self-clears bit 31; AUTO_CAL_STATUS (+1ECh) = #x1010
      (emit-mmio-w32 12 #x1E4 #x800000AA)
      (emit (a64-ldrw 13 12 #x1E4))
      (emit (a64-strw 13 10 +off-sd1-acalcfg+))
      (emit (a64-ldrw 13 12 #x1EC))
      (emit (a64-strw 13 10 +off-sd1-acalsta+))
      ;; Enable CMD_TIMEOUT status/signal & issue CMD0 with power off -> SPI 14
      (emit-mmio-w32 12 #x034 #x00010001)
      (emit-mmio-w32 12 #x038 #x00018000)
      (emit-mmio-w32 12 #x00C #x00000000)
      (emit (a64-ldrw 13 12 #x030))
      (emit (a64-strw 13 10 +off-sd1-intstat+))

      (emit-imm32 0 0)
      (emit +insn-eret+)

      (patch-b-ne b-not1 *emit-pc*))

    ;; --- SVC #2: DFLL (CL-DVFS defaults, closed loop, OUTPUT_FORCE/MIN I2C_STS) ---
    (emit (a64-cmp-w-imm 15 2))
    (let ((b-not2 *emit-pc*))
      (emit (a64-b-ne 0))
      (emit (a64-ldrw 11 10 +off-svc-dfll-cnt+))
      (emit (a64-addw-imm 11 11 1))
      (emit (a64-strw 11 10 +off-svc-dfll-cnt+))

      (emit-imm64 12 +va-dfll+)
      (emit (a64-ldrw 13 12 #x004))
      (emit (a64-strw 13 10 +off-dfll-cfg+))
      (emit (a64-ldrw 13 12 #x014))
      (emit (a64-strw 13 10 +off-dfll-freq-rst+))
      (emit (a64-ldrw 13 12 #x020))
      (emit (a64-strw 13 10 +off-dfll-out-rst+))
      ;; Enable OUTPUT_FORCE (bit 6, VALUE=#x12) + closed loop (CTRL=2)
      (emit-mmio-w32 12 #x024 #x00000052)
      (emit-mmio-w32 12 #x000 #x00000002)
      (emit (a64-ldrw 13 12 #x048))
      (emit (a64-strw 13 10 +off-dfll-i2c-frc+))
      ;; Clear OUTPUT_FORCE, set OUTPUT_CFG I2C_ENABLE=1 + MIN=#x0A
      (emit-mmio-w32 12 #x024 #x00000000)
      (emit-mmio-w32 12 #x020 #x40200A00)
      (emit (a64-ldrw 13 12 #x048))
      (emit (a64-strw 13 10 +off-dfll-i2c-min+))
      ;; Program FREQ_REQ (FREQ_VALID=1, MULT=#x25) & MONITOR_CTRL=6
      (emit-mmio-w32 12 #x014 #x000000A5)
      (emit-mmio-w32 12 #x028 #x00000006)
      (emit (a64-ldrw 13 12 #x000))
      (emit (a64-strw 13 10 +off-dfll-ctrl+))
      (emit (a64-ldrw 13 12 #x014))
      (emit (a64-strw 13 10 +off-dfll-freq+))
      (emit (a64-ldrw 13 12 #x028))
      (emit (a64-strw 13 10 +off-dfll-monctrl+))

      (emit-imm32 0 0)
      (emit +insn-eret+)

      (patch-b-ne b-not2 *emit-pc*))

    ;; --- SVC #3: MIPI_CAL (RO STATUS, STARTCAL self-clear -> CAL_DONE, DSIA cfg) ---
    (emit (a64-cmp-w-imm 15 3))
    (let ((b-not3 *emit-pc*))
      (emit (a64-b-ne 0))
      (emit (a64-ldrw 11 10 +off-svc-mipi-cnt+))
      (emit (a64-addw-imm 11 11 1))
      (emit (a64-strw 11 10 +off-svc-mipi-cnt+))

      (emit-imm64 12 +va-mipi-cal+)
      (emit (a64-ldrw 13 12 #x008))
      (emit (a64-strw 13 10 +off-mipi-st-init+))
      ;; Write to RO MIPI_CAL_STATUS (+08h) must be ignored
      (emit-mmio-w32 12 #x008 #xDEADBEEF)
      (emit (a64-ldrw 13 12 #x008))
      (emit (a64-strw 13 10 +off-mipi-st-ro+))
      ;; STARTCAL (bit 0) self-clears and sets CAL_DONE (bit 0) in STATUS (+08h)
      (emit-mmio-w32 12 #x000 #x00000005)
      (emit (a64-ldrw 13 12 #x000))
      (emit (a64-strw 13 10 +off-mipi-ctrl+))
      (emit (a64-ldrw 13 12 #x008))
      (emit (a64-strw 13 10 +off-mipi-st-done+))
      ;; DSIA pad config R/W
      (emit-mmio-w32 12 #x038 +mipi-dsia-cfg+)
      (emit (a64-ldrw 13 12 #x038))
      (emit (a64-strw 13 10 +off-mipi-dsia+))

      (emit-imm32 0 0)
      (emit +insn-eret+)

      (patch-b-ne b-not3 *emit-pc*))

    ;; --- SVC #4: ARB_SEMA (W1S/W1C/RO) + IPATCH (12-slot mask, regs 0/11) ---
    (emit (a64-cmp-w-imm 15 4))
    (let ((b-not4 *emit-pc*))
      (emit (a64-b-ne 0))
      (emit (a64-ldrw 11 10 +off-svc-arb-cnt+))
      (emit (a64-addw-imm 11 11 1))
      (emit (a64-strw 11 10 +off-svc-arb-cnt+))

      (emit-imm64 12 +va-arb-sema+)
      (emit (a64-ldrw 13 12 #x000))
      (emit (a64-strw 13 10 +off-arb-init+))
      ;; W1S SMP_GET (+04h) = 5 -> SMP_GNT_ST (+00h) and SMP_GET read 5
      (emit-mmio-w32 12 #x004 #x00000005)
      (emit (a64-ldrw 13 12 #x000))
      (emit (a64-strw 13 10 +off-arb-gnt-set+))
      (emit (a64-ldrw 13 12 #x004))
      (emit (a64-strw 13 10 +off-arb-get-rd+))
      ;; Write to RO SMP_GNT_ST (+00h) must be ignored
      (emit-mmio-w32 12 #x000 #xDEADBEEF)
      (emit (a64-ldrw 13 12 #x000))
      (emit (a64-strw 13 10 +off-arb-gnt-ro+))
      ;; W1C SMP_PUT (+08h) = 1 -> SMP_GNT_ST becomes 4
      (emit-mmio-w32 12 #x008 #x00000001)
      (emit (a64-ldrw 13 12 #x000))
      (emit (a64-strw 13 10 +off-arb-gnt-clr+))
      ;; Write to RO SMP_REQ_ST (+0Ch) must stay 0
      (emit-mmio-w32 12 #x00C #x12345678)
      (emit (a64-ldrw 13 12 #x00C))
      (emit (a64-strw 13 10 +off-arb-req-ro+))

      ;; IPATCH at +C00h in page #x6001D000
      (emit-imm64 12 +va-ipatch-page+)
      (emit-mmio-w32 12 #xC00 #x0000FFFF)
      (emit (a64-ldrw 13 12 #xC00))
      (emit (a64-strw 13 10 +off-ipatch-sel+))
      (emit-mmio-w32 12 #xC04 +ipatch-r0+)
      (emit (a64-ldrw 13 12 #xC04))
      (emit (a64-strw 13 10 +off-ipatch-r0+))
      (emit-mmio-w32 12 #xC30 +ipatch-r11+)
      (emit (a64-ldrw 13 12 #xC30))
      (emit (a64-strw 13 10 +off-ipatch-r11+))

      (emit-imm32 0 0)
      (emit +insn-eret+)

      (patch-b-ne b-not4 *emit-pc*))

    ;; Unknown SVC / bad EC: fault-park
    (patch-b-ne b-bad-ec *emit-pc*)
    (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

(defun emit-el0 ()
  ;; EL0t uses x19..x21 only; never executes MRS CurrentEL
  (emit-at +el0-code-pa+)
  (emit-imm64 19 +va-el0-shared+)
  (emit (a64-mrs-tpidrro-el0 20))
  (emit (a64-strw 20 19 +off-el0-tpidrro+))

  (emit (a64-svc 1))
  (emit (a64-strw 0 19 +off-sd1-ret+))
  (emit (a64-svc 2))
  (emit (a64-strw 0 19 +off-dfll-ret+))
  (emit (a64-svc 3))
  (emit (a64-strw 0 19 +off-mipi-ret+))
  (emit (a64-svc 4))
  (emit (a64-strw 0 19 +off-arb-ret+))

  (emit-imm32 21 +done-mark+)
  (emit (a64-strw 21 19 +off-done+))
  (emit +insn-dsb-ish+)
  (emit (a64-b 0)))

(defun test-horizon-soc-sd1-dfll-mipi ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))

  ;; Seed a 16-byte dummy iROM for live IPATCH post-check
  (flet ((seed-irom-word (off v)
           (declare (type u32 off v))
           (setf (aref sys.nx.soc::*soc-irom* off) (logand v #xFF)
                 (aref sys.nx.soc::*soc-irom* (+ off 1)) (logand (ash v -8) #xFF)
                 (aref sys.nx.soc::*soc-irom* (+ off 2)) (logand (ash v -16) #xFF)
                 (aref sys.nx.soc::*soc-irom* (+ off 3)) (logand (ash v -24) #xFF))))
    (seed-irom-word 0 #x11110000)
    (seed-irom-word 4 #x22223333)
    (seed-irom-word 8 #x44445555)
    (seed-irom-word 12 #x66667777))
  (setq sys.nx.soc::*soc-irom-loaded* 1)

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
  (check "SVC counts and EC (sd1=1, dfll=1, mipi=1, arb=1, EC=#x15, ret=0,0,0,0)"
         (list (r32 (+ +shared-pa+ +off-svc-sd1-cnt+))
               (r32 (+ +shared-pa+ +off-svc-dfll-cnt+))
               (r32 (+ +shared-pa+ +off-svc-mipi-cnt+))
               (r32 (+ +shared-pa+ +off-svc-arb-cnt+))
               (ash (r32 (+ +shared-pa+ +off-esr-el1+)) -26)
               (r32 (+ +shared-pa+ +off-sd1-ret+))
               (r32 (+ +shared-pa+ +off-dfll-ret+))
               (r32 (+ +shared-pa+ +off-mipi-ret+))
               (r32 (+ +shared-pa+ +off-arb-ret+)))
         '(1 1 1 1 #x15 0 0 0 0))
  (check "SDMMC1 caps, version, DLL/AUTO cal self-clear & CMD0 timeout"
         (list (r32 (+ +shared-pa+ +off-sd1-caps+))
               (r32 (+ +shared-pa+ +off-sd1-caps-hi+))
               (r32 (+ +shared-pa+ +off-sd1-ver+))
               (r32 (+ +shared-pa+ +off-sd1-dllcfg+))
               (r32 (+ +shared-pa+ +off-sd1-dllsta+))
               (r32 (+ +shared-pa+ +off-sd1-acalcfg+))
               (r32 (+ +shared-pa+ +off-sd1-acalsta+))
               (r32 (+ +shared-pa+ +off-sd1-intstat+)))
         (list +sd1-caps+ +sd1-caps-hi+ +sd1-ver+
               #x00000055 0 #x000000AA #x00001010 #x00018000))
  (check "DFLL defaults, closed loop, OUTPUT_FORCE/MIN I2C_STS & FREQ_REQ"
         (list (r32 (+ +shared-pa+ +off-dfll-cfg+))
               (r32 (+ +shared-pa+ +off-dfll-freq-rst+))
               (r32 (+ +shared-pa+ +off-dfll-out-rst+))
               (r32 (+ +shared-pa+ +off-dfll-i2c-frc+))
               (r32 (+ +shared-pa+ +off-dfll-i2c-min+))
               (r32 (+ +shared-pa+ +off-dfll-ctrl+))
               (r32 (+ +shared-pa+ +off-dfll-freq+))
               (r32 (+ +shared-pa+ +off-dfll-monctrl+)))
         '(#x00000006 #x0000FF40 #x50200000 #x00000024 #x00000014 2 #x000000A5 6))
  (check "MIPI_CAL RO STATUS, STARTCAL self-clear -> CAL_DONE & DSIA cfg"
         (list (r32 (+ +shared-pa+ +off-mipi-st-init+))
               (r32 (+ +shared-pa+ +off-mipi-st-ro+))
               (r32 (+ +shared-pa+ +off-mipi-ctrl+))
               (r32 (+ +shared-pa+ +off-mipi-st-done+))
               (r32 (+ +shared-pa+ +off-mipi-dsia+)))
         (list 0 0 4 1 +mipi-dsia-cfg+))
  (check "ARB_SEMA W1S/W1C/RO & IPATCH 12-slot mask/regs"
         (list (r32 (+ +shared-pa+ +off-arb-init+))
               (r32 (+ +shared-pa+ +off-arb-gnt-set+))
               (r32 (+ +shared-pa+ +off-arb-get-rd+))
               (r32 (+ +shared-pa+ +off-arb-gnt-ro+))
               (r32 (+ +shared-pa+ +off-arb-gnt-clr+))
               (r32 (+ +shared-pa+ +off-arb-req-ro+))
               (r32 (+ +shared-pa+ +off-ipatch-sel+))
               (r32 (+ +shared-pa+ +off-ipatch-r0+))
               (r32 (+ +shared-pa+ +off-ipatch-r11+)))
         (list 0 5 5 5 4 0 #x00000FFF +ipatch-r0+ +ipatch-r11+))
  (check "IPATCH live halfword patching on soc-irom-read32"
         (list (sys.nx.soc::soc-irom-read32 0)
               (sys.nx.soc::soc-irom-read32 4)
               (sys.nx.soc::soc-irom-read32 8))
         '(#x11110000 #x2222CAFE #x4444BABE))
  (check "GIC ISPENDR1 reflects SPI 14 (SDMMC1=1)"
         (let ((sys.nx.soc::*soc-ns* 0))
           (logand (r32 +gicd-ispendr1+) #x00004000))
         #x00004000)
  (check "TPIDRRO_EL0 preserved in EL0"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-soc-sd1-dfll-mipi)
(format t "nx_ccplex_horizon_soc_sd1_dfll_mipi: all passed~%")
