;;;; ccplex_horizon_el0_svc_uart_dma_tmr.lisp - Slice 142: Horizon Kernel
;;;;   Live EL0 SVC -> EL1 UART-A Loopback, APB-DMA Ch0 & TMR1 GICv2 SPI 0
;;;;   (INTID 32).
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - Configures GICD_IGROUPR0..3=#xFFFFFFFF, GICD_CTLR=#x3, GICC_PMR=#xFF,
;;;;       GICC_CTLR=#x3.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots). Maps GICD, GICC, UART-A, APB-DMA
;;;;       (global + ch0), PMC, and TMR1 as Device-nGnRnE (AttrIndx=1) in TTBR1.
;;;;     - Enables GICv2 SPI 0 (INTID 32, GICD_ISENABLER1 bit 0, target CPU0).
;;;;     - Installs VBAR_EL1 with:
;;;;       - SVC handler (EC == #x15, IRQ stays masked before ERET):
;;;;         - SVC #1: enables UART-A loopback (MCR=#x10), writes 4 ASCII bytes
;;;;           ('H', 'O', 'S', '!') to THR, reads them back from RBR into a
;;;;           32-bit LE word (#x21534F48), stores in shared RAM, increments
;;;;           svc-uart-cnt, returns 0 in x0, ERET.
;;;;         - SVC #2: runs APB-DMA ch0 64-byte ONCE transfers against
;;;;           PMC_SCRATCH0 (#x7000E440) in both DIR=1 (DRAM->APB) and DIR=0
;;;;           (APB->DRAM), checks/W1Cs ISE_EOC, stores telemetry in shared RAM,
;;;;           increments svc-dma-cnt, returns 0 in x0, ERET.
;;;;         - SVC #3: arms TMR1 one-shot timer (#x60005000) for 50 us, sets
;;;;           tmr-req = 1 in shared RAM, increments svc-tmr-cnt, returns 0 in
;;;;           x0, ERET.
;;;;       - IRQ handler (wired at both +0x280 and +0x480): reads GICC_IAR into
;;;;         w11, checks CMP w11, #1023; B.EQ, checks INTID == 32, W1Cs TMR1_PCR
;;;;         bit 30 (#x60005004), records tmr-iar and post-W1C PCR, increments
;;;;         tmr-irq-cnt, writes full w11 to GICC_EOIR, ERET.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, IRQ unmasked, SP_EL0,
;;;;       TPIDRRO_EL0=#xC0001420).
;;;;   - NS EL0t:
;;;;     - Invokes SVC #1 (UART-A loopback) and verifies #x21534F48.
;;;;     - Invokes SVC #2 (APB-DMA ch0) and verifies TX/RX status.
;;;;     - Invokes SVC #3 (TMR1 SPI 0) and spins until tmr-irq-cnt == 1 (no WFI;
;;;;       host loop calls soc-advance 100 + sys.nx.soc::soc-irqs once
;;;;       tmr-req == 1).
;;;;     - Writes done marker #xD1420000 and parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)
(defconstant +tmr+             #x60005000)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +apbdma+          #x60020000)
(defconstant +apbdma-c0+       #x60021000)
(defconstant +uarta+           #x70006000)
(defconstant +pmc+             #x7000E000)
(defconstant +pmc-base+        #x7000E400)
(defconstant +pmc-scratch0+    #x7000E440)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+        #x7C010000)
(defconstant +sp-el3-c0+       #x7C013000)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000, slot #x10)
(defconstant +el1-boot-pa+     #x80010000)
(defconstant +el1-high-pa+     #x80010400)
(defconstant +el1-svc-pa+      #x80010800)
(defconstant +el1-irq-pa+      #x80010C00)
(defconstant +vbar-el1-pa+     #x80014000)
(defconstant +sp-el1-pa+       #x80016800)
(defconstant +shared-pa+       #x80020000)

;; EL0 backing physical pages
(defconstant +el0-code-pa+     #x80032000)
(defconstant +el0-stk-pa+      #x80034000)

;; APB-DMA physical buffers (non-cached DMA addressing)
(defconstant +dma-src+         #x80048000)
(defconstant +dma-dst+         #x80049000)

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
;;   EL1: #x10 (boot/high/svc/irq), #x14 (VBAR_EL1), #x16 (SP_EL1),
;;        #x20 (shared), #x21 (GICD), #x22 (GICC), #x23 (UART-A),
;;        #x24 (APB-DMA global), #x25 (APB-DMA ch0), #x26 (PMC), #x27 (TMR1))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-svc+      #xFFFFFFFF80010800)
(defconstant +va-el1-irq+      #xFFFFFFFF80010C00)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-gicd+         #xFFFFFFFF80021000)
(defconstant +va-gicc+         #xFFFFFFFF80022000)
(defconstant +va-uarta+        #xFFFFFFFF80023000)
(defconstant +va-apbdma+       #xFFFFFFFF80024000)
(defconstant +va-apbdma-c0+    #xFFFFFFFF80025000)
(defconstant +va-pmc+          #xFFFFFFFF80026000)
(defconstant +va-tmr+          #xFFFFFFFF80027000)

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
(defconstant +scr-el3-ns+      #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+      #x80000000)
(defconstant +spsr-el1h+       #x000003C5)
(defconstant +spsr-el0t+       #x00000000)

;; UART-A offsets & expected loopback word ('H','O','S','!' LE)
(defconstant +uart-thr+        #x00)
(defconstant +uart-rbr+        #x00)
(defconstant +uart-mcr+        #x10)
(defconstant +uart-loopback+   #x10)
(defconstant +uart-word-want+  #x21534F48)

;; APB-DMA offsets (ch0 relative to +apbdma-c0+ = +apbdma+ + #x1000)
(defconstant +dma-cmd+         #x000)
(defconstant +dma-c0-csr+      #x000)
(defconstant +dma-c0-sta+      #x004)
(defconstant +dma-c0-bytes+    #x008)
(defconstant +dma-c0-ahb+      #x010)
(defconstant +dma-c0-apb+      #x018)
(defconstant +dma-c0-wcnt+     #x020)
(defconstant +pmc-scr0-off+    #x440)
(defconstant +dma-ise-eoc+     #x40000000)
(defconstant +dma-tx-last+     #xD0A0000F)
(defconstant +dma-rx-pat+      #xA5B6C7D8)

;; TMR1 offsets & GIC INTID
(defconstant +tmr1-ptv+        #x000)
(defconstant +tmr1-pcr+        #x004)
(defconstant +tmr1-oneshot-50+ #x80000031) ; EN=1, PER=0, PTV=49 (50 us)
(defconstant +tmr1-intid+      32)         ; SPI 0 -> GIC INTID 32

;; Test values & sentinels
(defconstant +tpidrro-tag+     #xC0001420)
(defconstant +done-mark+       #xD1420000)
(defconstant +fail-mark+       #xBAD14200)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+      #x00)
(defconstant +off-el1-cur+      #x04)
(defconstant +off-el0-cur+      #x08)
(defconstant +off-svc-uart-cnt+ #x0C)
(defconstant +off-svc-dma-cnt+  #x10)
(defconstant +off-svc-tmr-cnt+  #x14)
(defconstant +off-uart-word+    #x18)
(defconstant +off-dma-tx-sta+   #x1C)
(defconstant +off-dma-bytes+    #x20)
(defconstant +off-dma-tx-word+  #x24)
(defconstant +off-dma-rx-sta+   #x28)
(defconstant +off-dma-sta-clr+  #x2C)
(defconstant +off-tmr-req+      #x30)
(defconstant +off-tmr-irq-cnt+  #x34)
(defconstant +off-tmr-iar+      #x38)
(defconstant +off-tmr-stat+     #x3C)
(defconstant +off-esr-el1+      #x40)
(defconstant +off-el0-tpidrro+  #x44)
(defconstant +off-uart-svc-ret+ #x48)
(defconstant +off-dma-svc-ret+  #x4C)
(defconstant +off-tmr-svc-ret+  #x50)
(defconstant +off-fault-cnt+    #x54)
(defconstant +off-fault-esr+    #x58)
(defconstant +off-done+         #x5C)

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
(defun a64-orr-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsl-w-imm (rd rn shift)
  (declare (type u32 rd rn shift))
  (logior #x53000000
          (ash (logand (- 32 shift) 31) 16)
          (ash (- 31 shift) 10)
          (ash rn 5)
          rd))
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
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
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

(defun emit-uart-loopback-byte (base-reg byte-val shift acc-reg)
  (declare (type u32 base-reg byte-val shift acc-reg))
  (emit-mmio-w32 base-reg +uart-thr+ byte-val)
  (emit (a64-ldrw 14 base-reg +uart-rbr+))
  (emit-imm32 13 #xFF)
  (emit (a64-and-w-reg 14 14 13))
  (when (/= shift 0)
    (emit (a64-lsl-w-imm 14 14 shift)))
  (emit (a64-orr-w-reg acc-reg acc-reg 14)))

(defun patch-b (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b (ash (- target-pa branch-pa) -2))))

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (w32 branch-pa (a64-b-eq (ash (- target-pa branch-pa) -2))))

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
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+  +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+  +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+   +pte-el0-rw-ng+))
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
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +gicd+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +gicc+        +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x23 8))  (logior +uarta+       +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x24 8))  (logior +apbdma+      +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x25 8))  (logior +apbdma-c0+   +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x26 8))  (logior +pmc+         +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x27 8))  (logior +tmr+         +pte-el1-dev+)))

(defun emit-el3 ()
  ;; Secure EL3 entry at +tzram-c0+
  (emit-at +tzram-c0+)
  (emit-imm32 10 +sp-el3-c0+)
  (emit (a64-mov-sp 10))
  (emit (a64-mrs-currentel 10))
  (emit-imm32 23 +shared-pa+)
  (emit (a64-strw 10 23 +off-el3-cur+))

  ;; Configure GICv2 Secure distributor/CPU interface: Group 1, CTLR=3, PMR=#xFF
  (emit-imm32 21 +gicd+)
  (emit-imm32 22 +gicc+)
  (emit-mmio-w32 21 #x080 #xFFFFFFFF)  ; GICD_IGROUPR0
  (emit-mmio-w32 21 #x084 #xFFFFFFFF)  ; GICD_IGROUPR1
  (emit-mmio-w32 21 #x088 #xFFFFFFFF)  ; GICD_IGROUPR2
  (emit-mmio-w32 21 #x08C #xFFFFFFFF)  ; GICD_IGROUPR3
  (emit-mmio-w32 21 #x000 #x00000003)  ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 22 #x004 #x000000FF)  ; GICC_PMR = 0xFF
  (emit-mmio-w32 22 #x000 #x00000003)  ; GICC_CTLR = EnableGrp0 | EnableGrp1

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

  ;; High-VA EL1h setup: enable GICv2 SPI 0 (INTID 32), install VBAR_EL1/SP_EL1, ERET to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-gicd+)
  (emit-mmio-w32 10 #x104 #x00000001)  ; GICD_ISENABLER1 bit 0 = INTID 32 (SPI 0)
  (emit-mmio-w32 10 #x820 #x00000001)  ; GICD_ITARGETSR8 byte 0 (INTID 32) = CPU 0
  (emit-imm64 10 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 10))
  (emit-imm64 10 +va-sp-el1+)
  (emit (a64-mov-sp 10))
  (emit +insn-isb+)
  (emit-imm64 10 +va-el0-sp+)
  (emit (a64-msr-sp-el0 10))
  (emit-imm32 10 +tpidrro-tag+)
  (emit (a64-msr-tpidrro-el0 10))
  (emit-imm32 10 +spsr-el0t+)          ; EL0t, IRQ unmasked
  (emit (a64-msr-spsr-el1 10))
  (emit-imm64 10 +va-el0-code+)
  (emit (a64-msr-elr-el1 10))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL1: slot 8 (+0x400) -> SVC handler; slots 5 (+0x280) & 9 (+0x480) -> IRQ handler
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (cond
      ((= slot 8)
       (emit-imm64 10 +va-el1-svc+)
       (emit (a64-br 10)))
      ((or (= slot 5) (= slot 9))
       (emit-imm64 11 +va-el1-irq+)
       (emit (a64-br 11)))
      (t
       (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11)))))

  ;; High-VA EL1 SVC handler (EC == #x15; never unmask IRQ before ERET)
  (emit-at +el1-svc-pa+)
  (let ((b-bad-ec 0) (b-not-1 0) (b-not-2 0) (b-not-3 0)
        (b-done-1 0) (b-done-2 0))
    (declare (type u64 b-bad-ec b-not-1 b-not-2 b-not-3 b-done-1 b-done-2))
    (emit (a64-mrs-esr-el1 10))
    (emit-imm64 12 +va-shared+)
    (emit (a64-strw 10 12 +off-esr-el1+))
    (emit (a64-lsr-w-26 11 10))
    (emit (a64-cmp-w-imm 11 #x15))
    (setq b-bad-ec *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Extract ISS into w11
    (emit-imm32 13 #xFFFF)
    (emit (a64-and-w-reg 11 10 13))

    ;; SVC #1: UART-A loopback of 'H', 'O', 'S', '!' -> #x21534F48
    (emit (a64-cmp-w-imm 11 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-uarta+)
    (emit-mmio-w32 16 +uart-mcr+ +uart-loopback+)
    (emit-imm32 15 0)
    ;; 'H' (#x48) << 0
    (emit-mmio-w32 16 +uart-thr+ #x48)
    (emit (a64-ldrw 14 16 +uart-rbr+))
    (emit-imm32 13 #xFF)
    (emit (a64-and-w-reg 14 14 13))
    (emit (a64-orr-w-reg 15 15 14))
    ;; 'O' (#x4F) << 8
    (emit-uart-loopback-byte 16 #x4F 8 15)
    ;; 'S' (#x53) << 16
    (emit-uart-loopback-byte 16 #x53 16 15)
    ;; '!' (#x21) << 24
    (emit-uart-loopback-byte 16 #x21 24 15)
    (emit (a64-strw 15 12 +off-uart-word+))
    ;; Increment svc-uart-cnt, return 0 in x0
    (emit (a64-ldrw 13 12 +off-svc-uart-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-uart-cnt+))
    (emit-imm32 0 0)
    (setq b-done-1 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #2: APB-DMA ch0 64-byte ONCE transfers against PMC_SCRATCH0
    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 11 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-apbdma+)
    (emit-imm64 17 +va-apbdma-c0+)
    (emit-imm64 18 +va-pmc+)
    (emit-mmio-w32 16 +dma-cmd+ #x80000000) ; GEN = 1
    ;; DIR=1 (DRAM -> APB register), 64 bytes (WCOUNT = #x3C)
    (emit-mmio-w32 17 +dma-c0-ahb+  +dma-src+)
    (emit-mmio-w32 17 +dma-c0-apb+  +pmc-scratch0+)
    (emit-mmio-w32 17 +dma-c0-wcnt+ #x3C)
    (emit-mmio-w32 17 +dma-c0-csr+  #x98000000) ; ENB | DIR | ONCE
    (emit (a64-ldrw 14 17 +dma-c0-sta+))
    (emit (a64-strw 14 12 +off-dma-tx-sta+))
    (emit (a64-ldrw 14 17 +dma-c0-bytes+))
    (emit (a64-strw 14 12 +off-dma-bytes+))
    (emit (a64-ldrw 14 18 +pmc-scr0-off+))
    (emit (a64-strw 14 12 +off-dma-tx-word+))
    (emit-mmio-w32 17 +dma-c0-sta+ +dma-ise-eoc+) ; W1C ISE_EOC
    ;; DIR=0 (APB register -> DRAM), 64 bytes (WCOUNT = #x3C)
    (emit-mmio-w32 18 +pmc-scr0-off+ +dma-rx-pat+)
    (emit-mmio-w32 17 +dma-c0-ahb+  +dma-dst+)
    (emit-mmio-w32 17 +dma-c0-apb+  +pmc-scratch0+)
    (emit-mmio-w32 17 +dma-c0-wcnt+ #x3C)
    (emit-mmio-w32 17 +dma-c0-csr+  #x88000000) ; ENB | ONCE (DIR=0)
    (emit (a64-ldrw 14 17 +dma-c0-sta+))
    (emit (a64-strw 14 12 +off-dma-rx-sta+))
    (emit-mmio-w32 17 +dma-c0-sta+ +dma-ise-eoc+) ; W1C ISE_EOC
    (emit (a64-ldrw 14 17 +dma-c0-sta+))
    (emit (a64-strw 14 12 +off-dma-sta-clr+))
    ;; Increment svc-dma-cnt, return 0 in x0
    (emit (a64-ldrw 13 12 +off-svc-dma-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-dma-cnt+))
    (emit-imm32 0 0)
    (setq b-done-2 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #3: arm TMR1 one-shot timer (50 us, SPI 0 / INTID 32), signal tmr-req = 1
    (patch-b-ne b-not-2 *emit-pc*)
    (emit (a64-cmp-w-imm 11 3))
    (setq b-not-3 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-tmr+)
    (emit-mmio-w32 16 +tmr1-ptv+ +tmr1-oneshot-50+)
    (emit-mmio-w32 12 +off-tmr-req+ 1)
    ;; Increment svc-tmr-cnt, return 0 in x0
    (emit (a64-ldrw 13 12 +off-svc-tmr-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-tmr-cnt+))
    (emit-imm32 0 0)

    (patch-b b-done-1 *emit-pc*)
    (patch-b b-done-2 *emit-pc*)
    (emit +insn-eret+)

    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-3 bad-pa)
      (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

  ;; High-VA EL1 IRQ handler (uses w11 + x25..x29, preserves EL0 x0..x10 / x19)
  (emit-at +el1-irq-pa+)
  (let ((b-spur 0) (b-unexp 0) (b-eoir 0))
    (declare (type u64 b-spur b-unexp b-eoir))
    (emit-imm64 28 +va-gicc+)
    (emit-imm64 29 +va-shared+)
    (emit (a64-ldrw 11 28 #x0C))        ; w11 = GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))      ; spurious IRQ check
    (setq b-spur *emit-pc*)
    (emit (a64-b-eq 0))
    (emit (a64-cmp-w-imm 11 +tmr1-intid+))
    (setq b-unexp *emit-pc*)
    (emit (a64-b-ne 0))
    ;; TMR1 SPI 0 (INTID 32): record IAR, increment count, W1C TMR1_PCR bit 30
    (emit (a64-strw 11 29 +off-tmr-iar+))
    (emit (a64-ldrw 26 29 +off-tmr-irq-cnt+))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 +off-tmr-irq-cnt+))
    (emit-imm64 26 +va-tmr+)
    (emit-imm32 25 (ash 1 30))
    (emit (a64-strw 25 26 +tmr1-pcr+))  ; W1C TMR1_PCR bit 30
    (emit (a64-ldrw 25 26 +tmr1-pcr+))
    (emit (a64-strw 25 29 +off-tmr-stat+))
    (setq b-eoir *emit-pc*)
    (emit (a64-b 0))
    ;; Unexpected INTID
    (patch-b-ne b-unexp *emit-pc*)
    (emit (a64-ldrw 26 29 +off-fault-cnt+))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 +off-fault-cnt+))
    (emit (a64-strw 11 29 +off-fault-esr+))
    ;; Write full w11 to GICC_EOIR
    (patch-b b-eoir *emit-pc*)
    (emit (a64-strw 11 28 #x10))
    ;; Spurious return
    (patch-b-eq b-spur *emit-pc*)
    (emit +insn-eret+)))

(defun emit-el0 ()
  ;; Uses x0..x10 and callee-saved-convention base x19 (shared)
  (emit-at +el0-code-pa+)
  (let ((loop-spin 0)
        (b-f1 0) (b-f2 0) (b-f3 0) (b-f4 0))
    (declare (type u64 loop-spin b-f1 b-f2 b-f3 b-f4))
    (emit-imm64 19 +va-el0-shared+)
    ;; Record EL0 level (0) and TPIDRRO_EL0
    (emit-imm32 10 0)
    (emit (a64-strw 10 19 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 19 +off-el0-tpidrro+))

    ;; SVC #1: UART-A loopback ('H','O','S','!' -> #x21534F48)
    (emit (a64-svc 1))
    (emit (a64-strw 0 19 +off-uart-svc-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-f1 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Verify UART-A loopback word == #x21534F48
    (emit (a64-ldrw 9 19 +off-uart-word+))
    (emit-imm32 8 +uart-word-want+)
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f2 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; SVC #2: APB-DMA ch0 transfer
    (emit (a64-svc 2))
    (emit (a64-strw 0 19 +off-dma-svc-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-f3 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; SVC #3: arm TMR1 one-shot timer (SPI 0 / INTID 32)
    (emit (a64-svc 3))
    (emit (a64-strw 0 19 +off-tmr-svc-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-f4 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Spin until tmr-irq-cnt == 1 (no WFI)
    (setq loop-spin *emit-pc*)
    (emit (a64-ldrw 9 19 +off-tmr-irq-cnt+))
    (emit (a64-cmp-w-imm 9 1))
    (emit (a64-b-ne (ash (- loop-spin *emit-pc*) -2)))

    ;; Success marker and park
    (emit-imm32 10 +done-mark+)
    (emit (a64-strw 10 19 +off-done+))
    (emit (a64-b 0))

    ;; Failure marker and park
    (let ((fail-pa *emit-pc*))
      (declare (type u64 fail-pa))
      (patch-b-ne b-f1 fail-pa)
      (patch-b-ne b-f2 fail-pa)
      (patch-b-ne b-f3 fail-pa)
      (patch-b-ne b-f4 fail-pa)
      (emit-imm32 10 +fail-mark+)
      (emit (a64-strw 10 19 +off-done+))
      (emit (a64-b 0)))))

(defun dma-dst-matches-p (want)
  (declare (type u32 want))
  (let ((i 0)
        (ok t))
    (declare (type u32 i))
    (loop while (and ok (< i 16)) do
      (when (/= (dev-dma-read32 (+ +dma-dst+ (* i 4))) want)
        (setq ok nil))
      (setq i (+ i 1)))
    ok))

(defun test-horizon-el0-svc-uart-dma-tmr ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  ;; Fill APB-DMA source buffer (64 bytes = 16 words) and zero destination buffer
  (dotimes (i 16)
    (declare (type u32 i))
    (dev-dma-write32 (+ +dma-src+ (* i 4)) (logior #xD0A00000 i))
    (dev-dma-write32 (+ +dma-dst+ (* i 4)) 0))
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

  (let ((steps 0)
        (advanced nil))
    (declare (type u32 steps))
    (loop while (and (< steps 12000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (when (and (not advanced)
                        (= (r32 (+ +shared-pa+ +off-tmr-req+)) 1))
               (soc-advance 100)
               (sys.nx.soc::soc-irqs)
               (setq advanced t))
             (setq steps (+ steps 1))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 4 0))
  (check "SVC counts and EC (svc-uart=1, svc-dma=1, svc-tmr=1, EC=#x15, ret=0,0,0)"
         (list (r32 (+ +shared-pa+ +off-svc-uart-cnt+))
               (r32 (+ +shared-pa+ +off-svc-dma-cnt+))
               (r32 (+ +shared-pa+ +off-svc-tmr-cnt+))
               (ash (r32 (+ +shared-pa+ +off-esr-el1+)) -26)
               (r32 (+ +shared-pa+ +off-uart-svc-ret+))
               (r32 (+ +shared-pa+ +off-dma-svc-ret+))
               (r32 (+ +shared-pa+ +off-tmr-svc-ret+)))
         '(1 1 1 #x15 0 0 0))
  (check "UART-A loopback word 'HOS!' (0x21534F48)"
         (r32 (+ +shared-pa+ +off-uart-word+)) +uart-word-want+)
  (check "APB-DMA ch0 64-byte TX/RX matched PMC_SCRATCH0 and W1C cleared ISE_EOC"
         (list (r32 (+ +shared-pa+ +off-dma-tx-sta+))
               (r32 (+ +shared-pa+ +off-dma-bytes+))
               (r32 (+ +shared-pa+ +off-dma-tx-word+))
               (r32 (+ +shared-pa+ +off-dma-rx-sta+))
               (r32 (+ +shared-pa+ +off-dma-sta-clr+))
               (dma-dst-matches-p +dma-rx-pat+))
         (list +dma-ise-eoc+ 64 +dma-tx-last+ +dma-ise-eoc+ 0 t))
  (check "TMR1 one-shot fired GICv2 SPI 0 (INTID 32) and cleared PCR bit 30"
         (list (r32 (+ +shared-pa+ +off-tmr-irq-cnt+))
               (r32 (+ +shared-pa+ +off-tmr-iar+))
               (logand (r32 (+ +shared-pa+ +off-tmr-stat+)) (ash 1 30))
               (gic-irq sys.nx.soc::*gic* 0))
         '(1 32 0 0))
  (check "TPIDRRO_EL0 preserved in EL0"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-svc-uart-dma-tmr)
(format t "nx_ccplex_horizon_el0_svc_uart_dma_tmr: all passed~%")
