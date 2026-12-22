;;;; ccplex_horizon_soc_display_qspi.lisp - Slice 166: Horizon Kernel
;;;;   Live EL0 SVC -> EL1 Tegra X1 Display Controller (DC-A), DSI Panel,
;;;;   QSPI SPI-NOR Flash & ACTMON Driver Service.
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots). Maps DC-A (#x54200000..#x54202FFF),
;;;;       DSI (#x54300000), QSPI (#x70410000), and ACTMON (#x6000C000, base
;;;;       +0x800) as Device-nGnRnE (AttrIndx=1) in TTBR1.
;;;;     - Installs VBAR_EL1 with SVC handler (EC == #x15, IRQ stays masked
;;;;       before ERET):
;;;;       - SVC #1 (DC-A): selects Window A, programs WIN_OPTIONS/COLOR_DEPTH/
;;;;         SIZE/LINE_STRIDE/WINBUF_START_ADDR, enables C_DISPLAY and
;;;;         FRAME_END|V_BLANK IRQ, triggers STATE_CONTROL activation (verifies
;;;;         self-clear), and writes DC_CMD_GENERAL_INCR_SYNCPT (COND=0, INDX=5)
;;;;         to increment Host1x syncpt 5 live.
;;;;       - SVC #2 (DSI): sends SET_MAXIMUM_RETURN_PACKET_SIZE(3) + DCS read
;;;;         GET_DISPLAY_ID (04h), triggers HOST + IMM_BTA, reads JDI
;;;;         LAM062M109A panel ID from RX FIFO; then sends DCS Exit Sleep (11h)
;;;;         + Display On (29h) and reads back Power Mode (0Ah -> 9Ch).
;;;;       - SVC #3 (QSPI): checks reset FIFO_STATUS (#x00400005), unmasks RDY
;;;;         IRQ and enables IE_TX|IE_RX, runs RDID (9Fh -> #x001520C2), W1C
;;;;         clears RDY, runs 2-word SPI-NOR READ (03h) from offset #x000010,
;;;;         reads seeded flash words, leaves RDY=1 so SPI 10 (INTID 42) stays
;;;;         pending in GIC.
;;;;       - SVC #4 (ACTMON): sets DEV_INIT_AVG (#x5A5A) + DEV_CTRL bit 31,
;;;;         verifies DEV_AVG_COUNT readback and RO protection, verifies
;;;;         pre-seeded GLB_STATUS bit 0 == 1, W1C-clears DEV_INTR_STATUS (+0A4h),
;;;;         and verifies GLB_STATUS == 0 (clearing SPI 45 / INTID 77 in GIC).
;;;;     - Drops to NS EL0t (SPSR_EL1=0, SP_EL0, TPIDRRO_EL0=#xC0001660).
;;;;   - NS EL0t:
;;;;     - Invokes SVC #1..#4, verifies return values (0,0,0,0), writes
;;;;       done marker #xD1660000, and parks.
;;;;   - Host post-check: triggers one DC-A frame (tdc-frame + dc-sync-irq),
;;;;     asserts Host1x syncpt 5 == 1, DC-A INT_STATUS has FRAME_END|V_BLANK,
;;;;     GIC ISPENDR reflects SPI 73 (INTID 105) & SPI 10 (INTID 42) pending and
;;;;     SPI 45 (INTID 77) cleared, zero faults, and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +dc-pa0+          #x54200000)
(defconstant +dc-pa1+          #x54201000)
(defconstant +dc-pa2+          #x54202000)
(defconstant +dsi-pa+          #x54300000)
(defconstant +qspi-pa+         #x70410000)
(defconstant +actmon-page+     #x6000C000)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc-base+        #x7000E400)
(defconstant +gicd-ispendr1+   #x50041204)
(defconstant +gicd-ispendr2+   #x50041208)
(defconstant +gicd-ispendr3+   #x5004120C)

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
;;        #x20 (shared), #x21 (DC-A +0000), #x22 (DC-A +1000), #x23 (DC-A +2000),
;;        #x24 (DSI), #x25 (QSPI), #x26 (ACTMON page))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-svc+      #xFFFFFFFF80010800)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-dc0+          #xFFFFFFFF80021000)
(defconstant +va-dc1+          #xFFFFFFFF80022000)
(defconstant +va-dc2+          #xFFFFFFFF80023000)
(defconstant +va-dsi+          #xFFFFFFFF80024000)
(defconstant +va-qspi+         #xFFFFFFFF80025000)
(defconstant +va-actmon-page+  #xFFFFFFFF80026000)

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

;; DC-A offsets within pages #x21 (+0000), #x22 (+1000), #x23 (+2000)
(defconstant +dc-gen-syncpt+   #x000) ; page 0: DC_CMD_GENERAL_INCR_SYNCPT
(defconstant +dc-display-cmd+  #x0C8) ; page 0: word #x32
(defconstant +dc-int-status+   #x0DC) ; page 0: word #x37
(defconstant +dc-int-enable+   #x0E4) ; page 0: word #x39
(defconstant +dc-state-ctl+    #x104) ; page 0: word #x41
(defconstant +dc-win-hdr+      #x108) ; page 0: word #x42
(defconstant +dc1-win-opts+    #xC00) ; page 1: word #x700 (#x1C00 - #x1000)
(defconstant +dc1-color-depth+ #xC0C) ; page 1: word #x703 (#x1C0C - #x1000)
(defconstant +dc1-win-size+    #xC14) ; page 1: word #x705 (#x1C14 - #x1000)
(defconstant +dc1-line-stride+ #xC28) ; page 1: word #x70A (#x1C28 - #x1000)
(defconstant +dc2-winbuf-addr+ #x000) ; page 2: word #x800 (#x2000 - #x2000)

;; DSI offsets
(defconstant +dsi-rd-data+     #x024) ; word #x09
(defconstant +dsi-wr-data+     #x028) ; word #x0A
(defconstant +dsi-host-ctl+    #x03C) ; word #x0F
(defconstant +dsi-trigger+     #x04C) ; word #x13
(defconstant +dsi-status+      #x054) ; word #x15

;; QSPI offsets
(defconstant +qspi-cmd1+       #x000)
(defconstant +qspi-trans-st+   #x010)
(defconstant +qspi-fifo-st+    #x014)
(defconstant +qspi-dma-ctl+    #x020)
(defconstant +qspi-dma-blk+    #x024)
(defconstant +qspi-tx-fifo+    #x108)
(defconstant +qspi-rx-fifo+    #x188)
(defconstant +qspi-intr-mask+  #x18C)

;; ACTMON offsets within +va-actmon-page+ (#x6000C000, ACTMON base is +0x800)
(defconstant +act-glb-status+  #x800)
(defconstant +act-dev-ctrl+    #x880)
(defconstant +act-dev-initavg+ #x88C)
(defconstant +act-dev-avgcnt+  #x8A0)
(defconstant +act-dev-intrst+  #x8A4)

;; Test values & sentinels
(defconstant +flash-w0+        #xCAFEBABE)
(defconstant +flash-w1+        #x12345678)
(defconstant +act-avg-val+     #x00005A5A)
(defconstant +tpidrro-tag+     #xC0001660)
(defconstant +done-mark+       #xD1660000)
(defconstant +fail-mark+       #xBAD16600)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+      #x00)
(defconstant +off-el1-cur+      #x04)
(defconstant +off-el0-cur+      #x08)
(defconstant +off-svc-dc-cnt+   #x0C)
(defconstant +off-svc-dsi-cnt+  #x10)
(defconstant +off-svc-qspi-cnt+ #x14)
(defconstant +off-svc-act-cnt+  #x18)
(defconstant +off-esr-el1+      #x1C)
(defconstant +off-el0-tpidrro+  #x20)
(defconstant +off-dc-state-ctl+ #x24)
(defconstant +off-dsi-id-cnt+   #x28)
(defconstant +off-dsi-id-ack+   #x2C)
(defconstant +off-dsi-id-hdr+   #x30)
(defconstant +off-dsi-id-val+   #x34)
(defconstant +off-dsi-pm-cnt+   #x38)
(defconstant +off-dsi-pm-val+   #x3C)
(defconstant +off-qspi-rst-fs+  #x40)
(defconstant +off-qspi-rdid-ts+ #x44)
(defconstant +off-qspi-rdid+    #x48)
(defconstant +off-qspi-rd-w0+   #x4C)
(defconstant +off-qspi-rd-w1+   #x50)
(defconstant +off-qspi-rd-ts+   #x54)
(defconstant +off-act-avg+      #x58)
(defconstant +off-act-avg-ro+   #x5C)
(defconstant +off-act-glb-pre+  #x60)
(defconstant +off-act-glb-post+ #x64)
(defconstant +off-dc-ret+       #x68)
(defconstant +off-dsi-ret+      #x6C)
(defconstant +off-qspi-ret+     #x70)
(defconstant +off-act-ret+      #x74)
(defconstant +off-fault-cnt+    #x78)
(defconstant +off-fault-esr+    #x7C)
(defconstant +off-done+         #x80)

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
  (w64 (+ +pt1-l3+ (* #x21 8))  (logior +dc-pa0+      +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))  (logior +dc-pa1+      +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x23 8))  (logior +dc-pa2+      +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x24 8))  (logior +dsi-pa+      +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x25 8))  (logior +qspi-pa+     +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x26 8))  (logior +actmon-page+ +pte-el1-dev+)))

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

  ;; High-VA EL1 SVC handler (EC == #x15; never unmask IRQ before ERET)
  (emit-at +el1-svc-pa+)
  (let ((b-bad-ec 0) (b-not-1 0) (b-not-2 0) (b-not-3 0) (b-not-4 0)
        (b-done-1 0) (b-done-2 0) (b-done-3 0))
    (declare (type u64 b-bad-ec b-not-1 b-not-2 b-not-3 b-not-4
                   b-done-1 b-done-2 b-done-3))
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

    ;; SVC #1: DC-A Window A scanout setup + GENERAL_INCR_SYNCPT(COND=0, INDX=5)
    (emit (a64-cmp-w-imm 11 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-dc0+)
    (emit-mmio-w32 16 +dc-win-hdr+ #x10)         ; select Window A
    (emit-imm64 16 +va-dc1+)
    (emit-mmio-w32 16 +dc1-win-opts+ #x40000000) ; WIN_ENABLE
    (emit-mmio-w32 16 +dc1-color-depth+ #x0C)    ; B8G8R8A8
    (emit-mmio-w32 16 +dc1-win-size+ #x02D00500) ; 1280x720
    (emit-mmio-w32 16 +dc1-line-stride+ 5120)
    (emit-imm64 16 +va-dc2+)
    (emit-mmio-w32 16 +dc2-winbuf-addr+ #x82000000)
    (emit-imm64 16 +va-dc0+)
    (emit-mmio-w32 16 +dc-display-cmd+ #x20)     ; C_DISPLAY (mode 1)
    (emit-mmio-w32 16 +dc-int-enable+ #x06)      ; FRAME_END | V_BLANK
    (emit-mmio-w32 16 +dc-state-ctl+ #x03)       ; GENERAL_ACT_REQ | WIN_A_ACT_REQ
    (emit (a64-ldrw 14 16 +dc-state-ctl+))
    (emit (a64-strw 14 12 +off-dc-state-ctl+))
    (emit-mmio-w32 16 +dc-gen-syncpt+ 5)         ; IMMEDIATE incr Host1x syncpt 5
    (emit (a64-ldrw 13 12 +off-svc-dc-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-dc-cnt+))
    (emit-imm32 0 0)
    (setq b-done-1 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #2: DSI GET_DISPLAY_ID + Exit Sleep / Display On / Power Mode read
    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 11 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-dsi+)
    ;; Read JDI LAM062M109A panel ID (DCS 04h, maxret=3)
    (emit-mmio-w32 16 +dsi-wr-data+ #x00000337)
    (emit-mmio-w32 16 +dsi-wr-data+ #x00000406)
    (emit-mmio-w32 16 +dsi-trigger+ #x02)
    (emit-mmio-w32 16 +dsi-host-ctl+ #x08)
    (emit (a64-ldrw 14 16 +dsi-status+))
    (emit (a64-strw 14 12 +off-dsi-id-cnt+))
    (emit (a64-ldrw 14 16 +dsi-rd-data+))
    (emit (a64-strw 14 12 +off-dsi-id-ack+))
    (emit (a64-ldrw 14 16 +dsi-rd-data+))
    (emit (a64-strw 14 12 +off-dsi-id-hdr+))
    (emit (a64-ldrw 14 16 +dsi-rd-data+))
    (emit (a64-strw 14 12 +off-dsi-id-val+))
    ;; Exit Sleep (11h), Display On (29h), read Power Mode (0Ah, maxret=1)
    (emit-mmio-w32 16 +dsi-wr-data+ #x00001105)
    (emit-mmio-w32 16 +dsi-wr-data+ #x00002905)
    (emit-mmio-w32 16 +dsi-wr-data+ #x00000137)
    (emit-mmio-w32 16 +dsi-wr-data+ #x00000A06)
    (emit-mmio-w32 16 +dsi-trigger+ #x02)
    (emit-mmio-w32 16 +dsi-host-ctl+ #x08)
    (emit (a64-ldrw 14 16 +dsi-status+))
    (emit (a64-strw 14 12 +off-dsi-pm-cnt+))
    (emit (a64-ldrw 14 16 +dsi-rd-data+)) ; ack #x87
    (emit (a64-ldrw 14 16 +dsi-rd-data+)) ; hdr #x00011C
    (emit (a64-ldrw 14 16 +dsi-rd-data+)) ; power mode #x9C
    (emit (a64-strw 14 12 +off-dsi-pm-val+))
    (emit (a64-ldrw 13 12 +off-svc-dsi-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-dsi-cnt+))
    (emit-imm32 0 0)
    (setq b-done-2 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #3: QSPI RDID (9Fh) & 2-word SPI-NOR READ (03h) from offset #x000010
    (patch-b-ne b-not-2 *emit-pc*)
    (emit (a64-cmp-w-imm 11 3))
    (setq b-not-3 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-qspi+)
    (emit (a64-ldrw 14 16 +qspi-fifo-st+))
    (emit (a64-strw 14 12 +off-qspi-rst-fs+))
    (emit-mmio-w32 16 +qspi-intr-mask+ 0)        ; unmask RDY
    (emit-mmio-w32 16 +qspi-dma-ctl+ #x30000000) ; IE_RX | IE_TX
    ;; RDID (9Fh)
    (emit-mmio-w32 16 +qspi-tx-fifo+ #x0000009F)
    (emit-mmio-w32 16 +qspi-cmd1+ #xC0000000)    ; PIO | M_S
    (emit (a64-ldrw 14 16 +qspi-trans-st+))
    (emit (a64-strw 14 12 +off-qspi-rdid-ts+))
    (emit (a64-ldrw 14 16 +qspi-rx-fifo+))
    (emit (a64-strw 14 12 +off-qspi-rdid+))
    (emit-mmio-w32 16 +qspi-trans-st+ #x40000000) ; W1C RDY
    ;; READ (03h) 2 words from flash offset #x000010
    (emit-mmio-w32 16 +qspi-dma-blk+ 1)
    (emit-mmio-w32 16 +qspi-tx-fifo+ #x10000003)
    (emit-mmio-w32 16 +qspi-cmd1+ #xC0000000)
    (emit (a64-ldrw 14 16 +qspi-trans-st+))
    (emit (a64-strw 14 12 +off-qspi-rd-ts+))
    (emit (a64-ldrw 14 16 +qspi-rx-fifo+))
    (emit (a64-strw 14 12 +off-qspi-rd-w0+))
    (emit (a64-ldrw 14 16 +qspi-rx-fifo+))
    (emit (a64-strw 14 12 +off-qspi-rd-w1+))
    ;; Leave RDY=1 so SPI 10 (INTID 42) remains pending in GIC
    (emit (a64-ldrw 13 12 +off-svc-qspi-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-qspi-cnt+))
    (emit-imm32 0 0)
    (setq b-done-3 *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #4: ACTMON DEV_AVG_COUNT (RO) & GLB_STATUS W1C clear
    (patch-b-ne b-not-3 *emit-pc*)
    (emit (a64-cmp-w-imm 11 4))
    (setq b-not-4 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-actmon-page+)
    (emit-mmio-w32 16 +act-dev-initavg+ +act-avg-val+)
    (emit-mmio-w32 16 +act-dev-ctrl+ #x80000001)
    (emit (a64-ldrw 14 16 +act-dev-avgcnt+))
    (emit (a64-strw 14 12 +off-act-avg+))
    ;; Verify RO protection on DEV_AVG_COUNT
    (emit-mmio-w32 16 +act-dev-avgcnt+ #xDEADBEEF)
    (emit (a64-ldrw 14 16 +act-dev-avgcnt+))
    (emit (a64-strw 14 12 +off-act-avg-ro+))
    ;; Verify pre-seeded GLB_STATUS bit 0 == 1, then W1C clear DEV_INTR_STATUS
    (emit (a64-ldrw 14 16 +act-glb-status+))
    (emit (a64-strw 14 12 +off-act-glb-pre+))
    (emit-mmio-w32 16 +act-dev-intrst+ 1)
    (emit (a64-ldrw 14 16 +act-glb-status+))
    (emit (a64-strw 14 12 +off-act-glb-post+))
    (emit (a64-ldrw 13 12 +off-svc-act-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-act-cnt+))
    (emit-imm32 0 0)

    (let ((eret-pa *emit-pc*))
      (declare (type u64 eret-pa))
      (patch-b b-done-1 eret-pa)
      (patch-b b-done-2 eret-pa)
      (patch-b b-done-3 eret-pa)
      (emit +insn-eret+))

    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-4 bad-pa)
      (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11)))))

(defun emit-el0 ()
  ;; Uses x0..x10 and callee-saved-convention base x19 (shared)
  (emit-at +el0-code-pa+)
  (let ((b-f1 0) (b-f2 0) (b-f3 0) (b-f4 0))
    (declare (type u64 b-f1 b-f2 b-f3 b-f4))
    (emit-imm64 19 +va-el0-shared+)
    (emit-imm32 10 0)
    (emit (a64-strw 10 19 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 19 +off-el0-tpidrro+))

    (emit (a64-svc 1))
    (emit (a64-strw 0 19 +off-dc-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-f1 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-svc 2))
    (emit (a64-strw 0 19 +off-dsi-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-f2 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-svc 3))
    (emit (a64-strw 0 19 +off-qspi-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-f3 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-svc 4))
    (emit (a64-strw 0 19 +off-act-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-f4 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit-imm32 10 +done-mark+)
    (emit (a64-strw 10 19 +off-done+))
    (emit (a64-b 0))

    (let ((fail-pa *emit-pc*))
      (declare (type u64 fail-pa))
      (patch-b-ne b-f1 fail-pa)
      (patch-b-ne b-f2 fail-pa)
      (patch-b-ne b-f3 fail-pa)
      (patch-b-ne b-f4 fail-pa)
      (emit-imm32 10 +fail-mark+)
      (emit (a64-strw 10 19 +off-done+))
      (emit (a64-b 0)))))

(defun test-horizon-soc-display-qspi ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))

  ;; Seed QSPI SPI-NOR flash words at #x010 and ACTMON device 0 interrupt status
  (sys.nx.soc::qspi-flash-put32 #x010 +flash-w0+)
  (sys.nx.soc::qspi-flash-put32 #x014 +flash-w1+)
  (setf (dev-reg sys.nx.soc::*actmon* #x0A4) 1)
  (sys.nx.soc::actmon-sync-irq)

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

  ;; Trigger one DC-A frame and sync its IRQ to LIC/GIC SPI 73 (INTID 105)
  (dev.soc.tegra:tdc-frame sys.nx.soc::*dc*)
  (sys.nx.soc::dc-sync-irq)

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL1=4, EL0=0)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+))
               (r32 (+ +shared-pa+ +off-el0-cur+)))
         '(12 4 0))
  (check "SVC counts and EC (dc=1, dsi=1, qspi=1, actmon=1, EC=#x15, ret=0,0,0,0)"
         (list (r32 (+ +shared-pa+ +off-svc-dc-cnt+))
               (r32 (+ +shared-pa+ +off-svc-dsi-cnt+))
               (r32 (+ +shared-pa+ +off-svc-qspi-cnt+))
               (r32 (+ +shared-pa+ +off-svc-act-cnt+))
               (ash (r32 (+ +shared-pa+ +off-esr-el1+)) -26)
               (r32 (+ +shared-pa+ +off-dc-ret+))
               (r32 (+ +shared-pa+ +off-dsi-ret+))
               (r32 (+ +shared-pa+ +off-qspi-ret+))
               (r32 (+ +shared-pa+ +off-act-ret+)))
         '(1 1 1 1 #x15 0 0 0 0))
  (check "DC-A STATE_CONTROL self-clear, FRAME_END|V_BLANK, Host1x syncpt 5=1"
         (list (r32 (+ +shared-pa+ +off-dc-state-ctl+))
               (logand (r32 (+ +dc-pa0+ +dc-int-status+)) #x06)
               (aref (dev.soc.tegra::th1x-syncpt sys.nx.soc::*host1x*) 5))
         '(0 #x06 1))
  (check "DSI GET_DISPLAY_ID (JDI LAM062M109A) and DCS Power Mode (0x9C)"
         (list (r32 (+ +shared-pa+ +off-dsi-id-cnt+))
               (r32 (+ +shared-pa+ +off-dsi-id-ack+))
               (r32 (+ +shared-pa+ +off-dsi-id-hdr+))
               (r32 (+ +shared-pa+ +off-dsi-id-val+))
               (r32 (+ +shared-pa+ +off-dsi-pm-cnt+))
               (r32 (+ +shared-pa+ +off-dsi-pm-val+)))
         '(3 #x87 #x00031C #x00090010 3 #x9C))
  (check "QSPI reset FIFO_STATUS, RDID (9Fh), and 2-word SPI-NOR READ (03h)"
         (list (r32 (+ +shared-pa+ +off-qspi-rst-fs+))
               (r32 (+ +shared-pa+ +off-qspi-rdid-ts+))
               (r32 (+ +shared-pa+ +off-qspi-rdid+))
               (r32 (+ +shared-pa+ +off-qspi-rd-ts+))
               (r32 (+ +shared-pa+ +off-qspi-rd-w0+))
               (r32 (+ +shared-pa+ +off-qspi-rd-w1+)))
         (list #x00400005 #x40FF0001 #x001520C2 #x40FF0002 +flash-w0+ +flash-w1+))
  (check "ACTMON DEV_AVG_COUNT RO and GLB_STATUS W1C clear"
         (list (r32 (+ +shared-pa+ +off-act-avg+))
               (r32 (+ +shared-pa+ +off-act-avg-ro+))
               (r32 (+ +shared-pa+ +off-act-glb-pre+))
               (r32 (+ +shared-pa+ +off-act-glb-post+)))
         (list +act-avg-val+ +act-avg-val+ 1 0))
  (check "GIC ISPENDR reflects SPI 10 (QSPI=1), SPI 45 (ACTMON=0), SPI 73 (DC-A=1)"
         (let ((sys.nx.soc::*soc-ns* 0))
           (list (logand (r32 +gicd-ispendr1+) #x0400)
                 (logand (r32 +gicd-ispendr2+) #x2000)
                 (logand (r32 +gicd-ispendr3+) #x0200)))
         '(#x0400 0 #x0200))
  (check "TPIDRRO_EL0 preserved in EL0"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-soc-display-qspi)
(format t "nx_ccplex_horizon_soc_display_qspi: all passed~%")
