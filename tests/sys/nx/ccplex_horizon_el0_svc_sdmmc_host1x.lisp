;;;; ccplex_horizon_el0_svc_sdmmc_host1x.lisp - Slice 139: Horizon Kernel
;;;;   Live EL0 SVC -> EL1 SDMMC4 eMMC DMA Block Write/Readback + Host1x
;;;;   Syncpoint GICv2 SPI 65 (INTID 97).
;;;;   - Core 0 boots in Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures HCR_EL2.RW=1, SCR_EL3=#x501, CNTFRQ_EL0=19200000.
;;;;     - Configures GICD_IGROUPR0..3=#xFFFFFFFF, GICD_CTLR=#x3, GICC_PMR=#xFF,
;;;;       GICC_CTLR=#x3.
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1, unique
;;;;       (va >> 12) & #x3F TLB slots). Maps GICD, GICC, SDMMC4, and Host1x
;;;;       (pages #x50002000 and #x50003000) as Device-nGnRnE (AttrIndx=1).
;;;;     - Enables GICv2 SPI 65 (INTID 97, GICD_ISENABLER3 bit 1, target CPU0).
;;;;     - Installs VBAR_EL1 with:
;;;;       - SVC handler (EC == #x15, IRQ stays masked before ERET):
;;;;         - SVC #1: translates EL0 write/read buffer VAs to PAs, runs SDMMC4
;;;;           eMMC CMD24 DMA write to block 2 then CMD17 DMA readback,
;;;;           increments svc-sd-cnt, returns 0 in x0, ERET.
;;;;         - SVC #2: arms Host1x syncpoint 0 threshold = 1, enables CPU0
;;;;           threshold IRQ, increments syncpoint 0, increments svc-h1x-cnt,
;;;;           returns 0 in x0, ERET.
;;;;       - IRQ handler (wired at both +0x280 and +0x480): reads GICC_IAR into
;;;;         w11, checks CMP w11, #1023; B.EQ, checks INTID == 97, records
;;;;         spi65-iar, increments spi65-cnt, W1Cs Host1x syncpoint threshold
;;;;         status (#x2F80), writes full w11 to GICC_EOIR, ERET.
;;;;     - Drops to NS EL0t (SPSR_EL1=0, IRQ unmasked, SP_EL0,
;;;;       TPIDRRO_EL0=#xC0001390).
;;;;   - NS EL0t:
;;;;     - Fills 512-byte EL0 write buffer with #x13900000 + i and clears read
;;;;       buffer.
;;;;     - Issues SVC #1 (SDMMC4 write+readback) and verifies first, middle, and
;;;;       last words of the readback buffer match the written pattern.
;;;;     - Issues SVC #2 (Host1x syncpoint trigger) and spins until
;;;;       spi65-cnt == 1 (no WFI).
;;;;     - Writes done marker #xD1390000 and parks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+             #xFFFFFFFF)
(defconstant +host1x+          #x50000000)
(defconstant +host1x-p2+       #x50002000)
(defconstant +host1x-p3+       #x50003000)
(defconstant +gicd+            #x50041000)
(defconstant +gicc+            #x50042000)
(defconstant +car+             #x60006000)
(defconstant +flow+            #x60007000)
(defconstant +sb+              #x6000C000)
(defconstant +pmc+             #x7000E400)
(defconstant +sdmmc4-page+     #x700B0000)
(defconstant +sdmmc4+          #x700B0600)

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
(defconstant +sd-wr-pa+        #x80050000)
(defconstant +sd-rd-pa+        #x80051000)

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
;;   EL0: #x02 (code), #x04 (stack), #x05 (shared), #x06 (sd-wr), #x07 (sd-rd)
;;   EL1: #x10 (boot/high/svc/irq), #x14 (VBAR_EL1), #x16 (SP_EL1),
;;        #x20 (shared), #x21 (GICD), #x22 (GICC), #x23 (SDMMC4 page),
;;        #x24 (Host1x p2), #x25 (Host1x p3))
(defconstant +va-el1-high+     #xFFFFFFFF80010400)
(defconstant +va-el1-svc+      #xFFFFFFFF80010800)
(defconstant +va-el1-irq+      #xFFFFFFFF80010C00)
(defconstant +va-vbar-el1+     #xFFFFFFFF80014000)
(defconstant +va-sp-el1+       #xFFFFFFFF80016800)
(defconstant +va-shared+       #xFFFFFFFF80020000)
(defconstant +va-gicd+         #xFFFFFFFF80021000)
(defconstant +va-gicc+         #xFFFFFFFF80022000)
(defconstant +va-sdmmc4+       #xFFFFFFFF80023600)
(defconstant +va-h1x-p2+       #xFFFFFFFF80024000)
(defconstant +va-h1x-p3+       #xFFFFFFFF80025000)

(defconstant +va-el0-code+     #x0000000000402000)
(defconstant +va-el0-sp+       #x0000000000404F00)
(defconstant +va-el0-shared+   #x0000000000405000)
(defconstant +va-el0-sd-wr+    #x0000000000406000)
(defconstant +va-el0-sd-rd+    #x0000000000407000)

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

;; SDHCI register offsets (relative to +sdmmc4+ / +va-sdmmc4+)
(defconstant +sd-sdma+         #x00)
(defconstant +sd-blksize+      #x04)
(defconstant +sd-arg+          #x08)
(defconstant +sd-cmd+          #x0C)
(defconstant +sd-hostctl+      #x28)
(defconstant +sd-clkctl+       #x2C)
(defconstant +sd-intsts+       #x30)

;; Host1x register offsets (page-relative)
(defconstant +h1x-p2-stat0+    #xF80) ; #x2F80 - #x2000
(defconstant +h1x-p3-int-en0+  #x020) ; #x3020 - #x3000
(defconstant +h1x-p3-incr0+    #x060) ; #x3060 - #x3000
(defconstant +h1x-p3-syncpt0+  #x080) ; #x3080 - #x3000
(defconstant +h1x-p3-thresh0+  #x380) ; #x3380 - #x3000

(defconstant +host1x-intid+    97)    ; SPI 65 -> GIC INTID 32 + 65
(defconstant +sd-pattern-base+ #x13900000)
(defconstant +emmc-block+      2)

;; Test values & sentinels
(defconstant +tpidrro-tag+     #xC0001390)
(defconstant +done-mark+       #xD1390000)
(defconstant +fail-mark+       #xBAD13900)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+ / +va-el0-shared+
(defconstant +off-el3-cur+     #x00)
(defconstant +off-el1-cur+     #x04)
(defconstant +off-el0-cur+     #x08)
(defconstant +off-svc-sd-cnt+  #x0C)
(defconstant +off-svc-h1x-cnt+ #x10)
(defconstant +off-spi65-cnt+   #x14)
(defconstant +off-spi65-iar+   #x18)
(defconstant +off-h1x-val+     #x1C)
(defconstant +off-h1x-stat+    #x20)
(defconstant +off-esr-el1+     #x24)
(defconstant +off-el0-tpidrro+ #x28)
(defconstant +off-sd-svc-ret+  #x2C)
(defconstant +off-h1x-svc-ret+ #x30)
(defconstant +off-rd-first+    #x34)
(defconstant +off-rd-mid+      #x38)
(defconstant +off-rd-last+     #x3C)
(defconstant +off-fault-cnt+   #x40)
(defconstant +off-fault-esr+   #x44)
(defconstant +off-done+        #x48)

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
(defun a64-addx-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-sub-x-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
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

(defun attach-synthetic-emmc ()
  (let* ((card (dev.storage.sdhci::sdhci-card sys.nx.soc::*sdmmc4*))
         (med (dev.storage.sdcard::sd-med card)))
    (setf (dev.storage.blk::blk-file med) 0
          (dev.storage.blk::blk-bs med) 512
          (dev.storage.blk::blk-bytes med) (* 2 8192 512)
          (dev.storage.blk::blk-sparse med) 0
          (dev.storage.blk::blk-ovf med) -1
          (dev.storage.blk::blk-overlay med) sys.nx.soc::+sd-overlay-base+
          (dev.storage.sdcard::sd-mmc card) 1
          (dev.storage.sdcard::sd-window card) 0
          (dev.storage.sdcard::sd-blocks card) 8192)
    (dev.storage.sdcard::sd-mmc-power-up card)
    ;; Clear overlay bitmap byte 0 so CMD17 sees only what CMD24 writes
    (wmem-write 8 (+ sys.nx.soc::+sd-overlay-base+ dev.storage.blk::+blk-overlay-map+) 0)
    ;; Assert bus power & clock before card init
    (w32 (+ +sdmmc4+ +sd-hostctl+) #x00000100) ; Bus power | SDMA
    (w32 (+ +sdmmc4+ +sd-clkctl+)  #x00000005)
    ;; Put eMMC card in TRAN state
    (dev.storage.sdcard::sd-command card 1 #x40FF8080)
    (dev.storage.sdcard::sd-command card 2 0)
    (dev.storage.sdcard::sd-command card 3 (ash 1 16))
    (dev.storage.sdcard::sd-command card 7 (ash 1 16))
    card))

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
  ;; TTBR0_EL1 (ASID=1): EL0 code/stack/shared/sd-wr/sd-rd + temp EL1 identity page
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+  +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+  +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 2 8))    (logior +el0-code-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 4 8))    (logior +el0-stk-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 5 8))    (logior +shared-pa+   +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 6 8))    (logior +sd-wr-pa+    +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-lo+ (* 7 8))    (logior +sd-rd-pa+    +pte-el0-rw-ng+))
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
  (w64 (+ +pt1-l3+ (* #x23 8))  (logior +sdmmc4-page+ +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x24 8))  (logior +host1x-p2+   +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x25 8))  (logior +host1x-p3+   +pte-el1-dev+)))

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

  ;; High-VA EL1h setup: enable GICv2 SPI 65 (INTID 97), install VBAR_EL1/SP_EL1, ERET to EL0t
  (emit-at +el1-high-pa+)
  (emit-imm64 10 +va-gicd+)
  (emit-mmio-w32 10 #x10C #x00000002)  ; GICD_ISENABLER3 bit 1 = INTID 97 (SPI 65)
  (emit-mmio-w32 10 #x860 #x00000100)  ; GICD_ITARGETSR24 byte 1 (INTID 97) = CPU 0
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
  (let ((b-bad-ec 0) (b-not-1 0) (b-not-2 0) (b-done 0))
    (declare (type u64 b-bad-ec b-not-1 b-not-2 b-done))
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

    ;; SVC #1: SDMMC4 eMMC CMD24 DMA write + CMD17 DMA readback (block 2)
    ;; x0 = EL0 write buffer VA, x1 = EL0 read buffer VA
    (emit (a64-cmp-w-imm 11 1))
    (setq b-not-1 *emit-pc*)
    (emit (a64-b-ne 0))
    ;; Translate EL0 write/read buffer VAs -> PAs
    (emit-imm64 14 +va-el0-sd-wr+)
    (emit-imm32 15 +sd-wr-pa+)
    (emit (a64-sub-x-reg 0 0 14))
    (emit (a64-add-x-reg 0 0 15))
    (emit-imm64 14 +va-el0-sd-rd+)
    (emit-imm32 15 +sd-rd-pa+)
    (emit (a64-sub-x-reg 1 1 14))
    (emit (a64-add-x-reg 1 1 15))
    ;; SDMMC4 CMD24 write block 2
    (emit-imm64 16 +va-sdmmc4+)
    (emit-mmio-w32 16 +sd-hostctl+ #x00000100) ; Bus power | SDMA
    (emit-mmio-w32 16 +sd-clkctl+  #x00000005)
    (emit (a64-strw 0 16 +sd-sdma+))
    (emit-mmio-w32 16 +sd-blksize+ (logior (ash 1 16) 512))
    (emit-mmio-w32 16 +sd-arg+     +emmc-block+)
    (emit-mmio-w32 16 +sd-cmd+     #x183A0003) ; CMD24 | DATA | R1 | DMA | BCNT | WR
    (emit-mmio-w32 16 +sd-intsts+  #x00000003) ; W1C CMD_COMPLETE | XFER_COMPLETE
    ;; SDMMC4 CMD17 read block 2 back into read buffer PA
    (emit (a64-strw 1 16 +sd-sdma+))
    (emit-mmio-w32 16 +sd-blksize+ (logior (ash 1 16) 512))
    (emit-mmio-w32 16 +sd-arg+     +emmc-block+)
    (emit-mmio-w32 16 +sd-cmd+     #x113A0013) ; CMD17 | DATA | R1 | DMA | BCNT | RD
    (emit-mmio-w32 16 +sd-intsts+  #x00000003) ; W1C CMD_COMPLETE | XFER_COMPLETE
    ;; Increment svc-sd-cnt, return 0 in x0
    (emit (a64-ldrw 13 12 +off-svc-sd-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-sd-cnt+))
    (emit-imm32 0 0)
    (setq b-done *emit-pc*)
    (emit (a64-b 0))

    ;; SVC #2: arm Host1x syncpoint 0 threshold = 1, enable CPU0 IRQ, increment syncpoint 0
    (patch-b-ne b-not-1 *emit-pc*)
    (emit (a64-cmp-w-imm 11 2))
    (setq b-not-2 *emit-pc*)
    (emit (a64-b-ne 0))
    (emit-imm64 16 +va-h1x-p3+)
    (emit-mmio-w32 16 +h1x-p3-thresh0+ 1)
    (emit-mmio-w32 16 +h1x-p3-int-en0+ 1)
    (emit-mmio-w32 16 +h1x-p3-incr0+   1) ; 0 -> 1 (fires SPI 65 / INTID 97)
    (emit (a64-ldrw 13 16 +h1x-p3-syncpt0+))
    (emit (a64-strw 13 12 +off-h1x-val+))
    ;; Increment svc-h1x-cnt, return 0 in x0
    (emit (a64-ldrw 13 12 +off-svc-h1x-cnt+))
    (emit (a64-addw-imm 13 13 1))
    (emit (a64-strw 13 12 +off-svc-h1x-cnt+))
    (emit-imm32 0 0)

    (patch-b b-done *emit-pc*)
    (emit +insn-eret+)

    (let ((bad-pa *emit-pc*))
      (declare (type u64 bad-pa))
      (patch-b-ne b-bad-ec bad-pa)
      (patch-b-ne b-not-2 bad-pa)
      (emit-fault-park +va-shared+ (a64-mrs-esr-el1 11))))

  ;; High-VA EL1 IRQ handler (uses w11 + x24..x29, preserves EL0 x0..x10 / x19..x21)
  (emit-at +el1-irq-pa+)
  (let ((b-spur 0) (b-unexp 0) (b-eoir 0))
    (declare (type u64 b-spur b-unexp b-eoir))
    (emit-imm64 28 +va-gicc+)
    (emit-imm64 29 +va-shared+)
    (emit (a64-ldrw 11 28 #x0C))        ; w11 = GICC_IAR
    (emit (a64-cmp-w-imm 11 1023))      ; spurious IRQ check
    (setq b-spur *emit-pc*)
    (emit (a64-b-eq 0))
    (emit (a64-cmp-w-imm 11 +host1x-intid+))
    (setq b-unexp *emit-pc*)
    (emit (a64-b-ne 0))
    ;; Host1x SPI 65 (INTID 97): record IAR, increment count, W1C status (#x2F80)
    (emit (a64-strw 11 29 +off-spi65-iar+))
    (emit (a64-ldrw 26 29 +off-spi65-cnt+))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 +off-spi65-cnt+))
    (emit-imm64 26 +va-h1x-p2+)
    (emit-imm32 25 1)
    (emit (a64-strw 25 26 +h1x-p2-stat0+)) ; W1C SYNCPT_THRESH_CPU0_INT_STATUS_0
    (emit (a64-ldrw 25 26 +h1x-p2-stat0+))
    (emit (a64-strw 25 29 +off-h1x-stat+))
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
  ;; Uses x0..x10 and callee-saved-convention bases x19 (shared), x20 (sd-wr), x21 (sd-rd)
  (emit-at +el0-code-pa+)
  (let ((loop-fill 0) (loop-spin 0)
        (b-f1 0) (b-f2 0) (b-f3 0) (b-f4 0) (b-f5 0))
    (declare (type u64 loop-fill loop-spin b-f1 b-f2 b-f3 b-f4 b-f5))
    (emit-imm64 19 +va-el0-shared+)
    (emit-imm64 20 +va-el0-sd-wr+)
    (emit-imm64 21 +va-el0-sd-rd+)
    ;; Record EL0 level (0) and TPIDRRO_EL0
    (emit-imm32 10 0)
    (emit (a64-strw 10 19 +off-el0-cur+))
    (emit (a64-mrs-tpidrro-el0 10))
    (emit (a64-strw 10 19 +off-el0-tpidrro+))

    ;; Fill 512-byte write buffer with +sd-pattern-base+ + i, clear read buffer
    (emit-imm32 2 +sd-pattern-base+)
    (emit-imm32 3 0)
    (emit-imm64 4 +va-el0-sd-wr+)
    (emit-imm64 5 +va-el0-sd-rd+)
    (setq loop-fill *emit-pc*)
    (emit (a64-strw 2 4 0))
    (emit (a64-strw 31 5 0))
    (emit (a64-addw-imm 2 2 1))
    (emit (a64-addx-imm 4 4 4))
    (emit (a64-addx-imm 5 5 4))
    (emit (a64-addw-imm 3 3 1))
    (emit (a64-cmp-w-imm 3 128))
    (emit (a64-b-ne (ash (- loop-fill *emit-pc*) -2)))

    ;; SVC #1: SDMMC4 eMMC CMD24 write + CMD17 readback on block 2
    (emit-imm64 0 +va-el0-sd-wr+)
    (emit-imm64 1 +va-el0-sd-rd+)
    (emit (a64-svc 1))
    (emit (a64-strw 0 19 +off-sd-svc-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-f1 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Verify first (0), middle (64 / #x100), and last (127 / #x1FC) readback words
    (emit (a64-ldrw 9 21 #x000))
    (emit (a64-strw 9 19 +off-rd-first+))
    (emit-imm32 8 +sd-pattern-base+)
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f2 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-ldrw 9 21 #x100))
    (emit (a64-strw 9 19 +off-rd-mid+))
    (emit-imm32 8 (+ +sd-pattern-base+ 64))
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f3 *emit-pc*)
    (emit (a64-b-ne 0))

    (emit (a64-ldrw 9 21 #x1FC))
    (emit (a64-strw 9 19 +off-rd-last+))
    (emit-imm32 8 (+ +sd-pattern-base+ 127))
    (emit (a64-cmp-w-reg 9 8))
    (setq b-f4 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; SVC #2: Host1x syncpoint 0 trigger (SPI 65 / INTID 97)
    (emit (a64-svc 2))
    (emit (a64-strw 0 19 +off-h1x-svc-ret+))
    (emit (a64-cmp-w-imm 0 0))
    (setq b-f5 *emit-pc*)
    (emit (a64-b-ne 0))

    ;; Spin until spi65-cnt == 1 (no WFI)
    (setq loop-spin *emit-pc*)
    (emit (a64-ldrw 9 19 +off-spi65-cnt+))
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
      (patch-b-ne b-f5 fail-pa)
      (emit-imm32 10 +fail-mark+)
      (emit (a64-strw 10 19 +off-done+))
      (emit (a64-b 0)))))

(defun test-horizon-el0-svc-sdmmc-host1x ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (attach-synthetic-emmc)
  (build-page-tables)
  (emit-el3)
  (emit-el1)
  (emit-el0)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 12000)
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
  (check "SVC counts and EC (svc-sd=1, svc-h1x=1, EC=#x15, ret=0,0)"
         (list (r32 (+ +shared-pa+ +off-svc-sd-cnt+))
               (r32 (+ +shared-pa+ +off-svc-h1x-cnt+))
               (ash (r32 (+ +shared-pa+ +off-esr-el1+)) -26)
               (r32 (+ +shared-pa+ +off-sd-svc-ret+))
               (r32 (+ +shared-pa+ +off-h1x-svc-ret+)))
         '(1 1 #x15 0 0))
  (check "SDMMC4 block 2 readback first/mid/last words match pattern"
         (list (r32 (+ +shared-pa+ +off-rd-first+))
               (r32 (+ +shared-pa+ +off-rd-mid+))
               (r32 (+ +shared-pa+ +off-rd-last+)))
         (list +sd-pattern-base+
               (+ +sd-pattern-base+ 64)
               (+ +sd-pattern-base+ 127)))
  (check "Host1x syncpoint 0 fired GICv2 SPI 65 (INTID 97) and cleared"
         (list (r32 (+ +shared-pa+ +off-h1x-val+))
               (r32 (+ +shared-pa+ +off-spi65-cnt+))
               (r32 (+ +shared-pa+ +off-spi65-iar+))
               (r32 (+ +shared-pa+ +off-h1x-stat+))
               (gic-irq sys.nx.soc::*gic* 0))
         '(1 1 97 0 0))
  (check "TPIDRRO_EL0 preserved in EL0"
         (r32 (+ +shared-pa+ +off-el0-tpidrro+)) +tpidrro-tag+)
  (check "zero unexpected faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el0-svc-sdmmc-host1x)
(format t "nx_ccplex_horizon_el0_svc_sdmmc_host1x: all passed~%")
