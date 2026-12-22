;;;; ccplex_gm20b_irq_bar0_edge.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying GM20B BAR0 NV_PMC_BOOT_0 / PTIMER / NV_PMC_INTR_* semantics,
;;;; BAR1 physical-mode safety, and live GIC-400 Group 1 delivery of INT_GPU
;;;; (SPI 157 = INTID 189, LIC bank 4 bit 29).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+        #xFFFFFFFF)
(defconstant +gm20b-bar0+ #x57000000)
(defconstant +gm20b-bar1+ #x58000000)
(defconstant +gicd+       #x50041000)
(defconstant +gicc+       #x50042000)
(defconstant +lic+        #x60004000)
(defconstant +car+        #x60006000)
(defconstant +flow+       #x60007000)
(defconstant +sb+         #x6000C000)
(defconstant +pmc+        #x7000E400)
(defconstant +tzram+      #x7C010000)

;; DRAM layout
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)

;; GM20B BAR0 offsets (UNVERIFIED live boot)
(defconstant +nv-pmc-boot-0+     #x000)
(defconstant +nv-pmc-intr-0+     #x100)
(defconstant +nv-pmc-intr-rd-0+  #x110)
(defconstant +nv-pmc-intr-en-0+  #x140)
(defconstant +nv-pmc-intr-set-0+ #x144)
(defconstant +nv-pmc-intr-clr-0+ #x148)
(defconstant +nv-bus-bar1-block+ #x1704)
(defconstant +nv-ptimer-time-0+  #x9400)

;; GIC-400 INT_GPU (SPI 157 = INTID 189, LIC bank 4 bit 29; UNVERIFIED live boot)
(defconstant +irq-gpu+   189)
(defconstant +done-mark+ #xBEEF0094)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa)   (soc-read32 pa))

;; Minimal AArch64 encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm12)
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm12)
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-bne (imm19)
  (logior #x54000001 (ash (logand imm19 #x7FFFF) 5)))
(defun a64-mov-sp (rn)       (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-daifclr+ #xD50342FF)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base off val)
  (emit-imm32 0 base)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 in Secure EL3 before dropping to NS EL1h:
  ;; INTID 189 (GM20B INT_GPU, SPI 157) = bank 5 bit 29 (#x20000000).
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x094 #x20000000) ; IGROUPR5: INTID 189 -> Group 1
  (emit-mmio-w32 +gicd+ #x114 #x20000000) ; ISENABLER5: INTID 189
  (emit-mmio-w32 +gicd+ #x8BC #x00000100) ; ITARGETSR47: INTID 189 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #x000000FF) ; PMR
  (emit-mmio-w32 +gicc+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-imm32 0 #x80000000)              ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000501)              ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x000003C5)              ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Read GICC_IAR -> w10
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x0C))
  ;; Store INTID at +shared+ + #x100, increment count at +shared+ + #xF0
  (emit-imm32 11 +shared+)
  (emit (a64-strw 10 11 #x100))
  (emit (a64-ldrw 12 11 #xF0))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #xF0))
  ;; Capture NV_PMC_INTR_READ_0 (+110h) and clear NV_PMC_INTR_0 (+100h)
  (emit-imm32 12 +gm20b-bar0+)
  (emit (a64-ldrw 13 12 +nv-pmc-intr-rd-0+))
  (emit (a64-strw 13 11 #x20))
  (emit (a64-strw 31 12 +nv-pmc-intr-0+))
  ;; GICC_EOIR <- w10
  (emit (a64-strw 10 9 #x10))
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  ;; Unmask IRQ in NS EL1h
  (emit +insn-daifclr+)
  ;; Assert GM20B NV_PMC_INTR_0 bit 0 (masked), then unmask via EN_SET_0
  (emit-mmio-w32 +gm20b-bar0+ +nv-pmc-intr-0+ #x00000001)
  (emit-mmio-w32 +gm20b-bar0+ +nv-pmc-intr-set-0+ #x00000001)
  ;; Wait until IRQ 1 (INTID 189) has arrived
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 4 3 #xF0))
  (emit (a64-cmpw-imm 4 1))
  (emit (a64-bne -2))
  ;; Disable bit 0 via EN_CLEAR_0 and write completion marker
  (emit-mmio-w32 +gm20b-bar0+ +nv-pmc-intr-clr-0+ #x00000001)
  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-nop+))

(defun run-gm20b-bar0-checks ()
  ;; BOOT_0 is RO, PTIMER increments by 1000 per read, BAR1 physical mode reads 0 safely
  (w32-mmio (+ +gm20b-bar0+ +nv-pmc-boot-0+) #xDEADBEEF)
  (w32-mmio (+ +gm20b-bar0+ +nv-bus-bar1-block+) 0)
  (let ((boot0 (r32-mmio (+ +gm20b-bar0+ +nv-pmc-boot-0+)))
        (t0    (r32-mmio (+ +gm20b-bar0+ +nv-ptimer-time-0+)))
        (t1    (r32-mmio (+ +gm20b-bar0+ +nv-ptimer-time-0+)))
        (b1    (r32-mmio +gm20b-bar1+)))
    (check "GM20B BAR0 BOOT_0/PTIMER/BAR1 physical-mode safety"
           (list boot0 t0 t1 b1)
           '(#x12B000A1 1000 2000 0))))

(defun run-gm20b-irq-mask-checks ()
  ;; Pending INTR_0 without INTR_EN_0 does not raise INTR_READ_0 or LIC bank 4 bit 29
  (w32-mmio (+ +gm20b-bar0+ +nv-pmc-intr-0+) #x00000001)
  (w32-mmio (+ +gm20b-bar0+ +nv-pmc-intr-en-0+) 0)
  (let ((rd-masked  (r32-mmio (+ +gm20b-bar0+ +nv-pmc-intr-rd-0+)))
        (lic-masked (logbitp 29 (r32-mmio (+ +lic+ #x410)))))
    ;; EN_SET_0 unmasks bit 0 -> INTR_READ_0=1, LIC bank 4 bit 29 set
    (w32-mmio (+ +gm20b-bar0+ +nv-pmc-intr-set-0+) #x00000001)
    (let ((rd-on  (r32-mmio (+ +gm20b-bar0+ +nv-pmc-intr-rd-0+)))
          (lic-on (logbitp 29 (r32-mmio (+ +lic+ #x410)))))
      ;; EN_CLEAR_0 masks bit 0 -> INTR_READ_0=0, LIC bank 4 bit 29 cleared
      (w32-mmio (+ +gm20b-bar0+ +nv-pmc-intr-clr-0+) #x00000001)
      (let ((rd-off  (r32-mmio (+ +gm20b-bar0+ +nv-pmc-intr-rd-0+)))
            (lic-off (logbitp 29 (r32-mmio (+ +lic+ #x410)))))
        (w32-mmio (+ +gm20b-bar0+ +nv-pmc-intr-0+) 0)
        (check "GM20B NV_PMC_INTR_0 masking, EN_SET/EN_CLEAR, and LIC bank 4 bit 29"
               (list rd-masked lic-masked rd-on lic-on rd-off lic-off)
               '(0 nil 1 t 0 nil))))))

(defun power-on-core0 ()
  ;; Power on CCPLEX Core 0 via PMC, FLOW, SB, CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun main ()
  (soc-reset)
  (ccplex-reset)
  (run-gm20b-bar0-checks)
  (run-gm20b-irq-mask-checks)
  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)
  (power-on-core0)
  (let ((steps 0))
    (loop while (and (< steps 4000) (/= (dev-dma-read32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))
  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "GIC-400 Group 1 delivery of GM20B INT_GPU (189)"
         (list (dev-dma-read32 (+ +shared+ #xF0))
               (dev-dma-read32 (+ +shared+ #x100))
               (dev-dma-read32 (+ +shared+ #x20))
               (r32-mmio (+ +gm20b-bar0+ +nv-pmc-intr-en-0+))
               (logbitp 29 (r32-mmio (+ +lic+ #x410))))
         '(1 189 1 0 nil))
  (format t "nx_ccplex_gm20b_irq_bar0_edge: all passed~%"))

(main)
