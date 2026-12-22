;;;; ccplex_adsp_smmu_irq_edge.lisp - T210 ADSP (APE) MC_SMMU_APE_ASID (#xAB8)
;;;; checked translation, bypass mode, RW/RO/WO permission faults with
;;;; MC_ERR_STATUS/ADR/INTSTATUS latching, and live CCPLEX Core 0 EL3 -> NS EL1h
;;;; GIC-400 Group 1 delivery of MC SMMU fault IRQ (SPI 77 = INTID 109, LIC bank 2 bit 13).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun isa.a32:arm-bus-read8 (a) (declare (type u32 a)) (sys.nx.adsp:adsp-read-any a 1))
(defun isa.a32:arm-bus-read16 (a) (declare (type u32 a)) (sys.nx.adsp:adsp-read-any a 2))
(defun isa.a32:arm-bus-read32 (a) (declare (type u32 a)) (sys.nx.adsp:adsp-read-any a 4))
(defun isa.a32:arm-bus-read64 (a)
  (declare (type u32 a))
  (logior (sys.nx.adsp:adsp-read-any a 4)
          (ash (sys.nx.adsp:adsp-read-any (wrap 32 (+ a 4)) 4) 32)))
(defun isa.a32:arm-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (sys.nx.adsp:adsp-write-any a 1 v) nil)
(defun isa.a32:arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (sys.nx.adsp:adsp-write-any a 2 v) nil)
(defun isa.a32:arm-bus-write32 (a v) (declare (type u32 a v)) (sys.nx.adsp:adsp-write-any a 4 v) nil)
(defun isa.a32:arm-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (sys.nx.adsp:adsp-write-any a 4 (ldb (byte 32 0) v))
  (sys.nx.adsp:adsp-write-any (wrap 32 (+ a 4)) 4 (ldb (byte 32 32) v))
  nil)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +lic+   #x60004000)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +mc+    #x70019000)
(defconstant +tzram+ #x7C010000)

;; DRAM layout
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +bypass-pa+ #x80030000)
(defconstant +smmu-pd+   #x80040000)
(defconstant +smmu-pt+   #x80041000)
(defconstant +pa-rw+     #x80050000)
(defconstant +pa-ro+     #x80051000)
(defconstant +pa-wo+     #x80052000)

;; IOVA layout for ADSP (ASID 5)
(defconstant +iova-rw+    #x20000000)
(defconstant +iova-ro+    #x20001000)
(defconstant +iova-wo+    #x20002000)
(defconstant +iova-unmap+ #x20003000)

;; MC offsets
(defconstant +mc-intstatus+     #x000)
(defconstant +mc-intmask+       #x004)
(defconstant +mc-err-status+    #x008)
(defconstant +mc-err-adr+       #x00C)
(defconstant +mc-smmu-config+   #x010)
(defconstant +mc-smmu-ptb-asid+ #x01C)
(defconstant +mc-smmu-ptb-data+ #x020)
(defconstant +mc-smmu-ape-asid+ #xAB8)

;; GIC-400 MC fault IRQ (SPI 77 = INTID 109, LIC bank 2 bit 13; UNVERIFIED live boot)
(defconstant +irq-mc+    109)
(defconstant +done-mark+ #xBEEF0095)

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
  ;; INTID 109 (MC fault, SPI 77) = bank 3 bit 13 (#x2000).
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x08C #x00002000) ; IGROUPR3: INTID 109 -> Group 1
  (emit-mmio-w32 +gicd+ #x10C #x00002000) ; ISENABLER3: INTID 109
  (emit-mmio-w32 +gicd+ #x86C #x00000100) ; ITARGETSR27: INTID 109 -> CPU 0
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
  ;; Capture MC_INTSTATUS (+00h) and W1C bit 10 (#x400)
  (emit-imm32 12 +mc+)
  (emit (a64-ldrw 13 12 +mc-intstatus+))
  (emit (a64-strw 13 11 #x20))
  (emit-imm32 14 #x00000400)
  (emit (a64-strw 14 12 +mc-intstatus+))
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
  ;; Unmask IRQ in NS EL1h (takes pending MC SMMU fault IRQ 109 immediately)
  (emit +insn-daifclr+)
  ;; Wait until IRQ 1 (INTID 109) has arrived
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 4 3 #xF0))
  (emit (a64-cmpw-imm 4 1))
  (emit (a64-bne -2))
  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-nop+))

(defun setup-adsp-smmu ()
  ;; ASID 5 page directory -> page table for IOVA 0x20000000..0x203FFFFF
  (dev-dma-write32 (+ +smmu-pd+ (* 4 (ldb (byte 10 22) +iova-rw+)))
                   (logior #xF0000000 (ash +smmu-pt+ -12))) ; R/W/NS/TABLE
  (dev-dma-write32 (+ +smmu-pt+ (* 4 0)) (logior #xE0000000 (ash +pa-rw+ -12))) ; RW
  (dev-dma-write32 (+ +smmu-pt+ (* 4 1)) (logior #xA0000000 (ash +pa-ro+ -12))) ; RO
  (dev-dma-write32 (+ +smmu-pt+ (* 4 2)) (logior #x60000000 (ash +pa-wo+ -12))) ; WO
  (dev-dma-write32 (+ +smmu-pt+ (* 4 3)) 0)                                     ; unmapped
  (dev-dma-write32 +pa-rw+ 0)
  (dev-dma-write32 +pa-ro+ #xCAFEBABE)
  (dev-dma-write32 +pa-wo+ #x11223344)
  (w32-mmio (+ +mc+ +mc-smmu-ptb-asid+) 5)
  (w32-mmio (+ +mc+ +mc-smmu-ptb-data+) (logior #xE0000000 (ash +smmu-pd+ -12)))
  (w32-mmio (+ +mc+ +mc-intmask+) #x400)) ; bit 10: invalid SMMU page

(defun run-adsp-smmu-checks ()
  ;; 1. Bypass with SMMU_CONFIG=0
  (w32-mmio (+ +mc+ +mc-smmu-config+) 0)
  (w32-mmio (+ +mc+ +mc-smmu-ape-asid+) 5)
  (sys.nx.adsp:adsp-write-any +bypass-pa+ 4 #x12345678)
  (let ((b0 (sys.nx.adsp:adsp-read-any +bypass-pa+ 4)))
    ;; 2. Bypass with SMMU_CONFIG=1 but APE_ASID bit 31=0
    (setup-adsp-smmu)
    (w32-mmio (+ +mc+ +mc-smmu-config+) 1)
    (w32-mmio (+ +mc+ +mc-smmu-ape-asid+) 5)
    (sys.nx.adsp:adsp-write-any (+ +bypass-pa+ 4) 4 #x87654321)
    (let ((b1 (sys.nx.adsp:adsp-read-any (+ +bypass-pa+ 4) 4)))
      (check "ADSP SMMU bypass when SMMU or APE_ASID disabled"
             (list b0 b1)
             '(#x12345678 #x87654321))))
  ;; 3. Enable translation for APE (bit 31 = 1, ASID = 5)
  (w32-mmio (+ +mc+ +mc-smmu-ape-asid+) #x80000005)
  (sys.nx.adsp:adsp-write-any +iova-rw+ 4 #xA5A55A5A)
  (let ((rw-iova (sys.nx.adsp:adsp-read-any +iova-rw+ 4))
        (rw-pa   (dev-dma-read32 +pa-rw+)))
    ;; 4. Unmapped read fault -> returns 0, latches ERR_ADR/STATUS/INTSTATUS, raises LIC bank 2 bit 13
    (let* ((f-rd   (sys.nx.adsp:adsp-read-any +iova-unmap+ 4))
           (f-adr  (r32-mmio (+ +mc+ +mc-err-adr+)))
           (f-sts  (r32-mmio (+ +mc+ +mc-err-status+)))
           (f-int  (r32-mmio (+ +mc+ +mc-intstatus+)))
           (f-lic  (logbitp 13 (r32-mmio (+ +lic+ #x210)))))
      (w32-mmio (+ +mc+ +mc-intstatus+) #x400)
      (let ((clr-lic (logbitp 13 (r32-mmio (+ +lic+ #x210)))))
        (check "ADSP SMMU RW translation and unmapped read fault IRQ"
               (list rw-iova rw-pa f-rd f-adr f-sts f-int f-lic clr-lic)
               '(#xA5A55A5A #xA5A55A5A 0 #x20003000 #x600000B8 #x400 t nil)))))
  ;; 5. RO write fault drops write; RO read succeeds
  (sys.nx.adsp:adsp-write-any +iova-ro+ 4 #xDEADBEEF)
  (let ((ro-pa   (dev-dma-read32 +pa-ro+))
        (ro-adr  (r32-mmio (+ +mc+ +mc-err-adr+)))
        (ro-sts  (r32-mmio (+ +mc+ +mc-err-status+)))
        (ro-rd   (sys.nx.adsp:adsp-read-any +iova-ro+ 4)))
    (w32-mmio (+ +mc+ +mc-intstatus+) #x400)
    ;; 6. WO read fault returns 0; WO write succeeds
    (let ((wo-rd   (sys.nx.adsp:adsp-read-any +iova-wo+ 4))
          (wo-adr  (r32-mmio (+ +mc+ +mc-err-adr+)))
          (wo-sts  (r32-mmio (+ +mc+ +mc-err-status+))))
      (w32-mmio (+ +mc+ +mc-intstatus+) #x400)
      (sys.nx.adsp:adsp-write-any +iova-wo+ 4 #x55667788)
      (check "ADSP SMMU RO/WO permission faults"
             (list ro-pa ro-adr ro-sts ro-rd wo-rd wo-adr wo-sts (dev-dma-read32 +pa-wo+))
             '(#xCAFEBABE #x20001000 #x6A0100B8 #xCAFEBABE 0 #x20002000 #x660000B8 #x55667788)))))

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
  (sys.nx.adsp:adsp-power-reset)
  (run-adsp-smmu-checks)
  ;; Trigger a live ADSP SMMU fault IRQ to be delivered to CCPLEX Core 0 NS EL1h
  (sys.nx.adsp:adsp-read-any +iova-unmap+ 4)
  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)
  (power-on-core0)
  (let ((steps 0))
    (loop while (and (< steps 4000) (/= (dev-dma-read32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))
  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "GIC-400 Group 1 delivery of ADSP MC SMMU fault (109)"
         (list (dev-dma-read32 (+ +shared+ #xF0))
               (dev-dma-read32 (+ +shared+ #x100))
               (dev-dma-read32 (+ +shared+ #x20))
               (r32-mmio (+ +mc+ +mc-intstatus+))
               (logbitp 13 (r32-mmio (+ +lic+ #x210))))
         '(1 109 #x400 0 nil))
  (format t "nx_ccplex_adsp_smmu_irq_edge: all passed~%"))

(main)
