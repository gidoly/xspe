;;;; ccplex_smmu_pt_fault_dma.lisp - T210 CCPLEX EL1 multi-ASID MC/SMMU (0x70019000) page
;;;; directory/table translation, unified tmc-translate R/W permission enforcement, real APB DMA
;;;; (PPCS client 0x270) fault abort preserving protected DRAM, Linux MC_INTSTATUS/MC_ERR_STATUS
;;;; fault layout, and EL1 W1C fault clearing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-smmu-pt-fault-dma
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-smmu-pt-fault-dma)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C000)
(defconstant +apbdma+        #x60020000)
(defconstant +pwm-csr0+      #x7000A000)
(defconstant +pmc+           #x7000E400)
(defconstant +mc+            #x70019000)
(defconstant +tzram+         #x7C010000)
(defconstant +gicd-ispendr3+ #x5004120C)
(defconstant +lic2-isr+      #x60004210)
(defconstant +client-dc+     #x240)
(defconstant +client-ppcs+   #x270)
(defconstant +client-sdmmc1+ #xA94)

(defconstant +mc-int-smmu+   #x400) ; Linux drivers/memory/tegra: MC_INTSTATUS bit 10

(defconstant +asid1-pd+      #x80100000)
(defconstant +asid1-pt+      #x80110000)
(defconstant +asid2-pd+      #x80120000)
(defconstant +asid2-pt+      #x80130000)
(defconstant +asid1-rw-pa+   #x80200000)
(defconstant +asid2-rw-pa+   #x80210000)
(defconstant +prot-ro-pa+    #x80300000)
(defconstant +sec-4m-pa+     #x80800000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defvar *emit-pc* 0)
(defvar *emit-n* 0)
(defvar *ccplex-powered* nil)

(defun emit-begin ()
  (setq *emit-pc* +tzram+ *emit-n* 0))

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4) *emit-n* (+ *emit-n* 1)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32 (off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-r32 (rd off)
  (emit (a64-ldrw rd 0 off)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun emit-run-a64 ()
  (emit #x14000000) ; b .
  (unless *ccplex-powered*
    (power-on-parts '(0 15 14))
    (w32 (+ +flow+ #x040) 1)
    (w32 (+ +sb+ #x230) +tzram+)
    (w32 (+ +sb+ #x234) 0)
    (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
    (setq *ccplex-powered* t))
  (dotimes (i (+ *emit-n* 16)) (ccplex-step)))

(defun w1c-clear-fault ()
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (emit-begin)
  (emit-imm32 0 +mc+)
  (emit-r32 2 #x00C) ; ERR_ADR
  (emit-r32 3 #x008) ; ERR_STATUS
  (emit-r32 4 #x000) ; INTSTATUS before W1C
  (emit-w32 #x000 +mc-int-smmu+)
  (emit-r32 5 #x000) ; INTSTATUS after W1C
  (emit-run-a64)
  (sys.nx.soc::soc-irqs)
  (let ((c0 (aref *ccplex* 0)))
    (list (aref (isa.a64:a64-x c0) 2)
          (aref (isa.a64:a64-x c0) 3)
          (aref (isa.a64:a64-x c0) 4)
          (aref (isa.a64:a64-x c0) 5)
          (ldb (byte 1 13) (r32 +gicd-ispendr3+))
          (ldb (byte 1 13) (aref sys.nx.soc::*lic-isr* 2)))))

(defun apbdma-xfer (iova to-dev-p)
  "Run a 4-byte ONCE-mode APB DMA channel 0 transfer between IOVA and PWM CSR0."
  (w32 +apbdma+ #x80000000) ; COMMAND.GEN = 1
  (w32 (+ +apbdma+ #x1010) iova)
  (w32 (+ +apbdma+ #x1014) #x26000000)
  (w32 (+ +apbdma+ #x1018) +pwm-csr0+)
  (w32 (+ +apbdma+ #x101C) #x20010000)
  (w32 (+ +apbdma+ #x1020) 0) ; WCOUNT = 0 -> 4 bytes
  (w32 (+ +apbdma+ #x1000) (if to-dev-p #x98000000 #x88000000)))

(defun test-smmu-multi-asid-dma-isolation ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0 *ccplex-powered* nil)
  ;; Seed protected read-only page and isolated DMA targets
  (dev-dma-write32 +prot-ro-pa+ #xC0DEC0DE)
  (dev-dma-write32 (+ +asid1-rw-pa+ 4) #x00000000)
  (dev-dma-write32 (+ +asid2-rw-pa+ 4) #x00000000)
  (dev-dma-write32 (+ +sec-4m-pa+ #x10) #x00000000)
  ;; ASID 1 (DC client 0x240 & PPCS/APBDMA client 0x270) tables:
  ;;   PDE 0x200 (0x80000000..0x803FFFFF) -> table at +asid1-pt+ (R|W|NS|T = 0xF0000000)
  ;;   PTE 0     (0x80000000)             -> RW 4 KiB page +asid1-rw-pa+ (0xE0000000)
  ;;   PTE 1     (0x80001000)             -> RO NS 4 KiB page +prot-ro-pa+ (0xA0000000)
  ;;   PDE 0x201 (0x80400000..0x807FFFFF) -> RW 4 MiB section +sec-4m-pa+ (0xE0000000)
  ;;   PDE 0x202 (0x80800000..0x80BFFFFF) -> unmapped (0)
  (dev-dma-write32 (+ +asid1-pd+ (* 4 #x200)) (logior #xF0000000 (ash +asid1-pt+ -12)))
  (dev-dma-write32 (+ +asid1-pt+ (* 4 0))     (logior #xE0000000 (ash +asid1-rw-pa+ -12)))
  (dev-dma-write32 (+ +asid1-pt+ (* 4 1))     (logior #xA0000000 (ash +prot-ro-pa+ -12)))
  (dev-dma-write32 (+ +asid1-pd+ (* 4 #x201)) (logior #xE0000000 (ash +sec-4m-pa+ -12)))
  (dev-dma-write32 (+ +asid1-pd+ (* 4 #x202)) 0)
  ;; ASID 2 (SDMMC1A client 0xA94) tables:
  ;;   PDE 0x200 (0x80000000..0x803FFFFF) -> table at +asid2-pt+
  ;;   PTE 0     (0x80000000)             -> RW 4 KiB page +asid2-rw-pa+ (distinct PA!)
  ;;   PTE 1     (0x80001000)             -> unmapped (0)
  (dev-dma-write32 (+ +asid2-pd+ (* 4 #x200)) (logior #xF0000000 (ash +asid2-pt+ -12)))
  (dev-dma-write32 (+ +asid2-pt+ (* 4 0))     (logior #xE0000000 (ash +asid2-rw-pa+ -12)))
  (dev-dma-write32 (+ +asid2-pt+ (* 4 1))     0)
  ;; Configure both SMMU ASIDs, client bindings (incl. PPCS/APBDMA), TLB/PTC flushes, SMMU_CONFIG, INTMASK bit 10
  (emit-begin)
  (emit-imm32 0 +mc+)
  (emit-w32 #x01C 1)
  (emit-w32 #x020 (logior #xE0000000 (ash +asid1-pd+ -12)))
  (emit-w32 #x01C 2)
  (emit-w32 #x020 (logior #xE0000000 (ash +asid2-pd+ -12)))
  (emit-w32 +client-dc+ (logior #x80000000 1))
  (emit-w32 +client-ppcs+ (logior #x80000000 1))
  (emit-w32 +client-sdmmc1+ (logior #x80000000 2))
  (emit-w32 #x030 0)
  (emit-w32 #x034 0)
  (emit-w32 #x010 1)
  (emit-w32 #x004 +mc-int-smmu+)
  (emit-run-a64)
  (check "SMMU TLB and PTC flush counters incremented"
         (list (tmc-tlb-flushes *mc*) (tmc-ptc-flushes *mc*))
         '(1 1))
  ;; Multi-ASID RW translation isolation at identical IOVA 0x80000004 via tmc-translate-checked
  (let ((pa1 (tmc-translate-checked *mc* +client-dc+ #x80000004 +tmc-dir-write+))
        (pa2 (tmc-translate-checked *mc* +client-sdmmc1+ #x80000004 +tmc-dir-write+)))
    (dev-dma-write32 pa1 #x11223344)
    (dev-dma-write32 pa2 #xAABBCCDD)
    (check "multi-ASID translation isolated at same IOVA"
           (list (dev-dma-read32 (tmc-translate-checked *mc* +client-dc+ #x80000004 +tmc-dir-read+))
                 (dev-dma-read32 (tmc-translate-checked *mc* +client-sdmmc1+ #x80000004 +tmc-dir-read+))
                 (dev-dma-read32 (+ +asid1-rw-pa+ 4))
                 (dev-dma-read32 (+ +asid2-rw-pa+ 4)))
           '(#x11223344 #xAABBCCDD #x11223344 #xAABBCCDD)))
  ;; Real APB DMA (PPCS 0x270) read from RW page -> PWM CSR0, then write back to RW page
  (w32 +pwm-csr0+ 0)
  (apbdma-xfer #x80000004 t)
  (check "APBDMA read through SMMU RW page delivers word to PWM CSR0"
         (list (r32 +pwm-csr0+) (r32 (+ +apbdma+ #x004)))
         '(#x11223344 0))
  (w32 +pwm-csr0+ #x55667788)
  (apbdma-xfer #x80000004 nil)
  (check "APBDMA write through SMMU RW page updates mapped DRAM"
         (list (dev-dma-read32 (+ +asid1-rw-pa+ 4)) (r32 (+ +apbdma+ #x004)))
         '(#x55667788 0))
  ;; 4 MiB section RW translation under ASID 1
  (let ((pas (tmc-translate-checked *mc* +client-dc+ #x80400010 +tmc-dir-write+)))
    (dev-dma-write32 pas #x99887766)
    (check "ASID 1 4 MiB section read/write via tmc-translate-checked"
           (list (dev-dma-read32 (tmc-translate-checked *mc* +client-dc+ #x80400010 +tmc-dir-read+))
                 (dev-dma-read32 (+ +sec-4m-pa+ #x10)))
           '(#x99887766 #x99887766)))
  ;; Real APB DMA write to read-only NS page (0xA0000000): drops write, completes with ISE_EOC, preserves DRAM, latches Linux fault
  (w32 +pwm-csr0+ #xBAD0BAD0)
  (apbdma-xfer #x80001000 nil)
  (sys.nx.soc::soc-irqs)
  (check "APBDMA write to read-only page completes with ISE_EOC and preserves protected DRAM"
         (list (ldb (byte 1 30) (r32 (+ +apbdma+ #x1004)))
               (ldb (byte 1 31) (r32 (+ +apbdma+ #x1000)))
               (dev-dma-read32 +prot-ro-pa+)
               (ldb (byte 1 13) (r32 +gicd-ispendr3+))
               (ldb (byte 1 13) (r32 +lic2-isr+)))
         '(1 0 #xC0DEC0DE 1 1))
  ;; ERR_STATUS: type=6 (<<28) | R=1 (<<27) | W=0 (<<26) | NS=1 (<<25) | dir_write=1 (<<16) | PPCS_W=59 (0x3B) = 0x6A01003B
  (check "EL1 reads and W1C clears APBDMA read-only SMMU write fault"
         (w1c-clear-fault)
         '(#x80001000 #x6A01003B #x400 0 0 0))
  ;; Unmapped PTE read fault under ASID 2 (SDMMC1A client 0xA94 -> read ID 96 = 0x60)
  (let ((ur (tmc-translate-checked *mc* +client-sdmmc1+ #x80001008 +tmc-dir-read+)))
    (sys.nx.soc::soc-irqs)
    (check "ASID 2 unmapped PTE read faults and asserts GIC SPI 77"
           (list (= ur +tmc-fault+) (ldb (byte 1 13) (r32 +gicd-ispendr3+)))
           '(t 1)))
  ;; ERR_STATUS: type=6 (<<28) | entry=0 | dir_read=0 | SDMMC1A_R=96 (0x60) = 0x60000060; INTSTATUS = 0x400
  (check "EL1 reads and W1C clears ASID 2 unmapped PTE fault"
         (w1c-clear-fault)
         '(#x80001008 #x60000060 #x400 0 0 0))
  ;; Unmapped PDE write fault under ASID 1 (DC display0a client 0x240 -> ID 1 = 0x01)
  (let ((uw (tmc-translate-checked *mc* +client-dc+ #x80800020 +tmc-dir-write+)))
    (sys.nx.soc::soc-irqs)
    (check "ASID 1 unmapped PDE write faults and asserts GIC SPI 77"
           (list (= uw +tmc-fault+) (ldb (byte 1 13) (r32 +gicd-ispendr3+)))
           '(t 1)))
  ;; ERR_STATUS: type=6 (<<28) | entry=0 | dir_write=1 (<<16) | display0a=1 (0x01) = 0x60010001; INTSTATUS = 0x400
  (check "EL1 reads and W1C clears ASID 1 unmapped PDE fault"
         (w1c-clear-fault)
         '(#x80800020 #x60010001 #x400 0 0 0))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_smmu_pt_fault_dma: all passed~%"))

(test-smmu-multi-asid-dma-isolation)
