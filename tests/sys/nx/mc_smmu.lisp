;;;; mc_smmu.lisp - tests of T210 MC SMMU translation/faults, GPU/GPUB ASID, EMC MRR, and MC/EMC IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies MC (GIC SPI 77 = IRQ 109, LIC bank 2 bit 13) and EMC (GIC SPI 78 = IRQ 110, LIC bank 2 bit 14)
;;;; routing in src/sys/nx/soc/soc.lisp (UNVERIFIED against live Switch boot).

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +mc+ #x70019000)
(defconstant +emc0+ #x7001E000)
(defconstant +gicd-ispendr3+ #x5004120C)
(defconstant +lic2-isr+ #x60004210)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-gpu-asid ()
  (soc-reset)
  (w32 (+ +mc+ #xAA8) #xFFFFFFFF)
  (w32 (+ +mc+ #xAAC) #x00000001)
  (check "GPU_ASID bit 31 hardwired 0" (soc-read32 (+ +mc+ #xAA8)) #x7FFFFFFF)
  (check "GPUB_ASID bit 31 hardwired 1" (soc-read32 (+ +mc+ #xAAC)) #x80000001))

(defun test-smmu-and-mc-irq ()
  (soc-reset)
  ;; ASID 1 page directory at 8010_0000h, 4 KiB page table at 8011_0000h
  ;; PDE index 201h (VA 8040_0000h..807F_FFFFh): 4 MiB section -> PA 80C0_0000h
  (dev-dma-write32 (+ #x80100000 (* 4 #x201)) (logior #xE0000000 (ash #x80C00000 -12)))
  ;; PDE index 200h (VA 8000_0000h..803F_FFFFh): table at 8011_0000h (bit 28 set)
  (dev-dma-write32 (+ #x80100000 (* 4 #x200)) (logior #xF0000000 (ash #x80110000 -12)))
  ;; PTE index 3 (VA 8000_3000h): 4 KiB page -> PA 8023_4000h
  (dev-dma-write32 (+ #x80110000 (* 4 3)) (logior #xE0000000 (ash #x80234000 -12)))
  ;; Program ASID 1 PTB, enable MC_SMMU_DC_ASID (240h) bit 31 + ASID 1, enable SMMU
  (w32 (+ +mc+ #x1C) 1)
  (w32 (+ +mc+ #x20) (logior #xE0000000 (ash #x80100000 -12)))
  (w32 (+ +mc+ #x240) (logior #x80000000 1))
  (w32 (+ +mc+ #x10) 1)
  (check "SMMU 4 MiB section translation" (tmc-translate *mc* #x240 #x80401234) #x80C01234)
  (check "SMMU 4 KiB page translation" (tmc-translate *mc* #x240 #x80003050) #x80234050)
  ;; Enable MC_INTMASK bit 10 (INVALID_SMMU_PAGE) and trigger unmapped fault
  (w32 (+ +mc+ #x04) #x400)
  (check "SMMU unmapped fault returns VA" (tmc-translate *mc* #x240 #x80801234) #x80801234)
  (check "MC fault latches ERR_ADR, ERR_STATUS, INTSTATUS"
         (list (soc-read32 (+ +mc+ #x0C))
               (soc-read32 (+ +mc+ #x08))
               (soc-read32 (+ +mc+ #x00)))
         '(#x80801234 #x60000001 #x400))
  (soc-irqs)
  (check "MC fault asserts GIC SPI 77 and LIC bank 2 bit 13"
         (list (logbitp 13 (soc-read32 +gicd-ispendr3+))
               (logbitp 13 (aref *lic-isr* 2))
               (logbitp 13 (soc-read32 +lic2-isr+)))
         '(t t t))
  ;; W1C clear MC_INTSTATUS bit 10 and verify deassertion
  (w32 (+ +mc+ #x00) #x400)
  (soc-irqs)
  (check "MC W1C clears GIC SPI 77 and LIC bank 2 bit 13"
         (list (logbitp 13 (soc-read32 +gicd-ispendr3+))
               (logbitp 13 (aref *lic-isr* 2))
               (logbitp 13 (soc-read32 +lic2-isr+)))
         '(nil nil nil)))

(defun test-emc-mrr-and-irq ()
  (soc-reset)
  (w32 (+ +emc0+ #xEC) (ash 5 16))
  (check "EMC MRR MR5" (logand (soc-read32 (+ +emc0+ #xEC)) #xFFFF) #x01)
  (w32 (+ +emc0+ #xEC) (ash 6 16))
  (check "EMC MRR MR6" (logand (soc-read32 (+ +emc0+ #xEC)) #xFFFF) #x05)
  (w32 (+ +emc0+ #xEC) (ash 8 16))
  (check "EMC MRR MR8" (logand (soc-read32 (+ +emc0+ #xEC)) #xFFFF) #x10)
  ;; Latch EMC0 INTSTATUS bit 4 and enable INTMASK bit 4
  (setf (dev-reg *emc0* #x00) #x10)
  (w32 (+ +emc0+ #x04) #x10)
  (soc-irqs)
  (check "EMC IRQ asserts GIC SPI 78 and LIC bank 2 bit 14"
         (list (logbitp 14 (soc-read32 +gicd-ispendr3+))
               (logbitp 14 (aref *lic-isr* 2))
               (logbitp 14 (soc-read32 +lic2-isr+)))
         '(t t t))
  ;; W1C clear EMC0 INTSTATUS bit 4 and verify deassertion
  (w32 (+ +emc0+ #x00) #x10)
  (soc-irqs)
  (check "EMC W1C clears GIC SPI 78 and LIC bank 2 bit 14"
         (list (logbitp 14 (soc-read32 +gicd-ispendr3+))
               (logbitp 14 (aref *lic-isr* 2))
               (logbitp 14 (soc-read32 +lic2-isr+)))
         '(nil nil nil)))

(test-gpu-asid)
(test-smmu-and-mc-irq)
(test-emc-mrr-and-irq)
(format t "nx_mc_smmu: all passed~%")
