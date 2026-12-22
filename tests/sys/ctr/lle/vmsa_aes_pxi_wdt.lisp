;;;; vmsa_aes_pxi_wdt.lisp - Unit tests for 3DS LLE Batch 31:
;;;;   - ARM11 VMSA L2 Page Translation Fault (#x7) priority over Page Domain Fault (#xB)
;;;;   - ARM9 AES_CNT RDFIFO flush (bit 10) & START (bit 31) pumping armed NDMA AES-IN channels
;;;;   - PXI reset deasserting ARM11 GIC SPIs #x52/#x53
;;;;   - MPCore watchdog-mode reset clearing stale WDT_ISR and GIC PPI 30
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun test-vmsa-page-translation-before-domain ()
  (lle-reset)
  (setq *bus-master* 0)
  (let ((l1-base #x20040000)
        (l2-base #x20044000)
        (data-pa #x20050000))
    (declare (type u32 l1-base l2-base data-pa))
    ;; Seed physical target word before enabling MMU
    (lle-write32 0 data-pa #x13572468)
    ;; L1 entry #x400 (VA #x40000000): Coarse Page Table in domain 3
    (lle-write32 0 (+ l1-base (* #x400 4)) (logior l2-base (ash 3 5) 1))
    ;; L1 entry #x401 (VA #x40100000): Coarse Page Table pointing to unmapped PA #x38000000 in domain 3
    (lle-write32 0 (+ l1-base (* #x401 4)) (logior #x38000000 (ash 3 5) 1))
    ;; L2 entry 0 (VA #x40000000): unmapped (0); L2 entry 1 (VA #x40001000): Small Page RW/RW -> data-pa
    (lle-write32 0 (+ l2-base 0) 0)
    (lle-write32 0 (+ l2-base 4) (logior data-pa #x32))
    ;; Enable ARM11 Core 0 VMSA with DACR = 0 (domain 3 = No-Access)
    (setf (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) l1-base
          (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-dacr+)  0
          (aref (arm-cp15 *arm11-0*) +cp15-dfsr+)  0
          (aref (arm-cp15 *arm11-0*) +cp15-far+)   0
          (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)
    ;; Unmapped L2 entry in No-Access domain 3 must report Page Translation Fault (#x37), not Domain (#x3B)
    (check-eq 1 (lle-read32 0 #x40000000) 0)
    (check-eq 2 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000037)
    (check-eq 3 (aref (arm-cp15 *arm11-0*) +cp15-far+)  #x40000000)
    ;; Write to unmapped L2 entry in No-Access domain 3 -> write Page Translation Fault (#x837)
    (lle-write32 0 #x40000000 #xAABBCCDD)
    (check-eq 4 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000837)
    (check-eq 5 (aref (arm-cp15 *arm11-0*) +cp15-far+)  #x40000000)
    ;; Valid L2 Small Page in No-Access domain 3 must report Page Domain Fault (#x3B)
    (check-eq 6 (lle-read32 0 #x40001000) 0)
    (check-eq 7 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x0000003B)
    (check-eq 8 (aref (arm-cp15 *arm11-0*) +cp15-far+)  #x40001000)
    ;; Unmapped L2 table PA in No-Access domain 3 must also report Page Translation Fault (#x37)
    (check-eq 9 (lle-read32 0 #x40100000) 0)
    (check-eq 10 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000037)
    ;; Grant Client permission to domain 3 -> valid L2 Small Page translates cleanly
    (setf (aref (arm-cp15 *arm11-0*) +cp15-dacr+) (ash 1 6))
    (check-eq 11 (lle-read32 0 #x40001000) #x13572468))
  nil)

(defun test-aes-cnt-flush-start-pumps-ndma ()
  (lle-reset)
  (setq *bus-master* 2)
  (let ((src #x20060000)
        (exp0 0) (exp1 0) (exp2 0) (exp3 0))
    (declare (type u32 src exp0 exp1 exp2 exp3))
    ;; Compute reference AES-128-ECB encryption (keyslot 0 = zeros, BE in/out)
    (lle-write32 1 #x10009010 0)
    (lle-write32 1 #x10009000 #xB8C00C00) ; START + ECB encrypt (mode 7) + BE in/out + flush FIFOs
    (lle-write32 1 #x10009008 #x11223344)
    (lle-write32 1 #x10009008 #x55667788)
    (lle-write32 1 #x10009008 #x99AABBCC)
    (lle-write32 1 #x10009008 #xDDEEFF00)
    (setq exp0 (lle-read32 1 #x1000900C)
          exp1 (lle-read32 1 #x1000900C)
          exp2 (lle-read32 1 #x1000900C)
          exp3 (lle-read32 1 #x1000900C))
    ;; Seed stale RDFIFO block (all-zero plaintext) so *aes-rcnt* = 4 blocks NDMA AES-IN
    (lle-write32 1 #x10009008 0)
    (lle-write32 1 #x10009008 0)
    (lle-write32 1 #x10009008 0)
    (lle-write32 1 #x10009008 0)
    (check-eq 20 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 4)
    ;; Stage plaintext in FCRAM and arm NDMA ch 0 (mode 8 = AES-IN, fixed DAD = AES_WRFIFO)
    (lle-write32 1 (+ src 0)  #x11223344)
    (lle-write32 1 (+ src 4)  #x55667788)
    (lle-write32 1 (+ src 8)  #x99AABBCC)
    (lle-write32 1 (+ src 12) #xDDEEFF00)
    (lle-write32 1 #x10002000 1)           ; NDMA_GCNT enable
    (lle-write32 1 #x10002004 src)         ; NDMA0_SAD
    (lle-write32 1 #x10002008 #x10009008)  ; NDMA0_DAD (AES_WRFIFO)
    (lle-write32 1 #x1000200C 4)           ; NDMA0_TCNT = 4 words
    (lle-write32 1 #x10002010 4)           ; NDMA0_WCNT = 4 words
    (lle-write32 1 #x1000201C #x88000800)  ; enable + mode 8 (AES-IN) + DAD fixed
    ;; Still blocked behind non-empty RDFIFO
    (check-eq 21 (logand (lle-read32 1 #x1000201C) #x80000000) #x80000000)
    ;; Flushing AES_RDFIFO (bit 10) must immediately pump NDMA ch 0 into AES_WRFIFO
    (lle-write32 1 #x10009000 #x38C00400)
    (check-eq 22 (logand (lle-read32 1 #x1000201C) #x80000000) 0)
    (check-eq 23 (ldb (byte 5 5) (lle-read32 1 #x10009000)) 4)
    (check-eq 24 (lle-read32 1 #x1000900C) exp0)
    (check-eq 25 (lle-read32 1 #x1000900C) exp1)
    (check-eq 26 (lle-read32 1 #x1000900C) exp2)
    (check-eq 27 (lle-read32 1 #x1000900C) exp3))
  nil)

(defun test-pxi-reset-deasserts-gic-spis ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Enable ARM11 PXI Send Empty IRQ (bit 2 -> SPI #x52), Recv Not Empty IRQ (bit 10 -> SPI #x53), FIFO enable (bit 15)
  (lle-write32 0 #x10163004 #x00008404)
  ;; ARM9 enables PXI FIFO and pushes one word so ARM11 recv FIFO is non-empty
  (lle-write32 1 #x10008004 #x00008000)
  (lle-write32 1 #x10008008 #xCAFEBABE)
  ;; Both SPI #x52 (word 2 bit 18) and SPI #x53 (word 2 bit 19) must be pending
  (check-eq 30 (logand (lle-read32 0 #x17E01208) #x000C0000) #x000C0000)
  ;; Standalone pxi-reset (without irq-reset) must deassert both SPIs
  (pxi-reset)
  (check-eq 31 (logand (lle-read32 0 #x17E01208) #x000C0000) 0)
  nil)

(defun test-mpcore-wdt-reset-clears-isr-and-ppi30 ()
  (lle-reset)
  (setq *bus-master* 0)
  (lle-write32 0 #x17E01000 1)           ; GICD enable
  (lle-write32 0 #x17E00100 1)           ; GICC enable
  (lle-write32 0 #x17E00104 #xF0)        ; GICC PMR
  (lle-write32 0 #x17E01100 #x40000000)  ; Enable PPI 30
  ;; Expire WDT in timer mode -> WDT_ISR = 1 and PPI 30 pending
  (lle-write32 0 #x17E00620 2)
  (lle-write32 0 #x17E00628 #x00000005)
  (lle-priv-timer-tick 4)
  (check-eq 40 (lle-read32 0 #x17E0062C) 1)
  (check-eq 41 (logand (lle-read32 0 #x17E01200) #x40000000) #x40000000)
  ;; Without clearing WDT_ISR, switch to watchdog mode and expire
  (setf (arm-pc *arm11-0*) #x20001234)
  (lle-write32 0 #x17E00620 2)
  (lle-write32 0 #x17E00628 #x00000009)
  (lle-priv-timer-tick 4)
  (check-eq 42 (lle-read32 0 #x17E00630) 1)
  (check-eq 43 (arm-pc *arm11-0*) (arm-vbase *arm11-0*))
  (check-eq 44 (lle-read32 0 #x17E0062C) 0)
  (check-eq 45 (logand (lle-read32 0 #x17E01200) #x40000000) 0)
  ;; Disabling watchdog mode and re-enabling timer IRQ must not re-fire stale PPI 30
  (lle-write32 0 #x17E00634 #x12345678)
  (lle-write32 0 #x17E00634 #x87654321)
  (lle-write32 0 #x17E00628 #x00000004)
  (check-eq 46 (logand (lle-read32 0 #x17E01200) #x40000000) 0)
  nil)

(defun main ()
  (test-vmsa-page-translation-before-domain)
  (test-aes-cnt-flush-start-pumps-ndma)
  (test-pxi-reset-deasserts-gic-spis)
  (test-mpcore-wdt-reset-clears-isr-and-ppi30)
  (if (= *fail* 0)
      (say 0 "ctr_lle_vmsa_aes_pxi_wdt: PASS")
      (say 0 "ctr_lle_vmsa_aes_pxi_wdt: FAIL (" (udec *fail*) ")"))
  *fail*)

(unless (= (main) 0)
  (error "ctr_lle_vmsa_aes_pxi_wdt failed"))
