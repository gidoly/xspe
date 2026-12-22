;;;; firm_phys_nvram_pl330_mcu.lisp - Unit tests for 3DS LLE Batch 29:
;;;;   - lle-load-firm-mem direct physical-bus writes bypassing ARM11 VMSA MMU + FCSE and ARM9 MPU
;;;;   - NSPI NVRAM WEL (SR bit 1) auto-clear on CS deassert after PP (#x02) and PW (#x0A)
;;;;   - PL330 DMALPFE invalid opcode tightening (#x2D/#x2F fault instead of looping; #x28 still loops)
;;;;   - io-reset deasserting MCU GIC SPI #x55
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

(defun nvram-cmd-addr (cmd addr)
  (declare (type u8 cmd) (type u32 addr))
  (logior (logand cmd #xFF)
          (ash (ldb (byte 8 16) addr) 8)
          (ash (ldb (byte 8 8) addr) 16)
          (ash (ldb (byte 8 0) addr) 24)))

(defun test-firm-load-bypasses-mmu-fcse-mpu ()
  (lle-reset)
  (let ((stage #x20050000)
        (a11-dst #x20060000)
        (a9-dst  #x08020000)
        (l1      #x20020000))
    (declare (type u32 stage a11-dst a9-dst l1))
    ;; Build a minimal 2-section FIRM image in flat memory:
    ;;   Section 0 -> ARM11 (copy_method=0) at #x20060000 (4 bytes: #xCAFEBABE)
    ;;   Section 1 -> ARM9  (copy_method=1) at #x08020000 (4 bytes: #xDEADBEEF)
    (lle-zero-range stage #x300)
    (lle-zero-range a11-dst 16)
    (lle-zero-range (+ +arm9-wram+ #x20000) 16)
    (mem-write 32 (+ stage #x00) #x4D524946 :le) ; "FIRM"
    (mem-write 32 (+ stage #x08) a11-dst :le)
    (mem-write 32 (+ stage #x0C) a9-dst :le)
    ;; Section 0 header at +0x40
    (mem-write 32 (+ stage #x40) #x200 :le)
    (mem-write 32 (+ stage #x44) a11-dst :le)
    (mem-write 32 (+ stage #x48) 4 :le)
    (mem-write 32 (+ stage #x4C) 0 :le)
    ;; Section 1 header at +0x70
    (mem-write 32 (+ stage #x70) #x210 :le)
    (mem-write 32 (+ stage #x74) a9-dst :le)
    (mem-write 32 (+ stage #x78) 4 :le)
    (mem-write 32 (+ stage #x7C) 1 :le)
    ;; Section payloads
    (mem-write 32 (+ stage #x200) #xCAFEBABE :le)
    (mem-write 32 (+ stage #x210) #xDEADBEEF :le)
    ;; Enable ARM11 VMSA MMU (empty L1 table -> all VAs fault) + FCSE PID
    (lle-zero-range l1 #x4000)
    (setf (arm-cpsr *arm11-0*) #xD3
          (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) l1
          (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-dacr+) 3
          (aref (arm-cp15 *arm11-0*) +cp15-fcse+) #x04000000
          (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-far+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)
    ;; Enable ARM946E-S MPU with NO enabled regions (all ARM9 CPU accesses fault)
    (setf (arm-cpsr *arm9*) #xD3
          (aref (arm-cp15 *arm9*) +cp15-control+) #x00050001)
    (let ((u0 *lle-unmapped*))
      (declare (type u64 u0))
      (check-eq 1 (lle-load-firm-mem stage #x300) 1)
      ;; Physical FIRM load must not trigger ARM11 MMU faults or unmapped drops
      (check-eq 2 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0)
      (check-eq 3 (aref (arm-cp15 *arm11-0*) +cp15-far+) 0)
      (check-eq 4 (if (= *lle-unmapped* u0) 1 0) 1))
    ;; Disable MMU/FCSE/MPU and verify both physical sections loaded intact
    (setf (aref (arm-cp15 *arm11-0*) +cp15-control+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-fcse+) 0
          (aref (arm-cp15 *arm9*) +cp15-control+) #x00050000)
    (check-eq 5 (lle-read32 0 a11-dst) #xCAFEBABE)
    (check-eq 6 (lle-read32 1 a9-dst) #xDEADBEEF))
  nil)

(defun test-nvram-wel-autoclear-on-pp-pw ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; WREN (#x06) sets WEL (SR bit 1 = #x02)
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write32 0 #x1014200C #x06)
  (lle-write32 0 #x10142004 1)
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write32 0 #x1014200C #x05)
  (check-eq 10 (lle-read32 0 #x1014200C) #x02)
  (lle-write32 0 #x10142004 1)
  ;; PP (#x02) + CS deassert must clear WEL back to 0
  (lle-write32 0 #x10142008 4)
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write32 0 #x1014200C (nvram-cmd-addr #x02 #x000000))
  (lle-write32 0 #x1014200C #x12345678)
  (lle-write32 0 #x10142004 1)
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write32 0 #x1014200C #x05)
  (check-eq 11 (lle-read32 0 #x1014200C) 0)
  (lle-write32 0 #x10142004 1)
  ;; WREN (#x06) again -> PW (#x0A) + CS deassert must also clear WEL back to 0
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write32 0 #x1014200C #x06)
  (lle-write32 0 #x10142004 1)
  (lle-write32 0 #x10142008 4)
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write32 0 #x1014200C (nvram-cmd-addr #x0A #x000004))
  (lle-write32 0 #x1014200C #x87654321)
  (lle-write32 0 #x10142004 1)
  (lle-write32 0 #x10142000 #x0000A040)
  (lle-write32 0 #x1014200C #x05)
  (check-eq 12 (lle-read32 0 #x1014200C) 0)
  (lle-write32 0 #x10142004 1)
  ;; Verify both programmed words read back intact
  (lle-write32 0 #x10142008 8)
  (lle-write32 0 #x10142000 #x00008040)
  (lle-write32 0 #x1014200C (nvram-cmd-addr #x03 #x000000))
  (check-eq 13 (lle-read32 0 #x1014200C) #x12345678)
  (check-eq 14 (lle-read32 0 #x1014200C) #x87654321)
  (lle-write32 0 #x10142004 1)
  nil)

(defun test-pl330-dmalpfe-invalid-opcodes-fault ()
  (lle-reset)
  (setq *bus-master* 0)
  (let ((prog-bad1 #x20070000)
        (prog-bad2 #x20070020))
    (declare (type u32 prog-bad1 prog-bad2))
    ;; Invalid DMALPFE variant #x2D (nf=0, lc=1, bs=0, x=1) must fault channel 0
    (mem-write 8 (+ prog-bad1 0) #x2D)
    (mem-write 8 (+ prog-bad1 1) #x00)
    (lle-write32 0 #x10200D08 #x00A00000) ; DMAGO ch 0
    (lle-write32 0 #x10200D0C prog-bad1)
    (lle-write32 0 #x10200D04 0)
    (check-eq 20 (lle-read32 0 #x10200034) #x00000001) ; FSRC bit 0
    (check-eq 21 (lle-read32 0 #x10200040) #x00000001) ; FTR0 UNDEF_INSTR
    (check-eq 22 (lle-read32 0 #x10200100) #x0000000F) ; CSR0 Faulting
    ;; Invalid DMALPFE variant #x2F (nf=0, lc=1, bs=1, x=1) must fault channel 1
    (mem-write 8 (+ prog-bad2 0) #x2F)
    (mem-write 8 (+ prog-bad2 1) #x00)
    (lle-write32 0 #x10200D08 #x01A00000) ; DMAGO ch 1
    (lle-write32 0 #x10200D0C prog-bad2)
    (lle-write32 0 #x10200D04 0)
    (check-eq 23 (lle-read32 0 #x10200034) #x00000003) ; FSRC bits 0 & 1
    (check-eq 24 (lle-read32 0 #x10200044) #x00000001) ; FTR1 UNDEF_INSTR
    (check-eq 25 (lle-read32 0 #x10200108) #x0000000F)) ; CSR1 Faulting
  nil)

(defun test-io-reset-deasserts-mcu-spi55 ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Raise MCU IRQ -> GIC SPI #x55 (word 2 bit 21 = #x00200000) pending
  (mcu-raise-irq #x00000020)
  (check-eq 30 (logand (lle-read32 0 #x17E01208) #x00200000) #x00200000)
  ;; Direct io-reset (without irq-reset) must deassert SPI #x55
  (io-reset)
  (check-eq 31 (logand (lle-read32 0 #x17E01208) #x00200000) 0)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-firm-load-bypasses-mmu-fcse-mpu)
  (test-nvram-wel-autoclear-on-pp-pw)
  (test-pl330-dmalpfe-invalid-opcodes-fault)
  (test-io-reset-deasserts-mcu-spi55)
  (if (= *fail* 0)
      (say 0 "ctr_lle_firm_phys_nvram_pl330_mcu: PASS")
      (say 0 "ctr_lle_firm_phys_nvram_pl330_mcu: FAIL (" (udec *fail*) ")"))
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_firm_phys_nvram_pl330_mcu failed"))
