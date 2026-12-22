;;;; dma_phys_card_dsp.lisp - Unit tests for 3DS LLE Batch 27:
;;;;   - New3DS MVD physical bus-master access bypassing ARM11 VMSA MMU + FCSE
;;;;   - PL330 CDMA0 physical bus-master access bypassing ARM11 VMSA MMU
;;;;   - ARM9 NDMA physical bus-master access bypassing ARM946E-S MPU
;;;;   - card-eject preserving shared ARM11 GIC SPI #x4E when CAM IRQ is active
;;;;   - DSP_PDATA (#x10203000) sub-word byte-lane read auto-increment matching dsp-write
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

(defun test-mvd-phys-bypass-mmu-fcse ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; New3DS mode (CFG11_SOCINFO bit 2 = 1)
  (lle-write16 0 #x10140FFC #x0007)
  ;; Seed 2 YUYV pixels at physical FCRAM #x20010000: Y0=235, U=128, Y1=16, V=128
  ;; -> RGBA8888 white (#xFFFFFFFF) and black (#x000000FF)
  (let ((in-y #x20010000)
        (out  #x20010100)
        (l1   #x20020000))
    (declare (type u32 in-y out l1))
    (mem-write 8 (+ in-y 0) 235)
    (mem-write 8 (+ in-y 1) 128)
    (mem-write 8 (+ in-y 2) 16)
    (mem-write 8 (+ in-y 3) 128)
    (mem-write 32 (+ out 0) 0 :le)
    (mem-write 32 (+ out 4) 0 :le)
    ;; Build ARM11 L1 table mapping ONLY #x10200000 (MVD MMIO), leaving FCRAM #x20010000 unmapped
    (lle-zero-range l1 #x4000)
    (mem-write 32 (+ l1 (ash #x102 2)) (logior #x10200000 #x00000C02) :le)
    (setf (arm-cpsr *arm11-0*) #xD3
          (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) l1
          (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-dacr+) 3
          (aref (arm-cp15 *arm11-0*) +cp15-fcse+) #x04000000
          (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-far+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)
    ;; Confirm CPU access to #x20010000 faults under ARM11 MMU
    (check-eq 1 (lle-read32 0 in-y) 0)
    (check-eq 2 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) #x00000005)
    (setf (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-far+) 0)
    ;; Trigger MVD YUYV -> RGBA8888 conversion on physical FCRAM addresses
    (lle-write32 0 #x10208008 2)          ; swreg2: mode 2 (YUYV -> RGBA8888)
    (lle-write32 0 #x1020800C #x00010002) ; swreg3: w=2, h=1
    (lle-write32 0 #x10208030 in-y)       ; swreg12: in-y PA
    (lle-write32 0 #x10208034 out)        ; swreg13: out PA
    (lle-write32 0 #x10208004 1)          ; swreg1: START
    ;; MVD must succeed (#x1100) without faulting ARM11 MMU (DFSR/FAR remain 0)
    (check-eq 3 (lle-read32 0 #x10208004) #x00001100)
    (check-eq 4 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0)
    (check-eq 5 (aref (arm-cp15 *arm11-0*) +cp15-far+) 0)
    ;; Disable MMU + FCSE and verify converted RGBA8888 pixels in physical FCRAM
    (setf (aref (arm-cp15 *arm11-0*) +cp15-control+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-fcse+) 0)
    (check-eq 6 (lle-read32 0 (+ out 0)) #xFFFFFFFF)
    (check-eq 7 (lle-read32 0 (+ out 4)) #x000000FF))
  nil)

(defun test-pl330-and-ndma-phys-bypass ()
  ;; 1. PL330 CDMA0 (#x10200000) bypasses ARM11 VMSA MMU
  (lle-reset)
  (setq *bus-master* 0)
  (let ((prog #x20030000)
        (src  #x20030100)
        (dst  #x20030200)
        (l1   #x20020000))
    (declare (type u32 prog src dst l1))
    ;; PL330 program: DMAMOV SAR,src; DMAMOV DAR,dst; DMAMOV CCR,#x00014005; DMALD; DMAST; DMAEND
    (mem-write 8 (+ prog 0)  #xBC) (mem-write 8 (+ prog 1)  #x00)
    (mem-write 8 (+ prog 2)  #x00) (mem-write 8 (+ prog 3)  #x01)
    (mem-write 8 (+ prog 4)  #x03) (mem-write 8 (+ prog 5)  #x20)
    (mem-write 8 (+ prog 6)  #xBC) (mem-write 8 (+ prog 7)  #x02)
    (mem-write 8 (+ prog 8)  #x00) (mem-write 8 (+ prog 9)  #x02)
    (mem-write 8 (+ prog 10) #x03) (mem-write 8 (+ prog 11) #x20)
    (mem-write 8 (+ prog 12) #xBC) (mem-write 8 (+ prog 13) #x01)
    (mem-write 8 (+ prog 14) #x05) (mem-write 8 (+ prog 15) #x40)
    (mem-write 8 (+ prog 16) #x01) (mem-write 8 (+ prog 17) #x00)
    (mem-write 8 (+ prog 18) #x04) ; DMALD
    (mem-write 8 (+ prog 19) #x08) ; DMAST
    (mem-write 8 (+ prog 20) #x00) ; DMAEND
    (mem-write 32 src #x13572468 :le)
    (mem-write 32 dst 0 :le)
    ;; Map ONLY #x10200000 (CDMA0 MMIO) in ARM11 MMU; leave FCRAM #x20030000 unmapped
    (lle-zero-range l1 #x4000)
    (mem-write 32 (+ l1 (ash #x102 2)) (logior #x10200000 #x00000C02) :le)
    (setf (arm-cpsr *arm11-0*) #xD3
          (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) l1
          (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-dacr+) 3
          (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-far+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)
    ;; Trigger CDMA0 ch 0 DMAGO via DBGINST0/DBGINST1/DBGCMD
    (lle-write32 0 #x10200D08 #x00A00000)
    (lle-write32 0 #x10200D0C prog)
    (lle-write32 0 #x10200D04 0)
    (check-eq 10 (lle-read32 0 #x1020003C) 0) ; FSRC = 0 (no fault)
    (check-eq 11 (aref (arm-cp15 *arm11-0*) +cp15-dfsr+) 0)
    (check-eq 12 (aref (arm-cp15 *arm11-0*) +cp15-far+) 0)
    (setf (aref (arm-cp15 *arm11-0*) +cp15-control+) 0)
    (check-eq 13 (lle-read32 0 dst) #x13572468))
  ;; 2. ARM9 NDMA (#x10002000) bypasses ARM946E-S MPU
  (lle-reset)
  (setq *bus-master* 2)
  (lle-write32 1 #x08005000 #xCAFEBABE)
  (lle-write32 1 #x08005010 0)
  ;; Enable ARM9 MPU with Region 0 covering ONLY IO #x10000000 (64 KiB, sz=15), RW; WRAM #x08000000 unmapped
  (setf (arm-cpsr *arm9*) #xD3
        (aref (arm-cp15 *arm9*) (+ +cp15-region+ 0)) (logior #x10000000 (ash 15 1) 1)
        (aref (arm-cp15 *arm9*) (+ +cp15-dap+ 2)) #x00000003
        (aref (arm-cp15 *arm9*) +cp15-control+) 1)
  ;; Confirm ARM9 CPU read of WRAM is blocked by MPU
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    (check-eq 14 (lle-read32 1 #x08005000) 0)
    (check-eq 15 (if (> *lle-unmapped* u0) 1 0) 1))
  ;; Trigger NDMA ch 0 immediate transfer from #x08005000 -> #x08005010 (1 word)
  (lle-write32 1 #x10002000 1)
  (lle-write32 1 #x10002004 #x08005000)
  (lle-write32 1 #x10002008 #x08005010)
  (lle-write32 1 #x1000200C 1)
  (lle-write32 1 #x10002010 1)
  (lle-write32 1 #x1000201C #x90000000)
  ;; Disable ARM9 MPU and verify NDMA transfer succeeded
  (setf (aref (arm-cp15 *arm9*) +cp15-control+) 0)
  (check-eq 16 (lle-read32 1 #x08005010) #xCAFEBABE)
  nil)

(defun test-card-eject-preserves-cam-spi4e ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Enable CAM (bit 15) + CAM IRQ (bit 8) and push 1 pixel word -> GIC SPI #x4E (word 2 bit 14) pending
  (lle-write16 0 #x10205002 #x8100)
  (cam-push-word #x11223344)
  (check-eq 20 (logand (lle-read32 0 #x17E01208) #x00004000) #x00004000)
  ;; Load a CTR gamecard and eject it: SPI #x4E must stay asserted because CAM IRQ is still active
  (card-load-rom #x20040000 512 1)
  (card-eject)
  (check-eq 21 (logand (lle-read32 0 #x17E01208) #x00004000) #x00004000)
  ;; Drain CAM FIFO -> SPI #x4E clears
  (check-eq 22 (lle-read32 0 #x10205004) #x11223344)
  (check-eq 23 (logand (lle-read32 0 #x17E01208) #x00004000) 0)
  nil)

(defun test-dsp-pdata-subword-read-autoinc ()
  (lle-reset)
  (setq *bus-master* 0)
  ;; Enable DSP PCFG auto-increment (bit 1), MEMSEL=0 (data bank 0), PADR=#x0020
  (lle-write16 0 #x10203008 #x0002)
  (lle-write16 0 #x10203004 #x0020)
  ;; Write two 16-bit words (#xBEEF, #xCAFE) via 16-bit PDATA writes
  (lle-write16 0 #x10203000 #xBEEF)
  (lle-write16 0 #x10203000 #xCAFE)
  (check-eq 30 (lle-read16 0 #x10203004) #x0022)
  ;; Reset PADR=#x0020 and read word 0 via two 8-bit reads: byte 0 must NOT advance PADR
  (lle-write16 0 #x10203004 #x0020)
  (check-eq 31 (lle-read8 0 #x10203000) #xEF)
  (check-eq 32 (lle-read16 0 #x10203004) #x0020)
  (check-eq 33 (lle-read8 0 #x10203001) #xBE)
  (check-eq 34 (lle-read16 0 #x10203004) #x0021)
  ;; 16-bit read of word 1 returns #xCAFE and advances PADR to #x0022
  (check-eq 35 (lle-read16 0 #x10203000) #xCAFE)
  (check-eq 36 (lle-read16 0 #x10203004) #x0022)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-mvd-phys-bypass-mmu-fcse)
  (test-pl330-and-ndma-phys-bypass)
  (test-card-eject-preserves-cam-spi4e)
  (test-dsp-pdata-subword-read-autoinc)
  (if (= *fail* 0)
      (say 0 "ctr_lle_dma_phys_card_dsp: PASS")
      (say 0 "ctr_lle_dma_phys_card_dsp: FAIL (" (udec *fail*) ")"))
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_dma_phys_card_dsp failed"))
