;;;; mmu_tcm_exc.lisp - Unit tests for 3DS LLE CP15 MPIDR/TCM, exception dispatch, and ARM11 VMSA MMU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (code got exp)
  (declare (type u32 code got exp))
  (unless (= got exp)
    (say 0 "FAIL #" (udec code) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun test-mpidr-and-hivecs ()
  (lle-reset)
  (check-eq 1 (aref (arm-cp15 *arm11-0*) +cp15-mpidr+) 0)
  (check-eq 2 (aref (arm-cp15 *arm11-1*) +cp15-mpidr+) 1)
  (check-eq 3 (arm-vbase *arm11-0*) 0)
  (check-eq 4 (arm-vbase *arm11-1*) 0)
  (check-eq 5 (arm-vbase *arm9*) 0)
  (lle-coldboot-reset)
  (check-eq 6 (arm-vbase *arm11-0*) #xFFFF0000)
  (check-eq 7 (arm-vbase *arm11-1*) #xFFFF0000)
  (check-eq 8 (arm-vbase *arm9*) #xFFFF0000)
  nil)

(defun test-svc-dispatch ()
  (lle-reset)
  ;; ARM9 SVC vector at #x00000008 -> B #x00000040
  (lle-write32 1 #x00000008 #xEA00000C)
  (lle-write32 1 #x00000040 #xE3A05042) ; mov r5, #0x42
  (lle-write32 1 #x00000044 #xE1B0F00E) ; movs pc, lr
  ;; ARM9 main at #x00000100: svc #0; mov r6, #0x77; b .
  (lle-write32 1 #x00000100 #xEF000000)
  (lle-write32 1 #x00000104 #xE3A06077)
  (lle-write32 1 #x00000108 #xEAFFFFFE)
  ;; ARM11 SVC vector at #x1FF80008 -> B #x1FF80040
  (lle-write32 0 #x1FF80008 #xEA00000C)
  (lle-write32 0 #x1FF80040 #xE3A05033) ; mov r5, #0x33
  (lle-write32 0 #x1FF80044 #xE1B0F00E) ; movs pc, lr
  ;; ARM11 main at #x1FF80100: svc #0; mov r6, #0x88; b .
  (lle-write32 0 #x1FF80100 #xEF000000)
  (lle-write32 0 #x1FF80104 #xE3A06088)
  (lle-write32 0 #x1FF80108 #xEAFFFFFE)
  (setf (arm-vbase *arm9*) 0
        (arm-pc *arm9*) #x00000100
        (arm-cpsr *arm9*) #xD0
        (arm-vbase *arm11-0*) #x1FF80000
        (arm-pc *arm11-0*) #x1FF80100
        (arm-cpsr *arm11-0*) #xD0)
  ;; Single step triggers SVC on ARM11
  (lle-step)
  (check-eq 10 *lle-fault* 0)
  (check-eq 11 (logand (arm-cpsr *arm11-0*) #x1F) #x13)
  (check-eq 12 (aref (arm-r *arm11-0*) 14) #x1FF80104)
  (check-eq 13 (arm-pc *arm11-0*) #x1FF80008)
  ;; Second step triggers SVC on ARM9 as well
  (lle-step)
  (check-eq 14 *lle-fault* 0)
  (check-eq 15 (logand (arm-cpsr *arm9*) #x1F) #x13)
  (check-eq 16 (aref (arm-r *arm9*) 14) #x00000104)
  (check-eq 17 (arm-pc *arm9*) #x00000008)
  ;; Run enough steps for both handlers to return via MOVS PC, LR
  (dotimes (i 12)
    (lle-step))
  (check-eq 18 *lle-fault* 0)
  (check-eq 19 (aref (arm-r *arm11-0*) 5) #x33)
  (check-eq 20 (aref (arm-r *arm11-0*) 6) #x88)
  (check-eq 21 (aref (arm-r *arm9*) 5) #x42)
  (check-eq 22 (aref (arm-r *arm9*) 6) #x77)
  nil)

(defun test-arm9-dtcm-reloc ()
  (lle-reset)
  ;; Default DTCM base at #xFFF00000 (16 KiB)
  (lle-write32 1 #xFFF00000 #x12345678)
  (check-eq 30 (lle-read32 1 #xFFF00000) #x12345678)
  ;; Relocate DTCM to #x00800000 (16 KiB = size code 5 << 1 = #x0A)
  (setf (aref (arm-cp15 *arm9*) +cp15-dtcm+) #x0080000A)
  (check-eq 31 (lle-read32 1 #x00800000) #x12345678)
  (lle-write32 1 #x00800004 #xAABBCCDD)
  (check-eq 32 (lle-read32 1 #x00800004) #xAABBCCDD)
  ;; Old DTCM address is now unmapped
  (let ((before *lle-unmapped*))
    (declare (type u64 before))
    (check-eq 33 (lle-read32 1 #xFFF00000) 0)
    (check-eq 34 (if (> *lle-unmapped* before) 1 0) 1))
  ;; Disable DTCM via SCTLR bit 16 -> #x00800000 no longer hits DTCM
  (setf (aref (arm-cp15 *arm9*) +cp15-control+)
        (logand (aref (arm-cp15 *arm9*) +cp15-control+) (lognot #x10000)))
  (check-eq 35 (lle-read32 1 #x00800000) 0)
  nil)

(defun test-arm11-vmsa-mmu ()
  (lle-reset)
  ;; Park ARM9 in B . inside ITCM
  (lle-write32 1 #x00000000 #xEAFFFFFE)
  (setf (arm-pc *arm9*) #x00000000
        (arm-cpsr *arm9*) #xD3)
  ;; Known word in FCRAM at PA #x20020000
  (lle-write32 0 #x20020000 #xDEADBEEF)
  ;; Set up L1 page table at PA #x20000000 and L2 tables at #x20010000 / #x20011000
  ;; Identity map 1 MiB Section at PA #x1FF00000 for AXI WRAM code
  (lle-write32 0 (+ #x20000000 (ash #x1FF 2)) #x1FF00402)
  ;; Virtual MMIO: VA #xEFF00000 -> PA #x10100000 (1 MiB Section)
  (lle-write32 0 (+ #x20000000 (ash #xEFF 2)) #x10100402)
  ;; Remapped high vectors: VA #xFFFF0000 -> L2 coarse table at #x20010000
  (lle-write32 0 (+ #x20000000 (ash #xFFF 2)) #x20010001)
  (lle-write32 0 (+ #x20010000 (ash #xF0 2)) #x1FFF4002) ; 4 KiB Small Page -> PA #x1FFF4000
  ;; Remapped FCRAM page: VA #xE0001000 -> L2 coarse table at #x20011000
  (lle-write32 0 (+ #x20000000 (ash #xE00 2)) #x20011001)
  (lle-write32 0 (+ #x20011000 (ash #x01 2)) #x20020002) ; 4 KiB Small Page -> PA #x20020000
  ;; Place ARM11 high vector SVC handler in AXI WRAM at PA #x1FFF4000
  (lle-write32 0 #x1FFF4008 #xEA000004) ; b #xFFFF0020
  (lle-write32 0 #x1FFF4020 #xE3A05055) ; mov r5, #0x55
  (lle-write32 0 #x1FFF4024 #xE1B0F00E) ; movs pc, lr
  ;; Place ARM11 code at PA #x1FF80100:
  ;;   svc #0
  ;;   ldr r0, [pc, #8]   (#xEFF63004 -> PA #x10163004 PXI11_CNT)
  ;;   ldr r1, [r0]
  ;;   mov r6, #0x99
  ;;   b .
  (lle-write32 0 #x1FF80100 #xEF000000)
  (lle-write32 0 #x1FF80104 #xE59F0008)
  (lle-write32 0 #x1FF80108 #xE5901000)
  (lle-write32 0 #x1FF8010C #xE3A06099)
  (lle-write32 0 #x1FF80110 #xEAFFFFFE)
  (lle-write32 0 #x1FF80114 #xEFF63004)
  (let ((expected-pxi (pxi-read 0 #x10163004 4)))
    (declare (type u32 expected-pxi))
    ;; Configure ARM11 CP15 MMU + high vectors
    (lle-set-hivecs *arm11-0*)
    (setf (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) #x20000000
          (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-control+)
          (logior (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)
          (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xD0)
    (setq *bus-master* 0)
    ;; Verify L2 4 KiB Small Page and virtual MMIO reads
    (check-eq 40 (lle-read32 0 #xE0001000) #xDEADBEEF)
    (check-eq 41 (lle-read32 0 #xEFF63004) expected-pxi)
    ;; Step ARM11 through SVC at remapped #xFFFF0008 and virtual MMIO read
    (dotimes (i 12)
      (lle-step))
    (check-eq 42 *lle-fault* 0)
    (check-eq 43 (aref (arm-r *arm11-0*) 5) #x55)
    (check-eq 44 (aref (arm-r *arm11-0*) 1) expected-pxi)
    (check-eq 45 (aref (arm-r *arm11-0*) 6) #x99))
  nil)

(defun run-mmu-tcm-exc-tests ()
  (setq *fail* 0)
  (test-mpidr-and-hivecs)
  (test-svc-dispatch)
  (test-arm9-dtcm-reloc)
  (test-arm11-vmsa-mmu)
  (say 0 "ctr_lle_mmu_tcm_exc: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-mmu-tcm-exc-tests) 0)
  (error "ctr_lle_mmu_tcm_exc failed"))
