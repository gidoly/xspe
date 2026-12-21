;;;; smp_xdma.lisp - Unit tests for 3DS LLE ARM11 MPCore SMP bringup and ARM9 XDMA PL330 engine.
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

(defun test-mpcore-banking ()
  ;; Isolate Private Timer & WDT banks between Core 0 (*bus-master* = 0) and Core 1 (*bus-master* = 1)
  (irq-reset)
  (setq *bus-master* 0)
  (lle-write32 0 #x17E00600 #x11110000)
  (lle-write32 0 #x17E00620 #xAAAA0000)
  (setq *bus-master* 1)
  (lle-write32 0 #x17E00600 #x22220000)
  (lle-write32 0 #x17E00620 #xBBBB0000)
  ;; Verify each core reads back its own banked registers
  (check-eq 1 (lle-read32 0 #x17E00600) #x22220000)
  (check-eq 2 (lle-read32 0 #x17E00620) #xBBBB0000)
  (setq *bus-master* 0)
  (check-eq 3 (lle-read32 0 #x17E00600) #x11110000)
  (check-eq 4 (lle-read32 0 #x17E00620) #xAAAA0000)
  ;; Tick Core 1 private timer without affecting Core 0
  (setq *bus-master* 0)
  (lle-write32 0 #x17E00600 #x40)
  (lle-write32 0 #x17E00608 #x03)
  (setq *bus-master* 1)
  (lle-write32 0 #x17E00600 #x10)
  (lle-write32 0 #x17E00608 #x03)
  (lle-priv-timer-tick #x12)
  (check-eq 5 (lle-read32 0 #x17E0060C) 1)
  (setq *bus-master* 0)
  (check-eq 6 (lle-read32 0 #x17E0060C) 0)
  (check-eq 7 (lle-read32 0 #x17E00604) #x40)
  nil)

(defun test-smp-sgi-wake ()
  (lle-reset)
  ;; Core 1 starts parked in WFI
  (check-eq 10 *arm11-1-awake* 0)
  ;; Core 0 & ARM9 spin in B .
  (lle-write32 0 #x1FF80100 #xEAFFFFFE)
  (lle-write32 1 #x08000000 #xEAFFFFFE)
  (setf (arm-pc *arm11-0*) #x1FF80100
        (arm-cpsr *arm11-0*) #xD3
        (arm-pc *arm9*) #x08000000
        (arm-cpsr *arm9*) #xD3)
  ;; Core 1 handshake program in AXI WRAM: writes #xCAFEBABE to #x1FFFF000, then loops
  (lle-write32 0 #x1FF80200 #xE59F0008) ; ldr r0, [pc, #8]
  (lle-write32 0 #x1FF80204 #xE59F1008) ; ldr r1, [pc, #8]
  (lle-write32 0 #x1FF80208 #xE5810000) ; str r0, [r1]
  (lle-write32 0 #x1FF8020C #xEAFFFFFE) ; b .
  (lle-write32 0 #x1FF80210 #xCAFEBABE)
  (lle-write32 0 #x1FF80214 #x1FFFF000)
  (lle-write32 0 #x1FFFF000 0)
  ;; Set Core 1 reset PC and wake it from Core 0 via GIC SGI targeting CPU 1 (target-list bit 1)
  (setf (arm-pc *arm11-1*) #x1FF80200
        (arm-cpsr *arm11-1*) #xD3)
  (setq *bus-master* 0)
  (lle-write32 0 #x17E01000 1)          ; GICD_CTLR enable
  (lle-write32 0 #x17E01F00 #x00020001)  ; GICD_SGIR: filter=0, target=CPU1, SGI #1
  (check-eq 11 *arm11-1-awake* 1)
  ;; Step LLE until Core 1 executes the handshake write
  (dotimes (i 8)
    (lle-step))
  ;; Core 0 reads handshake magic back from AXI WRAM
  (check-eq 12 (lle-read32 0 #x1FFFF000) #xCAFEBABE)
  ;; Also verify lle-wake-arm11-1 helper
  (lle-reset)
  (check-eq 13 *arm11-1-awake* 0)
  (lle-wake-arm11-1 #x1FF80300)
  (check-eq 14 *arm11-1-awake* 1)
  (check-eq 15 (arm-pc *arm11-1*) #x1FF80300)
  ;; Verify lle-coldboot-reset initializes Core 1 too
  (lle-coldboot-reset)
  (check-eq 16 (arm-pc *arm11-1*) #xFFFF0000)
  (check-eq 17 (arm-cpsr *arm11-1*) #xD3)
  nil)

(defun pl330-emit (addr val)
  (declare (type u32 addr) (type u8 val))
  (lle-write8 1 addr val)
  (wrap 32 (+ addr 1)))

(defun test-xdma-pl330 ()
  (lle-reset)
  ;; Enable ARM9 IRQ #28 (XDMA)
  (lle-write32 1 #x10001000 #x10000000)
  ;; Source buffer in ARM9 WRAM (#x08000300..#x0800030F)
  (lle-write32 1 #x08000300 #x11223344)
  (lle-write32 1 #x08000304 #x55667788)
  (lle-write32 1 #x08000308 #x99AABBCC)
  (lle-write32 1 #x0800030C #xDDEEFF00)
  ;; Clear destination buffer (#x08000400..#x0800040F)
  (lle-write32 1 #x08000400 0)
  (lle-write32 1 #x08000404 0)
  (lle-write32 1 #x08000408 0)
  (lle-write32 1 #x0800040C 0)
  ;; Assemble PL330 program at #x08000200:
  ;;   DMAMOV SAR, #x08000300
  ;;   DMAMOV CCR, #x00014005  (src_inc=1, src_bsz=4B, dst_inc=1, dst_bsz=4B, blen=1)
  ;;   DMAMOV DAR, #x08000400
  ;;   DMALP lc0, 3           (4 iterations = 16 bytes)
  ;;   DMALD
  ;;   DMAST
  ;;   DMALPEND lc0, back=2
  ;;   DMASEV ev=0
  ;;   DMAEND
  (let ((p #x08000200))
    (declare (type u32 p))
    ;; DMAMOV SAR, #x08000300
    (setq p (pl330-emit p #xBC)) (setq p (pl330-emit p #x00))
    (setq p (pl330-emit p #x00)) (setq p (pl330-emit p #x03))
    (setq p (pl330-emit p #x00)) (setq p (pl330-emit p #x08))
    ;; DMAMOV CCR, #x00014005
    (setq p (pl330-emit p #xBC)) (setq p (pl330-emit p #x01))
    (setq p (pl330-emit p #x05)) (setq p (pl330-emit p #x40))
    (setq p (pl330-emit p #x01)) (setq p (pl330-emit p #x00))
    ;; DMAMOV DAR, #x08000400
    (setq p (pl330-emit p #xBC)) (setq p (pl330-emit p #x02))
    (setq p (pl330-emit p #x00)) (setq p (pl330-emit p #x04))
    (setq p (pl330-emit p #x00)) (setq p (pl330-emit p #x08))
    ;; DMALP lc0, 3
    (setq p (pl330-emit p #x20)) (setq p (pl330-emit p #x03))
    ;; DMALD; DMAST; DMALPEND lc0, back=2
    (setq p (pl330-emit p #x04))
    (setq p (pl330-emit p #x08))
    (setq p (pl330-emit p #x38)) (setq p (pl330-emit p #x02))
    ;; DMASEV ev=0; DMAEND
    (setq p (pl330-emit p #x34)) (setq p (pl330-emit p #x00))
    (setq p (pl330-emit p #x00)))
  ;; PrimeCell PL330 ID check on XDMA (#x1000C000)
  (check-eq 20 (lle-read32 1 #x1000CFE0) #x30)
  ;; Enable XDMA event 0 interrupt in INTEN before launching
  (lle-write32 1 #x1000C020 1)
  ;; Launch channel 0 with DMAGO (#xA0) via DBGINST0/DBGINST1/DBGCMD
  (lle-write32 1 #x1000CD08 #x00A00000)
  (lle-write32 1 #x1000CD0C #x08000200)
  (lle-write32 1 #x1000CD04 0)
  ;; Verify 16 bytes copied to #x08000400..#x0800040F
  (check-eq 21 (lle-read32 1 #x08000400) #x11223344)
  (check-eq 22 (lle-read32 1 #x08000404) #x55667788)
  (check-eq 23 (lle-read32 1 #x08000408) #x99AABBCC)
  (check-eq 24 (lle-read32 1 #x0800040C) #xDDEEFF00)
  ;; Verify XDMA INT_EVENT_RIS bit 0 and ARM9 IRQ #28 asserted
  (check-eq 25 (lle-read32 1 #x1000C024) 1)
  (check-eq 26 (lle-read32 1 #x10001004) #x10000000)
  (check-eq 27 (arm-irq-line *arm9*) 1)
  nil)

(defun run-smp-xdma-tests ()
  (lle-reset)
  (setq *fail* 0)
  (test-mpcore-banking)
  (test-smp-sgi-wake)
  (test-xdma-pl330)
  (say 0 "ctr_lle_smp_xdma: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (run-smp-xdma-tests) 0)
  (error "ctr_lle_smp_xdma failed"))
