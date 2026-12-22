;;;; wfi_dsp_sha_tmio_pl330.lisp - Unit tests for 3DS LLE Batch 18:
;;;;   - ARM9 + ARM11 Core 0/1 WFI halt-wake on IRQ/FIQ in real lle-step (PXI_SYNC & Private Timer PPI 29)
;;;;   - Teak DSP DMEM -> Shared WRAM (+dsp-data+) coherence on APBP reply mailbox and DSP_PCFG reset
;;;;   - SHA0 (ARM11) & SHA1 (ARM9) context save/restore with SHA_BLKCNT -> total length sync
;;;;   - TMIO2 (ARM11 SDIO2) SD_SWRST (#xE0) GIC SPI #x4C deassertion
;;;;   - PL330 CDMA0 invalid DMAMOV register fault and manager DMAKILL CPC cleanup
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

(defun gic-enable-spi-core (id core)
  (declare (type u32 id) (type u8 core))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8))
         (tmask (if (= core 1) 2 1)))
    (declare (type u32 word bit tw tb tmask))
    (setq *bus-master* core)
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw)
                 (logior (lle-read32 0 (+ #x17E01800 tw)) (ash tmask tb)))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1)
    (setq *bus-master* 0))
  nil)

(defun test-wfi-halt-wake-lle-step ()
  (lle-reset)
  ;; Park ARM11 Core 0 in B . at #x1FF80100
  (lle-write32 0 #x1FF80100 #xEAFFFFFE)
  (setf (arm-pc *arm11-0*) #x1FF80100
        (arm-cpsr *arm11-0*) #xD3)

  ;; 1) ARM9 halted (WFI, CPSR.I=1) wakes on ARM11 PXI_SYNC11 bit 29 -> ARM9 IRQ 12
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 (ash 1 12))
  (lle-write32 1 #x10008000 #x80000000) ; PXI_SYNC9 IRQ enable
  (lle-write32 1 #x00000100 #xE3A04099) ; mov r4, #0x99
  (lle-write32 1 #x00000104 #xEAFFFFFE) ; b .
  (setf (arm-pc *arm9*) #x00000100
        (arm-cpsr *arm9*) #xD3
        (arm-halted *arm9*) 1
        (aref (arm-r *arm9*) 4) 0)
  (dotimes (i 4) (lle-step))
  (check-eq 1 (arm-halted *arm9*) 1)
  (check-eq 2 (aref (arm-r *arm9*) 4) 0)
  (check-eq 3 (arm-pc *arm9*) #x00000100)
  ;; Pulse PXI_SYNC11 bit 29 -> asserts ARM9 IRQ 12 and wakes halted ARM9
  (lle-write32 0 #x10163000 #x20000000)
  (check-eq 4 (arm-irq-line *arm9*) 1)
  (check-eq 5 (arm-halted *arm9*) 0)
  (dotimes (i 4) (lle-step))
  (check-eq 6 (aref (arm-r *arm9*) 4) #x99)
  (check-eq 7 (arm-pc *arm9*) #x00000104)
  (lle-write32 1 #x10001004 (ash 1 12))
  (check-eq 8 (arm-irq-line *arm9*) 0)

  ;; 2) ARM11 Core 0 halted (WFI, CPSR.I=1) wakes on ARM9 PXI_SYNC9 bit 29 -> GIC SPI #x50
  (gic-enable-spi-core #x50 0)
  (lle-write32 0 #x10163000 #x80000000) ; PXI_SYNC11 IRQ enable
  (lle-write32 0 #x1FF80120 #xE3A050A0) ; mov r5, #0xA0
  (lle-write32 0 #x1FF80124 #xEAFFFFFE) ; b .
  (setf (arm-pc *arm11-0*) #x1FF80120
        (arm-cpsr *arm11-0*) #xD3
        (arm-halted *arm11-0*) 1
        (aref (arm-r *arm11-0*) 5) 0)
  (dotimes (i 2) (lle-step))
  (check-eq 9 (arm-halted *arm11-0*) 1)
  (check-eq 10 (aref (arm-r *arm11-0*) 5) 0)
  (lle-write32 1 #x10008000 #xA0000000) ; PXI_SYNC9 bit 29 -> SPI #x50
  (check-eq 11 (arm-irq-line *arm11-0*) 1)
  (check-eq 12 (arm-halted *arm11-0*) 0)
  (dotimes (i 2) (lle-step))
  (check-eq 13 (aref (arm-r *arm11-0*) 5) #xA0)
  (check-eq 14 (arm-pc *arm11-0*) #x1FF80124)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 15 iar #x50)
    (lle-write32 0 #x17E00110 iar))

  ;; 3) ARM11 Core 1 halted (WFI, CPSR.I=1) wakes on Private Timer PPI 29 during lle-step
  (setq *bus-master* 1)
  (lle-write32 0 #x17E01100 #x20000000) ; enable PPI 29 on Core 1
  (lle-write32 0 #x17E00104 #xF0)
  (lle-write32 0 #x17E00100 1)
  (lle-write32 0 #x17E00600 100)        ; Core 1 priv timer load = 100
  (lle-write32 0 #x17E00608 5)          ; enable + IRQ enable (one-shot)
  (setq *bus-master* 0)
  (lle-write32 0 #x1FF80220 #xE3A060B1) ; mov r6, #0xB1
  (lle-write32 0 #x1FF80224 #xEAFFFFFE) ; b .
  (lle-wake-arm11-1 #x1FF80220)
  (setf (arm-halted *arm11-1*) 1
        (aref (arm-r *arm11-1*) 6) 0)
  ;; Step 1: Core 1 timer 100 -> 36, still halted
  (lle-step)
  (check-eq 16 (arm-halted *arm11-1*) 1)
  (check-eq 17 (aref (arm-r *arm11-1*) 6) 0)
  ;; Step 2: Core 1 timer 36 -> 0, expires and wakes Core 1
  (lle-step)
  (check-eq 18 (arm-irq-line *arm11-1*) 1)
  (check-eq 19 (arm-halted *arm11-1*) 0)
  ;; Step 3: Core 1 executes mov r6, #0xB1
  (lle-step)
  (check-eq 20 (aref (arm-r *arm11-1*) 6) #xB1)
  (check-eq 21 (arm-pc *arm11-1*) #x1FF80224)
  nil)

(defun test-dsp-dmem-shared-wram-sync ()
  (lle-reset)
  ;; Map Shared WRAM Data slot 0 (bank 0) to ARM11 at #x1FF40000
  (lle-write8 0 #x10140008 #x81)
  ;; Release DSP reset (DSP_PCFG = #x0002)
  (lle-write16 0 #x10103008 #x0002)
  ;; Simulate Teak DSP writing DMEM payload + #x5A5A reply mailbox
  (setf (aref (ceva-dmem *dsp*) #x0010) #xCAFE
        (aref (ceva-dmem *dsp*) #x0011) #xBABE
        (aref (ceva-dmem *dsp*) #xF000) #x5A5A
        (aref (ceva-dmem *dsp*) #xF001) #x1111
        (aref (ceva-dmem *dsp*) #xF002) #x2222
        (aref (ceva-dmem *dsp*) #xF003) #x3333)
  ;; Live O(1) dsp-wram-mirror-read keeps Shared WRAM Data bank 0 coherent while DSP runs
  (check-eq 30 (lle-read32 0 #x1FF40020) #xBABECAFE)
  ;; Stepping DSP triggers reply mailbox and syncs DMEM -> Shared WRAM (+dsp-data+)
  (dsp-step-tick 1)
  (check-eq 31 (lle-read16 0 #x10103024) #x1111)
  (check-eq 32 (lle-read16 0 #x1010302C) #x2222)
  (check-eq 33 (lle-read16 0 #x10103034) #x3333)
  (check-eq 34 (lle-read32 0 #x1FF40020) #xBABECAFE)
  ;; Asserting DSP reset (DSP_PCFG bit 0: 0 -> 1) flushes DMEM writes before ceva-reset
  (setf (aref (ceva-dmem *dsp*) #x0020) #x1357
        (aref (ceva-dmem *dsp*) #x0021) #x2468)
  ;; Live O(1) coherence reflects DMEM immediately; asserting DSP reset preserves it in +dsp-data+
  (check-eq 35 (lle-read32 0 #x1FF40040) #x24681357)
  (lle-write16 0 #x10103008 #x0003)
  (check-eq 36 (lle-read32 0 #x1FF40040) #x24681357)
  nil)

(defun test-sha-context-restore-blkcnt ()
  (lle-reset)
  (let ((ref0 (make-array 8 :element-type 'u32 :initial-element 0))
        (sav0 (make-array 8 :element-type 'u32 :initial-element 0))
        (ref1 (make-array 5 :element-type 'u32 :initial-element 0))
        (sav1 (make-array 5 :element-type 'u32 :initial-element 0)))
    ;; 1) ARM11 SHA0 (#x10101000) SHA-256: 64 bytes + 3 tail bytes ("abc")
    (lle-write32 0 #x10101000 #x00000009) ; INIT | LE word readback | SHA-256
    (dotimes (i 16)
      (lle-write32 0 #x10101080 #x41414141))
    (lle-write8 0 #x10101080 #x61)
    (lle-write8 0 #x10101080 #x62)
    (lle-write8 0 #x10101080 #x63)
    (lle-write32 0 #x10101000 #x0000000A) ; FINAL
    (dotimes (i 8)
      (setf (aref ref0 i) (lle-read32 0 (+ #x10101040 (* i 4)))))

    ;; Now run block 0, save state + blkcnt=1, clobber SHA0, restore, feed "abc", finalize
    (lle-write32 0 #x10101000 #x00000009)
    (dotimes (i 16)
      (lle-write32 0 #x10101080 #x41414141))
    (let ((bc (lle-read32 0 #x10101004)))
      (declare (type u32 bc))
      (check-eq 40 bc 1)
      (dotimes (i 8)
        (setf (aref sav0 i) (lle-read32 0 (+ #x10101040 (* i 4)))))
      ;; Clobber SHA0 with unrelated hash
      (lle-write32 0 #x10101000 #x00000009)
      (lle-write32 0 #x10101080 #x7A7A7A7A)
      (lle-write32 0 #x10101000 #x0000000A)
      ;; Restore context + SHA_BLKCNT
      (lle-write32 0 #x10101000 #x00000009)
      (dotimes (i 8)
        (lle-write32 0 (+ #x10101040 (* i 4)) (aref sav0 i)))
      (lle-write32 0 #x10101004 bc)
      (lle-write8 0 #x10101080 #x61)
      (lle-write8 0 #x10101080 #x62)
      (lle-write8 0 #x10101080 #x63)
      (lle-write32 0 #x10101000 #x0000000A)
      (check-eq 41 (lle-read32 0 #x10101004) 2)
      (dotimes (i 8)
        (check-eq (+ 42 i) (lle-read32 0 (+ #x10101040 (* i 4))) (aref ref0 i))))

    ;; 2) ARM9 SHA1 (#x1000A000) SHA-1 (mode=2): 128 bytes (2 blocks) + 5 tail bytes
    (lle-write32 1 #x1000A000 #x00000029) ; INIT | LE | SHA-1
    (dotimes (i 32)
      (lle-write32 1 #x1000A080 (+ #x30313233 i)))
    (dotimes (i 5)
      (lle-write8 1 #x1000A080 (+ #x50 i)))
    (lle-write32 1 #x1000A000 #x0000002A) ; FINAL
    (dotimes (i 5)
      (setf (aref ref1 i) (lle-read32 1 (+ #x1000A040 (* i 4)))))

    (lle-write32 1 #x1000A000 #x00000029)
    (dotimes (i 32)
      (lle-write32 1 #x1000A080 (+ #x30313233 i)))
    (let ((bc (lle-read32 1 #x1000A004)))
      (declare (type u32 bc))
      (check-eq 50 bc 2)
      (dotimes (i 5)
        (setf (aref sav1 i) (lle-read32 1 (+ #x1000A040 (* i 4)))))
      ;; Clobber SHA1
      (lle-write32 1 #x1000A000 #x00000029)
      (lle-write32 1 #x1000A080 #xDEADBEEF)
      (lle-write32 1 #x1000A000 #x0000002A)
      ;; Restore context + SHA_BLKCNT
      (lle-write32 1 #x1000A000 #x00000029)
      (dotimes (i 5)
        (lle-write32 1 (+ #x1000A040 (* i 4)) (aref sav1 i)))
      (lle-write32 1 #x1000A004 bc)
      (dotimes (i 5)
        (lle-write8 1 #x1000A080 (+ #x50 i)))
      (lle-write32 1 #x1000A000 #x0000002A)
      (check-eq 51 (lle-read32 1 #x1000A004) 3)
      (dotimes (i 5)
        (check-eq (+ 52 i) (lle-read32 1 (+ #x1000A040 (* i 4))) (aref ref1 i)))))
  nil)

(defun test-tmio-swrst-irq-deassert ()
  (lle-reset)
  (gic-enable-spi-core #x4C 0)
  ;; Unmask CMD_RESP_END (bit 0) on ARM11 SDIO2 (TMIO2 #x10122000)
  (lle-write16 0 #x10122020 #xFFFE)
  (lle-write16 0 #x10122022 #xFFFF)
  (check-eq 60 (arm-irq-line *arm11-0*) 0)
  ;; Issue SDIO CMD5 -> sets CMD_RESP_END and asserts GIC SPI #x4C
  (lle-write16 0 #x10122000 5)
  (check-eq 61 (logand (lle-read16 0 #x1012201C) 1) 1)
  (check-eq 62 (arm-irq-line *arm11-0*) 1)
  ;; Assert SD_SWRST (#xE0 bit 0 = 0) -> clears stat0 and deasserts GIC SPI #x4C
  (lle-write16 0 #x101220E0 0)
  (check-eq 63 (logand (lle-read16 0 #x1012201C) 1) 0)
  (check-eq 64 (arm-irq-line *arm11-0*) 0)
  ;; Release SD_SWRST and verify subsequent CMD52 works and re-asserts SPI #x4C
  (lle-write16 0 #x101220E0 1)
  (lle-write16 0 #x10122004 0)
  (lle-write16 0 #x10122006 0)
  (lle-write16 0 #x10122000 52)
  (check-eq 65 (lle-read32 0 #x1012200C) #x00001023)
  (check-eq 66 (arm-irq-line *arm11-0*) 1)
  (lle-write16 0 #x1012201C #xFFFE)
  (check-eq 67 (arm-irq-line *arm11-0*) 0)
  nil)

(defun test-pl330-dmamov-fault-and-mgr-kill ()
  (lle-reset)
  ;; Stage illegal DMAMOV rd=3 (#xBC #x03 imm32) + DMAEND at #x20060000
  (lle-write8 0 #x20060000 #xBC)
  (lle-write8 0 #x20060001 #x03)
  (lle-write8 0 #x20060002 #x11)
  (lle-write8 0 #x20060003 #x22)
  (lle-write8 0 #x20060004 #x33)
  (lle-write8 0 #x20060005 #x44)
  (lle-write8 0 #x20060006 #x00)
  ;; Launch CDMA0 channel 1 via DMAGO
  (lle-write32 0 #x10200D08 #x01A00000)
  (lle-write32 0 #x10200D0C #x20060000)
  (lle-write32 0 #x10200D04 0)
  (check-eq 70 (lle-read32 0 #x10200034) #x00000002) ; FSRC bit 1
  (check-eq 71 (lle-read32 0 #x10200044) #x00000001) ; FTR1 UNDEF_INSTR
  (check-eq 72 (lle-read32 0 #x10200108) #x0000000F) ; CSR1 Faulting
  (check-eq 73 (lle-read32 0 #x1020010C) #x20060000) ; CPC1 at faulting DMAMOV
  ;; Manager DMAKILL (#x00010000) clears FSRC, FTR1, CSR1, and CPC1
  (lle-write32 0 #x10200D08 #x00010000)
  (lle-write32 0 #x10200D04 0)
  (check-eq 74 (lle-read32 0 #x10200034) 0)
  (check-eq 75 (lle-read32 0 #x10200044) 0)
  (check-eq 76 (lle-read32 0 #x10200108) 0)
  (check-eq 77 (lle-read32 0 #x1020010C) 0)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-wfi-halt-wake-lle-step)
  (test-dsp-dmem-shared-wram-sync)
  (test-sha-context-restore-blkcnt)
  (test-tmio-swrst-irq-deassert)
  (test-pl330-dmamov-fault-and-mgr-kill)
  (say 0 "ctr_lle_wfi_dsp_sha_tmio_pl330: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_wfi_dsp_sha_tmio_pl330 failed"))
