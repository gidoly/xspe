;;;; sixproc_wram_sdio_cam_mcu.lisp - Unit tests for 3DS LLE Batch 21:
;;;;   - End-to-end New3DS 6-processor coupled execution (ARM11 Cores 0..3 + ARM9 + Teak DSP)
;;;;     running simultaneously via lle-step with live Shared WRAM, GIC SGI broadcast, PXI, and APBP
;;;;   - Live O(1) ARM11/ARM9 <-> Teak DSP Shared WRAM Data coherence (8/16/32-bit reads & writes
;;;;     while DSP is running, without doorbell or reset)
;;;;   - Shared ARM11 GIC SPI #x4E OR-merge between CAM and CTRCARD (no cross-device clobber)
;;;;   - TMIO2 Wi-Fi SDIO Function 1 IRQ (CCCR #x04/#x05, SDIO_IRQ_STAT +0x38, SDIO_IRQ_MASK +0x3A, SWRST)
;;;;   - MCU shell-open helper (mcu-set-shell-open) & edge IRQ bit 5/6 on GIC SPI #x55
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

(defun gic-enable-core-id (id core)
  (declare (type u32 id) (type u8 core))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8))
         (tmask (ash 1 core)))
    (declare (type u32 word bit tw tb tmask))
    (setq *bus-master* (arm11-core-master core))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (when (>= id 32)
      (lle-write32 0 (+ #x17E01800 tw)
                   (logior (lle-read32 0 (+ #x17E01800 tw)) (ash tmask tb))))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1)
    (setq *bus-master* 0))
  nil)

(defun emit-arm11-worker (base out-addr)
  "Emit ARM11 worker program at BASE: read MPIDR, WFI for SGI #5, ack IAR/EOIR, store (MPIDR<<16)|IAR to OUT-ADDR."
  (declare (type u32 base out-addr))
  (lle-write32 0 (+ base #x00) #xEE101FB0) ; mrc p15, 0, r1, c0, c0, 5 (MPIDR)
  (lle-write32 0 (+ base #x04) #xEE070F90) ; mcr p15, 0, r0, c7, c0, 4 (WFI)
  (lle-write32 0 (+ base #x08) #xE59F201C) ; ldr r2, [pc, #0x1C] -> #x17E00100
  (lle-write32 0 (+ base #x0C) #xE592300C) ; ldr r3, [r2, #0x0C] (GICC_IAR)
  (lle-write32 0 (+ base #x10) #xE5823010) ; str r3, [r2, #0x10] (GICC_EOIR)
  (lle-write32 0 (+ base #x14) #xE20330FF) ; and r3, r3, #0xFF
  (lle-write32 0 (+ base #x18) #xE1833801) ; orr r3, r3, r1, lsl #16
  (lle-write32 0 (+ base #x1C) #xE59F400C) ; ldr r4, [pc, #0x0C] -> out-addr
  (lle-write32 0 (+ base #x20) #xE5843000) ; str r3, [r4]
  (lle-write32 0 (+ base #x24) #xEAFFFFFE) ; b .
  (lle-write32 0 (+ base #x28) #x00000000)
  (lle-write32 0 (+ base #x2C) #x17E00100)
  (lle-write32 0 (+ base #x30) out-addr)
  nil)

(declaim (type (simple-array u8 (42)) *dsp-live-prog*))
(defparameter *dsp-live-prog*
  (make-array 42 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_10 #x1111 a0l)   ; step 1
                          (mov_2 a0l #x0012)    ; step 2: live write #x1111 to DMEM #x0012 (#x1FF40024)
                          (mov_10 #x2222 a0l)   ; step 3: Core 0 writes #x4321 to #x1FF40020 on step 3
                          (mov_5 #x0010 a0)     ; step 4: read LIVE #x4321 from DMEM #x0010
                          (mov_2 a0l #x0011)    ; step 5: echo #x4321 to DMEM #x0011 (#x1FF40022)
                          (mov_2 a0l #xF001)    ; step 6: stage into DSP_REP0
                          (mov_10 #x0001 a0l)   ; step 7: ctl = bit 0 (post REP0)
                          (mov_2 a0l #xF004)    ; step 8
                          (mov_10 #x5A5B a0l)   ; step 9: ring selective APBP doorbell
                          (mov_2 a0l #xF000)    ; step 10
                          (trap))               ; step 11: halt cleanly
                        0)))

(defun test-six-processor-coupled-execution ()
  (lle-reset)
  ;; Map Shared WRAM Data slot 0 (bank 0) to ARM11 at #x1FF40000
  (lle-write8 0 #x10140008 #x81)
  (lle-write32 0 #x1FF40020 0)
  (lle-write32 0 #x1FF40024 0)

  ;; Enable PXI FIFOs on both ARM11 and ARM9
  (lle-write32 0 #x10163004 #x8008)
  (lle-write32 1 #x10008004 #x8008)

  ;; Enable SGI #5 on ARM11 Cores 1, 2, 3
  (gic-enable-core-id 5 1)
  (gic-enable-core-id 5 2)
  (gic-enable-core-id 5 3)

  ;; Upload Teak DSP program to IMEM word 0 and release DSP from reset BEFORE ARM11 writes #x1FF40020
  (lle-write16 0 #x10103008 #x4003)
  (lle-write16 0 #x10103004 0)
  (dotimes (i 21)
    (let ((w (logior (aref *dsp-live-prog* (* i 2))
                     (ash (aref *dsp-live-prog* (+ (* i 2) 1)) 8))))
      (declare (type u16 w))
      (lle-write16 0 #x10103000 w)))
  (lle-write16 0 #x10103008 #x0000)

  ;; Clear AXI WRAM output mailboxes
  (lle-write32 0 #x1FF80404 0)
  (lle-write32 0 #x1FF80408 0)
  (lle-write32 0 #x1FF8040C 0)
  (lle-write32 0 #x1FF80410 0)

  ;; ARM11 Core 0 (#x1FF80000): live-write #x4321 to #x1FF40020, send PXI #xCAFE0006, broadcast SGI #5 to Cores 1..3
  (lle-write32 0 #x1FF80000 #xE59F0020) ; ldr r0, [pc, #0x20] -> #x1FF40020
  (lle-write32 0 #x1FF80004 #xE59F1020) ; ldr r1, [pc, #0x20] -> #x00004321
  (lle-write32 0 #x1FF80008 #xE1C010B0) ; strh r1, [r0]
  (lle-write32 0 #x1FF8000C #xE59F201C) ; ldr r2, [pc, #0x1C] -> #x10163008
  (lle-write32 0 #x1FF80010 #xE59F301C) ; ldr r3, [pc, #0x1C] -> #xCAFE0006
  (lle-write32 0 #x1FF80014 #xE5823000) ; str r3, [r2]
  (lle-write32 0 #x1FF80018 #xE59F4018) ; ldr r4, [pc, #0x18] -> #x17E01F00
  (lle-write32 0 #x1FF8001C #xE59F5018) ; ldr r5, [pc, #0x18] -> #x000E0005
  (lle-write32 0 #x1FF80020 #xE5845000) ; str r5, [r4]
  (lle-write32 0 #x1FF80024 #xEAFFFFFE) ; b .
  (lle-write32 0 #x1FF80028 #x1FF40020)
  (lle-write32 0 #x1FF8002C #x00004321)
  (lle-write32 0 #x1FF80030 #x10163008)
  (lle-write32 0 #x1FF80034 #xCAFE0006)
  (lle-write32 0 #x1FF80038 #x17E01F00)
  (lle-write32 0 #x1FF8003C #x000E0005)

  ;; ARM11 Cores 1, 2, 3 workers
  (emit-arm11-worker #x1FF80100 #x1FF80404)
  (emit-arm11-worker #x1FF80200 #x1FF80408)
  (emit-arm11-worker #x1FF80300 #x1FF8040C)

  ;; ARM9 (#x08000000): wait for PXI9 recv, add #x10, store to #x1FF80410, reply via PXI9 send
  (lle-write32 1 #x08000000 #xE59F0020) ; ldr r0, [pc, #0x20] -> #x10008000
  (lle-write32 1 #x08000004 #xE5901004) ; ldr r1, [r0, #0x04] (PXI9_CNT)
  (lle-write32 1 #x08000008 #xE3110C01) ; tst r1, #0x100 (RECV_EMPTY)
  (lle-write32 1 #x0800000C #x1AFFFFFC) ; bne -12 (back to #x08000004)
  (lle-write32 1 #x08000010 #xE590200C) ; ldr r2, [r0, #0x0C] (PXI9_RECV)
  (lle-write32 1 #x08000014 #xE2822010) ; add r2, r2, #0x10
  (lle-write32 1 #x08000018 #xE59F300C) ; ldr r3, [pc, #0x0C] -> #x1FF80410
  (lle-write32 1 #x0800001C #xE5832000) ; str r2, [r3]
  (lle-write32 1 #x08000020 #xE5802008) ; str r2, [r0, #0x08] (PXI9_SEND)
  (lle-write32 1 #x08000024 #xEAFFFFFE) ; b .
  (lle-write32 1 #x08000028 #x10008000)
  (lle-write32 1 #x0800002C #x1FF80410)

  ;; Start all 6 processors: ARM11 Core 0, Core 1, Core 2, Core 3, ARM9, and Teak DSP
  (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3
        (arm-pc *arm9*)    #x08000000 (arm-cpsr *arm9*)    #xD3)
  (lle-wake-arm11-core 1 #x1FF80100)
  (lle-wake-arm11-core 2 #x1FF80200)
  (lle-wake-arm11-core 3 #x1FF80300)

  ;; Step 2 ticks: DSP has written #x1111 to DMEM #x0012 (visible LIVE in Shared WRAM before doorbell/reset!)
  ;; and Cores 1..3 are halted in WFI waiting for Core 0's SGI #5
  (lle-step)
  (lle-step)
  (check-eq 1 (lle-read16 0 #x1FF40024) #x1111)
  (check-eq 2 (arm-halted *arm11-1*) 1)
  (check-eq 3 (arm-halted *arm11-2*) 1)
  (check-eq 4 (arm-halted *arm11-3*) 1)

  ;; Run 30 more lle-step ticks so all 6 processors finish their coupled work
  (dotimes (i 30) (lle-step))
  (check-eq 5 (if (>= *lle-insns* 32) 1 0) 1)
  (check-eq 6 (if (>= *lle-arm9-insns* 16) 1 0) 1)
  (check-eq 7 (if (>= *lle-dsp-insns* 11) 1 0) 1)
  ;; Teak DSP read Core 0's live Shared WRAM write (#x4321), echoed to #x1FF40022 and DSP_REP0
  (check-eq 8 (lle-read16 0 #x1FF40022) #x4321)
  (check-eq 9 (lle-read16 0 #x10103024) #x4321)
  ;; ARM11 Cores 1, 2, 3 woke on SGI #5 and stamped (MPIDR << 16) | 5
  (check-eq 10 (lle-read32 0 #x1FF80404) #x00010005)
  (check-eq 11 (lle-read32 0 #x1FF80408) #x00020005)
  (check-eq 12 (lle-read32 0 #x1FF8040C) #x00030005)
  ;; ARM9 received PXI #xCAFE0006, added #x10, wrote AXI WRAM and replied via PXI
  (check-eq 13 (lle-read32 0 #x1FF80410) #xCAFE0016)
  (check-eq 14 (lle-read32 0 #x1016300C) #xCAFE0016)
  nil)

(defun test-live-dsp-wram-coherence-widths ()
  (lle-reset)
  ;; Map Shared WRAM Data slot 0 (bank 0) to ARM11 and release DSP from reset (no program needed)
  (lle-write8 0 #x10140008 #x81)
  (lle-write16 0 #x10103008 #x0000)

  ;; 32-bit ARM11 write -> immediately visible in two consecutive (ceva-dmem *dsp*) u16 words
  (lle-write32 0 #x1FF40040 #xAABBCCDD)
  (check-eq 20 (aref (ceva-dmem *dsp*) #x0020) #xCCDD)
  (check-eq 21 (aref (ceva-dmem *dsp*) #x0021) #xAABB)

  ;; 8-bit ARM11 write to odd byte -> updates high byte of u16 word in (ceva-dmem *dsp*)
  (lle-write8 0 #x1FF40041 #x77)
  (check-eq 22 (aref (ceva-dmem *dsp*) #x0020) #x77DD)

  ;; Direct DSP DMEM writes -> immediately visible to ARM11 8/16/32-bit reads while DSP runs
  (setf (aref (ceva-dmem *dsp*) #x0022) #x1357
        (aref (ceva-dmem *dsp*) #x0023) #x2468)
  (check-eq 23 (lle-read32 0 #x1FF40044) #x24681357)
  (check-eq 24 (lle-read16 0 #x1FF40046) #x2468)
  (check-eq 25 (lle-read8  0 #x1FF40045) #x13)
  nil)

(defun test-spi-4e-cam-ctrcard-or-merge ()
  (lle-reset)
  (gic-enable-core-id #x4E 0)

  ;; Stage a 512B CTRCARD ROM so CTRCARD chip-id command can assert SPI #x4E
  (lle-write32 0 #x20001000 #x43545231)
  (card-load-rom #x20001000 512 1)
  (card-set-chip-id #xC2001234)

  ;; Assert BOTH CAM IRQ (enable + IRQ_EN + 1 FIFO word) and CTRCARD IRQ (CMD #x82 + START|IRQ_EN)
  (lle-write16 0 #x10205002 #x8100)
  (cam-push-word #xDEADBEEF)
  (lle-write32 0 #x10164020 #x82000000)
  (lle-write32 0 #x10164000 #xC0000000)
  (check-eq 30 (arm-irq-line *arm11-0*) 1)

  ;; Drain CTRCARD FIFO -> SPI #x4E MUST remain asserted because CAM still has data
  (check-eq 31 (lle-read32 0 #x10164030) #xC2001234)
  (check-eq 32 (arm-irq-line *arm11-0*) 1)

  ;; Drain CAM FIFO -> now BOTH are clear, SPI #x4E deasserts
  (check-eq 33 (lle-read32 0 #x10205004) #xDEADBEEF)
  (check-eq 34 (arm-irq-line *arm11-0*) 0)

  ;; Reverse order: assert both, then reset CAM (#x10205008 bit 16) -> CTRCARD keeps SPI #x4E asserted
  (cam-push-word #x11223344)
  (lle-write32 0 #x10164020 #x82000000)
  (lle-write32 0 #x10164000 #xC0000000)
  (check-eq 35 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x10205008 #x00010000) ; CAM soft-reset
  (check-eq 36 (arm-irq-line *arm11-0*) 1)
  ;; Drain CTRCARD -> now SPI #x4E deasserts
  (check-eq 37 (lle-read32 0 #x10164030) #xC2001234)
  (check-eq 38 (arm-irq-line *arm11-0*) 0)
  nil)

(defun sdio2-cmd52 (write-p fn addr val)
  "Issue SDIO CMD52 on ARM11 TMIO2 (#x10122000) and return R5 response byte."
  (declare (type u8 write-p fn val) (type u32 addr))
  (let ((arg (logior (if (/= write-p 0) #x80000000 0)
                     (ash (logand fn 7) 28)
                     (ash (logand addr #x1FFFF) 9)
                     val)))
    (declare (type u32 arg))
    (lle-write16 0 #x10122004 (logand arg #xFFFF))
    (lle-write16 0 #x10122006 (ash arg -16))
    (lle-write16 0 #x10122000 52)
    (logand (lle-read16 0 #x1012200C) #xFF)))

(defun test-tmio2-sdio-fn1-irq ()
  (lle-reset)
  (gic-enable-core-id #x4C 0)

  ;; Default SDIO_IRQ_STAT (+0x38) = 0, SDIO_IRQ_MASK (+0x3A) = #xFFFF (masked)
  (check-eq 40 (lle-read16 0 #x10122038) 0)
  (check-eq 41 (lle-read16 0 #x1012203A) #xFFFF)
  (check-eq 42 (arm-irq-line *arm11-0*) 0)

  ;; Raise Fn1 IRQ before CCCR #x04 IENM|IEN1 enabled -> CCCR #x05 bit 1 set, SDIO_IRQ_STAT still 0
  (tmio-sdio-raise-irq 2)
  (check-eq 43 (sdio2-cmd52 0 0 #x05 0) #x02)
  (check-eq 44 (lle-read16 0 #x10122038) 0)

  ;; Enable CCCR #x04 = #x03 (IENM | IEN1) -> latches SDIO_IRQ_STAT bit 0 immediately
  (sdio2-cmd52 1 0 #x04 #x03)
  (check-eq 45 (lle-read16 0 #x10122038) #x0001)
  ;; Still masked by SDIO_IRQ_MASK (+0x3A = #xFFFF)
  (check-eq 46 (arm-irq-line *arm11-0*) 0)

  ;; Unmask bit 0 in SDIO_IRQ_MASK (+0x3A = #xFFFE) -> GIC SPI #x4C asserts!
  (lle-write16 0 #x1012203A #xFFFE)
  (check-eq 47 (arm-irq-line *arm11-0*) 1)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 48 (logand iar #x3FF) #x4C)
    ;; Write-0-to-clear SDIO_IRQ_STAT (+0x38 = 0) -> clears stat, CCCR #x05, and deasserts SPI #x4C
    (lle-write16 0 #x10122038 0)
    (lle-write32 0 #x17E00110 iar))
  (check-eq 49 (lle-read16 0 #x10122038) 0)
  (check-eq 50 (sdio2-cmd52 0 0 #x05 0) 0)
  (check-eq 51 (arm-irq-line *arm11-0*) 0)

  ;; Raise again while enabled & unmasked, then verify TMIO SWRST (+0xE0 = 0) clears SDIO IRQ
  (tmio-sdio-raise-irq 2)
  (check-eq 52 (arm-irq-line *arm11-0*) 1)
  (lle-write16 0 #x101220E0 0)
  (check-eq 53 (lle-read16 0 #x10122038) 0)
  (check-eq 54 (arm-irq-line *arm11-0*) 0)
  nil)

(defun i2c1-mcu-write-reg (reg val)
  (declare (type u8 reg val))
  (lle-write8 0 #x10144000 #x94) ; MCU addr #x4A write
  (lle-write8 0 #x10144001 #x82) ; START
  (lle-write8 0 #x10144000 reg)
  (lle-write8 0 #x10144001 #x80) ; data
  (lle-write8 0 #x10144000 val)
  (lle-write8 0 #x10144001 #x81) ; data + STOP
  nil)

(defun i2c1-mcu-read-reg (reg)
  (declare (type u8 reg))
  (lle-write8 0 #x10144000 #x94) ; MCU addr #x4A write
  (lle-write8 0 #x10144001 #x82) ; START
  (lle-write8 0 #x10144000 reg)
  (lle-write8 0 #x10144001 #x81) ; data + STOP
  (lle-write8 0 #x10144000 #x95) ; MCU addr #x4A read
  (lle-write8 0 #x10144001 #x82) ; START
  (lle-write8 0 #x10144001 #xA1) ; READ + STOP
  (lle-read8 0 #x10144000))

(defun test-mcu-shell-open-edge-irq ()
  (lle-reset)
  (gic-enable-core-id #x55 0)

  ;; Default shell is open (MCU reg #x0F bit 1 = #x02); unmask MCU IRQ bits 5 & 6 (#x18 = #x9F)
  (check-eq 60 (i2c1-mcu-read-reg #x0F) #x02)
  (i2c1-mcu-write-reg #x18 #x9F)
  (check-eq 61 (arm-irq-line *arm11-0*) 0)

  ;; Close shell (1 -> 0): reg #x0F becomes 0, IRQ bit 5 (#x20) latches, SPI #x55 asserts
  (mcu-set-shell-open 0)
  (check-eq 62 (i2c1-mcu-read-reg #x0F) #x00)
  (check-eq 63 (arm-irq-line *arm11-0*) 1)
  (check-eq 64 (logand (i2c1-mcu-read-reg #x10) #x60) #x20)
  (check-eq 65 (arm-irq-line *arm11-0*) 0)

  ;; Open shell (0 -> 1): reg #x0F becomes #x02, IRQ bit 6 (#x40) latches, SPI #x55 asserts
  (mcu-set-shell-open 1)
  (check-eq 66 (i2c1-mcu-read-reg #x0F) #x02)
  (check-eq 67 (arm-irq-line *arm11-0*) 1)
  (check-eq 68 (logand (i2c1-mcu-read-reg #x10) #x60) #x40)
  (check-eq 69 (arm-irq-line *arm11-0*) 0)
  nil)

(defun main ()
  (test-six-processor-coupled-execution)
  (test-live-dsp-wram-coherence-widths)
  (test-spi-4e-cam-ctrcard-or-merge)
  (test-tmio2-sdio-fn1-irq)
  (test-mcu-shell-open-edge-irq)
  (if (= *fail* 0)
      (progn (say 0 "PASS ctr_lle_sixproc_wram_sdio_cam_mcu") 0)
      (progn (say 0 "FAIL ctr_lle_sixproc_wram_sdio_cam_mcu count=" (udec *fail*)) 1)))

(unless (= (main) 0) (error "ctr_lle_sixproc_wram_sdio_cam_mcu failed"))
