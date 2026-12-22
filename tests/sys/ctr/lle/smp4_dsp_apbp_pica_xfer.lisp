;;;; smp4_dsp_apbp_pica_xfer.lisp - Unit tests for 3DS LLE Batch 20:
;;;;   - New3DS 4-core ARM11 SMP (Core 0..3): MPIDR, lle-wake-arm11-core, lle-step execution,
;;;;     Core 2 SVC exception dispatch, Core 3 WFI halt-wake via GICD_SGIR, PDN_LGR_CPU_CNT power-off,
;;;;     and Old3DS CFG11_SOCINFO gating
;;;;   - 4-core MPCore Private Timer banks (PPI 29) and independent per-core VMSA MMU on Cores 2 & 3
;;;;   - Real executing CEVA XpertTeak DSP program reading mirrored APBP CMD0/PSEM (#xF010/#xF013)
;;;;     and ringing selective APBP doorbell #x5A5B (REP0, CMD0 consume, SEM bit 2, PSEM ack, SPI 74)
;;;;   - PICA200 24-bit/16-bit PSC0/1 MemoryFill, PPF DisplayTransfer (RGBA8->RGB565 + FLIP + SPI #x2E),
;;;;     and CMDBUF_TRIGGER1 (channel 1) command-list DMA (P3D SPI #x2F)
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

(defun test-n3ds-4core-smp-execution ()
  (lle-reset)
  ;; Verify New3DS default and 4-core MPIDR/awake reset state
  (check-eq 1 (aref (arm-cp15 *arm11-0*) +cp15-mpidr+) 0)
  (check-eq 2 (aref (arm-cp15 *arm11-1*) +cp15-mpidr+) 1)
  (check-eq 3 (aref (arm-cp15 *arm11-2*) +cp15-mpidr+) 2)
  (check-eq 4 (aref (arm-cp15 *arm11-3*) +cp15-mpidr+) 3)
  (check-eq 5 *arm11-2-awake* 0)
  (check-eq 6 *arm11-3-awake* 0)

  ;; Park Core 0, Core 1, ARM9, and Core 2 SVC vector in B .
  (lle-write32 0 #x1FF80000 #xEAFFFFFE)
  (lle-write32 0 #x1FF80100 #xEAFFFFFE)
  (lle-write32 0 #x1FF80508 #xEAFFFFFE)
  (lle-write32 1 #x08000000 #xEAFFFFFE)
  (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3
        (arm-pc *arm9*)    #x08000000 (arm-cpsr *arm9*)    #xD3
        (arm-vbase *arm11-2*) #x1FF80500)

  ;; Core 2 program (#x1FF80200): read MPIDR -> store to #x1FF80408 -> SVC #0
  (lle-write32 0 #x1FF80408 0)
  (lle-write32 0 #x1FF80200 #xEE101FB0) ; mrc p15, 0, r1, c0, c0, 5
  (lle-write32 0 #x1FF80204 #xE59F2008) ; ldr r2, [pc, #8] -> #x1FF80214
  (lle-write32 0 #x1FF80208 #xE5821000) ; str r1, [r2]
  (lle-write32 0 #x1FF8020C #xEF000000) ; svc #0
  (lle-write32 0 #x1FF80210 #xEAFFFFFE) ; b .
  (lle-write32 0 #x1FF80214 #x1FF80408)

  ;; Core 3 program (#x1FF80300): read MPIDR -> store to #x1FF8040C -> WFI -> mov r4, #0x77
  (lle-write32 0 #x1FF8040C 0)
  (lle-write32 0 #x1FF80300 #xEE101FB0) ; mrc p15, 0, r1, c0, c0, 5
  (lle-write32 0 #x1FF80304 #xE59F200C) ; ldr r2, [pc, #12] -> #x1FF80318
  (lle-write32 0 #x1FF80308 #xE5821000) ; str r1, [r2]
  (lle-write32 0 #x1FF8030C #xEE070F90) ; mcr p15, 0, r0, c7, c0, 4 (WFI)
  (lle-write32 0 #x1FF80310 #xE3A04077) ; mov r4, #0x77
  (lle-write32 0 #x1FF80314 #xEAFFFFFE) ; b .
  (lle-write32 0 #x1FF80318 #x1FF8040C)

  ;; Enable SGI #5 on Core 3 before waking
  (gic-enable-core-id 5 3)

  ;; Wake Core 2 and Core 3 on New3DS
  (lle-wake-arm11-core 2 #x1FF80200)
  (lle-wake-arm11-core 3 #x1FF80300)
  (check-eq 7 *arm11-2-awake* 1)
  (check-eq 8 *arm11-3-awake* 1)
  (check-eq 9 (lle-read8 0 #x10141312) #x31)
  (check-eq 10 (lle-read8 0 #x10141313) #x31)

  ;; Run 4 lle-step ticks: Core 2 executes + takes SVC #0; Core 3 executes + halts on WFI
  (dotimes (i 4) (lle-step))
  (check-eq 11 *bus-master* 0)
  (check-eq 12 (lle-read32 0 #x1FF80408) 2)
  (check-eq 13 (arm-pc *arm11-2*) #x1FF80508)
  (check-eq 14 (lle-read32 0 #x1FF8040C) 3)
  (check-eq 15 (arm-halted *arm11-3*) 1)
  (check-eq 16 (aref (arm-r *arm11-3*) 4) 0)

  ;; Core 0 sends GICD_SGIR (filter=0, target=bit 3 [Core 3], SGI #5) -> wakes halted Core 3
  (setq *bus-master* 0)
  (lle-write32 0 #x17E01F00 #x00080005)
  (check-eq 17 (arm-halted *arm11-3*) 0)
  (lle-step)
  (check-eq 18 (aref (arm-r *arm11-3*) 4) #x77)
  (setq *bus-master* (arm11-core-master 3))
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 19 (logand iar #x3FF) 5)
    (lle-write32 0 #x17E00110 iar))
  (setq *bus-master* 0)

  ;; Powering off Core 2 via PDN_LGR_CPU_CNT2 (#x10141312 = 0) clears *arm11-2-awake*
  (lle-write8 0 #x10141312 0)
  (check-eq 20 *arm11-2-awake* 0)
  (check-eq 21 (lle-read8 0 #x10141312) 0)

  ;; Old3DS gating: clear CFG11_SOCINFO bit 2 -> Core 2/3 cannot be woken via helper or SGIR
  (lle-write8 0 #x10141313 0)
  (lle-write16 0 #x10140FFC #x0001)
  (lle-wake-arm11-core 2 #x1FF80200)
  (lle-write32 0 #x17E01F00 #x000C0005)
  (check-eq 22 *arm11-2-awake* 0)
  (check-eq 23 *arm11-3-awake* 0)
  nil)

(defun test-n3ds-4core-priv-timer-and-vmsa ()
  (lle-reset)
  ;; Park all 4 cores & ARM9 in B .
  (lle-write32 0 #x1FF80000 #xEAFFFFFE)
  (lle-write32 1 #x08000000 #xEAFFFFFE)
  (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3
        (arm-pc *arm9*)    #x08000000 (arm-cpsr *arm9*)    #xD3)
  (lle-wake-arm11-core 2 #x1FF80000)
  (lle-wake-arm11-core 3 #x1FF80000)

  ;; Enable PPI 29 on Core 2 and Core 3
  (gic-enable-core-id 29 2)
  (gic-enable-core-id 29 3)

  ;; Program distinct private timers on Core 2 (load=100) and Core 3 (load=200)
  (setq *bus-master* (arm11-core-master 2))
  (lle-write32 0 #x17E00600 100)
  (lle-write32 0 #x17E00608 5) ; enable + IRQ, one-shot
  (setq *bus-master* (arm11-core-master 3))
  (lle-write32 0 #x17E00600 200)
  (lle-write32 0 #x17E00608 5)
  (setq *bus-master* 0)
  ;; Verify Core 0 private timer bank is untouched
  (check-eq 30 (lle-read32 0 #x17E00600) 0)

  ;; 2 lle-step ticks = 128 cycles: Core 2 expires (>100), Core 3 still at 200-128 = 72
  (lle-step)
  (lle-step)
  (setq *bus-master* (arm11-core-master 2))
  (check-eq 31 (lle-read32 0 #x17E0060C) 1)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 32 (logand iar #x3FF) 29)
    (lle-write32 0 #x17E0060C 1)
    (lle-write32 0 #x17E00110 iar))
  (setq *bus-master* (arm11-core-master 3))
  (check-eq 33 (lle-read32 0 #x17E0060C) 0)
  (check-eq 34 (lle-read32 0 #x17E00604) 72)
  (setq *bus-master* 0)

  ;; 2 more lle-step ticks (+128 cycles): Core 3 expires and raises PPI 29
  (lle-step)
  (lle-step)
  (setq *bus-master* (arm11-core-master 3))
  (check-eq 35 (lle-read32 0 #x17E0060C) 1)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 36 (logand iar #x3FF) 29)
    (lle-write32 0 #x17E0060C 1)
    (lle-write32 0 #x17E00110 iar))
  (setq *bus-master* 0)

  ;; Independent per-core VMSA MMU translation on Core 2 vs Core 3
  ;; Write distinct payloads to PA #x20100000 and #x20200000
  (lle-write32 0 #x20100000 #x2222C002)
  (lle-write32 0 #x20200000 #x3333C003)
  ;; L1 section descriptor for VA #x40000000 (index #x400 -> offset #x1000):
  ;; Core 2 L1 table at #x20004000 -> PA #x20100000 (AP=11, section=2 -> #x20100C02)
  ;; Core 3 L1 table at #x20008000 -> PA #x20200000 (AP=11, section=2 -> #x20200C02)
  (lle-write32 0 #x20005000 #x20100C02)
  (lle-write32 0 #x20009000 #x20200C02)
  (setf (aref (arm-cp15 *arm11-2*) +cp15-ttbr0+) #x20004000
        (aref (arm-cp15 *arm11-2*) +cp15-control+) 1
        (aref (arm-cp15 *arm11-3*) +cp15-ttbr0+) #x20008000
        (aref (arm-cp15 *arm11-3*) +cp15-control+) 1)
  (setq *bus-master* (arm11-core-master 2))
  (check-eq 37 (lle-read32 0 #x40000000) #x2222C002)
  (setq *bus-master* (arm11-core-master 3))
  (check-eq 38 (lle-read32 0 #x40000000) #x3333C003)
  (setq *bus-master* 0)
  nil)

(declaim (type (simple-array u8 (46)) *dsp-apbp-prog*))
(defparameter *dsp-apbp-prog*
  (make-array 46 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_5 #xF010 a0)     ; read mirrored DSP_CMD0
                          (mov_2 a0l #x0030)    ; store to DMEM #x0030 (Shared WRAM #x1FF40060)
                          (mov_2 a0l #xF001)    ; echo into DSP_REP0 slot
                          (mov_5 #xF013 a0)     ; read mirrored DSP_PSEM
                          (mov_2 a0l #xF006)    ; ack all observed PSEM bits
                          (mov_10 #x0009 a0l)   ; ctl: bit 0 (post REP0) | bit 3 (consume CMD0)
                          (mov_2 a0l #xF004)
                          (mov_10 #x0004 a0l)   ; raise DSP_SEM bit 2
                          (mov_2 a0l #xF005)
                          (mov_10 #x5A5B a0l)   ; ring selective APBP doorbell #x5A5B
                          (mov_2 a0l #xF000)
                          (trap))
                        0)))

(defun test-dsp-real-exec-apbp-bridge ()
  (lle-reset)
  (gic-enable-core-id 74 0)

  ;; Map Shared WRAM Data slot 0 (bank 0) to ARM11 at #x1FF40000
  (lle-write8 0 #x10140008 #x81)

  ;; Load CEVA XpertTeak program into IMEM word 0 via DSP_PCFG/DSP_PADR/DSP_PDATA
  (lle-write16 0 #x10103008 #x4003) ; code bank 0 + auto-inc + reset
  (lle-write16 0 #x10103004 0)
  (dotimes (i 23)
    (let ((w (logior (aref *dsp-apbp-prog* (* i 2))
                     (ash (aref *dsp-apbp-prog* (+ (* i 2) 1)) 8))))
      (declare (type u16 w))
      (lle-write16 0 #x10103000 w)))

  ;; Host writes CMD0, CMD1, PSEM, and unmasks only SEM bit 2 in PMASK
  (lle-write16 0 #x10103020 #xBEEF) ; CMD0
  (lle-write16 0 #x10103028 #x1234) ; CMD1 (left unconsumed)
  (lle-write16 0 #x10103010 #x0005) ; PSEM = bits 0 & 2
  (lle-write16 0 #x10103014 #xFFFB) ; PMASK: unmask only bit 2
  ;; Verify CMD0+CMD1 pending in PSTS (bits 13, 14) and PSEM non-zero (bit 9)
  (check-eq 40 (logand (lle-read16 0 #x1010300C) #x6200) #x6200)

  ;; Release DSP reset (DSP_PCFG = #x0202: bit 0=0, bit 1=auto-inc, bit 9=REP0 IRQ)
  (lle-write16 0 #x10103008 #x0202)
  (dsp-step-tick 16)

  ;; Verify real CEVA execution ran and halted on TRAP
  (check-eq 41 (if (>= *lle-dsp-insns* 12) 1 0) 1)
  (check-eq 42 (if (/= (ceva-stop *dsp*) 0) 1 0) 1)
  ;; Verify DMEM -> Shared WRAM mirror at word #x0030 (#x1FF40060)
  (check-eq 43 (lle-read16 0 #x1FF40060) #xBEEF)
  ;; Verify selective APBP doorbell: REP0 pending (bit 10), CMD0 consumed (bit 13=0), CMD1 still pending (bit 14=1),
  ;; PSEM cleared (bit 9=0), SEM bit 2 set (#x0004)
  (check-eq 44 (logand (lle-read16 0 #x1010300C) #x7F00) #x4500)
  (check-eq 45 (lle-read16 0 #x10103010) 0)
  (check-eq 46 (lle-read16 0 #x1010301C) #x0004)
  ;; Verify GIC SPI 74 fired and REP0 returns #xBEEF
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 47 (logand iar #x3FF) 74)
    (lle-write32 0 #x17E00110 iar))
  (check-eq 48 (lle-read16 0 #x10103024) #xBEEF)
  ;; Clear SEM bit 2 -> SPI 74 deasserts
  (lle-write16 0 #x10103018 #x0004)
  (check-eq 49 (lle-read16 0 #x1010301C) 0)
  (check-eq 50 (lle-read32 0 #x17E0010C) 1023)
  nil)

(defun test-pica200-display-transfer-fill-cmdbuf1 ()
  (lle-reset)
  (gic-enable-core-id #x2C 0)
  (gic-enable-core-id #x2D 0)
  (gic-enable-core-id #x2E 0)
  (gic-enable-core-id #x2F 0)

  ;; 1) PSC0 24-bit RGB8 fill (#x00AABBCC) across 24 bytes at #x20005000..#x20005018
  (dotimes (i 6) (lle-write32 0 (+ #x20005000 (* i 4)) 0))
  (lle-write32 0 #x10400010 (ash #x20005000 -3))
  (lle-write32 0 #x10400014 (ash #x20005018 -3))
  (lle-write32 0 #x10400018 #x00AABBCC)
  (lle-write32 0 #x1040001C #x00000101) ; bit 8 = 24-bit, bit 0 = trigger
  (check-eq 60 (lle-read8 0 #x20005000) #xCC)
  (check-eq 61 (lle-read8 0 #x20005001) #xBB)
  (check-eq 62 (lle-read8 0 #x20005002) #xAA)
  (check-eq 63 (lle-read8 0 #x20005003) #xCC)
  (check-eq 64 (lle-read8 0 #x20005017) #xAA)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 65 iar #x2C)
    (lle-write32 0 #x17E00110 iar))
  (lle-write32 0 #x1040001C 0)

  ;; 2) PSC1 16-bit fill (#x1234) across 16 bytes at #x20005100..#x20005110
  (dotimes (i 4) (lle-write32 0 (+ #x20005100 (* i 4)) 0))
  (lle-write32 0 #x10400020 (ash #x20005100 -3))
  (lle-write32 0 #x10400024 (ash #x20005110 -3))
  (lle-write32 0 #x10400028 #x00001234)
  (lle-write32 0 #x1040002C #x00000001) ; 16-bit fill + trigger
  (check-eq 66 (lle-read32 0 #x20005100) #x12341234)
  (check-eq 67 (lle-read32 0 #x2000510C) #x12341234)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 68 iar #x2D)
    (lle-write32 0 #x17E00110 iar))
  (lle-write32 0 #x1040002C 0)

  ;; 3) PPF DisplayTransfer: 8x8 linear RGBA8 -> linear RGB565 with vertical FLIP (bit 0)
  ;;    Rows 0..3 = #xFFFFFFFF (white -> RGB565 #xFFFF), Rows 4..7 = #x00000000 (black -> #x0000)
  (dotimes (y 8)
    (let ((px (if (< y 4) #xFFFFFFFF 0)))
      (declare (type u32 px))
      (dotimes (x 8)
        (lle-write32 0 (+ #x20006000 (* (+ x (* y 8)) 4)) px))))
  (dotimes (i 32) (lle-write32 0 (+ #x20006400 (* i 4)) #x55555555))
  (lle-write32 0 #x10400C00 (ash #x20006000 -3)) ; INPUT_ADDR
  (lle-write32 0 #x10400C04 (ash #x20006400 -3)) ; OUTPUT_ADDR
  (lle-write32 0 #x10400C08 #x00080008)          ; OUTPUT_DIM 8x8
  (lle-write32 0 #x10400C0C #x00080008)          ; INPUT_DIM 8x8
  ;; flags: bit 0=FLIP, bit 1=LINEAR, bit 5=NO_SWIZZLE, in-fmt=0 (RGBA8), out-fmt=2 (RGB565)
  (lle-write32 0 #x10400C10 #x00002023)
  (lle-write32 0 #x10400C18 1)
  ;; After vertical flip: output row 0 is black (#x0000), output row 7 is white (#xFFFF)
  (check-eq 69 (lle-read16 0 #x20006400) #x0000)
  (check-eq 70 (lle-read16 0 (+ #x20006400 (* 7 16))) #xFFFF)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 71 iar #x2E)
    (lle-write32 0 #x17E00110 iar))
  (lle-write32 0 #x10400C18 0)

  ;; 4) PICA200 CMDBUF_TRIGGER1 (channel 1) DMA -> sets IRQ_CMP + fires P3D SPI #x2F
  (lle-write32 0 #x20007000 #x00000077)
  (lle-write32 0 #x20007004 #x000F0020) ; GPUREG_IRQ_CMP (#x020)
  (lle-write32 0 #x20007008 #x00000077)
  (lle-write32 0 #x2000700C #x000F0010) ; GPUREG_IRQ_REQ (#x010)
  (lle-write32 0 #x104018E4 2)                    ; CMDBUF_SIZE1 = 16 bytes / 8
  (lle-write32 0 #x104018EC (ash #x20007000 -3))  ; CMDBUF_ADDR1
  (lle-write32 0 #x104018F4 1)                    ; CMDBUF_TRIGGER1
  (check-eq 72 (lle-read32 0 #x104018F4) 0)
  (check-eq 73 (lle-read32 0 #x10401080) #x00000077)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 74 iar #x2F)
    (lle-write32 0 #x17E00110 iar))
  (lle-write32 0 #x10401044 1) ; GPUREG_IRQ_ACK
  (check-eq 75 (lle-read32 0 #x17E0010C) 1023)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-n3ds-4core-smp-execution)
  (test-n3ds-4core-priv-timer-and-vmsa)
  (test-dsp-real-exec-apbp-bridge)
  (test-pica200-display-transfer-fill-cmdbuf1)
  (say 0 "ctr_lle_smp4_dsp_apbp_pica_xfer: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_smp4_dsp_apbp_pica_xfer failed"))
