;;;; coupled_arm9_arm11_milestone50.lisp - Milestone Batch 50 live ARM9+ARM11+DSP coupled LLE integration test:
;;;;   - Phase 1: TMIO0 SD -> ARM9 NDMA -> ARM9 SHA-256 + AES-128-ECB -> live ARM11 Core 0 <-> ARM9
;;;;     coupled execution in lle-step (PXI FIFO, PXI_SYNC WFI halt-wake, GIC SPI #x50, IRQ9 #12,
;;;;     and Batch 42/46 FIFO slot-zeroing checks)
;;;;   - Phase 2: New3DS PDN_LGR_SOCMODE (#x10141300) mask & SPI #x59, PL330 CDMA0 FCRAM DMA + GIC SPI #x40,
;;;;     ARM9 XDMA 8-event mask + IRQ9 #28, and live ARM11 Core 0 + ARM11 Core 1 + CEVA XpertTeak DSP
;;;;     coupled execution in lle-step (GICD_SGIR IPI WFI wake, DSP APBP doorbell #x5A5B, Shared WRAM
;;;;     coherence, and GIC SPI 74 wake)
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

(defun ndma-reg (ch off)
  (declare (type u32 ch off))
  (+ #x10002004 (* ch #x1C) off))

(defun tmio0-cmd (cmd arg)
  (declare (type u16 cmd) (type u32 arg))
  (lle-write32 1 #x10006004 arg)
  (lle-write16 1 #x10006000 cmd)
  nil)

(defun pl330-emit (arm9-p addr val)
  (declare (type u8 arm9-p val) (type u32 addr))
  (lle-write8 arm9-p addr val)
  (wrap 32 (+ addr 1)))

(defun pl330-emit-mov (arm9-p addr rd imm)
  (declare (type u8 arm9-p rd) (type u32 addr imm))
  (let ((p addr))
    (declare (type u32 p))
    (setq p (pl330-emit arm9-p p #xBC))
    (setq p (pl330-emit arm9-p p rd))
    (setq p (pl330-emit arm9-p p (logand imm #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -8) #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -16) #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -24) #xFF)))
    p))

(defun test-coupled-arm9-arm11-tmio-ndma-crypto-pxi ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; 1) Seed 1 SD sector (512B): bytes 0..3 = "abc\0", words 1..127 = #x50515253 + i
    (let ((img #x20004000))
      (declare (type u32 img))
      (mem-write 32 img #x00636261 :le)
      (dotimes (i 127)
        (mem-write 32 (+ img (* (+ i 1) 4)) (+ #x50515253 (+ i 1)) :le))
      (tmio-load-sd img 512))
    (lle-write16 1 #x10006002 0) ; SDPORTSEL = 0 (SD card)
    (lle-write16 1 #x10006020 0) ; SDIR_MASK0
    (lle-write16 1 #x10006022 0) ; SDIR_MASK1
    (tmio0-cmd 0 0)
    (tmio0-cmd 8 #x000001AA)
    (tmio0-cmd #x0069 #x40FF8000) ; ACMD41
    (tmio0-cmd 2 0)
    (tmio0-cmd 3 0)
    (tmio0-cmd 7 #x12340000)
    (tmio0-cmd 16 512)
    ;; Issue CMD17 read of LBA 0 in 32-bit FIFO mode -> ARM9 NDMA ch1 into WRAM #x08004000
    (lle-write32 1 #x10002000 1) ; NDMA_GCNT enable
    (lle-write32 1 #x10006100 #x0002)
    (lle-write32 1 #x10006104 512)
    (lle-write32 1 #x10006108 1)
    (lle-write16 1 #x1000601C #xFFFB)
    (tmio0-cmd 17 0)
    (check-eq 1 (logand (lle-read32 1 #x10006100) #x0100) #x0100) ; DATA32 RXRDY
    (lle-write32 1 (ndma-reg 1 #x00) #x1000610C) ; SAD = TMIO0 DATA32_FIFO
    (lle-write32 1 (ndma-reg 1 #x04) #x08004000) ; DAD = ARM9 WRAM
    (lle-write32 1 (ndma-reg 1 #x08) 128)
    (lle-write32 1 (ndma-reg 1 #x0C) 128)
    (lle-write32 1 (ndma-reg 1 #x18) #x90004000) ; EN | IMM | SRC_FIXED
    (check-eq 2 (lle-read32 1 #x08004000) #x00636261)
    (check-eq 3 (lle-read32 1 #x08004004) #x50515254)
    (check-eq 4 (lle-read32 1 #x080041FC) (+ #x50515253 127))

    ;; 2) Hash first 3 bytes ("abc") from NDMA buffer via ARM9 SHA1 (#x1000A000) -> NIST H0 = #xBA7816BF
    (lle-write32 1 #x1000A000 #x00000009) ; INIT | SHA-256 | LE word read
    (lle-write8  1 #x1000A080 (lle-read8 1 #x08004000))
    (lle-write8  1 #x1000A080 (lle-read8 1 #x08004001))
    (lle-write8  1 #x1000A080 (lle-read8 1 #x08004002))
    (lle-write32 1 #x1000A000 #x0000000A) ; FINAL | LE word read
    (check-eq 5 (lle-read32 1 #x1000A040) #xBA7816BF)

    ;; 3) Compute NIST AES-128-ECB(key=0, pt=0) on ARM9 AES (#x10009000) -> word 0 = #x66E94BD4
    (lle-write8  1 #x10009011 #x2D)
    (dotimes (i 4) (lle-write32 1 #x10009100 0))
    (lle-write8  1 #x10009010 #x2D)
    (lle-write32 1 #x10009000 #x38C00C00) ; ECB encrypt | in_be | out_be | flush FIFOs
    (dotimes (i 4) (lle-write32 1 #x10009008 0))
    (check-eq 6 (logand (ash (lle-read32 1 #x10009000) -5) #x1F) 4)

    ;; 4) Arm GIC SPI #x50 on ARM11 Core 0, ARM9 IRQ 12 (PXI_SYNC), and PXI9 FIFO/IRQ
    (gic-enable-core-id #x50 0)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (ash 1 12))
    (lle-write32 1 #x10008000 #x80000000) ; PXI_SYNC9 IRQ enable
    (lle-write32 1 #x10008004 #x00008000) ; PXI_CNT9 FIFO enable

    ;; Clear results buffers
    (dotimes (i 4)
      (lle-write32 0 (+ #x1FF80400 (* i 4)) 0)
      (lle-write32 1 (+ #x08004100 (* i 4)) 0))

    ;; ARM11 Core 0 program at #x1FF80100 (AXI WRAM):
    ;;   Enable PXI11 FIFO, send #x5000C0DE to ARM9, ring PXI_SYNC11 (#xA0005000) to wake ARM9,
    ;;   halt on WFI, wake on ARM9 PXI_SYNC9 -> GIC SPI #x50, ack IAR/EOIR, pop SHA H0 & AES word 0,
    ;;   and read PXI_SYNC11 byte 0 (#xA5).
    (lle-write32 0 #x1FF80100 #xE59F0078) ; ldr r0, [pc, #0x78] -> #x10163000 (PXI11)
    (lle-write32 0 #x1FF80104 #xE59F1078) ; ldr r1, [pc, #0x78] -> #x00008000 (PXI_CNT11)
    (lle-write32 0 #x1FF80108 #xE5801004) ; str r1, [r0, #4]
    (lle-write32 0 #x1FF8010C #xE59F1074) ; ldr r1, [pc, #0x74] -> #x5000C0DE
    (lle-write32 0 #x1FF80110 #xE5801008) ; str r1, [r0, #8]    (PXI_SEND11)
    (lle-write32 0 #x1FF80114 #xE59F1070) ; ldr r1, [pc, #0x70] -> #xA0005000
    (lle-write32 0 #x1FF80118 #xE5801000) ; str r1, [r0, #0]    (PXI_SYNC11 -> wake ARM9)
    (lle-write32 0 #x1FF8011C #xEE070F90) ; mcr p15, 0, r0, c7, c0, 4 (WFI)
    (lle-write32 0 #x1FF80120 #xE59F2068) ; ldr r2, [pc, #0x68] -> #x17E00100 (GICC)
    (lle-write32 0 #x1FF80124 #xE592300C) ; ldr r3, [r2, #0x0C] (GICC_IAR)
    (lle-write32 0 #x1FF80128 #xE5823010) ; str r3, [r2, #0x10] (GICC_EOIR)
    (lle-write32 0 #x1FF8012C #xE59F4060) ; ldr r4, [pc, #0x60] -> #x1FF80400 (results)
    (lle-write32 0 #x1FF80130 #xE5843000) ; str r3, [r4, #0]    (IAR = #x50)
    (lle-write32 0 #x1FF80134 #xE590500C) ; ldr r5, [r0, #0x0C] (PXI_RECV11 word 0)
    (lle-write32 0 #x1FF80138 #xE5845004) ; str r5, [r4, #4]    (SHA-256 H0)
    (lle-write32 0 #x1FF8013C #xE590600C) ; ldr r6, [r0, #0x0C] (PXI_RECV11 word 1)
    (lle-write32 0 #x1FF80140 #xE5846008) ; str r6, [r4, #8]    (AES word 0)
    (lle-write32 0 #x1FF80144 #xE5D07000) ; ldrb r7, [r0, #0]   (PXI_SYNC11 byte 0)
    (lle-write32 0 #x1FF80148 #xE584700C) ; str r7, [r4, #0x0C] (#xA5)
    (lle-write32 0 #x1FF8014C #xEAFFFFFE) ; b .
    ;; ARM11 literal pool at #x1FF80180
    (lle-write32 0 #x1FF80180 #x10163000)
    (lle-write32 0 #x1FF80184 #x00008000)
    (lle-write32 0 #x1FF80188 #x5000C0DE)
    (lle-write32 0 #x1FF8018C #xA0005000)
    (lle-write32 0 #x1FF80190 #x17E00100)
    (lle-write32 0 #x1FF80194 #x1FF80400)

    ;; ARM9 program at #x00000100 (ITCM, starts halted in WFI):
    ;;   Wake on IRQ 12, clear IRQ_IF bit 12, pop PXI_RECV9 & PXI_SYNC9 byte 0,
    ;;   push live SHA1_HASH[0] & AES_RDFIFO[0] to PXI_SEND9, ring PXI_SYNC9 (#xA000A500).
    (lle-write32 1 #x00000100 #xE59F0078) ; ldr r0, [pc, #0x78] -> #x10008000 (PXI9)
    (lle-write32 1 #x00000104 #xE59F1078) ; ldr r1, [pc, #0x78] -> #x10001004 (IRQ_IF)
    (lle-write32 1 #x00000108 #xE3A02C10) ; mov r2, #0x1000     (bit 12)
    (lle-write32 1 #x0000010C #xE5812000) ; str r2, [r1, #0]    (ack IRQ 12)
    (lle-write32 1 #x00000110 #xE590300C) ; ldr r3, [r0, #0x0C] (PXI_RECV9)
    (lle-write32 1 #x00000114 #xE59F406C) ; ldr r4, [pc, #0x6C] -> #x08004100 (log)
    (lle-write32 1 #x00000118 #xE5843000) ; str r3, [r4, #0]    (#x5000C0DE)
    (lle-write32 1 #x0000011C #xE5D03000) ; ldrb r3, [r0, #0]   (PXI_SYNC9 byte 0)
    (lle-write32 1 #x00000120 #xE5843004) ; str r3, [r4, #4]    (#x50)
    (lle-write32 1 #x00000124 #xE59F5060) ; ldr r5, [pc, #0x60] -> #x1000A040 (SHA1 H0)
    (lle-write32 1 #x00000128 #xE5956000) ; ldr r6, [r5, #0]
    (lle-write32 1 #x0000012C #xE5806008) ; str r6, [r0, #8]    (PXI_SEND9 word 0)
    (lle-write32 1 #x00000130 #xE59F5058) ; ldr r5, [pc, #0x58] -> #x1000900C (AES_RDFIFO)
    (lle-write32 1 #x00000134 #xE5956000) ; ldr r6, [r5, #0]
    (lle-write32 1 #x00000138 #xE5806008) ; str r6, [r0, #8]    (PXI_SEND9 word 1)
    (lle-write32 1 #x0000013C #xE59F7050) ; ldr r7, [pc, #0x50] -> #xA000A500
    (lle-write32 1 #x00000140 #xE5807000) ; str r7, [r0, #0]    (PXI_SYNC9 -> wake ARM11)
    (lle-write32 1 #x00000144 #xEAFFFFFE) ; b .
    ;; ARM9 literal pool at #x00000180
    (lle-write32 1 #x00000180 #x10008000)
    (lle-write32 1 #x00000184 #x10001004)
    (lle-write32 1 #x00000188 #x08004100)
    (lle-write32 1 #x0000018C #x1000A040)
    (lle-write32 1 #x00000190 #x1000900C)
    (lle-write32 1 #x00000194 #xA000A500)

    (setf (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x00000100
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 1)

    ;; Step coupled ARM11 + ARM9 loop (80 steps completes full roundtrip)
    (dotimes (i 80) (lle-step))

    ;; Verify ARM9 received ARM11 command & sync byte, cleared IRQ 12, and parked
    (check-eq 7  (lle-read32 1 #x08004100) #x5000C0DE)
    (check-eq 8  (lle-read32 1 #x08004104) #x00000050)
    (check-eq 9  (arm-pc *arm9*) #x00000144)
    (check-eq 10 (arm-irq-line *arm9*) 0)
    ;; Verify ARM11 Core 0 woke from WFI on SPI #x50 and captured live SHA-256 + AES + sync byte
    (check-eq 11 (lle-read32 0 #x1FF80400) #x00000050)
    (check-eq 12 (lle-read32 0 #x1FF80404) #xBA7816BF)
    (check-eq 13 (lle-read32 0 #x1FF80408) #x66E94BD4)
    (check-eq 14 (lle-read32 0 #x1FF8040C) #x000000A5)
    (check-eq 15 (arm-pc *arm11-0*) #x1FF8014C)
    (check-eq 16 (arm-irq-line *arm11-0*) 0)
    ;; Verify Batch 42/46 FIFO slot-zeroing on popped PXI & AES RDFIFO slots
    (check-eq 17 (aref *pxi-f11to9* 0) 0)
    (check-eq 18 (aref *pxi-f9to11* 0) 0)
    (check-eq 19 (aref *pxi-f9to11* 1) 0)
    (check-eq 20 (aref *aes-rout* 0) 0)
    (check-eq 21 *lle-fault* 0)
    (check-eq 22 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(declaim (type (simple-array u8 (46)) *dsp-m50-prog*))
(defparameter *dsp-m50-prog*
  (make-array 46 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_5 #xF010 a0)     ; read mirrored DSP_CMD0 (#x5050)
                          (mov_2 a0l #x0030)    ; store to DMEM #x0030 (Shared WRAM #x1FF40060)
                          (mov_2 a0l #xF001)    ; echo into DSP_REP0 slot
                          (mov_5 #xF013 a0)     ; read mirrored DSP_PSEM
                          (mov_2 a0l #xF006)    ; ack observed PSEM bits
                          (mov_10 #x0009 a0l)   ; ctl: post REP0 (bit 0) | consume CMD0 (bit 3)
                          (mov_2 a0l #xF004)
                          (mov_10 #x0004 a0l)   ; raise DSP_SEM bit 2
                          (mov_2 a0l #xF005)
                          (mov_10 #x5A5B a0l)   ; ring selective APBP doorbell #x5A5B
                          (mov_2 a0l #xF000)
                          (trap))
                        0)))

(defun test-coupled-smp-dsp-pl330-pdn ()
  (lle-reset)
  (let ((u0 *lle-unmapped*))
    (declare (type u64 u0))
    ;; 1) New3DS PDN_LGR_SOCMODE (#x10141300) mask & SPI #x59 non-spurious check (Batch 49)
    (gic-enable-core-id #x59 0)
    (lle-write32 0 #x10141300 #xFFFF0005)
    (check-eq 30 (lle-read32 0 #x10141300) #x00000005)
    (let ((iar (lle-read32 0 #x17E0010C)))
      (declare (type u32 iar))
      (check-eq 31 (logand iar #x3FF) #x59)
      (lle-write32 0 #x17E00110 iar))
    (lle-write32 0 #x10141300 #x0000FF05) ; reserved-only change -> no spurious SPI #x59
    (check-eq 32 (lle-read32 0 #x17E0010C) 1023)

    ;; 2) PL330 CDMA0 (#x10200000) 16-byte FCRAM copy (#x20008000 -> #x20009000) + DMASEV 0 -> SPI #x40
    (gic-enable-core-id #x40 0)
    (dotimes (i 4)
      (lle-write32 0 (+ #x20008000 (* i 4)) (+ #xC0005000 i))
      (lle-write32 0 (+ #x20009000 (* i 4)) 0))
    (let ((p #x20007000))
      (declare (type u32 p))
      (setq p (pl330-emit-mov 0 p 0 #x20008000)) ; SAR
      (setq p (pl330-emit-mov 0 p 2 #x20009000)) ; DAR
      (setq p (pl330-emit-mov 0 p 1 #x000D4035)) ; CCR: 4x4B inc->inc
      (setq p (pl330-emit 0 p #x04))             ; DMALD
      (setq p (pl330-emit 0 p #x08))             ; DMAST
      (setq p (pl330-emit 0 p #x34))             ; DMASEV 0
      (setq p (pl330-emit 0 p #x00))
      (setq p (pl330-emit 0 p #x00)))            ; DMAEND
    (lle-write32 0 #x10200020 #x00000001) ; CDMA0 INTEN bit 0
    (lle-write32 0 #x10200D08 #x00A00000) ; DMAGO ch0
    (lle-write32 0 #x10200D0C #x20007000)
    (lle-write32 0 #x10200D04 0)
    (check-eq 33 (lle-read32 0 #x20009000) #xC0005000)
    (check-eq 34 (lle-read32 0 #x2000900C) #xC0005003)
    (let ((iar (lle-read32 0 #x17E0010C)))
      (declare (type u32 iar))
      (check-eq 35 (logand iar #x3FF) #x40)
      (lle-write32 0 #x1020002C #x00000001) ; INTCLR bit 0
      (lle-write32 0 #x17E00110 iar))

    ;; 3) ARM9 XDMA (#x1000C000) 8-event mask & IRQ #28 (Batch 49)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x1000C020 #xFFFFFFFF)
    (check-eq 36 (lle-read32 1 #x1000C020) #x000000FF)
    (lle-write32 1 #x1000CD08 #x18340000) ; manager DMASEV ev=3
    (lle-write32 1 #x1000CD04 0)
    (check-eq 37 (lle-read32 1 #x1000C024) #x00000008)
    (check-eq 38 (logand (lle-read32 1 #x10001004) (ash 1 28)) (ash 1 28))
    (lle-write32 1 #x1000C02C #x00000008)
    (lle-write32 1 #x10001004 (ash 1 28))

    ;; 4) Coupled ARM11 Core 0 + ARM11 Core 1 + CEVA XpertTeak DSP live execution in lle-step
    (gic-enable-core-id 74 0) ; DSP SPI 74 on Core 0
    (gic-enable-core-id 3 1)  ; SGI #3 on Core 1
    ;; Map Shared WRAM Data slot 0 (bank 0) to ARM11 at #x1FF40000
    (lle-write8 0 #x10140008 #x81)
    ;; Load CEVA XpertTeak program into IMEM word 0
    (lle-write16 0 #x10103008 #x4003) ; code bank 0 + auto-inc + reset
    (lle-write16 0 #x10103004 0)
    (dotimes (i 23)
      (let ((w (logior (aref *dsp-m50-prog* (* i 2))
                       (ash (aref *dsp-m50-prog* (+ (* i 2) 1)) 8))))
        (declare (type u16 w))
        (lle-write16 0 #x10103000 w)))

    ;; Park ARM9 in B . at #x08000000
    (lle-write32 1 #x08000000 #xEAFFFFFE)
    (setf (arm-pc *arm9*) #x08000000 (arm-cpsr *arm9*) #xD3 (arm-halted *arm9*) 0)

    ;; Clear results
    (lle-write32 0 #x1FF80420 0)
    (lle-write32 0 #x1FF80424 0)
    (lle-write32 0 #x1FF80430 0)
    (lle-write32 0 #x1FF80434 0)

    ;; ARM11 Core 0 program at #x1FF80200:
    ;;   Start Teak DSP with CMD0=#x5050, send SGI #3 to wake halted Core 1, WFI for DSP SPI 74,
    ;;   ack IAR/EOIR and capture DSP_REP0.
    (lle-write32 0 #x1FF80200 #xE59F0078) ; ldr r0, [pc, #0x78] -> #x10103000 (DSP)
    (lle-write32 0 #x1FF80204 #xE59F1078) ; ldr r1, [pc, #0x78] -> #x00005050
    (lle-write32 0 #x1FF80208 #xE5801020) ; str r1, [r0, #0x20] (DSP_CMD0)
    (lle-write32 0 #x1FF8020C #xE3A01001) ; mov r1, #1
    (lle-write32 0 #x1FF80210 #xE5801010) ; str r1, [r0, #0x10] (DSP_PSEM)
    (lle-write32 0 #x1FF80214 #xE59F106C) ; ldr r1, [pc, #0x6C] -> #x0000FFFB
    (lle-write32 0 #x1FF80218 #xE5801014) ; str r1, [r0, #0x14] (DSP_PMASK)
    (lle-write32 0 #x1FF8021C #xE59F1068) ; ldr r1, [pc, #0x68] -> #x00000202
    (lle-write32 0 #x1FF80220 #xE5801008) ; str r1, [r0, #0x08] (DSP_PCFG: release reset)
    (lle-write32 0 #x1FF80224 #xE59F2064) ; ldr r2, [pc, #0x64] -> #x17E01F00 (GICD_SGIR)
    (lle-write32 0 #x1FF80228 #xE59F1064) ; ldr r1, [pc, #0x64] -> #x00020003 (Core 1, SGI #3)
    (lle-write32 0 #x1FF8022C #xE5821000) ; str r1, [r2, #0]    (wake Core 1)
    (lle-write32 0 #x1FF80230 #xEE070F90) ; mcr p15, 0, r0, c7, c0, 4 (WFI)
    (lle-write32 0 #x1FF80234 #xE59F205C) ; ldr r2, [pc, #0x5C] -> #x17E00100 (GICC)
    (lle-write32 0 #x1FF80238 #xE592300C) ; ldr r3, [r2, #0x0C] (GICC_IAR)
    (lle-write32 0 #x1FF8023C #xE5823010) ; str r3, [r2, #0x10] (GICC_EOIR)
    (lle-write32 0 #x1FF80240 #xE59F4054) ; ldr r4, [pc, #0x54] -> #x1FF80430 (results)
    (lle-write32 0 #x1FF80244 #xE5843000) ; str r3, [r4, #0]    (IAR = 74)
    (lle-write32 0 #x1FF80248 #xE5905024) ; ldr r5, [r0, #0x24] (DSP_REP0)
    (lle-write32 0 #x1FF8024C #xE5845004) ; str r5, [r4, #4]    (#x5050)
    (lle-write32 0 #x1FF80250 #xEAFFFFFE) ; b .
    ;; Core 0 literal pool at #x1FF80280
    (lle-write32 0 #x1FF80280 #x10103000)
    (lle-write32 0 #x1FF80284 #x00005050)
    (lle-write32 0 #x1FF80288 #x0000FFFB)
    (lle-write32 0 #x1FF8028C #x00000202)
    (lle-write32 0 #x1FF80290 #x17E01F00)
    (lle-write32 0 #x1FF80294 #x00020003)
    (lle-write32 0 #x1FF80298 #x17E00100)
    (lle-write32 0 #x1FF8029C #x1FF80430)

    ;; ARM11 Core 1 program at #x1FF80300:
    ;;   Record MPIDR (1), halt on WFI, wake on Core 0 SGI #3, store #x50, park.
    (lle-write32 0 #x1FF80300 #xEE101FB0) ; mrc p15, 0, r1, c0, c0, 5
    (lle-write32 0 #x1FF80304 #xE59F2010) ; ldr r2, [pc, #0x10] -> #x1FF80420
    (lle-write32 0 #x1FF80308 #xE5821000) ; str r1, [r2, #0]
    (lle-write32 0 #x1FF8030C #xEE070F90) ; mcr p15, 0, r0, c7, c0, 4 (WFI)
    (lle-write32 0 #x1FF80310 #xE3A03050) ; mov r3, #0x50
    (lle-write32 0 #x1FF80314 #xE5823004) ; str r3, [r2, #4]
    (lle-write32 0 #x1FF80318 #xEAFFFFFE) ; b .
    (lle-write32 0 #x1FF8031C #x1FF80420)

    (setf (arm-pc *arm11-0*) #x1FF80200
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0)
    (lle-wake-arm11-core 1 #x1FF80300)

    ;; Step coupled ARM11 Core 0 + Core 1 + ARM9 + Teak DSP (40 steps)
    (dotimes (i 40) (lle-step))

    ;; Verify Core 1 MPIDR & SGI #3 WFI wake
    (check-eq 39 (lle-read32 0 #x1FF80420) 1)
    (check-eq 40 (lle-read32 0 #x1FF80424) #x50)
    (check-eq 41 (arm-pc *arm11-1*) #x1FF80318)
    ;; Verify Teak DSP executed, mirrored #x5050 to Shared WRAM, and halted on TRAP
    (check-eq 42 (if (>= *lle-dsp-insns* 12) 1 0) 1)
    (check-eq 43 (if (/= (ceva-stop *dsp*) 0) 1 0) 1)
    (check-eq 44 (lle-read16 0 #x1FF40060) #x5050)
    ;; Verify Core 0 woke from WFI on DSP SPI 74 and captured DSP_REP0 = #x5050
    (check-eq 45 (logand (lle-read32 0 #x1FF80430) #x3FF) 74)
    (check-eq 46 (lle-read32 0 #x1FF80434) #x5050)
    (check-eq 47 (arm-pc *arm11-0*) #x1FF80250)
    (check-eq 48 *lle-fault* 0)
    (check-eq 49 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(test-coupled-arm9-arm11-tmio-ndma-crypto-pxi)
(test-coupled-smp-dsp-pl330-pdn)

(if (= *fail* 0)
    (say 0 "ctr_lle_coupled_arm9_arm11_milestone50: PASS")
    (progn
      (say 0 "ctr_lle_coupled_arm9_arm11_milestone50: FAIL count=" (udec *fail*))
      (host-exit 1)))
