;;;; coupled_n3ds_6proc_grand_milestone.lisp - Grand Milestone Batch 60 live coupled 6-processor
;;;;   New3DS LLE cold-boot integration test (ARM946E-S + ARM11 Cores 0..3 SMP + CEVA XpertTeak DSP):
;;;;   - ARM946E-S (running live from Boot9 #xFFFF0000 with HIVECS):
;;;;       * Configures CP15 ITCM (#x00000000, 128 MiB), DTCM (#xFFF00000, 16 KiB), and MPU Regions 0..5
;;;;         (background deny, Boot9 RO/Exec, 256 KiB ARM9 IO RW/NX, DTCM RW/NX, 128 MiB New3DS Extended
;;;;         FCRAM #x28000000 RW/NX, 64 KiB ITCM RW/Exec), enables ITCM+DTCM+HIVECS+MPU (#x00052079).
;;;;       * Loads 128-bit NIST SP 800-38A F.2.1 key from OTP (#x10012000), runs AES-128-CBC (2 blocks,
;;;;         IRQ9 #15) -> SHA-256 (#x1000A000, IRQ9 #21) -> TMIO0 SD CMD17 read via NDMA ch0 (mode 6,
;;;;         IRQ9 #16|#0) directly into New3DS extended FCRAM (#x28001000).
;;;;       * Verifies the NDMA payload through live MPU r4, writes summary header at #x28001200, hands
;;;;         off SHA-256 H0 + payload base to ARM11 Core 0 via PXI9->11 + PXI_SYNC9 (GIC SPI #x50),
;;;;         waits in WFI for Core 0's ACK (IRQ9 #12), logs ACK to DTCM, stamps #xA9600006, and parks.
;;;;   - Quad-Core ARM11 MPCore (Cores 0..3 SMP):
;;;;       * Core 0 (#x1FF80000) starts in WFI awaiting ARM9's PXI_SYNC9 (GIC SPI #x50), verifies
;;;;         ARM9's PXI digest and New3DS extended FCRAM payload (#x28001000).
;;;;       * Switches PDN_LGR_SOCMODE (#x10141300) 0 -> 5 (804 MHz + L2C, GIC SPI #x59), enables
;;;;         L2C-310 (#x17E10000), enables VFPv2 (CPACR + FPEXC) and executes VMUL.F32 + VADD.F32
;;;;         (3.5f * 2.0f + 1.25f = 8.25f = #x41040000).
;;;;       * Powers on Cores 2 & 3 (PDN_LGR_CPU_CNT2/3 -> #x31), broadcasts GIC SGI #3 (filter=1)
;;;;         waking Cores 1..3 simultaneously for a 4-core LDREX/STREX atomic barrier + bitmask in
;;;;         #x28000000, and collects completion SGIs #4/#5/#6.
;;;;       * Configures PDC0/PDC1 framebuffers, submits a live PICA200 GPU command list (P3D SPI #x2F),
;;;;         runs a PL330 CDMA0 transfer (#x28001000 -> #x28002000, SPI #x40), drives a live CEVA
;;;;         XpertTeak DSP mailbox/reply command (DSP_PDATA/DSP_PSTS/DSP_REP0, GIC SPI #x4A + Shared
;;;;         WRAM #x1FF40060), cleans L2C-310, ACKs ARM9 over PXI11->9 + PXI_SYNC11, and parks.
;;;;   - CEVA XpertTeak DSP (6th processor):
;;;;       * Program loaded into IMEM via DSP_PDATA; released from reset by Core 0, executes live in
;;;;         lle-step, echoes DSP_CMD0 (#x60D5) to Shared WRAM (#x1FF40060) & DSP_REP0, acks PSEM,
;;;;         raises SEM bit 2, rings selective APBP doorbell #x5A5B (GIC SPI #x4A), and halts on TRAP.
;;;;   - Clean final state: all 5 ARM CPUs parked & unhalted, DSP reply verified, *lle-fault* == 0,
;;;;     arm-irq-line == 0 on all 5 ARM CPUs, GICC_IAR == 1023 on all 4 ARM11 cores, *lle-unmapped* == u0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit*)
         (type u8 *emit-mode*))
(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)
;; *emit-mode*: 0 = ARM11 phys, 1 = ARM9 phys, 2 = Boot9 ROM backing (+boot9+)
(defparameter *emit-mode* 0)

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

(defun tmio0-cmd (cmd arg)
  (declare (type u16 cmd) (type u32 arg))
  (lle-write32 1 #x10006004 arg)
  (lle-write16 1 #x10006000 cmd)
  nil)

(defun init-sd-port0-seeded ()
  "Seed 1 SD sector (512B) with #x605D0000+i and initialize TMIO0 SD Port 0."
  (let ((img #x20004000))
    (declare (type u32 img))
    (dotimes (i 128)
      (mem-write 32 (+ img (* i 4)) (+ #x605D0000 i) :le))
    (tmio-load-sd img 512))
  (lle-write16 1 #x10006002 0) ; SDPORTSEL = 0 (SD card)
  (lle-write16 1 #x10006020 0) ; SDIR_MASK0 = unmask all
  (lle-write16 1 #x10006022 0) ; SDIR_MASK1 = unmask all
  (tmio0-cmd 0 0)
  (tmio0-cmd 8 #x000001AA)
  (tmio0-cmd #x0069 #x40FF8000) ; ACMD41 (HCS=1)
  (tmio0-cmd 2 0)
  (tmio0-cmd 3 0)
  (tmio0-cmd 7 #x12340000)
  (tmio0-cmd 16 512)
  (lle-write16 1 #x1000601C #xFFFA)
  (lle-write16 1 #x1000601E #x0000)
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  nil)

(defun pica-hdr (id mask extra group)
  (declare (type u32 id mask extra group))
  (logior (logand id #xFFFF)
          (ash (logand mask #xF) 16)
          (ash (logand extra #xFF) 20)
          (ash (logand group 1) 31)))

(defun pica-emit (base idx val hdr)
  (declare (type u32 base idx val hdr))
  (lle-write32 0 (+ base (* idx 8)) val)
  (lle-write32 0 (+ base (* idx 8) 4) hdr)
  (+ idx 1))

(defun pl330-emit (arm9-p addr val)
  (declare (type u8 arm9-p val) (type u32 addr))
  (lle-write8 arm9-p addr val)
  (+ addr 1))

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

(declaim (type (simple-array u8 (46)) *dsp-m60-prog*))
(defparameter *dsp-m60-prog*
  (make-array 46 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_5 #xF010 a0)     ; read mirrored DSP_CMD0 (#x60D5)
                          (mov_2 a0l #x0030)    ; store to DMEM #x0030 (Shared WRAM #x1FF40060)
                          (mov_2 a0l #xF001)    ; echo into DSP_REP0 slot
                          (mov_5 #xF013 a0)     ; read mirrored DSP_PSEM
                          (mov_2 a0l #xF006)    ; ack all observed PSEM bits
                          (mov_10 #x0009 a0l)   ; ctl: bit 0 (post REP0) | bit 3 (consume CMD0)
                          (mov_2 a0l #xF004)
                          (mov_10 #x0004 a0l)   ; raise DSP_SEM bit 2
                          (mov_2 a0l #xF005)
                          (mov_10 #x5A5B a0l)   ; ring selective APBP doorbell #x5A5B -> GIC SPI #x4A
                          (mov_2 a0l #xF000)
                          (trap))
                        0)))

(defun emit-put32 (addr word)
  (declare (type u32 addr word))
  (if (= *emit-mode* 2)
      (mem-write 32 (+ +boot9+ (logand addr #xFFFF)) word :le)
      (lle-phys-write32 *emit-mode* addr word))
  nil)

(defun emit-w (word)
  (declare (type u32 word))
  (emit-put32 *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (emit-put32 *emit-lit* val)
    (setq *emit-lit* (+ *emit-lit* 4))
    (emit-w (logior #xE59F0000 (ash (logand rd #xF) 12) (logand off #xFFF))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-mov-lsl-reg (rd rm rs)
  (declare (type u32 rd rm rs))
  (emit-w (logior #xE1A00010 (ash (logand rd #xF) 12) (ash (logand rs #xF) 8) (logand rm #xF)))
  nil)

(defun emit-mov-lsl-imm (rd rm imm5)
  (declare (type u32 rd rm imm5))
  (emit-w (logior #xE1A00000 (ash (logand rd #xF) 12) (ash (logand imm5 #x1F) 7) (logand rm #xF)))
  nil)

(defun emit-mov-lsr-imm (rd rm imm5)
  (declare (type u32 rd rm imm5))
  (emit-w (logior #xE1A00020 (ash (logand rd #xF) 12) (ash (logand imm5 #x1F) 7) (logand rm #xF)))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-orr-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (emit-w (logior #xE1500000 (ash (logand rn #xF) 16) (logand rm #xF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1C000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-str-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7800100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1D000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-ldrex (rt rn)
  (declare (type u32 rt rn))
  (emit-w (logior #xE1900F9F (ash (logand rn #xF) 16) (ash (logand rt #xF) 12)))
  nil)

(defun emit-strex (rd rt rn)
  (declare (type u32 rd rt rn))
  (emit-w (logior #xE1800F90 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rt #xF)))
  nil)

(defun emit-b-cond (cond-bits target)
  (declare (type u32 cond-bits target))
  (let* ((t64 target)
         (p64 (+ *emit-pc* 8))
         (delta (- t64 p64))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s64 t64 p64 delta) (type u32 imm24))
    (emit-w (logior cond-bits imm24)))
  nil)

(defun emit-beq (target)
  (declare (type u32 target))
  (emit-b-cond #x0A000000 target)
  nil)

(defun emit-bne (target)
  (declare (type u32 target))
  (emit-b-cond #x1A000000 target)
  nil)

(defun emit-mcr-p15 (rd crn crm opc2)
  (declare (type u32 rd crn crm opc2))
  (emit-w (logior #xEE000F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand opc2 7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-mrc-p15 (rd crn crm opc2)
  (declare (type u32 rd crn crm opc2))
  (emit-w (logior #xEE100F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand opc2 7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-vmsr-fpexc (rt)
  (declare (type u32 rt))
  (emit-w (logior #xEEE80A10 (ash (logand rt #xF) 12)))
  nil)

(defun emit-vmov-s-from-r (sn rt)
  (declare (type u32 sn rt))
  (emit-w (logior #xEE000A10
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand sn 1) 7)))
  nil)

(defun emit-vmov-r-from-s (rt sn)
  (declare (type u32 rt sn))
  (emit-w (logior #xEE100A10
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand sn 1) 7)))
  nil)

(defun emit-vfp-f32 (base sd sn sm)
  (declare (type u32 base sd sn sm))
  (emit-w (logior base
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vmul-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-vfp-f32 #xEE200A00 sd sn sm)
  nil)

(defun emit-vadd-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-vfp-f32 #xEE300A00 sd sn sm)
  nil)

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun emit-4core-barrier ()
  "Emit live 4-core LDREX/STREX barrier + bitmask in New3DS extended FCRAM (r8=#x28000000, r1=mpidr, r3=iar)."
  ;; 1) Atomic increment [r8 + 0] (barrier_count)
  (let ((inc-pc *emit-pc*))
    (declare (type u32 inc-pc))
    (emit-ldrex 0 8)
    (emit-add-imm 0 0 1)
    (emit-strex 2 0 8)
    (emit-cmp-imm 2 0)
    (emit-bne inc-pc))
  ;; 2) Atomic bitmask OR [r8 + 4] (core_mask |= 1 << mpidr)
  (emit-add-imm 9 8 4)
  (emit-mov 5 1)
  (emit-mov-lsl-reg 5 5 1)
  (let ((mask-pc *emit-pc*))
    (declare (type u32 mask-pc))
    (emit-ldrex 0 9)
    (emit-orr-reg 0 0 5)
    (emit-strex 2 0 9)
    (emit-cmp-imm 2 0)
    (emit-bne mask-pc))
  ;; 3) Store per-core signature (#x60C00000 | (mpidr << 16) | iar) at [r8 + 0x10 + mpidr*4]
  (emit-lit 0 #x60C00000)
  (emit-mov-lsl-imm 2 1 16)
  (emit-orr-reg 0 0 2)
  (emit-orr-reg 0 0 3)
  (emit-add-imm 9 8 #x10)
  (emit-str-idx4 0 9 1)
  ;; 4) Spin until all 4 cores arrive ([r8 + 0] == 4)
  (let ((wait-pc *emit-pc*))
    (declare (type u32 wait-pc))
    (emit-ldr 0 8 0)
    (emit-cmp-imm 0 4)
    (emit-bne wait-pc))
  nil)

(defun emit-secondary-core (code-pc lit-pc sgi-reply-id)
  "Assemble secondary ARM11 core (1..3): ack broadcast SGI #3, join 4-core barrier, send completion SGI to Core 0, park."
  (declare (type u32 code-pc lit-pc sgi-reply-id))
  (setq *emit-mode* 0 *emit-pc* code-pc *emit-lit* lit-pc)
  (emit-lit 8  #x28000000)          ; New3DS extended FCRAM shared block
  (emit-lit 10 #x17E00100)          ; GICC base
  (emit-lit 11 #x17E01F00)          ; GICD_SGIR
  ;; Acknowledge broadcast SGI #3 from Core 0
  (emit-ldr 3 10 #x0C)              ; r3 = GICC_IAR (#x00000003)
  (emit-str 3 10 #x10)              ; GICC_EOIR
  ;; Read MPIDR (c0,c0,5 -> 1, 2, or 3)
  (emit-mrc-p15 1 0 0 5)
  ;; Join 4-core LDREX/STREX barrier in New3DS extended FCRAM
  (emit-4core-barrier)
  ;; Send per-core completion SGI (filter=0, target=bit 0 [Core 0])
  (emit-lit 0 (logior #x00010000 (logand sgi-reply-id #xF)))
  (emit-str 0 11 0)                 ; GICD_SGIR
  (let ((park-pc *emit-pc*))
    (declare (type u32 park-pc))
    (emit-park)
    park-pc))

(defun test-coupled-n3ds-6proc-grand-milestone ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (ext-fcram   #x28000000)
        (sd-payload  #x28001000)
        (cdma-dst    #x28002000)
        (cmdlist     #x20005000)
        (cdma-prog   #x20006000)
        (dtcm-log    #xFFF00000)
        (itcm-mark   #x00000100)
        (c0-park 0)
        (c1-park 0)
        (c2-park 0)
        (c3-park 0)
        (a9-park 0))
    (declare (type u64 u0)
             (type u32 ext-fcram sd-payload cdma-dst cmdlist cdma-prog
                   dtcm-log itcm-mark c0-park c1-park c2-park c3-park a9-park))

    ;; Zero New3DS extended FCRAM regions
    (lle-zero-range ext-fcram  #x100)
    (lle-zero-range sd-payload #x300)
    (lle-zero-range cdma-dst   #x100)

    ;; Seed OTP (#x10012000..#x1001200F) with NIST SP 800-38A F.2.1 128-bit AES key
    (mem-write 32 (+ +otp+ #x00) #x2B7E1516 :le)
    (mem-write 32 (+ +otp+ #x04) #x28AED2A6 :le)
    (mem-write 32 (+ +otp+ #x08) #xABF71588 :le)
    (mem-write 32 (+ +otp+ #x0C) #x09CF4F3C :le)

    ;; Seed & initialize TMIO0 SD Port 0 (1 sector = 512 bytes: #x605D0000..#x605D007F)
    (init-sd-port0-seeded)

    ;; Stage PICA200 GPU command list (4 commands = 32 bytes) at #x20005000
    (let ((n 0))
      (declare (type u32 n))
      (setq n (pica-emit cmdlist n #x0032F000 (pica-hdr #x041 #xF 0 0)))
      (setq n (pica-emit cmdlist n #x00000003 (pica-hdr #x065 #xF 0 0)))
      (setq n (pica-emit cmdlist n #x00000060 (pica-hdr #x020 #xF 0 0)))
      (setq n (pica-emit cmdlist n #x00000060 (pica-hdr #x010 #xF 0 0)))
      (check-eq 1 n 4))

    ;; Stage PL330 CDMA0 microcode at #x20006000: copy 16 bytes #x28001000 -> #x28002000 + DMASEV 0
    (let ((p cdma-prog))
      (declare (type u32 p))
      (setq p (pl330-emit-mov 0 p 0 sd-payload)) ; SAR = ARM9 verified SD payload in N3DS ext FCRAM
      (setq p (pl330-emit-mov 0 p 2 cdma-dst))   ; DAR = #x28002000
      (setq p (pl330-emit-mov 0 p 1 #x000D4035)) ; CCR: 4x4B inc->inc
      (setq p (pl330-emit 0 p #x04))             ; DMALD
      (setq p (pl330-emit 0 p #x08))             ; DMAST
      (setq p (pl330-emit 0 p #x34))             ; DMASEV 0 -> GIC SPI #x40
      (setq p (pl330-emit 0 p #x00))
      (setq p (pl330-emit 0 p #x00)))            ; DMAEND

    ;; Map Shared WRAM Data slot 0 (bank 0) to ARM11 at #x1FF40000 & load CEVA XpertTeak DSP program via DSP_PDATA
    (lle-write8  0 #x10140008 #x81)
    (lle-write16 0 #x10103008 #x4003) ; DSP_PCFG: code bank 0 + auto-inc + hold reset
    (lle-write16 0 #x10103004 0)      ; DSP_PADR = 0
    (dotimes (i 23)
      (let ((w (logior (aref *dsp-m60-prog* (* i 2))
                       (ash (aref *dsp-m60-prog* (+ (* i 2) 1)) 8))))
        (declare (type u16 w))
        (lle-write16 0 #x10103000 w))) ; DSP_PDATA

    ;; Enable GIC interrupts:
    ;;   Core 0: SPI #x50 (PXI_SYNC9), SPI #x59 (PDN_LGR_SOCMODE), SGIs 4/5/6 (Cores 1..3),
    ;;           SPI #x2F (PICA200 P3D), SPI #x40 (PL330 CDMA0), SPI #x4A (74: CEVA DSP APBP)
    ;;   Cores 1, 2, 3: SGI #3 (Core 0 broadcast wake)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x59 0)
    (gic-enable-core-id 4 0)
    (gic-enable-core-id 5 0)
    (gic-enable-core-id 6 0)
    (gic-enable-core-id #x2F 0)
    (gic-enable-core-id #x40 0)
    (gic-enable-core-id #x4A 0)
    (gic-enable-core-id 3 1)
    (gic-enable-core-id 3 2)
    (gic-enable-core-id 3 3)

    ;; ---- Assemble ARM11 Cores 1, 2, 3 in AXI WRAM ----
    (setq c1-park (emit-secondary-core #x1FF80800 #x1FF80900 4))
    (setq c2-park (emit-secondary-core #x1FF80A00 #x1FF80B00 5))
    (setq c3-park (emit-secondary-core #x1FF80C00 #x1FF80D00 6))

    ;; ---- Assemble ARM11 Core 0 at #x1FF80000 (literal pool #x1FF80500) ----
    (setq *emit-mode* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80500)
    (emit-lit 8  ext-fcram)         ; r8  = #x28000000 (New3DS extended FCRAM)
    (emit-lit 10 #x17E00100)        ; r10 = GICC base
    (emit-lit 11 #x17E10000)        ; r11 = New3DS L2C-310 base
    ;; 1) Arm PXI11 FIFO + IRQ_EN and halt in WFI until ARM9 Boot9/crypto/SD/NDMA hands off (SPI #x50)
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)             ; PXI_CNT11 FIFO enable
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)             ; PXI_SYNC11 IRQ_EN
    (emit-wfi)
    ;; 2) Woke on ARM9 PXI_SYNC9 (GIC SPI #x50): ack IAR/EOIR & verify ARM9 digest + N3DS ext FCRAM payload
    (emit-ldr 3 10 #x0C)            ; GICC_IAR -> #x50
    (emit-str 3 10 #x10)            ; GICC_EOIR
    (emit-str 3 8 #x40)             ; [ext+0x40] = #x50
    (emit-ldrb 0 4 #x00)            ; PXI_SYNC11 byte 0 -> #xA9
    (emit-str 0 8 #x44)             ; [ext+0x44] = #xA9
    (emit-ldr 0 4 #x0C)             ; PXI_RECV11 word 0 = SHA-256 H0 (#x0C9230B2)
    (emit-str 0 8 #x48)             ; [ext+0x48] = #x0C9230B2
    (emit-ldr 5 4 #x0C)             ; PXI_RECV11 word 1 = payload base (#x28001000)
    (emit-str 5 8 #x4C)             ; [ext+0x4C] = #x28001000
    (emit-ldr 0 5 #x00)             ; verify ARM9 NDMA SD word 0 (#x605D0000)
    (emit-str 0 8 #x50)             ; [ext+0x50] = #x605D0000
    ;; 3) Switch PDN_LGR_SOCMODE (#x10141300) 0 -> 5 (804 MHz + L2C) & ack GIC SPI #x59
    (emit-lit 4 #x10141300)
    (emit-mov 0 5)
    (emit-str 0 4 0)
    (emit-ldr 3 10 #x0C)            ; r3 = GICC_IAR (#x59) — preserved for 4-core barrier sig
    (emit-str 3 10 #x10)            ; GICC_EOIR
    (emit-str 3 8 #x54)             ; [ext+0x54] = #x59
    ;; 4) Enable New3DS L2C-310 (#x17E10000): read ID, set AUX_CTRL=#x02060000, CTRL=1, INV_WAY + SYNC
    (emit-ldr 0 11 #x000)           ; L2C_CACHE_ID (#x410000C8)
    (emit-str 0 8 #x58)             ; [ext+0x58] = #x410000C8
    (emit-lit 0 #x02060000)
    (emit-str 0 11 #x104)           ; L2C_AUX_CTRL
    (emit-mov 0 1)
    (emit-str 0 11 #x100)           ; L2C_CTRL = 1
    (emit-mov 0 #xFF)
    (emit-str 0 11 #x77C)           ; L2C_INV_WAY = #xFF
    (emit-mov 0 0)
    (emit-str 0 11 #x730)           ; L2C_CACHE_SYNC = 0
    ;; 5) Enable VFPv2 (CPACR + FPEXC) and run VMUL.F32 + VADD.F32: 3.5f * 2.0f + 1.25f = 8.25f (#x41040000)
    (emit-lit 0 #x00F00000)
    (emit-mcr-p15 0 1 0 2)          ; CPACR: CP10+CP11 full access
    (emit-lit 0 #x40000000)
    (emit-vmsr-fpexc 0)             ; FPEXC.EN = 1
    (emit-lit 0 #x40600000)         ; 3.5f
    (emit-lit 1 #x40000000)         ; 2.0f
    (emit-lit 2 #x3FA00000)         ; 1.25f
    (emit-vmov-s-from-r 0 0)        ; s0 = 3.5f
    (emit-vmov-s-from-r 1 1)        ; s1 = 2.0f
    (emit-vmov-s-from-r 2 2)        ; s2 = 1.25f
    (emit-vmul-f32 4 0 1)           ; s4 = 7.0f
    (emit-vadd-f32 4 4 2)           ; s4 = 8.25f (#x41040000)
    (emit-vmov-r-from-s 0 4)
    (emit-str 0 8 #x5C)             ; [ext+0x5C] = #x41040000
    ;; 6) Power on Cores 2 & 3 + Broadcast GIC SGI #3 (filter=1) + 4-core LDREX/STREX barrier
    (emit-mov 0 1)
    (emit-strb 0 4 #x12)            ; PDN_LGR_CPU_CNT2 = 1 -> #x31
    (emit-strb 0 4 #x13)            ; PDN_LGR_CPU_CNT3 = 1 -> #x31
    (emit-lit 4 #x17E01F00)
    (emit-lit 0 #x01000003)         ; filter=1 (all other CPUs), SGI #3
    (emit-str 0 4 0)
    (emit-mrc-p15 1 0 0 5)          ; r1 = MPIDR (0), r3 = #x59
    (emit-4core-barrier)
    ;; Collect 3 completion SGIs from Cores 1..3 (#x0404, #x0805, #x0C06)
    (emit-mov 6 0)
    (emit-lit 7 1023)
    (let ((sgi-loop *emit-pc*))
      (declare (type u32 sgi-loop))
      (emit-ldr 3 10 #x0C)          ; GICC_IAR
      (emit-cmp-reg 3 7)
      (emit-beq sgi-loop)
      (emit-str 3 10 #x10)          ; GICC_EOIR
      (emit-mov-lsr-imm 0 3 10)     ; r0 = src_cpu (1..3)
      (emit-and-imm 0 0 3)
      (emit-add-imm 9 8 #x1C)       ; [ext + 0x20/+0x24/+0x28]
      (emit-str-idx4 3 9 0)
      (emit-add-imm 6 6 1)
      (emit-cmp-imm 6 3)
      (emit-bne sgi-loop))
    ;; 7) Configure PDC0/PDC1 framebuffers & submit live PICA200 GPU command list (P3D SPI #x2F)
    (emit-lit 4 #x10400400)
    (emit-lit 0 #x019000F0) (emit-str 0 4 #x05C) ; PDC0_FB_SIZE (400x240)
    (emit-lit 0 #x18000000) (emit-str 0 4 #x068) ; PDC0_FB_A_ADDR_1
    (emit-lit 0 720)        (emit-str 0 4 #x090) ; PDC0_FB_STRIDE
    (emit-mov 0 1)          (emit-str 0 4 #x070) ; PDC0_FB_FMT = RGB8
    (emit-lit 0 #x014000F0) (emit-str 0 4 #x15C) ; PDC1_FB_SIZE (320x240)
    (emit-lit 0 #x18119400) (emit-str 0 4 #x168) ; PDC1_FB_A_ADDR_1
    (emit-lit 0 480)        (emit-str 0 4 #x190) ; PDC1_FB_STRIDE
    (emit-mov 0 2)          (emit-str 0 4 #x170) ; PDC1_FB_FMT = RGB565
    (emit-lit 4 #x10401800)
    (emit-mov 0 4)          (emit-str 0 4 #x0E0) ; CMDBUF_SIZE0 = 4 (32 bytes)
    (emit-lit 0 (ash cmdlist -3))
    (emit-str 0 4 #x0E8)                         ; CMDBUF_ADDR0
    (emit-mov 0 1)          (emit-str 0 4 #x0F0) ; CMDBUF_TRIGGER0 = 1 -> raises P3D SPI #x2F
    (emit-ldr 3 10 #x0C)                         ; GICC_IAR -> #x2F
    (emit-str 3 8 #x60)                          ; [ext+0x60] = #x2F
    (emit-lit 2 #x10401000)
    (emit-mov 0 1)          (emit-str 0 2 #x044) ; PICA_IRQ_ACK = 1
    (emit-str 3 10 #x10)                         ; GICC_EOIR
    ;; 8) Run PL330 CDMA0 (#x10200000): copy 16 bytes #x28001000 -> #x28002000 & ack SPI #x40
    (emit-lit 4 #x10200000)
    (emit-mov 0 1)          (emit-str 0 4 #x020) ; CDMA0 INTEN bit 0
    (emit-lit 0 #x00A00000) (emit-str 0 4 #xD08) ; DMAGO ch0
    (emit-lit 0 cdma-prog)  (emit-str 0 4 #xD0C) ; microcode addr
    (emit-mov 0 0)          (emit-str 0 4 #xD04) ; DBGCMD execute -> copies 16B & fires SPI #x40
    (emit-ldr 3 10 #x0C)                         ; GICC_IAR -> #x40
    (emit-str 3 8 #x64)                          ; [ext+0x64] = #x40
    (emit-mov 0 1)          (emit-str 0 4 #x02C) ; CDMA0 INTCLR bit 0
    (emit-str 3 10 #x10)                         ; GICC_EOIR
    ;; 9) Drive live CEVA XpertTeak DSP (#x10103000): CMD0=#x60D5, PSEM=#x5, PMASK=#xFFFB, release reset
    (emit-lit 4 #x10103000)
    (emit-lit 0 #x000060D5) (emit-strh 0 4 #x20) ; DSP_CMD0 = #x60D5
    (emit-mov 0 #x05)       (emit-strh 0 4 #x10) ; DSP_PSEM = bits 0 & 2
    (emit-lit 0 #x0000FFFB) (emit-strh 0 4 #x14) ; DSP_PMASK = unmask bit 2
    (emit-ldrh 0 4 #x0C)                         ; DSP_PSTS pre-release (CMD0+PSEM pending)
    (emit-str 0 8 #x68)                          ; [ext+0x68]
    (emit-lit 0 #x00000202) (emit-strh 0 4 #x08) ; DSP_PCFG: release reset + REP0 IRQ enable
    (emit-wfi)                                   ; wait for live DSP APBP doorbell -> GIC SPI #x4A
    (emit-ldr 3 10 #x0C)                         ; GICC_IAR -> #x4A (74)
    (emit-str 3 8 #x6C)                          ; [ext+0x6C] = #x4A
    (emit-ldrh 0 4 #x0C)                         ; DSP_PSTS post-reply (REP0 + SEM pending)
    (emit-str 0 8 #x70)                          ; [ext+0x70]
    (emit-ldrh 0 4 #x24)                         ; DSP_REP0 -> #x60D5 (clears REP0 pending)
    (emit-str 0 8 #x74)                          ; [ext+0x74] = #x60D5
    (emit-mov 0 #x04)       (emit-strh 0 4 #x18) ; DSP_SEM_CLEAR bit 2 (deasserts SPI #x4A)
    (emit-str 3 10 #x10)                         ; GICC_EOIR
    ;; 10) Clean L2C-310, ACK ARM9 over PXI11->9 + PXI_SYNC11 (IRQ 12), and park
    (emit-mov 0 #xFF)       (emit-str 0 11 #x7BC) ; L2C_CLEAN_WAY = #xFF
    (emit-mov 0 0)          (emit-str 0 11 #x730) ; L2C_CACHE_SYNC = 0
    (emit-lit 4 #x10163000)
    (emit-ldr 1 8 #x04)                          ; core_mask (#x0000000F)
    (emit-lit 0 #x60AC0000)
    (emit-orr-reg 0 0 1)                         ; #x60AC000F
    (emit-str 0 4 #x08)                          ; PXI_SEND11
    (emit-lit 0 #xA0006000)                      ; IRQ_EN | ARM9 IRQ 12 | sync byte #x60
    (emit-str 0 4 #x00)                          ; PXI_SYNC11 -> wakes WFI-halted ARM9
    (setq c0-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble ARM946E-S Program in Boot9 ROM (#xFFFF0000, literal pool #xFFFF0500) ----
    (setq *emit-mode* 2 *emit-pc* #xFFFF0000 *emit-lit* #xFFFF0500)
    ;; 1) Configure ITCM (#x00000000, 128 MiB), DTCM (#xFFF00000, 16 KiB) & CP15 MPU Regions 0..5
    (emit-lit 0 #x00000024) (emit-mcr-p15 0 9 1 1) ; ITCM: [0, 128 MiB)
    (emit-lit 0 #xFFF0000A) (emit-mcr-p15 0 9 1 0) ; DTCM: [#xFFF00000, 16 KiB)
    (emit-lit 0 #x0000003F) (emit-mcr-p15 0 6 0 0) ; r0: 4 GiB background deny
    (emit-lit 0 #xFFFF001F) (emit-mcr-p15 0 6 1 0) ; r1: 64 KiB Boot9 (#xFFFF0000) RO/Exec
    (emit-lit 0 #x10000023) (emit-mcr-p15 0 6 2 0) ; r2: 256 KiB ARM9 IO (#x10000000..#x1003FFFF) RW/NX
    (emit-lit 0 #xFFF0001B) (emit-mcr-p15 0 6 3 0) ; r3: 16 KiB DTCM (#xFFF00000) RW/NX
    (emit-lit 0 #x28000035) (emit-mcr-p15 0 6 4 0) ; r4: 128 MiB N3DS Ext FCRAM (#x28000000) RW/NX
    (emit-lit 0 #x0000001F) (emit-mcr-p15 0 6 5 0) ; r5: 64 KiB ITCM (#x00000000) RW/Exec
    (emit-lit 0 #x00333350) (emit-mcr-p15 0 5 0 2) ; Ext Data AP: r1=5, r2..r5=3, r0=0
    (emit-lit 0 #x00300030) (emit-mcr-p15 0 5 0 3) ; Ext Inst AP: r1=3, r5=3, rest NX
    (emit-lit 0 #x00052079) (emit-mcr-p15 0 1 0 0) ; SCTLR: ITCM(18)+DTCM(16)+HIVECS(13)+MPU(0)
    ;; Write ITCM & DTCM live sentinels through active MPU
    (emit-lit 1 itcm-mark)
    (emit-lit 0 #xA96017C0) (emit-str 0 1 #x00)
    (emit-lit 11 dtcm-log)
    (emit-lit 0 #xA960D7C0) (emit-str 0 11 #x00)
    ;; 2) Enable ARM9 IRQ9 lines: #0 (NDMA ch0), #12 (PXI_SYNC11), #15 (AES), #16 (TMIO0), #21 (SHA)
    (emit-lit 10 #x10001000)
    (emit-lit 0 #xFFFFFFFF) (emit-str 0 10 #x04) ; clear IF
    (emit-lit 0 #x00219001) (emit-str 0 10 #x00) ; IE
    ;; 3) AES-128-CBC Encrypt (NIST SP 800-38A F.2.1, 2 blocks) using OTP key + IRQ9 #15 ack
    (emit-lit 0 #x10009000) ; AES base
    (emit-mov 2 #x91)       (emit-strb 2 0 #x11) ; AES_KEYCNT = slot #x11 | FIFO flush
    (emit-lit 1 #x10012000) ; OTP base
    (emit-ldr 2 1 #x00)     (emit-str 2 0 #x100)
    (emit-ldr 2 1 #x04)     (emit-str 2 0 #x100)
    (emit-ldr 2 1 #x08)     (emit-str 2 0 #x100)
    (emit-ldr 2 1 #x0C)     (emit-str 2 0 #x100)
    (emit-mov 2 #x11)       (emit-strb 2 0 #x10) ; AES_KEYSEL = slot #x11
    (emit-lit 2 #x00010203) (emit-str 2 0 #x020) ; IV
    (emit-lit 2 #x04050607) (emit-str 2 0 #x024)
    (emit-lit 2 #x08090A0B) (emit-str 2 0 #x028)
    (emit-lit 2 #x0C0D0E0F) (emit-str 2 0 #x02C)
    (emit-lit 2 #x00020000) (emit-str 2 0 #x004) ; AES_BLKCNT = 2 blocks
    (emit-lit 2 #xE8C00C00) (emit-str 2 0 #x000) ; START | IRQ_EN | CBC enc | IN_BE | OUT_BE | flush
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 0 #x008) ; Plaintext block 1
    (emit-lit 2 #x2E409F96) (emit-str 2 0 #x008)
    (emit-lit 2 #xE93D7E11) (emit-str 2 0 #x008)
    (emit-lit 2 #x7393172A) (emit-str 2 0 #x008)
    (emit-lit 2 #xAE2D8A57) (emit-str 2 0 #x008) ; Plaintext block 2
    (emit-lit 2 #x1E03AC9C) (emit-str 2 0 #x008)
    (emit-lit 2 #x9EB76FAC) (emit-str 2 0 #x008)
    (emit-lit 2 #x45AF8E51) (emit-str 2 0 #x008)
    (emit-ldr 3 10 #x04)    (emit-str 3 11 #x04) ; dtcm[0x04] = #x00008000 (IRQ9 #15)
    (emit-str 3 10 #x04)                         ; W1C ack
    ;; 4) SHA-256 (#x1000A000) over all 8 AES-128-CBC ciphertext words + IRQ9 #21 ack
    (emit-lit 4 #x10009000) ; AES base
    (emit-lit 0 #x1000A000) ; ARM9 SHA base
    (emit-mov 1 #x0D)       (emit-str 1 0 #x000) ; INIT | IRQ_EN | OUT_BE | SHA-256
    (emit-ldr 2 4 #x00C)    (emit-str 2 11 #x08) (emit-str 2 0 #x080) ; C1[0] = #x7649ABAC
    (emit-ldr 2 4 #x00C)    (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C)    (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C)    (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C)    (emit-str 2 11 #x0C) (emit-str 2 0 #x080) ; C2[0] = #x5086CB9B
    (emit-ldr 2 4 #x00C)    (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C)    (emit-str 2 0 #x080)
    (emit-ldr 2 4 #x00C)    (emit-str 2 0 #x080)
    (emit-mov 1 #x0E)       (emit-str 1 0 #x000) ; FINAL | IRQ_EN | OUT_BE | SHA-256 -> IRQ9 #21
    (emit-ldr 3 10 #x04)    (emit-str 3 11 #x10) ; dtcm[0x10] = #x00200000 (IRQ9 #21)
    (emit-str 3 10 #x04)                         ; W1C ack
    (emit-ldr 6 0 #x040)    (emit-str 6 11 #x14) ; r6 = SHA-256 H0 (#x0C9230B2)
    (emit-ldr 7 0 #x044)    (emit-str 7 11 #x18) ; r7 = SHA-256 H1 (#x869B3671)
    ;; 5) TMIO0 SD 1-sector CMD17 read via NDMA ch0 (mode 6) into New3DS extended FCRAM (#x28001000)
    (emit-lit 0 #x10002000)
    (emit-mov 1 1)          (emit-str 1 0 #x000) ; NDMA_GCNT enable
    (emit-lit 0 #x10006000) ; TMIO0 base
    (emit-mov 1 2)          (emit-str 1 0 #x100) ; SD_DATA32_CTL = DATA32_EN
    (emit-lit 1 512)        (emit-str 1 0 #x104) ; SD_DATA32_BLKLEN = 512
    (emit-mov 1 1)          (emit-str 1 0 #x108) ; SD_DATA32_BLKCNT = 1
    (emit-lit 1 #x0000FFFB) (emit-strh 1 0 #x1C) ; clear STAT0 DATA_END
    (emit-mov 1 0)          (emit-str 1 0 #x004) ; SD_ARG = LBA 0
    (emit-mov 1 17)         (emit-strh 1 0 #x00) ; SD_CMD = CMD17
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 10 #x04) ; clear IF before DMA
    (emit-lit 2 #x10002004) ; NDMA ch0 base
    (emit-lit 1 #x1000610C) (emit-str 1 2 #x000) ; SAD = TMIO0 DATA32_FIFO
    (emit-lit 1 sd-payload) (emit-str 1 2 #x004) ; DAD = #x28001000 (N3DS ext FCRAM)
    (emit-mov 1 128)        (emit-str 1 2 #x008) ; TCNT = 128 words (512B)
    (emit-mov 1 128)        (emit-str 1 2 #x00C) ; WCNT = 128 words/burst
    (emit-lit 1 #xC6004000) (emit-str 1 2 #x018) ; ENABLE | IRQ_EN | MODE=6 | SRC_FIXED
    (emit-ldr 3 10 #x04)    (emit-str 3 11 #x1C) ; dtcm[0x1C] = #x00010001 (TMIO0 #16 | NDMA ch0 #0)
    (emit-str 3 10 #x04)                         ; W1C ack
    ;; Write verified payload summary header at #x28001200 through live MPU r4
    (emit-lit 8 sd-payload)
    (emit-ldr 2 8 #x000)                         ; SD word 0 (#x605D0000)
    (emit-ldr 3 8 #x1FC)                         ; SD word 127 (#x605D007F)
    (emit-str 6 8 #x200)                         ; [#x28001200] = SHA-256 H0
    (emit-str 7 8 #x204)                         ; [#x28001204] = SHA-256 H1
    (emit-str 2 8 #x208)                         ; [#x28001208] = #x605D0000
    (emit-str 3 8 #x20C)                         ; [#x2800120C] = #x605D007F
    ;; 6) Hand off to ARM11 Core 0 via PXI9->11 + PXI_SYNC9 (GIC SPI #x50) and wait in WFI for ACK
    (emit-lit 4 #x10008000) ; PXI9 base
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)  ; PXI_CNT9 FIFO enable
    (emit-str 6 4 #x08)                          ; PXI_SEND9 word 0 = SHA-256 H0
    (emit-str 8 4 #x08)                          ; PXI_SEND9 word 1 = #x28001000
    (emit-lit 0 #xA000A900) (emit-str 0 4 #x00)  ; PXI_SYNC9: IRQ_EN | SPI #x50 | sync byte #xA9
    (emit-wfi)                                   ; wait for Core 0's PXI_SYNC11 (IRQ 12) ACK
    ;; 7) Woke on Core 0 ACK (IRQ 12): clear IF, log ACK to DTCM, stamp #xA9600006, and park
    (emit-lit 0 #x00001000) (emit-str 0 10 #x04) ; IF clear bit 12
    (emit-ldrb 0 4 #x00)    (emit-str 0 11 #x20) ; dtcm[0x20] = #x60
    (emit-ldr 0 4 #x0C)     (emit-str 0 11 #x24) ; dtcm[0x24] = #x60AC000F
    (emit-lit 8 ext-fcram)
    (emit-lit 0 #xA9600006) (emit-str 0 8 #x30)  ; [ext+0x30] = #xA9600006
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Initialize CPU states: Core 0 & ARM9 running; Cores 1..3 asleep until SGIR broadcast ----
    (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) #x1FF80800 (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 1
          (arm-pc *arm11-2*) #x1FF80A00 (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 1
          (arm-pc *arm11-3*) #x1FF80C00 (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 1
          (aref (arm-cp15 *arm9*) +cp15-control+) #x00002078 ; MPU/TCM off, HIVECS V=1
          (aref (arm-cp15 *arm9*) +cp15-itcm+) 0
          (aref (arm-cp15 *arm9*) +cp15-dtcm+) 0
          (arm-vbase *arm9*) #xFFFF0000
          (arm-pc *arm9*) #xFFFF0000
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 0)
    (setq *bus-master* 0
          *arm11-1-awake* 0
          *arm11-2-awake* 0
          *arm11-3-awake* 0)

    ;; Phase 1: after 20 lle-steps, Core 0 is halted in WFI waiting for ARM9 Boot9/crypto/SD/NDMA handoff,
    ;; while Cores 1..3 are still asleep and ARM9 is actively executing Boot9.
    (dotimes (i 20) (lle-step))
    (check-eq 2 (arm-halted *arm11-0*) 1)
    (check-eq 3 (arm-halted *arm9*)    0)
    (check-eq 4 *arm11-1-awake* 0)
    (check-eq 5 *arm11-2-awake* 0)
    (check-eq 6 *arm11-3-awake* 0)

    ;; Phase 2: step until all 6 processors complete their coupled cold-boot milestone and park cleanly
    (dotimes (i 700) (lle-step))

    ;; 1) All 5 ARM CPUs cleanly parked & unhalted; CEVA XpertTeak DSP executed and halted on TRAP
    (check-eq 7  (arm-pc *arm11-0*) c0-park)
    (check-eq 8  (arm-pc *arm11-1*) c1-park)
    (check-eq 9  (arm-pc *arm11-2*) c2-park)
    (check-eq 10 (arm-pc *arm11-3*) c3-park)
    (check-eq 11 (arm-pc *arm9*)    a9-park)
    (check-eq 12 (arm-halted *arm11-0*) 0)
    (check-eq 13 (arm-halted *arm11-1*) 0)
    (check-eq 14 (arm-halted *arm11-2*) 0)
    (check-eq 15 (arm-halted *arm11-3*) 0)
    (check-eq 16 (arm-halted *arm9*)    0)
    (check-eq 17 (if (>= *lle-dsp-insns* 12) 1 0) 1)
    (check-eq 18 (if (/= (ceva-stop *dsp*) 0) 1 0) 1)

    ;; 2) ARM946E-S Boot9 + ITCM/DTCM + CP15 MPU + AES-128-CBC + SHA-256 + TMIO0/NDMA telemetry
    (check-eq 19 (logand (aref (arm-cp15 *arm9*) +cp15-control+) #x00052001) #x00052001) ; ITCM+DTCM+HIVECS+MPU
    (check-eq 20 (lle-phys-read32 1 itcm-mark)              #xA96017C0) ; ITCM live sentinel
    (check-eq 21 (lle-phys-read32 1 (+ dtcm-log #x00))      #xA960D7C0) ; DTCM live sentinel
    (check-eq 22 (lle-phys-read32 1 (+ dtcm-log #x04))      #x00008000) ; AES IRQ9 #15
    (check-eq 23 (lle-phys-read32 1 (+ dtcm-log #x08))      #x7649ABAC) ; AES-128-CBC C1[0]
    (check-eq 24 (lle-phys-read32 1 (+ dtcm-log #x0C))      #x5086CB9B) ; AES-128-CBC C2[0]
    (check-eq 25 (lle-phys-read32 1 (+ dtcm-log #x10))      #x00200000) ; SHA-256 IRQ9 #21
    (check-eq 26 (lle-phys-read32 1 (+ dtcm-log #x14))      #x0C9230B2) ; SHA-256 H0
    (check-eq 27 (lle-phys-read32 1 (+ dtcm-log #x18))      #x869B3671) ; SHA-256 H1
    (check-eq 28 (lle-phys-read32 1 (+ dtcm-log #x1C))      #x00010001) ; TMIO0 #16 | NDMA ch0 #0
    (check-eq 29 (lle-phys-read32 1 (+ dtcm-log #x20))      #x00000060) ; ARM9 saw PXI_SYNC11 byte #x60
    (check-eq 30 (lle-phys-read32 1 (+ dtcm-log #x24))      #x60AC000F) ; ARM9 received Core 0 ACK
    (check-eq 31 (lle-phys-read32 0 (+ sd-payload #x000))   #x605D0000) ; NDMA SD word 0 in N3DS ext FCRAM
    (check-eq 32 (lle-phys-read32 0 (+ sd-payload #x1FC))   #x605D007F) ; NDMA SD word 127 in N3DS ext FCRAM
    (check-eq 33 (lle-phys-read32 0 (+ sd-payload #x200))   #x0C9230B2) ; Verified header SHA-256 H0
    (check-eq 34 (lle-phys-read32 0 (+ sd-payload #x20C))   #x605D007F) ; Verified header SD word 127
    (check-eq 35 (lle-phys-read32 0 (+ ext-fcram #x30))     #xA9600006) ; ARM9 final milestone stamp

    ;; 3) Quad-Core ARM11 SMP + PDN_LGR_SOCMODE + L2C-310 + VFPv2 + 4-core LDREX/STREX barrier
    (check-eq 36 (lle-phys-read32 0 (+ ext-fcram #x40))     #x00000050) ; Core 0 woke on SPI #x50
    (check-eq 37 (lle-phys-read32 0 (+ ext-fcram #x44))     #x000000A9) ; Core 0 saw PXI_SYNC9 byte #xA9
    (check-eq 38 (lle-phys-read32 0 (+ ext-fcram #x48))     #x0C9230B2) ; Core 0 popped SHA-256 H0
    (check-eq 39 (lle-phys-read32 0 (+ ext-fcram #x4C))     #x28001000) ; Core 0 popped payload base
    (check-eq 40 (lle-phys-read32 0 (+ ext-fcram #x50))     #x605D0000) ; Core 0 verified SD word 0
    (check-eq 41 (lle-phys-read32 0 (+ ext-fcram #x54))     #x00000059) ; Core 0 acked SOCMODE SPI #x59
    (check-eq 42 (lle-phys-read32 0 #x10141300)             #x00000005) ; PDN_LGR_SOCMODE == 5
    (check-eq 43 (lle-phys-read32 0 (+ ext-fcram #x58))     #x410000C8) ; L2C_CACHE_ID
    (check-eq 44 (lle-phys-read32 0 #x17E10100)             #x00000001) ; L2C_CTRL enabled
    (check-eq 45 (lle-phys-read32 0 (+ ext-fcram #x5C))     #x41040000) ; VFPv2 8.25f (VMUL+VADD.F32)
    (check-eq 46 (lle-phys-read8  0 #x10141312)             #x31)       ; PDN_LGR_CPU_CNT2 ready
    (check-eq 47 (lle-phys-read8  0 #x10141313)             #x31)       ; PDN_LGR_CPU_CNT3 ready
    (check-eq 48 (lle-phys-read32 0 (+ ext-fcram #x00))     4)          ; barrier_count == 4
    (check-eq 49 (lle-phys-read32 0 (+ ext-fcram #x04))     #x0000000F) ; core_mask == 0xF (Cores 0..3)
    (check-eq 50 (lle-phys-read32 0 (+ ext-fcram #x10))     #x60C00059) ; Core 0 sig
    (check-eq 51 (lle-phys-read32 0 (+ ext-fcram #x14))     #x60C10003) ; Core 1 sig
    (check-eq 52 (lle-phys-read32 0 (+ ext-fcram #x18))     #x60C20003) ; Core 2 sig
    (check-eq 53 (lle-phys-read32 0 (+ ext-fcram #x1C))     #x60C30003) ; Core 3 sig
    (check-eq 54 (lle-phys-read32 0 (+ ext-fcram #x20))     #x00000404) ; Core 0 SGI #4 from CPU 1
    (check-eq 55 (lle-phys-read32 0 (+ ext-fcram #x24))     #x00000805) ; Core 0 SGI #5 from CPU 2
    (check-eq 56 (lle-phys-read32 0 (+ ext-fcram #x28))     #x00000C06) ; Core 0 SGI #6 from CPU 3

    ;; 4) PICA200 GPU + PDC + PL330 CDMA0 + CEVA XpertTeak DSP telemetry
    (check-eq 57 (lle-phys-read32 0 #x1040045C)             #x019000F0) ; PDC0_FB_SIZE (400x240)
    (check-eq 58 (lle-phys-read32 0 #x1040055C)             #x014000F0) ; PDC1_FB_SIZE (320x240)
    (check-eq 59 (lle-phys-read32 0 (+ ext-fcram #x60))     #x0000002F) ; PICA200 P3D SPI #x2F
    (check-eq 60 (lle-phys-read32 0 (+ ext-fcram #x64))     #x00000040) ; PL330 CDMA0 SPI #x40
    (check-eq 61 (lle-phys-read32 0 (+ cdma-dst #x00))      #x605D0000) ; CDMA0 copied word 0
    (check-eq 62 (lle-phys-read32 0 (+ cdma-dst #x0C))      #x605D0003) ; CDMA0 copied word 3
    (check-eq 63 (logand (lle-phys-read32 0 (+ ext-fcram #x68)) #x7F00) #x2200) ; DSP_PSTS pre-release
    (check-eq 64 (lle-phys-read32 0 (+ ext-fcram #x6C))     #x0000004A) ; DSP GIC SPI #x4A (74)
    (check-eq 65 (logand (lle-phys-read32 0 (+ ext-fcram #x70)) #x7F00) #x0500) ; DSP_PSTS post-reply
    (check-eq 66 (lle-phys-read32 0 (+ ext-fcram #x74))     #x000060D5) ; DSP_REP0 reply == #x60D5
    (check-eq 67 (lle-phys-read16 0 #x1FF40060)             #x60D5)     ; DSP DMEM -> Shared WRAM echo

    ;; 5) Clean final state: zero faults, zero IRQ lines, GICC_IAR == 1023 on all 4 cores, zero unmapped
    (check-eq 68 *lle-fault* 0)
    (check-eq 69 (arm-irq-line *arm11-0*) 0)
    (check-eq 70 (arm-irq-line *arm11-1*) 0)
    (check-eq 71 (arm-irq-line *arm11-2*) 0)
    (check-eq 72 (arm-irq-line *arm11-3*) 0)
    (check-eq 73 (arm-irq-line *arm9*)    0)
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 74 c) (lle-phys-read32 0 #x17E0010C) 1023))
    (setq *bus-master* 0)
    (check-eq 78 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-coupled-n3ds-6proc-grand-milestone)
  (when (/= *fail* 0)
    (error "ctr_lle_coupled_n3ds_6proc_grand_milestone failed"))
  (say 0 "ctr_lle_coupled_n3ds_6proc_grand_milestone: PASS")
  nil)

(main)
