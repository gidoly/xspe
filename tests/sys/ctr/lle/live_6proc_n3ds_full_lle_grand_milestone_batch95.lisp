;;;; live_6proc_n3ds_full_lle_grand_milestone_batch95.lisp - 3DS (CTR) LLE Grand Milestone Batch 95:
;;;;   Unified Live New3DS 6-Processor Full-Hardware LLE Milestone (all 4 ARM11 MPCore CPUs +
;;;;   ARM946E-S + CEVA XpertTeak DSP executing live machine code in ONE lle-step run),
;;;;   combining Batches 91-94:
;;;;   1) 4-Core ARM11 MPCore SMP (B91):
;;;;      - All 4 ARM11 cores (*arm11-0*..*arm11-3*) read MPIDR (0..3), initialize per-core
;;;;        AXI WRAM stacks (#x1FF82000 + mpidr<<10) with push/pop tags, wake via GICD_SGIR
;;;;        SGI #3 (#x01000003), run banked per-core MPCore Private Timer (#x17E00600, PPI #x1D)
;;;;        WFI wakeups, complete live LDREX/STREX atomic barrier (count=4, mask=#xF) + DMB,
;;;;        and Cores 1..3 send completion SGIs (#4/#5/#6) to Core 0 and park cleanly.
;;;;   2) ARM11 Core 0 MMU + Exceptions + Thumb-1 + VFPv2 + PICA200 + PSC1/PPF +
;;;;      L2C-310/CAM/IR/CTRCARD + Live CEVA XpertTeak DSP APBP (B92/B93/B94):
;;;;      - Enables CP15 VMSA MMU + HIVECS (#xFFFF0000 -> PA #x1FFF4000) + ASID #x5A + VFPv2.
;;;;      - Verifies L1 Section VA alias (#xC0000100 -> #x20100100), L2 Small Page VA alias
;;;;        (#xD0000040 -> #x20110040), DABT #1 (Section Translation Fault DFSR=#x00000005),
;;;;        and DABT #2 (Dom 2 Section Domain Fault DFSR=#x00000829 -> upgrades DACR to #x17).
;;;;      - Executes live High Vector SVC #x95, UND (#xE7F000F0), ARM<->Thumb-1 interworking
;;;;        (BLX Rm -> BX lr -> #x4A95), and VFPv2 FP32/FP64 (FMACS, FSQRTS, FDIVD).
;;;;      - Unmasks IRQs (System mode #x5F) and runs PICA200 Command List A+B (SPI #x2F),
;;;;        PSC1 MemoryFill 8x8 RGBA8 (SPI #x2D), and PPF DisplayTransfer RGBA8->RGB565 into
;;;;        VRAM #x18040000 (SPI #x2E), all caught live by the High Vector IRQ handler.
;;;;      - Masks IRQs (#xDF) and runs L2C-310 (SPI #x76), CAM (SPI #x4E), IR loopback
;;;;        (SPI #x6D), CTRCARD Chip-ID (#xC2FA9401), and live CEVA XpertTeak DSP APBP
;;;;        (#x95D5 -> Shared WRAM #x1FF40060 + doorbell -> SPI #x4A).
;;;;   3) ARM946E-S MPU/TCM + Crypto + NTRCARD + PL330 XDMA + 3DS Keyslot Scrambler (B93/B94):
;;;;      - Wakes from WFI on PXI_SYNC11 (IRQ9 #12), enables CP15 MPU Regions 0..3 + ITCM +
;;;;        DTCM + HIVECS (#x00052079), verifies Boot9 RO (#xB0079095), ITCM mirror, DTCM,
;;;;        and SMP4 shared AXI WRAM barrier_count=4 / core_mask=#xF.
;;;;      - Executes hardware AES-128-CTR (NIST SP 800-38A F.5.1, IRQ9 #15) -> SHA-1 (IRQ9 #21)
;;;;        + AES-128-CCM enc/dec + MAC_VALID (#x00200000), NTRCARD Chip-ID & ROM reads
;;;;        (IRQ9 #23), PL330 XDMA copy WRAM->FCRAM (IRQ9 #28), and 3DS Keyslot Scrambler
;;;;        (slot #x2C) + AES-128-ECB enc/dec round-trip, then replies over PXI9->11 (SPI #x50).
;;;;   4) Final Checks:
;;;;      - All 6 processors executed live instructions and cleanly parked/stopped, zero pending
;;;;        IRQs, GICC_IAR == 1023 on all 4 ARM11 cores, *lle-fault* == 0, *lle-unmapped* == u0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit*)
         (type u8 *emit-arm9*))
(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)
(defparameter *emit-arm9* 0)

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

(defun pica-hdr (id mask extra group)
  (declare (type u32 id mask extra group))
  (logior (logand id #xFFFF)
          (ash (logand mask #xF) 16)
          (ash (logand extra #x7FF) 20)
          (ash (logand group 1) 31)))

(defun pica-emit (base idx val hdr)
  (declare (type u32 base idx val hdr))
  (lle-phys-write32 0 (+ base (* idx 8)) val)
  (lle-phys-write32 0 (+ base (* idx 8) 4) hdr)
  (+ idx 1))

(declaim (type (simple-array u8 (46)) *dsp-b95-prog*))
(defparameter *dsp-b95-prog*
  (make-array 46 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_5 #xF010 a0)     ; read mirrored DSP_CMD0 (#x95D5)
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

(defun emit-w (word)
  (declare (type u32 word))
  (lle-phys-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (lle-phys-write32 *emit-arm9* *emit-lit* val)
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

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-reg-lsl (rd rn rm imm5)
  (declare (type u32 rd rn rm imm5))
  (emit-w (logior #xE0800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand imm5 #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr-lsl (rd rn rm shift)
  (declare (type u32 rd rn rm shift))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand shift #x1F) 7)
                  (logand rm #xF)))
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
  (let* ((pc8 (+ *emit-pc* 8))
         (imm24 (if (>= target pc8)
                    (logand (ash (- target pc8) -2) #xFFFFFF)
                    (logand (- #x1000000 (ash (- pc8 target) -2)) #xFFFFFF))))
    (declare (type u32 pc8 imm24))
    (emit-w (logior (ash (logand cond-bits #xF) 28) #x0A000000 imm24)))
  nil)

(defun emit-b (target)
  (declare (type u32 target))
  (emit-b-cond #xE target)
  nil)

(defun emit-beq (target)
  (declare (type u32 target))
  (emit-b-cond #x0 target)
  nil)

(defun emit-bne (target)
  (declare (type u32 target))
  (emit-b-cond #x1 target)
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

(defun emit-dmb ()
  (emit-mov 0 0)
  (emit-mcr-p15 0 7 10 5)
  nil)

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF)))
  nil)

(defun emit-blx-r (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF30 (logand rm #xF)))
  nil)

(defun emit-svc (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #xFFFFFF)))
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

(defun emit-vmov-d-from-rr (dm rt rt2)
  (declare (type u32 dm rt rt2))
  (emit-w (logior #xEC400B10
                  (ash (logand rt2 #xF) 16)
                  (ash (logand rt #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vmov-rr-from-d (rt rt2 dm)
  (declare (type u32 rt rt2 dm))
  (emit-w (logior #xEC500B10
                  (ash (logand rt2 #xF) 16)
                  (ash (logand rt #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vmla-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-w (logior #xEE000A00
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vsqrt-f32 (sd sm)
  (declare (type u32 sd sm))
  (emit-w (logior #xEEB10AC0
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vdiv-f64 (dd dn dm)
  (declare (type u32 dd dn dm))
  (emit-w (logior #xEE800B00
                  (ash (logand dn #xF) 16)
                  (ash (logand dd #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-wfi ()
  (emit-w #xE320F003)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun emit-init-stack-and-log ()
  "Initialize per-core AXI WRAM stack SP = #x1FF82000 + (MPIDR << 10), verify push/pop, log SP & tag (r8=#x1FF81000, r1=mpidr)."
  (emit-lit 0 #x1FF82000)
  (emit-add-reg-lsl 13 0 1 10)
  (emit-add-imm 9 8 #x20)
  (emit-str-idx4 13 9 1)
  (emit-lit 0 #x57AC0000)
  (emit-orr 0 0 1)
  (emit-sub-imm 13 13 4)
  (emit-str 0 13 0)
  (emit-ldr 2 13 0)
  (emit-add-imm 13 13 4)
  (emit-add-imm 9 8 #x30)
  (emit-str-idx4 2 9 1)
  nil)

(defun emit-priv-timer-wfi ()
  "Program per-core MPCore Private Timer (#x17E00600, PPI #x1D), wake from WFI, ack GIC & PRIV_ISR, log #x1D -> r4."
  (emit-lit 5 #x17E00600)
  (emit-lit 0 #x000000C0)
  (emit-str 0 5 #x00)
  (emit-mov 0 1)
  (emit-str 0 5 #x0C)
  (emit-mov 0 5)
  (emit-str 0 5 #x08)
  (emit-wfi)
  (emit-ldr 4 10 #x0C)
  (emit-mov 0 1)
  (emit-str 0 5 #x0C)
  (emit-str 4 10 #x10)
  (emit-add-imm 9 8 #x40)
  (emit-str-idx4 4 9 1)
  nil)

(defun emit-4core-barrier ()
  "Emit live 4-core LDREX/STREX atomic counter + bitmask + DMB + spin barrier in shared AXI WRAM (r8=#x1FF81000, r1=mpidr, r3=iar)."
  (let ((inc-pc *emit-pc*))
    (declare (type u32 inc-pc))
    (emit-ldrex 0 8)
    (emit-add-imm 0 0 1)
    (emit-strex 2 0 8)
    (emit-cmp-imm 2 0)
    (emit-bne inc-pc))
  (emit-add-imm 9 8 4)
  (emit-mov 5 1)
  (emit-mov-lsl-reg 5 5 1)
  (let ((mask-pc *emit-pc*))
    (declare (type u32 mask-pc))
    (emit-ldrex 0 9)
    (emit-orr 0 0 5)
    (emit-strex 2 0 9)
    (emit-cmp-imm 2 0)
    (emit-bne mask-pc))
  (emit-dmb)
  (emit-lit 0 #x95C00000)
  (emit-mov-lsl-imm 2 1 16)
  (emit-orr 0 0 2)
  (emit-orr 0 0 3)
  (emit-add-imm 9 8 #x10)
  (emit-str-idx4 0 9 1)
  (let ((wait-pc *emit-pc*))
    (declare (type u32 wait-pc))
    (emit-ldr 0 8 0)
    (emit-cmp-imm 0 4)
    (emit-bne wait-pc))
  (emit-dmb)
  nil)

(defun emit-secondary-core (code-pc lit-pc sgi-reply-id)
  "Assemble secondary ARM11 core (1..3): WFI -> wake on SGI #3 -> MPIDR -> stack -> PrivTimer PPI #x1D -> 4-core barrier -> reply SGI -> park."
  (declare (type u32 code-pc lit-pc sgi-reply-id))
  (setq *emit-arm9* 0 *emit-pc* code-pc *emit-lit* lit-pc)
  (emit-wfi)
  (emit-lit 8  #x1FF81000)
  (emit-lit 10 #x17E00100)
  (emit-lit 11 #x17E01F00)
  (emit-ldr 3 10 #x0C)
  (emit-str 3 10 #x10)
  (emit-mrc-p15 1 0 0 5)
  (emit-init-stack-and-log)
  (emit-priv-timer-wfi)
  (emit-4core-barrier)
  (emit-lit 0 (logior #x00010000 (logand sgi-reply-id #xF)))
  (emit-str 0 11 0)
  (let ((park-pc *emit-pc*))
    (declare (type u32 park-pc))
    (emit-park)
    park-pc))

(defun test-live-6proc-n3ds-full-lle-grand-milestone-batch95 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (insnsdsp-0 *lle-dsp-insns*)
        ;; AXI WRAM regions
        (shared       #x1FF81000)
        (log11        #x1FF81200)
        (thumb-fn     #x1FF81600)
        ;; FCRAM regions
        (ttbr0        #x20000000)
        (l2-vec       #x20004000)
        (l2-alias     #x20005000)
        (pica-lista   #x20008000)
        (pica-listb   #x20008200)
        (fcram-crypto #x20009000)
        (fcram-xdma   #x2000A000)
        (psc1-buf     #x20010000)
        (rom-stage    #x20012000)
        (sec-alias-pa #x20100000)
        (l2-alias-pa  #x20110000)
        (dabt1-pa     #x20200000)
        (dabt2-pa     #x20300000)
        ;; VRAM & ARM9 Internal WRAM regions
        (ppf-vram-dst #x18040000)
        (xdma-mc      #x08001000)
        (xdma-src     #x08001100)
        (log9         #x08002000)
        ;; Virtual aliases & fault VAs
        (sec-alias-va #xC0000000)
        (l2-alias-va  #xD0000000)
        (dabt1-va     #xE1000000)
        (dabt2-va     #xE2000000)
        ;; Dynamic assembly variables
        (pica-n       0)
        (c0-park      0)
        (c1-park      0)
        (c2-park      0)
        (c3-park      0)
        (a9-park      0))
    (declare (type u64 u0 insns11-0 insns9-0 insnsdsp-0)
             (type u32 shared log11 thumb-fn ttbr0 l2-vec l2-alias
                       pica-lista pica-listb fcram-crypto fcram-xdma
                       psc1-buf rom-stage sec-alias-pa l2-alias-pa
                       dabt1-pa dabt2-pa ppf-vram-dst xdma-mc xdma-src log9
                       sec-alias-va l2-alias-va dabt1-va dabt2-va
                       pica-n c0-park c1-park c2-park c3-park a9-park))

    ;; =======================================================================
    ;; 1) Configure MPCore GIC (all 4 ARM11 cores) & ARM9 IRQ9 + PXI9
    ;; =======================================================================
    ;; Core 0: PPI #x1D, SGIs 4/5/6, PSC1 #x2D, PPF #x2E, P3D #x2F,
    ;;         DSP APBP #x4A, CAM #x4E, PXI_SYNC9 #x50, IR #x6D, L2C-310 #x76
    (gic-enable-core-id 29 0)
    (gic-enable-core-id 4 0)
    (gic-enable-core-id 5 0)
    (gic-enable-core-id 6 0)
    (gic-enable-core-id #x2D 0)
    (gic-enable-core-id #x2E 0)
    (gic-enable-core-id #x2F 0)
    (gic-enable-core-id #x4A 0)
    (gic-enable-core-id #x4E 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x6D 0)
    (gic-enable-core-id #x76 0)
    ;; Cores 1..3: SGI #3 (wake broadcast) + PPI #x1D (per-core Private Timer)
    (gic-enable-core-id 3 1)
    (gic-enable-core-id 29 1)
    (gic-enable-core-id 3 2)
    (gic-enable-core-id 29 2)
    (gic-enable-core-id 3 3)
    (gic-enable-core-id 29 3)

    ;; ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11), #15 (AES),
    ;; #21 (SHA), #23 (NTRCARD), #28 (XDMA)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000
                 (logior (ash 1 12) (ash 1 15) (ash 1 21) (ash 1 23) (ash 1 28)))
    ;; ARM9 PXI FIFO & PXI_SYNC9 IRQ_EN so Core 0's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; =======================================================================
    ;; 2) Zero Buffers, Stage PICA200 / MMU / Gamecard / CAM / Boot9 / DSP
    ;; =======================================================================
    (lle-zero-range ttbr0 #x6000)
    (lle-zero-range pica-lista #x1000)
    (lle-zero-range fcram-crypto #x2000)
    (lle-zero-range psc1-buf #x1000)
    (lle-zero-range sec-alias-pa #x1000)
    (lle-zero-range l2-alias-pa #x1000)
    (lle-zero-range dabt1-pa #x1000)
    (lle-zero-range dabt2-pa #x1000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ shared (* i 4)) 0)
      (lle-phys-write32 0 (+ ppf-vram-dst (* i 4)) 0)
      (lle-phys-write32 1 (+ log9 (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ log11 (* i 4)) 0))

    ;; Seed DABT #1 target page sentinel & ARM9 Boot9 RO sentinel (#xFFFF0040)
    (lle-phys-write32 0 dabt1-pa #x95DAB701)
    (mem-write 32 (+ +boot9+ #x40) #xB0079095 :le)

    ;; Stage 1024-byte Gamecard ROM + insert CTR/NTR card with Chip ID #xC2FA9401
    (dotimes (i 256)
      (lle-phys-write32 0 (+ rom-stage (* i 4)) 0))
    (lle-phys-write32 0 (+ rom-stage #x000) #x94CA0001)
    (lle-phys-write32 0 (+ rom-stage #x004) #x94CA0002)
    (lle-phys-write32 0 (+ rom-stage #x200) #x945E0100)
    (lle-phys-write32 0 (+ rom-stage #x204) #x945E0104)
    (card-load-rom rom-stage #x400 1)
    (card-set-chip-id #xC2FA9401)

    ;; Pre-push 4 camera pixel words into CAM FIFO
    (cam-push-word #xCA009501)
    (cam-push-word #xCA009502)
    (cam-push-word #xCA009503)
    (cam-push-word #xCA009504)

    ;; Map Shared WRAM Data slot 0 (bank 0) to ARM11 (#x1FF40000) & load CEVA XpertTeak DSP program
    (lle-write8  0 #x10140008 #x81)
    (lle-write16 0 #x10103008 #x4003) ; DSP_PCFG: code bank 0 + auto-inc + hold reset
    (lle-write16 0 #x10103004 0)      ; DSP_PADR = 0
    (dotimes (i 23)
      (let ((w (logior (aref *dsp-b95-prog* (* i 2))
                       (ash (aref *dsp-b95-prog* (+ (* i 2) 1)) 8))))
        (declare (type u16 w))
        (lle-write16 0 #x10103000 w)))

    ;; Populate PICA200 Command List A (viewport, scissor, FB, jump to List B) + List B (P3D IRQ #x95)
    (setq pica-n 0)
    (setq pica-n (pica-emit pica-lista pica-n #x0032F000 (pica-hdr #x041 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x0033C800 (pica-hdr #x043 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000000 (pica-hdr #x068 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x003F0000 (pica-hdr #x04D #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000000 (pica-hdr #x04E #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000003 (pica-hdr #x065 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000000 (pica-hdr #x066 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x018F00EF (pica-hdr #x067 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000002 (pica-hdr #x116 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000002 (pica-hdr #x117 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n (ash #x18100000 -3) (pica-hdr #x11C #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n (ash #x18000000 -3) (pica-hdr #x11D #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x018F00EF (pica-hdr #x11E #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n 2 (pica-hdr #x239 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n (ash pica-listb -3) (pica-hdr #x23B #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n 1 (pica-hdr #x23D #xF 0 0)))
    (pica-emit pica-listb 0 #x00000095 (pica-hdr #x020 #xF 0 0))
    (pica-emit pica-listb 1 #x00000095 (pica-hdr #x010 #xF 0 0))

    ;; Build ARM11 Core 0 VMSA L1 + L2 Page Tables:
    ;; Identity sections (Dom 1 Client, AP=1 Priv RW -> #x...00422):
    ;;   AXI WRAM (#x1FF), FCRAM (#x200..#x203), VRAM (#x180..#x185),
    ;;   IO/DSP/PDN/IR/PXI/CTRCARD (#x101), CAM (#x102), GPU (#x104), GIC/L2C (#x17E)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x201 2)) #x20100422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x202 2)) #x20200422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x203 2)) #x20300422)
    (dotimes (m 6)
      (lle-phys-write32 0 (+ ttbr0 (ash (+ #x180 m) 2))
                        (logior (ash (+ #x180 m) 20) #x00422)))
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x102 2)) #x10200422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x104 2)) #x10400422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00422)
    ;; Virtual aliases, fault entries, and HIVECS L2 mapping (#xFFFF0000 -> PA #x1FFF4000)
    (lle-phys-write32 0 (+ ttbr0 (ash #xC00 2)) (logior sec-alias-pa #x00422))
    (lle-phys-write32 0 (+ ttbr0 (ash #xD00 2)) (logior l2-alias (ash 1 5) 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #xE10 2)) 0)
    (lle-phys-write32 0 (+ ttbr0 (ash #xE20 2)) (logior dabt2-pa #x00442))
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec (ash 1 5) 1))
    (lle-phys-write32 0 (+ l2-alias (ash 0 2)) (logior l2-alias-pa #x12))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior #x1FFF4000 #x12))

    ;; Assemble ARM11 Thumb-1 interworking subroutine at #x1FF81600:
    ;;   MOVS r0, #0x4A (#x204A); LSLS r0, r0, #8 (#x0200); ADDS r0, #0x95 (#x3095); BX lr (#x4770)
    (lle-phys-write32 0 (+ thumb-fn #x00) #x0200204A)
    (lle-phys-write32 0 (+ thumb-fn #x04) #x47703095)

    ;; =======================================================================
    ;; 3) Assemble ARM11 High Vector Table at PA #x1FFF4000 (VA #xFFFF0000)
    ;; =======================================================================
    (setq *emit-arm9* 0 *emit-lit* #x1FFF4300)
    (setq *emit-pc* #x1FFF4004) (emit-b #x1FFF4020) ; UND  -> #xFFFF0020
    (setq *emit-pc* #x1FFF4008) (emit-b #x1FFF4040) ; SVC  -> #xFFFF0040
    (setq *emit-pc* #x1FFF4010) (emit-b #x1FFF4080) ; DABT -> #xFFFF0080
    (setq *emit-pc* #x1FFF4018) (emit-b #x1FFF4140) ; IRQ  -> #xFFFF0140

    ;; UND Handler at PA #x1FFF4020 (r11 = log11):
    (setq *emit-pc* #x1FFF4020)
    (emit-w #xE51E1004)             ; LDR r1, [lr, #-4] -> #xE7F000F0
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)         ; mode = #x1B (UND)
    (emit-str 1 11 #x7C)            ; log11[+0x7C] = #xE7F000F0
    (emit-str 2 11 #x80)            ; log11[+0x80] = #x0000001B
    (emit-w #xE1B0F00E)             ; MOVS pc, lr

    ;; SVC Handler at PA #x1FFF4040 (r11 = log11):
    (setq *emit-pc* #x1FFF4040)
    (emit-w #xE51E1004)             ; LDR r1, [lr, #-4] -> SVC #0x95 (#xEF000095)
    (emit-and-imm 1 1 #xFF)         ; imm = #x95
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)         ; mode = #x13 (SVC)
    (emit-str 1 11 #x70)            ; log11[+0x70] = #x00000095
    (emit-str 2 11 #x74)            ; log11[+0x74] = #x00000013
    (emit-add-imm 0 0 1)            ; r0 = #x5C950000 -> #x5C950001
    (emit-w #xE1B0F00E)             ; MOVS pc, lr

    ;; DABT Handler at PA #x1FFF4080:
    (setq *emit-pc* #x1FFF4080)
    (emit-w #xE92D003F)             ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 0)          ; r0 = DFSR
    (emit-mrc-p15 1 6 0 0)          ; r1 = FAR
    (emit-lit 2 log11)
    (emit-ldr 3 2 #x10)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x10)             ; log11[+0x10] = dabt_count
    (emit-and-imm 4 0 #x0F)
    (emit-cmp-imm 4 5)              ; Section Translation Fault?
    (let ((bne-dom *emit-pc*))
      (declare (type u32 bne-dom))
      (emit-w 0)
      ;; DABT #1: map #xE1000000 -> PA #x20200000 (Dom 1, AP=1)
      (emit-str 0 2 #x14)           ; log11[+0x14] = #x00000005
      (emit-str 1 2 #x18)           ; log11[+0x18] = #xE1000000
      (emit-lit 4 (+ ttbr0 (ash #xE10 2)))
      (emit-lit 5 (logior dabt1-pa #x00422))
      (emit-str 5 4 0)
      (let ((b-done *emit-pc*))
        (declare (type u32 b-done))
        (emit-w 0)
        (let ((dom-pc *emit-pc*))
          (declare (type u32 dom-pc))
          (let ((saved *emit-pc*))
            (declare (type u32 saved))
            (setq *emit-pc* bne-dom) (emit-bne dom-pc)
            (setq *emit-pc* saved))
          ;; DABT #2: Dom 2 write fault -> upgrade DACR to #x17
          (emit-str 0 2 #x1C)       ; log11[+0x1C] = #x00000829
          (emit-str 1 2 #x20)       ; log11[+0x20] = #xE2000000
          (emit-mov 5 #x17)
          (emit-mcr-p15 5 3 0 0)    ; DACR = #x00000017
          (let ((done-pc *emit-pc*))
            (declare (type u32 done-pc))
            (let ((saved *emit-pc*))
              (declare (type u32 saved))
              (setq *emit-pc* b-done) (emit-b done-pc)
              (setq *emit-pc* saved))
            (emit-mov 0 0)
            (emit-mcr-p15 0 8 7 0)  ; TLBIALL
            (emit-w #xE8BD003F)     ; LDMFD sp!, {r0-r5}
            (emit-w #xE25EF008))))) ; SUBS pc, lr, #8

    ;; IRQ Handler at PA #x1FFF4140 (handles P3D #x2F, PSC1 #x2D, PPF #x2E):
    (setq *emit-pc* #x1FFF4140)
    (emit-w #xE92D403F)             ; STMFD sp!, {r0-r5, lr}
    (emit-lit 4 #x17E00100)         ; GICC base
    (emit-ldr 0 4 #x0C)             ; r0 = GICC_IAR
    (emit-lit 2 log11)
    (emit-ldr 3 2 #x3C)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x3C)             ; log11[+0x3C] = irq_count
    (emit-cmp-imm 0 #x2F)
    (let ((bne-psc1 *emit-pc*))
      (declare (type u32 bne-psc1))
      (emit-w 0)
      (emit-lit 3 #x10401044)
      (emit-mov 5 1)
      (emit-str 5 3 0)              ; clear P3D IRQ latch bit 5 + SPI #x2F
      (emit-str 0 2 #x30)           ; log11[+0x30] = #x2F
      (let ((b-eoi1 *emit-pc*))
        (declare (type u32 b-eoi1))
        (emit-w 0)
        (let ((psc1-pc *emit-pc*))
          (declare (type u32 psc1-pc))
          (let ((saved *emit-pc*))
            (declare (type u32 saved))
            (setq *emit-pc* bne-psc1) (emit-bne psc1-pc)
            (setq *emit-pc* saved))
          (emit-cmp-imm 0 #x2D)
          (let ((bne-ppf *emit-pc*))
            (declare (type u32 bne-ppf))
            (emit-w 0)
            (emit-lit 3 #x1040002C)
            (emit-mov 5 0)
            (emit-str 5 3 0)        ; clear PSC1 IRQ latch bit 1 + SPI #x2D
            (emit-str 0 2 #x34)     ; log11[+0x34] = #x2D
            (let ((b-eoi2 *emit-pc*))
              (declare (type u32 b-eoi2))
              (emit-w 0)
              (let ((ppf-pc *emit-pc*))
                (declare (type u32 ppf-pc))
                (let ((saved *emit-pc*))
                  (declare (type u32 saved))
                  (setq *emit-pc* bne-ppf) (emit-bne ppf-pc)
                  (setq *emit-pc* saved))
                (emit-cmp-imm 0 #x2E)
                (let ((bne-eoi *emit-pc*))
                  (declare (type u32 bne-eoi))
                  (emit-w 0)
                  (emit-lit 3 #x10400C18)
                  (emit-mov 5 0)
                  (emit-str 5 3 0)  ; clear PPF IRQ latch bit 4 + SPI #x2E
                  (emit-str 0 2 #x38) ; log11[+0x38] = #x2E
                  (let ((eoi-pc *emit-pc*))
                    (declare (type u32 eoi-pc))
                    (let ((saved *emit-pc*))
                      (declare (type u32 saved))
                      (setq *emit-pc* b-eoi1) (emit-b eoi-pc)
                      (setq *emit-pc* b-eoi2) (emit-b eoi-pc)
                      (setq *emit-pc* bne-eoi) (emit-bne eoi-pc)
                      (setq *emit-pc* saved))
                    (emit-str 0 4 #x10) ; GICC_EOIR = r0
                    (emit-w #xE8BD403F) ; LDMFD sp!, {r0-r5, lr}
                    (emit-w #xE25EF004))))))))) ; SUBS pc, lr, #4

    ;; =======================================================================
    ;; 4) Assemble ARM11 Secondary Cores 1, 2, 3 in AXI WRAM
    ;; =======================================================================
    (setq c1-park (emit-secondary-core #x1FF81800 #x1FF81980 4))
    (setq c2-park (emit-secondary-core #x1FF81A00 #x1FF81B80 5))
    (setq c3-park (emit-secondary-core #x1FF81C00 #x1FF81D80 6))

    ;; =======================================================================
    ;; 5) Assemble ARM11 Core 0 Master Program (#x1FF80000, lit #x1FF80800)
    ;; =======================================================================
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80800)
    (emit-lit 8  shared)            ; r8  = #x1FF81000 (SMP4 shared block)
    (emit-lit 10 #x17E00100)        ; r10 = GICC base

    ;; --- Phase A: 4-Core ARM11 MPCore SMP (B91) ---
    (emit-mrc-p15 1 0 0 5)          ; r1 = MPIDR (0)
    (emit-lit 4 #x17E00000)         ; SCU base
    (emit-mov 0 1)
    (emit-str 0 4 #x00)             ; SCU_CTRL = 1
    (emit-ldr 0 4 #x04)             ; SCU_CONFIG -> 3 (4 CPUs)
    (emit-str 0 8 #x08)             ; shared[+0x08] = 3
    (emit-ldr 0 4 #x00)             ; SCU_CTRL -> 1
    (emit-str 0 8 #x0C)             ; shared[+0x0C] = 1
    (emit-init-stack-and-log)
    (emit-priv-timer-wfi)
    (emit-mov-lsl-imm 3 4 0)        ; r3 = #x1D
    ;; Power on Cores 2 & 3 via PDN_LGR_CPU_CNT2/3 & broadcast SGI #3 to Cores 1..3
    (emit-lit 4 #x10141300)
    (emit-mov 0 1)
    (emit-strb 0 4 #x12)            ; PDN_LGR_CPU_CNT2 = 1 -> #x31
    (emit-strb 0 4 #x13)            ; PDN_LGR_CPU_CNT3 = 1 -> #x31
    (emit-lit 4 #x17E01F00)         ; GICD_SGIR
    (emit-lit 0 #x01000003)         ; filter=1 (all other CPUs), SGI #3
    (emit-str 0 4 0)                ; Wakes Cores 1, 2, 3 from WFI
    ;; Join 4-core LDREX/STREX atomic barrier
    (emit-4core-barrier)
    ;; Collect all 3 completion SGIs from Cores 1..3 (#x0404, #x0805, #x0C06)
    (emit-mov 6 0)
    (emit-lit 7 1023)
    (let ((sgi-loop *emit-pc*))
      (declare (type u32 sgi-loop))
      (emit-ldr 3 10 #x0C)
      (emit-cmp-reg 3 7)
      (emit-beq sgi-loop)
      (emit-str 3 10 #x10)
      (emit-mov-lsr-imm 0 3 10)
      (emit-and-imm 0 0 3)
      (emit-add-imm 9 8 #x4C)
      (emit-str-idx4 3 9 0)
      (emit-add-imm 6 6 1)
      (emit-cmp-imm 6 3)
      (emit-bne sgi-loop))

    ;; --- Phase B: Core 0 VFPv2 + CP15 MMU + DABT + SVC/UND/Thumb-1 (B92/B93) ---
    (emit-lit 11 log11)             ; r11 = log11 (#x1FF81200)
    ;; Enable VFPv2 (CPACR + FPEXC.EN)
    (emit-lit 0 #x00F00000)
    (emit-mcr-p15 0 1 0 2)          ; CPACR
    (emit-lit 0 #x40000000)
    (emit-vmsr-fpexc 0)             ; FPEXC.EN = 1
    ;; Enable CP15 VMSA MMU + ASID #x5A + DACR #x07 + HIVECS (#xFFFF0000)
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)          ; TTBCR = 0
    (emit-lit 0 ttbr0)
    (emit-mcr-p15 0 2 0 0)          ; TTBR0 = #x20000000
    (emit-mov 0 #x07)
    (emit-mcr-p15 0 3 0 0)          ; DACR = #x07 (Dom0=Mgr, Dom1=Client, Dom2=NoAccess)
    (emit-lit 0 #x0000955A)
    (emit-mcr-p15 0 13 0 1)         ; CONTEXTIDR = #x0000955A
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)          ; TLBIALL
    (emit-lit 0 #x00052079)         ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)
    (emit-mrc-p15 0 13 0 1)
    (emit-str 0 11 #x00)            ; log11[+0x00] = #x0000955A

    ;; L1 Section & L2 Small Page virtual alias verification
    (emit-lit 4 (+ sec-alias-va #x100))
    (emit-lit 5 (+ sec-alias-pa #x100))
    (emit-lit 0 #x95A11A50)
    (emit-str 0 4 0)
    (emit-ldr 1 5 0)
    (emit-str 1 11 #x04)            ; log11[+0x04] = #x95A11A50
    (emit-lit 4 (+ l2-alias-va #x40))
    (emit-lit 5 (+ l2-alias-pa #x40))
    (emit-lit 0 #x9522CAFE)
    (emit-str 0 4 0)
    (emit-ldr 1 5 0)
    (emit-str 1 11 #x08)            ; log11[+0x08] = #x9522CAFE

    ;; DABT #1 (Unmapped L1 Section Read -> recovers #x95DAB701)
    (emit-lit 4 dabt1-va)
    (emit-ldr 0 4 0)
    (emit-str 0 11 #x0C)            ; log11[+0x0C] = #x95DAB701
    ;; DABT #2 (Domain-2 L1 Section Write -> upgrades DACR to #x17 & writes #x95D0AA22)
    (emit-lit 4 dabt2-va)
    (emit-lit 0 #x95D0AA22)
    (emit-str 0 4 0)
    (emit-lit 5 dabt2-pa)
    (emit-ldr 1 5 0)
    (emit-str 1 11 #x24)            ; log11[+0x24] = #x95D0AA22
    (emit-mrc-p15 0 3 0 0)
    (emit-str 0 11 #x28)            ; log11[+0x28] = #x00000017

    ;; High Vector SVC #0x95 + UND (#xE7F000F0) + Thumb-1 interworking (System mode #xDF)
    (emit-lit 0 #x5C950000)
    (emit-svc #x95)
    (emit-str 0 11 #x78)            ; log11[+0x78] = #x5C950001
    (emit-w #xE7F000F0)             ; UDF #0 -> UND handler logs +0x7C/#xE7F000F0, +0x80/#x1B
    (emit-lit 1 (+ thumb-fn 1))
    (emit-blx-r 1)
    (emit-str 0 11 #x84)            ; log11[+0x84] = #x00004A95
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x3F)
    (emit-str 2 11 #x88)            ; log11[+0x88] = #x0000001F (System mode, T=0)

    ;; Live VFPv2 FP32 & FP64 arithmetic (FMACS / FSQRTS / FDIVD)
    (emit-lit 0 #x3FC00000)         ; 1.5f
    (emit-lit 1 #x40200000)         ; 2.5f
    (emit-lit 2 #x40500000)         ; 3.25f
    (emit-vmov-s-from-r 0 0)
    (emit-vmov-s-from-r 1 1)
    (emit-vmov-s-from-r 2 2)
    (emit-vmla-f32 2 0 1)           ; 3.25f + 1.5f*2.5f = 7.0f (#x40E00000)
    (emit-vmov-r-from-s 0 2)
    (emit-str 0 11 #x60)            ; log11[+0x60] = #x40E00000
    (emit-lit 0 #x41A20000)         ; 20.25f
    (emit-vmov-s-from-r 3 0)
    (emit-vsqrt-f32 4 3)            ; 4.5f (#x40900000)
    (emit-vmov-r-from-s 0 4)
    (emit-str 0 11 #x64)            ; log11[+0x64] = #x40900000
    (emit-mov 0 0)
    (emit-lit 1 #x3FF00000)         ; 1.0
    (emit-vmov-d-from-rr 4 0 1)
    (emit-lit 1 #x40080000)         ; 3.0
    (emit-vmov-d-from-rr 5 0 1)
    (emit-vdiv-f64 6 4 5)           ; 1.0 / 3.0 = #x3FD55555_55555555
    (emit-vmov-rr-from-d 0 1 6)
    (emit-str 0 11 #x68)            ; log11[+0x68] = #x55555555
    (emit-str 1 11 #x6C)            ; log11[+0x6C] = #x3FD55555

    ;; --- Phase C: Unmask IRQs (#x5F) -> PICA200 + PSC1 + PPF (B92) ---
    (emit-msr-cpsr-c #x5F)          ; System mode, FIQ masked, IRQ UNMASKED
    ;; PICA200 Command List A+B -> live P3D IRQ (SPI #x2F)
    (emit-lit 4 #x10401800)
    (emit-mov 0 pica-n)
    (emit-str 0 4 #xE0)
    (emit-lit 0 (ash pica-lista -3))
    (emit-str 0 4 #xE8)
    (emit-mov 0 1)
    (emit-str 0 4 #xF0)
    (emit-lit 4 #x10401000)
    (emit-ldr 0 4 (* #x041 4))      ; viewport half-width (#x0032F000)
    (emit-str 0 11 #x40)
    (emit-ldr 0 4 (* #x11D 4))      ; color FB addr (#x03000000)
    (emit-str 0 11 #x44)
    (emit-ldr 0 4 (* #x020 4))      ; IRQ_COMPARE (#x00000095)
    (emit-str 0 11 #x48)

    ;; PSC1 MemoryFill (8x8 RGBA8 #xA86C58FF) -> live SPI #x2D
    (emit-lit 4 #x10400000)
    (emit-lit 0 (ash psc1-buf -3))
    (emit-str 0 4 #x20)
    (emit-lit 0 (ash (+ psc1-buf 256) -3))
    (emit-str 0 4 #x24)
    (emit-lit 0 #xA86C58FF)
    (emit-str 0 4 #x28)
    (emit-lit 0 #x00000201)
    (emit-str 0 4 #x2C)
    (emit-lit 5 psc1-buf)
    (emit-ldr 0 5 #x00) (emit-str 0 11 #x4C)
    (emit-ldr 0 5 #xFC) (emit-str 0 11 #x50)

    ;; PPF DisplayTransfer (8x8 linear RGBA8->RGB565 #xAB6BAB6B into VRAM) -> live SPI #x2E
    (emit-lit 4 #x10400C00)
    (emit-lit 0 (ash psc1-buf -3))     (emit-str 0 4 #x00)
    (emit-lit 0 (ash ppf-vram-dst -3)) (emit-str 0 4 #x04)
    (emit-lit 0 #x00080008)            (emit-str 0 4 #x08)
    (emit-str 0 4 #x0C)
    (emit-lit 0 #x00002022)            (emit-str 0 4 #x10)
    (emit-mov 0 1)                     (emit-str 0 4 #x18)
    (emit-lit 5 ppf-vram-dst)
    (emit-ldr 0 5 #x00) (emit-str 0 11 #x54)
    (emit-ldr 0 5 #x7C) (emit-str 0 11 #x58)
    (emit-ldr 0 5 #x80) (emit-str 0 11 #x5C)

    ;; Mask IRQs back (#xDF) for polled/WFI GIC acks on L2C/CAM/IR/DSP/PXI
    (emit-msr-cpsr-c #xDF)

    ;; --- Phase D: L2C-310 + CAM + IR + CTRCARD + Live CEVA DSP (B94/B90) ---
    ;; 1) L2C-310 (#x17E10000) -> GIC SPI #x76
    (emit-lit 4 #x17E10000)
    (emit-ldr 1 4 #x000) (emit-str 1 11 #x8C) ; CACHE_ID = #x410000C8
    (emit-ldr 1 4 #x004) (emit-str 1 11 #x90) ; CACHE_TYPE = #x1C100100
    (emit-lit 1 #x00020000) (emit-str 1 4 #x104)
    (emit-lit 1 #x00000111) (emit-str 1 4 #x108)
    (emit-lit 1 #x00000121) (emit-str 1 4 #x10C)
    (emit-lit 1 #x30000007) (emit-str 1 4 #xF60)
    (emit-mov 1 3)          (emit-str 1 4 #xF80)
    (emit-mov 1 1)          (emit-str 1 4 #x100)
    (emit-mov 1 1)          (emit-str 1 4 #x214)
    (emit-mov 1 5)          (emit-str 1 4 #x208)
    (emit-mov 1 1)          (emit-str 1 4 #x200)
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 4 #x210) ; EV_VAL0 saturate -> SPI #x76
    (emit-ldr 1 4 #x218) (emit-str 1 11 #x94)    ; INT_MASK_STAT = 1
    (emit-ldr 2 10 #x0C) (emit-str 2 11 #x98)    ; GICC_IAR = #x76
    (emit-mov 1 1)       (emit-str 1 4 #x220)    ; INT_CLR = 1
    (emit-str 2 10 #x10)                         ; GICC_EOIR = #x76
    (emit-ldr 1 4 #x21C) (emit-str 1 11 #x9C)    ; INT_RAW = 0

    ;; 2) CAM (#x10205000) -> GIC SPI #x4E, drain 4 pixels
    (emit-lit 4 #x10205000)
    (emit-lit 1 #x00100020) (emit-str 1 4 #x010)
    (emit-lit 1 #x00EF013F) (emit-str 1 4 #x014)
    (emit-lit 1 #x81000002) (emit-str 1 4 #x000) ; CAM_MCNT=#x0002, CAM_CNT=#x8100 -> SPI #x4E
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #xA0) ; #x89000022
    (emit-ldr 2 10 #x0C)    (emit-str 2 11 #xA4) ; GICC_IAR = #x4E
    (emit-ldr 5 4 #x004)
    (emit-ldr 6 4 #x004)
    (emit-ldr 7 4 #x004)
    (emit-ldr 8 4 #x004)
    (emit-str 2 10 #x10)
    (emit-str 5 11 #xA8)                         ; #xCA009501
    (emit-str 8 11 #xAC)                         ; #xCA009504
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #xB0) ; #x81000022

    ;; 3) IR (#x1014B000) loopback -> GIC SPI #x6D, #x3C2B1A95
    (emit-lit 4 #x1014B000)
    (emit-mov 1 #x73)       (emit-str 1 4 #x00C)
    (emit-lit 1 #x00000103) (emit-str 1 4 #x000)
    (emit-mov 1 #x95)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x1A)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x2B)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x3C)       (emit-strb 1 4 #x008)
    (emit-ldr 1 4 #x004)    (emit-str 1 11 #xB4) ; #x80000405
    (emit-ldr 2 10 #x0C)    (emit-str 2 11 #xB8) ; GICC_IAR = #x6D
    (emit-ldrb 5 4 #x008)
    (emit-ldrb 6 4 #x008) (emit-orr-lsl 5 5 6 8)
    (emit-ldrb 6 4 #x008) (emit-orr-lsl 5 5 6 16)
    (emit-ldrb 6 4 #x008) (emit-orr-lsl 5 5 6 24)
    (emit-str 2 10 #x10)
    (emit-mov 1 0)          (emit-str 1 4 #x000)
    (emit-str 5 11 #xBC)                         ; #x3C2B1A95

    ;; 4) CTRCARD (#x10164000) Chip-ID #x82000000 -> #xC2FA9401
    (emit-lit 4 #x10164000)
    (emit-lit 1 #x82000000) (emit-str 1 4 #x020)
    (emit-mov 1 0)          (emit-str 1 4 #x024)
    (emit-lit 1 #x80000000) (emit-str 1 4 #x000)
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #xC0) ; DRQ = #x08000000
    (emit-ldr 7 4 #x030)    (emit-str 7 11 #xC4) ; r7 = #xC2FA9401

    ;; 5) Live CEVA XpertTeak DSP APBP (#x10103000, #x95D5 -> GIC SPI #x4A)
    (emit-lit 4 #x10103000)
    (emit-lit 1 #x000095D5) (emit-strh 1 4 #x20) ; DSP_PCOM0 = #x95D5
    (emit-mov 1 #x05)       (emit-strh 1 4 #x10) ; DSP_PSEM = bits 0 & 2
    (emit-lit 1 #x0000FFFB) (emit-strh 1 4 #x14) ; DSP_PMASK = unmask bit 2
    (emit-lit 1 #x00000202) (emit-strh 1 4 #x08) ; DSP_PCFG: release reset + REP0 IRQ_EN
    (emit-wfi)                                   ; wake on live CEVA DSP doorbell -> SPI #x4A
    (emit-ldr 3 10 #x0C)    (emit-str 3 11 #xC8) ; log11[+0xC8] = #x4A
    (emit-ldrh 1 4 #x0C)    (emit-str 1 11 #xCC) ; log11[+0xCC] = DSP_PSTS
    (emit-ldrh 9 4 #x24)    (emit-str 9 11 #xD0) ; log11[+0xD0] = DSP_PREP0 (#x95D5)
    (emit-mov 1 #x04)       (emit-strh 1 4 #x18) ; DSP_PCLEAR bit 2 -> deassert SPI #x4A
    (emit-str 3 10 #x10)                         ; GICC_EOIR = #x4A

    ;; --- Phase E: PXI11->9 Kick -> ARM9 Full Pipeline -> WFI SPI #x50 -> Verify ---
    (emit-lit 4 #x10163000)
    (emit-lit 1 #x00008000) (emit-str 1 4 #x004) ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x9500CAFE) (emit-str 1 4 #x008) ; word 0 = request token
    (emit-lit 1 fcram-crypto) (emit-str 1 4 #x008) ; word 1 = fcram-crypto
    (emit-lit 1 fcram-xdma) (emit-str 1 4 #x008) ; word 2 = fcram-xdma
    (emit-str 7 4 #x008)                         ; word 3 = CTRCARD Chip ID (#xC2FA9401)
    (emit-lit 1 #xA0009500) (emit-str 1 4 #x000) ; PXI_SYNC11 -> ARM9 IRQ9 #12, sync #x95
    (emit-wfi)                                   ; halt until ARM9 replies via SPI #x50

    ;; Wake on GIC SPI #x50, ack, pop 4-word PXI9->11 reply
    (emit-ldr 3 10 #x0C)    (emit-str 3 11 #xD4) ; log11[+0xD4] = #x50
    (emit-str 3 10 #x10)
    (emit-ldrb 1 4 #x00)    (emit-str 1 11 #xD8) ; log11[+0xD8] = #x95
    (emit-ldr 1 4 #x0C)     (emit-str 1 11 #xDC) ; log11[+0xDC] = #x9500ACE9 (ack)
    (emit-ldr 5 4 #x0C)     (emit-str 5 11 #xE0) ; log11[+0xE0] = #x874D6191 (AES-CTR C1[0])
    (emit-ldr 6 4 #x0C)     (emit-str 6 11 #xE4) ; log11[+0xE4] = #x46A1ED08 (SHA-1 H0)
    (emit-ldr 7 4 #x0C)     (emit-str 7 11 #xE8) ; log11[+0xE8] = #x2DA7E104 (Keyslot AES CT0)

    ;; Live on-CPU XOR summary check over FCRAM crypto + SHA-1 + XDMA + Keyslot AES + DSP
    (emit-mov 8 0)
    (emit-lit 2 #x9500ACE9) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-lit 2 #x000095D5) (emit-eor 1 9 2) (emit-orr 8 8 1)
    (emit-lit 9 fcram-crypto)
    (emit-ldr 1 9 #x00) (emit-eor 2 1 5) (emit-orr 8 8 2)
    (emit-lit 2 #x874D6191) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x10) (emit-lit 2 #x9806F66B) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x40) (emit-eor 2 1 6) (emit-orr 8 8 2)
    (emit-lit 2 #x46A1ED08) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x50) (emit-lit 2 #xFE0FCDF1) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-lit 9 fcram-xdma)
    (emit-ldr 1 9 #x00) (emit-lit 2 #x945E0100) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x04) (emit-lit 2 #x945E0104) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x08) (emit-lit 2 #xC2FA9401) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x0C) (emit-lit 2 #x94D0A001) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x20) (emit-eor 2 1 7) (emit-orr 8 8 2)
    (emit-lit 2 #x2DA7E104) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x24) (emit-lit 2 #xED58D4C1) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x28) (emit-lit 2 #x47CF8582) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-ldr 1 9 #x2C) (emit-lit 2 #x00CE2D9E) (emit-eor 1 1 2) (emit-orr 8 8 1)
    (emit-str 8 11 #xEC)            ; log11[+0xEC] = 0 on bit-for-bit match

    (setq c0-park *emit-pc*)
    (emit-park)

    ;; =======================================================================
    ;; 6) Assemble Live ARM946E-S Program (#x00000100 ITCM, lit #x00000A00)
    ;; =======================================================================
    (setq *emit-arm9* 1 *emit-pc* #x00000100 *emit-lit* #x00000A00)
    (emit-lit 0  #x10008000)        ; r0  = PXI9 base
    (emit-lit 10 #x10001000)        ; r10 = IRQ9 base
    (emit-lit 11 log9)              ; r11 = log9 (#x08002000)

    ;; 1) Woke on IRQ9 #12: ack IF, read PXI_SYNC9, pop 4-word request
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x00) (emit-str 3 10 #x04)
    (emit-ldrb 2 0 #x00) (emit-str 2 11 #x04) ; #x95
    (emit-ldr 1 0 #x0C)  (emit-str 1 11 #x08) ; #x9500CAFE
    (emit-ldr 9 0 #x0C)  (emit-str 9 11 #x0C) ; r9 = fcram-crypto (#x20009000)
    (emit-ldr 12 0 #x0C)                      ; r12 = fcram-xdma (#x2000A000)
    (emit-ldr 5 0 #x0C)                       ; r5 = CTRCARD Chip ID (#xC2FA9401)

    ;; 2) Configure ARM946E-S CP15 MPU Regions 0..3 + ITCM + DTCM + HIVECS
    (emit-lit 1 #x0000003F) (emit-mcr-p15 1 6 0 0) ; Region 0: 4 GiB bg
    (emit-lit 1 #x0000001D) (emit-mcr-p15 1 6 1 0) ; Region 1: ITCM 32 KiB
    (emit-lit 1 #xFFF0001B) (emit-mcr-p15 1 6 2 0) ; Region 2: DTCM 16 KiB
    (emit-lit 1 #xFFFF001F) (emit-mcr-p15 1 6 3 0) ; Region 3: Boot9 64 KiB
    (emit-lit 1 #x00005333)
    (emit-mcr-p15 1 5 0 2)                         ; Extended Data AP
    (emit-mcr-p15 1 5 0 3)                         ; Extended Inst AP
    (emit-lit 1 #x00052079) (emit-mcr-p15 1 1 0 0) ; ITCM | DTCM | HIVECS | MPU
    (emit-mrc-p15 1 1 0 0)  (emit-str 1 11 #x10)

    ;; 3) Verify Boot9 RO, ITCM mirror, DTCM, and SMP4 shared AXI WRAM barrier
    (emit-lit 1 #xFFFF0040) (emit-ldr 2 1 0) (emit-str 2 11 #x14) ; #xB0079095
    (emit-lit 1 #x01FFA000) (emit-lit 2 #x9517C0DE) (emit-str 2 1 0)
    (emit-lit 1 #x00002000) (emit-ldr 2 1 0) (emit-str 2 11 #x18) ; #x9517C0DE
    (emit-lit 1 #xFFF00100) (emit-lit 2 #x95D7C0DE) (emit-str 2 1 0)
    (emit-ldr 2 1 0) (emit-str 2 11 #x1C)                         ; #x95D7C0DE
    (emit-lit 8 shared)
    (emit-ldr 1 8 #x00) (emit-str 1 8 #x60)                       ; barrier_count = 4
    (emit-ldr 2 8 #x04) (emit-str 2 8 #x64)                       ; core_mask = #xF
    (emit-lit 3 #xA9950000) (emit-orr 3 3 1) (emit-str 3 8 #x68)  ; #xA9950004

    ;; 4) Hardware AES-128-CTR (NIST SP 800-38A F.5.1, slot #x11, 2 blocks) -> SHA-1
    (emit-lit 4 #x10009000)
    (emit-mov 2 #x91) (emit-strb 2 4 #x011)
    (emit-lit 2 #x2B7E1516) (emit-str 2 4 #x100)
    (emit-lit 2 #x28AED2A6) (emit-str 2 4 #x100)
    (emit-lit 2 #xABF71588) (emit-str 2 4 #x100)
    (emit-lit 2 #x09CF4F3C) (emit-str 2 4 #x100)
    (emit-mov 2 #x11) (emit-strb 2 4 #x010)
    (emit-lit 2 #xF0F1F2F3) (emit-str 2 4 #x020)
    (emit-lit 2 #xF4F5F6F7) (emit-str 2 4 #x024)
    (emit-lit 2 #xF8F9FAFB) (emit-str 2 4 #x028)
    (emit-lit 2 #xFCFDFEFF) (emit-str 2 4 #x02C)
    (emit-lit 2 #x00020000) (emit-str 2 4 #x004)
    (emit-lit 2 #xD0C00C00) (emit-str 2 4 #x000)
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 4 #x008)
    (emit-lit 2 #x2E409F96) (emit-str 2 4 #x008)
    (emit-lit 2 #xE93D7E11) (emit-str 2 4 #x008)
    (emit-lit 2 #x7393172A) (emit-str 2 4 #x008)
    (emit-lit 2 #xAE2D8A57) (emit-str 2 4 #x008)
    (emit-lit 2 #x1E03AC9C) (emit-str 2 4 #x008)
    (emit-lit 2 #x9EB76FAC) (emit-str 2 4 #x008)
    (emit-lit 2 #x45AF8E51) (emit-str 2 4 #x008)
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x20) (emit-str 3 10 #x04) ; IRQ9 #15
    (emit-ldr 2 4 #x02C) (emit-str 2 11 #x24)                      ; CTR[3] = #xFCFE0001
    ;; Stream 8 CTR ciphertext words to fcram-crypto +0x00..+0x1C & live SHA-1 (#x1000A000)
    (emit-lit 6 #x1000A000)
    (emit-mov 1 #x2D) (emit-str 1 6 #x000)
    (dotimes (i 8)
      (emit-ldr 2 4 #x00C)
      (emit-str 2 9 (* i 4))
      (emit-str 2 6 #x080))
    (emit-mov 1 #x2E) (emit-str 1 6 #x000)                         ; SHA-1 FINAL -> IRQ9 #21
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x28) (emit-str 3 10 #x04) ; #x00200000
    (dotimes (i 5)
      (emit-ldr 2 6 (+ #x040 (* i 4)))
      (emit-str 2 9 (+ #x040 (* i 4))))

    ;; 5) Hardware AES-128-CCM Encrypt + Decrypt + MAC_VALID Verify
    (emit-lit 2 #x11223344) (emit-str 2 4 #x020)
    (emit-lit 2 #x55667788) (emit-str 2 4 #x024)
    (emit-lit 2 #x99AABBCC) (emit-str 2 4 #x028)
    (emit-mov 2 0)          (emit-str 2 4 #x02C)
    (emit-lit 2 #x00010001) (emit-str 2 4 #x004)
    (emit-lit 2 #xC8070C00) (emit-str 2 4 #x000)
    (emit-lit 2 #xA1A2A3A4) (emit-str 2 4 #x008)
    (emit-lit 2 #xB1B2B3B4) (emit-str 2 4 #x008)
    (emit-lit 2 #xC1C2C3C4) (emit-str 2 4 #x008)
    (emit-lit 2 #xD1D2D3D4) (emit-str 2 4 #x008)
    (emit-lit 2 #x10203040) (emit-str 2 4 #x008)
    (emit-lit 2 #x50607080) (emit-str 2 4 #x008)
    (emit-lit 2 #x90A0B0C0) (emit-str 2 4 #x008)
    (emit-lit 2 #xD0E0F095) (emit-str 2 4 #x008)
    (emit-ldr 3 10 #x04) (emit-str 3 10 #x04)
    (dotimes (i 8)
      (emit-ldr 2 4 #x00C)
      (emit-str 2 9 (+ #x020 (* i 4))))
    ;; CCM Decrypt & MAC Verify
    (emit-lit 2 #x11223344) (emit-str 2 4 #x020)
    (emit-lit 2 #x55667788) (emit-str 2 4 #x024)
    (emit-lit 2 #x99AABBCC) (emit-str 2 4 #x028)
    (emit-mov 2 0)          (emit-str 2 4 #x02C)
    (dotimes (i 4)
      (emit-ldr 2 9 (+ #x030 (* i 4)))
      (emit-str 2 4 (+ #x030 (* i 4))))
    (emit-lit 2 #x00010001) (emit-str 2 4 #x004)
    (emit-lit 2 #xC0070C00) (emit-str 2 4 #x000)
    (emit-lit 2 #xA1A2A3A4) (emit-str 2 4 #x008)
    (emit-lit 2 #xB1B2B3B4) (emit-str 2 4 #x008)
    (emit-lit 2 #xC1C2C3C4) (emit-str 2 4 #x008)
    (emit-lit 2 #xD1D2D3D4) (emit-str 2 4 #x008)
    (dotimes (i 4)
      (emit-ldr 2 9 (+ #x020 (* i 4)))
      (emit-str 2 4 #x008))
    (emit-ldr 3 10 #x04) (emit-str 3 10 #x04)
    (emit-ldr 2 4 #x000) (emit-lit 3 #x00200000) (emit-and 2 2 3) (emit-str 2 11 #x2C)
    (emit-mov 8 0)
    (emit-ldr 2 4 #x00C) (emit-lit 3 #x10203040) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-lit 3 #x50607080) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-lit 3 #x90A0B0C0) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-lit 3 #xD0E0F095) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-str 8 11 #x30)

    ;; 6) NTRCARD (#x10004000): Chip-ID (#x90) + 2 ROM reads (#xB7 @ +0x200, +0x204) + IRQ9 #23
    (emit-lit 4 #x10004000)
    (emit-lit 1 #x0000C000) (emit-str 1 4 #x000)
    (emit-mov 1 #x90)       (emit-str 1 4 #x008)
    (emit-mov 1 0)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x80000000) (emit-str 1 4 #x004)
    (emit-ldr 6 4 #x010)    (emit-str 6 11 #x34) ; #xC2FA9401
    (emit-ldr 1 10 #x04)    (emit-str 1 11 #x38) (emit-str 1 10 #x04) ; #x00800000
    (emit-lit 1 #x020000B7) (emit-str 1 4 #x008)
    (emit-mov 1 0)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x87000000) (emit-str 1 4 #x004)
    (emit-ldr 7 4 #x010)    (emit-str 7 11 #x3C) ; r7 = #x945E0100
    (emit-ldr 1 10 #x04)    (emit-str 1 10 #x04)
    (emit-lit 1 #x020000B7) (emit-str 1 4 #x008)
    (emit-mov 1 4)          (emit-str 1 4 #x00C)
    (emit-lit 1 #x87000000) (emit-str 1 4 #x004)
    (emit-ldr 8 4 #x010)    (emit-str 8 11 #x40) ; r8 = #x945E0104
    (emit-ldr 1 10 #x04)    (emit-str 1 10 #x04)

    ;; 7) PL330 XDMA (#x1000C000): copy 4 words WRAM #x08001100 -> FCRAM #x2000A000 + IRQ9 #28
    (emit-lit 4 xdma-mc)
    (emit-lit 1 #x110000BC) (emit-str 1 4 #x000)
    (emit-lit 1 #x02BC0800) (emit-str 1 4 #x004)
    (emit-lit 1 #x2000A000) (emit-str 1 4 #x008)
    (emit-lit 1 #x403501BC) (emit-str 1 4 #x00C)
    (emit-lit 1 #x0804000D) (emit-str 1 4 #x010)
    (emit-lit 1 #x00001834) (emit-str 1 4 #x014)
    (emit-lit 4 xdma-src)
    (emit-str 7 4 #x000)                         ; #x945E0100
    (emit-str 8 4 #x004)                         ; #x945E0104
    (emit-str 5 4 #x008)                         ; #xC2FA9401
    (emit-lit 1 #x94D0A001) (emit-str 1 4 #x00C)
    (emit-lit 4 #x1000C000)
    (emit-ldr 1 4 #xE00)    (emit-str 1 11 #x44) ; CR0 = #x00038171
    (emit-ldr 1 4 #xE0C)    (emit-str 1 11 #x48) ; CR3 = #x000000FF
    (emit-mov 1 8)          (emit-str 1 4 #x020) ; INTEN = bit 3
    (emit-lit 1 #x02A00000) (emit-str 1 4 #xD08) ; DBGINST0 DMAGO ch=2
    (emit-lit 1 xdma-mc)    (emit-str 1 4 #xD0C)
    (emit-mov 1 0)          (emit-str 1 4 #xD04) ; DBGCMD = 0 -> IRQ9 #28
    (emit-ldr 1 4 #x024)    (emit-str 1 11 #x4C) ; INT_EVENT_RIS = #x08
    (emit-mov 1 8)          (emit-str 1 4 #x02C) ; INTCLR = #x08
    (emit-ldr 1 10 #x04)    (emit-str 1 11 #x50) (emit-str 1 10 #x04) ; #x10000000

    ;; 8) 3DS Keyslot Scrambler (slot #x2C) + AES-128-ECB enc/dec round-trip
    (emit-lit 4 #x10009000)
    (emit-lit 1 #x0000AC2C) (emit-str 1 4 #x010)
    (emit-lit 1 #x01234567) (emit-str 1 4 #x104)
    (emit-lit 1 #x89ABCDEF) (emit-str 1 4 #x104)
    (emit-lit 1 #xFEDCBA98) (emit-str 1 4 #x104)
    (emit-lit 1 #x76543210) (emit-str 1 4 #x104)
    (emit-lit 1 #x94001122) (emit-str 1 4 #x108)
    (emit-lit 1 #x33445566) (emit-str 1 4 #x108)
    (emit-lit 1 #x778899AA) (emit-str 1 4 #x108)
    (emit-lit 1 #xBBCCDDEE) (emit-str 1 4 #x108)
    (emit-lit 1 #x00010000) (emit-str 1 4 #x004)
    (emit-lit 1 #xF8C00C00) (emit-str 1 4 #x000) ; ECB encrypt
    (dotimes (i 4)
      (emit-ldr 1 12 (* i 4))
      (emit-str 1 4 #x008))
    (emit-ldr 1 10 #x04) (emit-str 1 11 #x54) (emit-str 1 10 #x04) ; IRQ9 #15
    (emit-ldr 6 4 #x00C) (emit-str 6 12 #x020)   ; r6 = CT0 (#x2DA7E104)
    (emit-ldr 1 4 #x00C) (emit-str 1 12 #x024)
    (emit-ldr 1 4 #x00C) (emit-str 1 12 #x028)
    (emit-ldr 1 4 #x00C) (emit-str 1 12 #x02C)
    (emit-lit 1 #x00010000) (emit-str 1 4 #x004)
    (emit-lit 1 #xF0C00C00) (emit-str 1 4 #x000) ; ECB decrypt
    (dotimes (i 4)
      (emit-ldr 1 12 (+ #x020 (* i 4)))
      (emit-str 1 4 #x008))
    (emit-ldr 1 10 #x04) (emit-str 1 10 #x04)
    (emit-mov 8 0)
    (dotimes (i 4)
      (emit-ldr 1 4 #x00C)
      (emit-ldr 2 12 (* i 4))
      (emit-eor 1 1 2)
      (emit-orr 8 8 1))
    (emit-str 8 11 #x58)                         ; ECB round-trip diff = 0

    ;; 9) Send 4-word PXI9->11 reply & trigger PXI_SYNC9 -> ARM11 GIC SPI #x50
    (emit-lit 1 #x9500ACE9) (emit-str 1 0 #x008) ; word 0 = ack token
    (emit-ldr 1 9 #x000)    (emit-str 1 0 #x008) ; word 1 = AES-128-CTR C1[0]
    (emit-ldr 1 9 #x040)    (emit-str 1 0 #x008) ; word 2 = SHA-1 H0
    (emit-str 6 0 #x008)                         ; word 3 = Keyslot AES-ECB CT0
    (emit-lit 1 #xA0009500) (emit-str 1 0 #x000) ; PXI_SYNC9 -> SPI #x50

    (setq a9-park *emit-pc*)
    (emit-park)

    ;; =======================================================================
    ;; 7) Launch All 6 Processors in ONE Live lle-step Run
    ;; =======================================================================
    ;; Core 0 in System mode (#xDF, I=1) + banked SVC/ABT/IRQ stacks;
    ;; Cores 1..3 awake at WFI entry; ARM946E-S halted in WFI waiting for PXI_SYNC11;
    ;; CEVA XpertTeak DSP held in reset until Core 0 releases DSP_PCFG.
    (setf (arm-pc *arm11-0*) #x1FF80000 (arm-cpsr *arm11-0*) #xDF (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) #x1FF81800 (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) #x1FF81A00 (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) #x1FF81C00 (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    #x00000100 (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (arm-set-mode-r13 *arm11-0* +mode-svc+ #x1FFF2000)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ #x1FFF3000)
    (arm-set-mode-r13 *arm11-0* +mode-irq+ #x1FFF3800)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; Phase 1 (2 steps): Cores 1..3 enter WFI; Core 0 running; ARM9 halted
    (dotimes (i 2) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 0)
    (check-eq 2 (arm-halted *arm11-1*) 1)
    (check-eq 3 (arm-halted *arm11-2*) 1)
    (check-eq 4 (arm-halted *arm11-3*) 1)
    (check-eq 5 (arm-halted *arm9*)    1)

    ;; Phase 2 (+48 steps = 50 total): Core 0 PPI #x1D fired & SGI #3 woke Cores 1..3
    (dotimes (i 48) (lle-step))
    (check-eq 6 (lle-phys-read32 0 (+ shared #x40)) #x0000001D)
    (check-eq 7 (arm-halted *arm11-1*) 0)
    (check-eq 8 (arm-halted *arm11-2*) 0)
    (check-eq 9 (arm-halted *arm11-3*) 0)

    ;; Phase 3 (+2450 steps = 2500 total): all 6 processors complete full pipeline & park/stop
    (dotimes (i 2450) (lle-step))

    ;; =======================================================================
    ;; 8) Comprehensive 6-Processor Hardware Verification
    ;; =======================================================================
    ;; 8.1) All 6 processors executed live code & cleanly parked/stopped
    (check-eq 10 (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 11 (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 12 (if (> *lle-dsp-insns* insnsdsp-0) 1 0) 1)
    (check-eq 13 (arm-pc *arm11-0*) c0-park)
    (check-eq 14 (arm-pc *arm11-1*) c1-park)
    (check-eq 15 (arm-pc *arm11-2*) c2-park)
    (check-eq 16 (arm-pc *arm11-3*) c3-park)
    (check-eq 17 (arm-pc *arm9*)    a9-park)
    (check-eq 18 (arm-halted *arm11-0*) 0)
    (check-eq 19 (arm-halted *arm11-1*) 0)
    (check-eq 20 (arm-halted *arm11-2*) 0)
    (check-eq 21 (arm-halted *arm11-3*) 0)
    (check-eq 22 (arm-halted *arm9*)    0)
    (check-eq 23 (ceva-stop *dsp*)      1)

    ;; 8.2) 4-Core ARM11 MPCore SMP (B91)
    (check-eq 24 (lle-phys-read32 0 (+ shared #x00)) 4)
    (check-eq 25 (lle-phys-read32 0 (+ shared #x04)) #x0000000F)
    (check-eq 26 (lle-phys-read32 0 (+ shared #x08)) #x00000003)
    (check-eq 27 (lle-phys-read32 0 (+ shared #x0C)) #x00000001)
    (check-eq 28 (lle-phys-read8  0 #x10141312) #x31)
    (check-eq 29 (lle-phys-read8  0 #x10141313) #x31)
    (check-eq 30 (lle-phys-read32 0 (+ shared #x10)) #x95C0001D)
    (check-eq 31 (lle-phys-read32 0 (+ shared #x14)) #x95C10003)
    (check-eq 32 (lle-phys-read32 0 (+ shared #x18)) #x95C20003)
    (check-eq 33 (lle-phys-read32 0 (+ shared #x1C)) #x95C30003)
    (check-eq 34 (lle-phys-read32 0 (+ shared #x20)) #x1FF82000)
    (check-eq 35 (lle-phys-read32 0 (+ shared #x2C)) #x1FF82C00)
    (check-eq 36 (lle-phys-read32 0 (+ shared #x30)) #x57AC0000)
    (check-eq 37 (lle-phys-read32 0 (+ shared #x3C)) #x57AC0003)
    (check-eq 38 (lle-phys-read32 0 (+ shared #x40)) #x0000001D)
    (check-eq 39 (lle-phys-read32 0 (+ shared #x44)) #x0000001D)
    (check-eq 40 (lle-phys-read32 0 (+ shared #x48)) #x0000001D)
    (check-eq 41 (lle-phys-read32 0 (+ shared #x4C)) #x0000001D)
    (check-eq 42 (lle-phys-read32 0 (+ shared #x50)) #x00000404)
    (check-eq 43 (lle-phys-read32 0 (+ shared #x54)) #x00000805)
    (check-eq 44 (lle-phys-read32 0 (+ shared #x58)) #x00000C06)
    (check-eq 45 (lle-phys-read32 0 (+ shared #x60)) 4)
    (check-eq 46 (lle-phys-read32 0 (+ shared #x64)) #x0000000F)
    (check-eq 47 (lle-phys-read32 0 (+ shared #x68)) #xA9950004)

    ;; 8.3) Core 0 MMU + DABT + Exceptions + Thumb-1 + VFPv2 + PICA200 + PSC1/PPF (B92/B93)
    (check-eq 48 (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)
    (check-eq 49 (arm-vbase *arm11-0*) #xFFFF0000)
    (check-eq 50 (lle-phys-read32 0 (+ log11 #x00)) #x0000955A)
    (check-eq 51 (lle-phys-read32 0 (+ log11 #x04)) #x95A11A50)
    (check-eq 52 (lle-phys-read32 0 (+ log11 #x08)) #x9522CAFE)
    (check-eq 53 (lle-phys-read32 0 (+ log11 #x0C)) #x95DAB701)
    (check-eq 54 (lle-phys-read32 0 (+ log11 #x10)) 2)
    (check-eq 55 (lle-phys-read32 0 (+ log11 #x14)) #x00000005)
    (check-eq 56 (lle-phys-read32 0 (+ log11 #x18)) #xE1000000)
    (check-eq 57 (lle-phys-read32 0 (+ log11 #x1C)) #x00000829)
    (check-eq 58 (lle-phys-read32 0 (+ log11 #x20)) #xE2000000)
    (check-eq 59 (lle-phys-read32 0 (+ log11 #x24)) #x95D0AA22)
    (check-eq 60 (lle-phys-read32 0 (+ log11 #x28)) #x00000017)
    (check-eq 61 (lle-phys-read32 0 (+ log11 #x30)) #x0000002F)
    (check-eq 62 (lle-phys-read32 0 (+ log11 #x34)) #x0000002D)
    (check-eq 63 (lle-phys-read32 0 (+ log11 #x38)) #x0000002E)
    (check-eq 64 (lle-phys-read32 0 (+ log11 #x3C)) 3)
    (check-eq 65 (lle-phys-read32 0 (+ log11 #x40)) #x0032F000)
    (check-eq 66 (lle-phys-read32 0 (+ log11 #x44)) #x03000000)
    (check-eq 67 (lle-phys-read32 0 (+ log11 #x48)) #x00000095)
    (check-eq 68 (lle-phys-read32 0 (+ log11 #x4C)) #xA86C58FF)
    (check-eq 69 (lle-phys-read32 0 (+ log11 #x50)) #xA86C58FF)
    (check-eq 70 (lle-phys-read32 0 (+ log11 #x54)) #xAB6BAB6B)
    (check-eq 71 (lle-phys-read32 0 (+ log11 #x58)) #xAB6BAB6B)
    (check-eq 72 (lle-phys-read32 0 (+ log11 #x5C)) #x00000000)
    (check-eq 73 (lle-phys-read32 0 (+ log11 #x60)) #x40E00000)
    (check-eq 74 (lle-phys-read32 0 (+ log11 #x64)) #x40900000)
    (check-eq 75 (lle-phys-read32 0 (+ log11 #x68)) #x55555555)
    (check-eq 76 (lle-phys-read32 0 (+ log11 #x6C)) #x3FD55555)
    (check-eq 77 (lle-phys-read32 0 (+ log11 #x70)) #x00000095)
    (check-eq 78 (lle-phys-read32 0 (+ log11 #x74)) #x00000013)
    (check-eq 79 (lle-phys-read32 0 (+ log11 #x78)) #x5C950001)
    (check-eq 80 (lle-phys-read32 0 (+ log11 #x7C)) #xE7F000F0)
    (check-eq 81 (lle-phys-read32 0 (+ log11 #x80)) #x0000001B)
    (check-eq 82 (lle-phys-read32 0 (+ log11 #x84)) #x00004A95)
    (check-eq 83 (lle-phys-read32 0 (+ log11 #x88)) #x0000001F)

    ;; 8.4) Core 0 L2C-310 + CAM + IR + CTRCARD + Live CEVA DSP + PXI Reply (B94/B90)
    (check-eq 84  (lle-phys-read32 0 (+ log11 #x8C)) #x410000C8)
    (check-eq 85  (lle-phys-read32 0 (+ log11 #x90)) #x1C100100)
    (check-eq 86  (lle-phys-read32 0 (+ log11 #x94)) #x00000001)
    (check-eq 87  (lle-phys-read32 0 (+ log11 #x98)) #x00000076)
    (check-eq 88  (lle-phys-read32 0 (+ log11 #x9C)) #x00000000)
    (check-eq 89  (lle-phys-read32 0 (+ log11 #xA0)) #x89000022)
    (check-eq 90  (lle-phys-read32 0 (+ log11 #xA4)) #x0000004E)
    (check-eq 91  (lle-phys-read32 0 (+ log11 #xA8)) #xCA009501)
    (check-eq 92  (lle-phys-read32 0 (+ log11 #xAC)) #xCA009504)
    (check-eq 93  (lle-phys-read32 0 (+ log11 #xB0)) #x81000022)
    (check-eq 94  (lle-phys-read32 0 (+ log11 #xB4)) #x80000405)
    (check-eq 95  (lle-phys-read32 0 (+ log11 #xB8)) #x0000006D)
    (check-eq 96  (lle-phys-read32 0 (+ log11 #xBC)) #x3C2B1A95)
    (check-eq 97  (lle-phys-read32 0 (+ log11 #xC0)) #x08000000)
    (check-eq 98  (lle-phys-read32 0 (+ log11 #xC4)) #xC2FA9401)
    (check-eq 99  (lle-phys-read32 0 (+ log11 #xC8)) #x0000004A)
    (check-eq 100 (logand (lle-phys-read32 0 (+ log11 #xCC)) #x2500) #x0500)
    (check-eq 101 (lle-phys-read32 0 (+ log11 #xD0)) #x000095D5)
    (check-eq 102 (lle-phys-read16 0 #x1FF40060)      #x95D5)
    (check-eq 103 (lle-phys-read32 0 (+ log11 #xD4)) #x00000050)
    (check-eq 104 (lle-phys-read32 0 (+ log11 #xD8)) #x00000095)
    (check-eq 105 (lle-phys-read32 0 (+ log11 #xDC)) #x9500ACE9)
    (check-eq 106 (lle-phys-read32 0 (+ log11 #xE0)) #x874D6191)
    (check-eq 107 (lle-phys-read32 0 (+ log11 #xE4)) #x46A1ED08)
    (check-eq 108 (lle-phys-read32 0 (+ log11 #xE8)) #x2DA7E104)
    (check-eq 109 (lle-phys-read32 0 (+ log11 #xEC)) #x00000000)

    ;; 8.5) ARM946E-S MPU/TCM + Boot9 + AES-CTR/CCM + SHA-1 + NTRCARD + XDMA + Keyslot (B93/B94)
    (check-eq 110 (lle-phys-read32 1 (+ log9 #x00)) #x00001000)
    (check-eq 111 (lle-phys-read32 1 (+ log9 #x04)) #x00000095)
    (check-eq 112 (lle-phys-read32 1 (+ log9 #x08)) #x9500CAFE)
    (check-eq 113 (lle-phys-read32 1 (+ log9 #x0C)) fcram-crypto)
    (check-eq 114 (lle-phys-read32 1 (+ log9 #x10)) #x00052079)
    (check-eq 115 (lle-phys-read32 1 (+ log9 #x14)) #xB0079095)
    (check-eq 116 (lle-phys-read32 1 (+ log9 #x18)) #x9517C0DE)
    (check-eq 117 (lle-phys-read32 1 (+ log9 #x1C)) #x95D7C0DE)
    (check-eq 118 (lle-phys-read32 1 (+ log9 #x20)) #x00008000)
    (check-eq 119 (lle-phys-read32 1 (+ log9 #x24)) #xFCFDFF01)
    (check-eq 120 (lle-phys-read32 1 (+ log9 #x28)) #x00200000)
    (check-eq 121 (lle-phys-read32 1 (+ log9 #x2C)) #x00200000)
    (check-eq 122 (lle-phys-read32 1 (+ log9 #x30)) #x00000000)
    (check-eq 123 (lle-phys-read32 1 (+ log9 #x34)) #xC2FA9401)
    (check-eq 124 (lle-phys-read32 1 (+ log9 #x38)) #x00800000)
    (check-eq 125 (lle-phys-read32 1 (+ log9 #x3C)) #x945E0100)
    (check-eq 126 (lle-phys-read32 1 (+ log9 #x40)) #x945E0104)
    (check-eq 127 (lle-phys-read32 1 (+ log9 #x44)) #x00038171)
    (check-eq 128 (lle-phys-read32 1 (+ log9 #x48)) #x000000FF)
    (check-eq 129 (lle-phys-read32 1 (+ log9 #x4C)) #x00000008)
    (check-eq 130 (lle-phys-read32 1 (+ log9 #x50)) #x10000000)
    (check-eq 131 (lle-phys-read32 1 (+ log9 #x54)) #x00008000)
    (check-eq 132 (lle-phys-read32 1 (+ log9 #x58)) #x00000000)

    ;; 8.6) Clean final hardware state across all 6 processors
    (check-eq 133 *lle-fault* 0)
    (check-eq 134 *gpu-irq-latch* 0)
    (check-eq 135 (arm-irq-line *arm11-0*) 0)
    (check-eq 136 (arm-irq-line *arm11-1*) 0)
    (check-eq 137 (arm-irq-line *arm11-2*) 0)
    (check-eq 138 (arm-irq-line *arm11-3*) 0)
    (check-eq 139 (arm-irq-line *arm9*)    0)
    (check-eq 140 (lle-phys-read32 1 #x10001004) 0)
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 141 c) (lle-phys-read32 0 #x17E0010C) 1023))
    (setq *bus-master* 0)
    (check-eq 145 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-6proc-n3ds-full-lle-grand-milestone-batch95)
  (when (/= *fail* 0)
    (error "ctr_lle_live_6proc_n3ds_full_lle_grand_milestone_batch95 failed"))
  (say 0 "ctr_lle_live_6proc_n3ds_full_lle_grand_milestone_batch95: PASS")
  nil)

(main)
