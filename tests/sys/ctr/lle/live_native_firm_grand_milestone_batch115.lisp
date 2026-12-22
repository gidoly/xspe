;;;; live_native_firm_grand_milestone_batch115.lisp - 3DS (CTR) LLE Batch 115:
;;;;   Grand Milestone End-to-End 3DS Retail Cold-Boot & NATIVE_FIRM 6-Processor LLE
;;;;   (Unifying Batches 111-114 into a single live execution):
;;;;   1) Live Boot9 + Boot11 -> Encrypted FIRM AES-128-CBC / SHA-256 Chain-of-Trust:
;;;;      - Boot9 (ARM946E-S at #xFFFF0000) verifies "FIRM" header (#x20020000),
;;;;        decrypts Section 0 (ARM9 Process9 kernel -> #x08006000, 1536B) and
;;;;        Section 1 (ARM11 NATIVE_FIRM kernel -> #x1FF84000, 256B) via hardware
;;;;        AES-128-CBC (#x10009000, MODE=4, IRQ9 #15), verifies both sections via
;;;;        hardware SHA-256 (#x1000A000, IRQ9 #21, all 16 digest words on-CPU),
;;;;        writes arm11_entry (#x1FF84000) to #x1FFFFFF8, signals Boot11 via
;;;;        PXI_SYNC9 (GIC SPI #x50, sync #xB1), and jumps via BX to decrypted Process9.
;;;;      - Boot11 (ARM11 Cores 0..3 at #xFFFF0000): Core 0 wakes on SPI #x50, reads
;;;;        #x1FFFFFF8, wakes Cores 1..3 via GIC SGI #1, and all 4 ARM11 cores jump
;;;;        via BX to decrypted NATIVE_FIRM (#x1FF84000).
;;;;   2) Decrypted NATIVE_FIRM Quad-ARM11 User/Kernel SVC + CEVA DSP1 + PICA200/PDC0 +
;;;;      Y2R/CSND/HID/I2C1-MCU + Decrypted ARM9 Process9:
;;;;      - All 4 ARM11 cores enable VMSA MMU + HIVECS (#xFFFF0000 -> PA #x1FFF4000)
;;;;        + distinct TPIDRURO TLS (#x1FF83000 + core*#x100) and drop to User mode (#x10).
;;;;      - Cores 1..3 call SVC #0x24 (WaitSynchronization1) waiting on GIC SGI #2.
;;;;      - Core 0 calls SVC #0x32 (PXI11->9 -> decrypted ARM9 Process9), which executes
;;;;        TMIO0 SD CMD18 + SHA-256 + NDMA0 8-word copy + NTRCARD/CTRCARD Chip ID +
;;;;        RSA-128 modexp + PRNG and replies with p9_digest (#x97F7928E) via SPI #x50.
;;;;      - Core 0 calls SVC #0x25 executing live CEVA XpertTeak DSP1 (SPI #x4A, 24 insns),
;;;;        Y2R 8x8 YUV420->RGBA8888 (SPI #x4B), CSND dual-ch PCM16 + stereo capture,
;;;;        HID_PAD + HID_PADIRQ (SPI #x68), and I2C1 MCU (SPI #x55).
;;;;      - Core 0 calls SVC #0x26 executing live PSC0 (SPI #x2C), PICA200 List A->B
;;;;        (SPI #x2F), PPF RGBA8->RGB565 (SPI #x2E), and PDC0 VBlank WFI (SPI #x2A).
;;;;      - Core 0 publishes grand_digest (p9_digest ^ dsp_digest = #x97F70F3A) and calls
;;;;        SVC #0x18 (SignalEvent) broadcasting GIC SGI #2 to Cores 1..3.
;;;;      - All 4 ARM11 User-mode threads verify grand_digest and complete a contended
;;;;        LDREX/STREX userland counter (4 x 8 = 32, sum = 80) before parking cleanly.
;;;;   3) Final Clean State:
;;;;      - All 4 ARM11 cores parked in User mode (#x10), ARM9 parked in SVC mode (#x13),
;;;;        CEVA DSP1 halted cleanly (ceva-stop == 1, 24 insns), *lle-fault* == 0,
;;;;        arm-irq-line == 0 on all 5 CPUs, IRQ9_IF == 0, GICC_IAR == 1023 on all 4
;;;;        ARM11 cores, *lle-unmapped* == u0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit* *emit-arm9*))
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
          (ash (logand extra #xFF) 20)
          (ash (logand group 1) 31)))

(defun pica-emit (base idx val hdr)
  (declare (type u32 base idx val hdr))
  (lle-phys-write32 0 (+ base (* idx 8)) val)
  (lle-phys-write32 0 (+ base (* idx 8) 4) hdr)
  (+ idx 1))

(defun sd-write-word (off val)
  (declare (type u32 off val))
  (tmio-sd-write-byte (+ off 0) (logand val #xFF))
  (tmio-sd-write-byte (+ off 1) (logand (ash val -8) #xFF))
  (tmio-sd-write-byte (+ off 2) (logand (ash val -16) #xFF))
  (tmio-sd-write-byte (+ off 3) (logand (ash val -24) #xFF))
  nil)

;;; Live CEVA XpertTeak DSP program (24 instructions, 92 bytes = 46 halfwords):
;;;   REP0 / DMEM[#x0020] = DMEM[#x0010] + DMEM[#x0011] + CMD1 = #x2108 + #x0345 + #x0400 = #x284D
;;;   REP1 / DMEM[#x0021] = (DMEM[#x0010] - DMEM[#x0011]) ^ DMEM[#x0012] = (#x2108 - #x0345) ^ #x00B7 = #x1D74
;;;   REP2 / DMEM[#x0022] = (CMD0 ^ CMD2) + #x20 = (#xA801 ^ #x006C) + #x20 = #xA88D
(declaim (type (simple-array u8 (92)) *dsp-b115-prog*))
(defparameter *dsp-b115-prog*
  (make-array 92 :element-type 'u8
    :initial-contents (isa.ceva:ceva-assemble
                        '((mov_5 #x0010 a0)     ; a0 = DMEM[#x0010] (#x2108)
                          (alu 3 #x0011 a0)     ; a0 += DMEM[#x0011] (#x0345) -> #x244D
                          (alu 3 #xF011 a0)     ; a0 += CMD1 (#x0400) -> #x284D
                          (mov_2 a0l #x0020)    ; DMEM[#x0020] (#x1FF40040) = #x284D
                          (mov_2 a0l #xF001)    ; stage REP0 = #x284D
                          (mov_5 #x0010 a0)     ; a0 = DMEM[#x0010] (#x2108)
                          (alu_1 1 #x0011 a0)   ; a0 -= DMEM[#x0011] (#x0345) -> #x1DC3
                          (alu 2 #x0012 a0)     ; a0 ^= DMEM[#x0012] (#x00B7) -> #x1D74
                          (mov_2 a0l #x0021)    ; DMEM[#x0021] (#x1FF40042) = #x1D74
                          (mov_2 a0l #xF002)    ; stage REP1 = #x1D74
                          (mov_5 #xF010 a0)     ; a0 = sext16(CMD0 = #xA801)
                          (alu 2 #xF012 a0)     ; a0 ^= CMD2 (#x006C) -> low16 #xA86D
                          (add_imm8_a0 #x20)    ; a0 += #x20 -> low16 #xA88D
                          (mov_2 a0l #x0022)    ; DMEM[#x0022] (#x1FF40044) = #xA88D
                          (mov_2 a0l #xF003)    ; stage REP2 = #xA88D
                          (mov_5 #xF013 a0)     ; read mirrored DSP_PSEM (#x0007)
                          (mov_2 a0l #xF006)    ; ack all observed PSEM bits
                          (mov_10 #x003F a0l)   ; ctl: bits 2:0=post REP0..2 | bits 5:3=consume CMD0..2
                          (mov_2 a0l #xF004)
                          (mov_10 #x0004 a0l)   ; raise DSP_SEM bit 2
                          (mov_2 a0l #xF005)
                          (mov_10 #x5A5B a0l)   ; ring selective APBP doorbell #x5A5B -> GIC SPI #x4A
                          (mov_2 a0l #xF000)
                          (trap))
                        0)))

;;; ---- A32 Emitters (supporting Boot9/Boot11 ROM and WRAM targets) ---------

(defun emit-store32 (addr word)
  (declare (type u32 addr word))
  (if (>= addr #xFFFF0000)
      (mem-write 32 (+ (if (= *emit-arm9* 1) +boot9+ +boot11+)
                       (logand addr #xFFFF))
                 word :le)
      (lle-phys-write32 *emit-arm9* addr word))
  nil)

(defun emit-w (word)
  (declare (type u32 word))
  (emit-store32 *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let* ((l64 *emit-lit*)
         (p64 (+ *emit-pc* 8))
         (off (- l64 p64)))
    (declare (type s64 l64 p64 off))
    (when (or (< off 0) (> off #xFFF))
      (error "emit-lit offset out of range"))
    (emit-store32 *emit-lit* val)
    (setq *emit-lit* (+ *emit-lit* 4))
    (emit-w (logior #xE59F0000 (ash (logand rd #xF) 12) (logand off #xFFF))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-mov-reg (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE1A00000 (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-add-reg-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE0800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7800100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1D000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1C000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
  nil)

(defun emit-ldmia-wb (rn reglist)
  (declare (type u32 rn reglist))
  (emit-w (logior #xE8B00000 (ash (logand rn #xF) 16) (logand reglist #xFFFF)))
  nil)

(defun emit-stmia-wb (rn reglist)
  (declare (type u32 rn reglist))
  (emit-w (logior #xE8A00000 (ash (logand rn #xF) 16) (logand reglist #xFFFF)))
  nil)

(defun emit-ldrex (rt rn)
  (declare (type u32 rt rn))
  (emit-w (logior #xE1900F9F (ash (logand rn #xF) 16) (ash (logand rt #xF) 12)))
  nil)

(defun emit-strex (rd rt rn)
  (declare (type u32 rd rt rn))
  (emit-w (logior #xE1800F90 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rt #xF)))
  nil)

(defun emit-branch (cond-hi target)
  (declare (type u32 cond-hi target))
  (let* ((t64 target)
         (p64 (+ *emit-pc* 8))
         (delta (- t64 p64))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s64 t64 p64 delta) (type u32 imm24))
    (emit-w (logior cond-hi imm24)))
  nil)

(defun emit-b (target)
  (declare (type u32 target))
  (emit-branch #xEA000000 target))

(defun emit-beq (target)
  (declare (type u32 target))
  (emit-branch #x0A000000 target))

(defun emit-bne (target)
  (declare (type u32 target))
  (emit-branch #x1A000000 target))

(defun emit-bx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF10 (logand rm #xF)))
  nil)

(defun emit-swi (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #xFFFFFF)))
  nil)

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-mrs-spsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE14F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF)))
  nil)

(defun emit-mcr-p15 (rd crn crm op2)
  (declare (type u32 rd crn crm op2))
  (emit-w (logior #xEE000F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand op2 #x7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-mrc-p15 (rd crn crm op2)
  (declare (type u32 rd crn crm op2))
  (emit-w (logior #xEE100F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand op2 #x7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-dmb ()
  (emit-mov 0 0)
  (emit-mcr-p15 0 7 10 5)
  nil)

(defun emit-wfi ()
  ;; MCR p15, 0, r0, c7, c0, 4 (Wait For Interrupt on ARM11 and ARM946E-S)
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun emit-chk-reg (reg exp-val)
  "XOR REG against EXP-VAL into r1 and OR into mismatch accumulator r8 (clobbers r0, r1)."
  (declare (type u32 reg exp-val))
  (emit-lit 0 exp-val)
  (emit-eor 1 reg 0)
  (emit-orr 8 8 1)
  nil)

;;; ---- Boot9 FIRM Section Decrypt (AES-128-CBC) + Verify (SHA-256) Helper --

(defun emit-boot9-load-verify-section (sec-off iv0 iv1 iv2 iv3 exp-blkcnt log-aes-if log-sha-if log-blkcnt log-hash)
  "Emit Boot9 ARM9 code to AES-128-CBC decrypt FIRM section SEC-OFF into its target RAM
address and SHA-256 verify all 8 digest words against the FIRM header hash.
Assumes: r4=AES base, r8=mismatch accum, r9=FIRM base, r10=IRQ9 base, r11=log9."
  (declare (type u32 sec-off iv0 iv1 iv2 iv3 exp-blkcnt log-aes-if log-sha-if log-blkcnt log-hash))
  (let ((aes-loop 0)
        (sha-loop 0))
    (declare (type u32 aes-loop sha-loop))
    ;; 1) Parse FIRM section descriptor: src = firm + offset, dst = address, blkcnt = size >> 4
    (emit-ldr 5 9 sec-off)
    (emit-add-reg 5 9 5)                    ; r5 = encrypted payload source in FCRAM
    (emit-ldr 6 9 (+ sec-off 4))            ; r6 = target RAM destination
    (emit-ldr 7 9 (+ sec-off 8))
    (emit-mov-lsr-imm 7 7 4)                ; r7 = number of 16-byte AES blocks
    ;; 2) Configure hardware AES-128-CBC decrypt (MODE=4, IN_LE/OUT_LE, IRQ_EN)
    (emit-lit 0 iv0) (emit-str 0 4 #x020)
    (emit-lit 0 iv1) (emit-str 0 4 #x024)
    (emit-lit 0 iv2) (emit-str 0 4 #x028)
    (emit-lit 0 iv3) (emit-str 0 4 #x02C)
    (emit-mov-lsl-imm 0 7 16)
    (emit-str 0 4 #x004)                    ; AES_BLKCNT = blkcnt << 16
    (emit-lit 0 #xE0000C00)                 ; START | IRQ_EN | MODE=4 (CBC-DEC) | IN_LE | OUT_LE | FLUSH_R/W
    (emit-str 0 4 #x000)
    ;; Stream 16-byte blocks: LDMIA src! -> AES_WRFIFO -> AES_RDFIFO -> STMIA dst!
    (setq aes-loop *emit-pc*)
    (emit-ldmia-wb 5 #x000F)                ; r0..r3 = 4 ciphertext words
    (emit-str 0 4 #x008)
    (emit-str 1 4 #x008)
    (emit-str 2 4 #x008)
    (emit-str 3 4 #x008)
    (emit-ldr 0 4 #x00C)
    (emit-ldr 1 4 #x00C)
    (emit-ldr 2 4 #x00C)
    (emit-ldr 3 4 #x00C)
    (emit-stmia-wb 6 #x000F)                ; store 4 decrypted plaintext words to target RAM
    (emit-subs-imm 7 7 1)
    (emit-bne aes-loop)
    ;; Observe & W1C-ack AES IRQ9 #15 (#x00008000)
    (emit-ldr 3 10 #x04)
    (emit-str 3 11 log-aes-if)
    (emit-str 3 10 #x04)
    (emit-chk-reg 3 #x00008000)
    ;; 3) Hardware SHA-256 (#x1000A000, MODE=0, OUT_BE, IRQ_EN) over decrypted target RAM
    (emit-lit 7 #x1000A000)                 ; r7 = ARM9 SHA base
    (emit-ldr 5 9 (+ sec-off 4))            ; r5 = decrypted target RAM start
    (emit-ldr 6 9 (+ sec-off 8))
    (emit-mov-lsr-imm 6 6 4)                ; r6 = number of 16-byte (4-word) chunks
    (emit-mov 0 #x0D)                       ; INIT | IRQ_EN | OUT_BE | MODE=0 (SHA-256)
    (emit-str 0 7 #x000)
    (setq sha-loop *emit-pc*)
    (emit-ldmia-wb 5 #x000F)
    (emit-str 0 7 #x080)
    (emit-str 1 7 #x080)
    (emit-str 2 7 #x080)
    (emit-str 3 7 #x080)
    (emit-subs-imm 6 6 1)
    (emit-bne sha-loop)
    (emit-mov 0 #x0E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=0 -> IRQ9 #21
    (emit-str 0 7 #x000)
    ;; Observe & W1C-ack SHA IRQ9 #21 (#x00200000) and verify SHA_BLKCNT
    (emit-ldr 3 10 #x04)
    (emit-str 3 11 log-sha-if)
    (emit-str 3 10 #x04)
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 7 #x04)
    (emit-str 2 11 log-blkcnt)
    (emit-chk-reg 2 exp-blkcnt)
    ;; Compare all 8 computed SHA-256 words against FIRM header hash words
    (dotimes (i 8)
      (emit-ldr 2 7 (+ #x40 (* i 4)))
      (emit-str 2 11 (+ log-hash (* i 4)))
      (emit-ldr 3 9 (+ sec-off #x10 (* i 4)))
      (emit-eor 1 2 3)
      (emit-orr 8 8 1)))
  nil)

;;; ---- Main Batch 115 Grand Milestone Live Execution Test ------------------

(defun test-live-native-firm-grand-milestone-batch115 ()
  (lle-reset)
  (let ((u0          *lle-unmapped*)
        (insns11-0   *lle-insns*)
        (insns9-0    *lle-arm9-insns*)
        (insnsdsp-0  *lle-dsp-insns*)
        ;; FCRAM layout (#x20000000..#x200208FF)
        (ttbr0       #x20000000)            ; ARM11 VMSA L1 page table (16KB)
        (l2-vec      #x20004000)            ; ARM11 VMSA L2 page table for #xFFF (4KB)
        (fcram-sd    #x20008000)            ; TMIO0 512B SD sector destination
        (ndma-src    #x20008200)            ; NDMA0 8-word source block
        (ndma-dst    #x20008300)            ; NDMA0 8-word destination block
        (fcram-ps    #x20008400)            ; Process9 RSA-128 & PRNG output struct
        (rom-stage   #x20008800)            ; Gamecard ROM staging buffer
        (pica-lista  #x20009000)            ; PICA200 Command List A
        (pica-listb  #x20009400)            ; PICA200 Command List B
        (y2r-y-buf   #x2000A000)            ; Y2R 8x8 Y plane (64B)
        (y2r-u-buf   #x2000A100)            ; Y2R 4x4 U plane (16B)
        (y2r-v-buf   #x2000A200)            ; Y2R 4x4 V plane (16B)
        (y2r-rgb-buf #x2000A300)            ; Y2R 64x RGBA8888 output (256B)
        (csnd-ch0    #x2000A400)            ; CSND Ch0 PCM16 samples
        (csnd-ch1    #x2000A410)            ; CSND Ch1 PCM16 samples
        (csnd-cap0   #x2000A500)            ; CSND Cap0 Left output
        (csnd-cap1   #x2000A510)            ; CSND Cap1 Right output
        (firm-base   #x20020000)            ; Real 3DS FIRM header (512B)
        (firm-s0     #x20020200)            ; Encrypted Section 0: Process9 (1536B)
        (firm-s1     #x20020800)            ; Encrypted Section 1: NATIVE_FIRM ARM11 (256B)
        ;; VRAM layout
        (psc0-vram   #x18020000)            ; PSC0 8x8 RGBA8 clear target (256B)
        (ppf-vram    #x18040000)            ; PPF 8x8 RGB565 output & PDC0 A1 FB
        ;; ARM9 WRAM layout
        (log9        #x08001000)            ; Boot9 telemetry log
        (p9-log      #x08002000)            ; Process9 telemetry log
        (a9-entry    #x08006000)            ; Decrypted FIRM Section 0 (Process9, 1536B)
        ;; AXI WRAM layout
        (a11-user    #x1FF81000)            ; Quad-ARM11 Userland threads (2KB)
        (boot11-log  #x1FF82000)            ; Boot11 telemetry log
        (kern-log    #x1FF82200)            ; NATIVE_FIRM HIVECS SVC telemetry log (512B)
        (shared      #x1FF82400)            ; Shared sync & LDREX/STREX mutex block
        (user-log    #x1FF82800)            ; Per-core userland log (4 x #x40B)
        (tls-base    #x1FF83000)            ; Per-core TPIDRURO TLS pages (4 x #x100B)
        (user-sp0    #x1FF83800)            ; Per-core User stacks (4 x #x100B)
        (a11-entry   #x1FF84000)            ; Decrypted FIRM Section 1 (NATIVE_FIRM ARM11, 256B)
        (svc-sp0     #x1FFF0000)            ; Per-core Kernel SVC stacks (4 x #x200B)
        (hivecs-pa   #x1FFF4000)            ; HIVECS SVC page (VA #xFFFF0000, 4KB)
        (b11-mbox    #x1FFFFFF8)            ; Real 3DS Boot11 handoff mailbox
        (key-ea      (+ +crypto-buf+ #x300))
        (iv-ea       (+ +crypto-buf+ #x310))
        ;; Python-verified cryptographic constants & digests
        (req-token   #x1130CAFE)
        (sd-h0       #x63A0AE29)
        (ndma-xor    #x88002008)
        (chip-id     #xC2FA1140)
        (rsa-c0      #x3935574A)
        (rsa-c1      #x0266C479)
        (rsa-c2      #x309419A6)
        (rsa-c3      #x6EA67432)
        (prng-w0     #x87985AA5)
        (prng-w1     #x155B24A3)
        (p9-digest   #x97F7928E)            ; sd-h0 ^ ndma-xor ^ chip-id ^ rsa-c0 ^ prng-w0
        (dsp-digest  #x00009DB4)            ; #x284D ^ #x1D74 ^ #xA88D
        (grand-dig   #x97F70F3A)            ; p9-digest ^ dsp-digest
        (mcu-summary #x00502645)            ; (batt% #x50 << 16) | (volt #x26 << 8) | rtc_sec #x45
        (evt-handle  #x000E0001)
        (pxi-handle  #x00030002)
        (svc25-hdl   #x00040001)
        (gsp-handle  #x00020001)
        ;; Python-verified SHA-256 digests of decrypted FIRM Section 0 (1536B) & Section 1 (256B)
        (s0-h0 #xC9DFE53C) (s0-h1 #x7255CBC3) (s0-h2 #xC39D1F1D) (s0-h3 #x22C2DEC2)
        (s0-h4 #x350A0325) (s0-h5 #xCB8362E2) (s0-h6 #xA75ABDA1) (s0-h7 #x08FD1563)
        (s1-h0 #x8A8D6EE2) (s1-h1 #x556B2880) (s1-h2 #xA4EFF2FD) (s1-h3 #xAC2A9625)
        (s1-h4 #x3BD556E7) (s1-h5 #x227EA423) (s1-h6 #x03DE1FB0) (s1-h7 #xB6729ADD)
        ;; Assembly-time trackers
        (pica-n      0)
        (a9-park     0)
        (a11-park    0))
    (declare (type u64 u0 insns11-0 insns9-0 insnsdsp-0)
             (type u32 ttbr0 l2-vec fcram-sd ndma-src ndma-dst fcram-ps rom-stage
                   pica-lista pica-listb y2r-y-buf y2r-u-buf y2r-v-buf y2r-rgb-buf
                   csnd-ch0 csnd-ch1 csnd-cap0 csnd-cap1 firm-base firm-s0 firm-s1
                   psc0-vram ppf-vram log9 p9-log a9-entry a11-user boot11-log
                   kern-log shared user-log tls-base user-sp0 a11-entry svc-sp0
                   hivecs-pa b11-mbox key-ea iv-ea
                   req-token sd-h0 ndma-xor chip-id rsa-c0 rsa-c1 rsa-c2 rsa-c3
                   prng-w0 prng-w1 p9-digest dsp-digest grand-dig mcu-summary
                   evt-handle pxi-handle svc25-hdl gsp-handle
                   s0-h0 s0-h1 s0-h2 s0-h3 s0-h4 s0-h5 s0-h6 s0-h7
                   s1-h0 s1-h1 s1-h2 s1-h3 s1-h4 s1-h5 s1-h6 s1-h7
                   pica-n a9-park a11-park))

    ;; 1) Zero page tables, FIRM image area, buffers, VRAM targets, TLS, logs, and FIRM RAM targets
    (lle-zero-range ttbr0 #x5000)
    (lle-zero-range firm-base #x1000)
    (dotimes (i 128)
      (lle-phys-write32 0 (+ fcram-sd  (* i 4)) 0)
      (lle-phys-write32 0 (+ psc0-vram (* i 4)) 0)
      (lle-phys-write32 0 (+ ppf-vram  (* i 4)) 0)
      (lle-phys-write32 0 (+ kern-log  (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ fcram-ps    (* i 4)) 0)
      (lle-phys-write32 0 (+ y2r-rgb-buf (* i 4)) 0)
      (lle-phys-write32 0 (+ boot11-log  (* i 4)) 0)
      (lle-phys-write32 0 (+ shared      (* i 4)) 0)
      (lle-phys-write32 0 (+ user-log    (* i 4)) 0)
      (lle-phys-write32 1 (+ log9        (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log      (* i 4)) 0))
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base  (* i 4)) 0)
      (lle-phys-write32 0 (+ rom-stage (* i 4)) 0))
    (dotimes (i 8)
      (lle-phys-write32 0 (+ ndma-dst (* i 4)) 0))
    (lle-phys-write32 0 (+ csnd-cap0 #x00) 0)
    (lle-phys-write32 0 (+ csnd-cap0 #x04) 0)
    (lle-phys-write32 0 (+ csnd-cap1 #x00) 0)
    (lle-phys-write32 0 (+ csnd-cap1 #x04) 0)
    (lle-phys-write32 0 b11-mbox 0)
    (dotimes (i 384)
      (lle-phys-write32 1 (+ a9-entry (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ a11-entry (* i 4)) 0))

    ;; 2) Configure Quad-ARM11 MPCore GIC interrupts:
    ;;    - Core 0 SPIs: #x2A (PDC0), #x2C (PSC0), #x2E (PPF), #x2F (PICA200 P3D),
    ;;                   #x4A (CEVA DSP1), #x4B (Y2R), #x50 (PXI_SYNC9),
    ;;                   #x55 (I2C1 MCU), #x68 (HID_PADIRQ)
    ;;    - Cores 1..3 SGIs: #1 (Boot11 wakeup) and #2 (SignalEvent broadcast)
    (gic-enable-core-id #x2A 0)
    (gic-enable-core-id #x2C 0)
    (gic-enable-core-id #x2E 0)
    (gic-enable-core-id #x2F 0)
    (gic-enable-core-id #x4A 0)
    (gic-enable-core-id #x4B 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x55 0)
    (gic-enable-core-id #x68 0)
    (gic-enable-core-id 1 1)
    (gic-enable-core-id 1 2)
    (gic-enable-core-id 1 3)
    (gic-enable-core-id 2 1)
    (gic-enable-core-id 2 2)
    (gic-enable-core-id 2 3)

    ;; 3) Seed all hardware peripherals:
    ;;    3a) Shared WRAM Data slot 0 -> ARM11 (#x1FF40000) + CEVA DSP1 code (held in reset)
    (lle-write8 0 #x10140008 #x81)
    (dotimes (i 16)
      (lle-phys-write32 0 (+ #x1FF40020 (* i 4)) 0))
    (lle-write16 0 #x10103008 #x4003)       ; DSP_PCFG: code bank 0 + auto-inc + hold reset
    (lle-write16 0 #x10103004 0)             ; DSP_PADR = 0
    (dotimes (i 46)
      (let ((w (logior (aref *dsp-b115-prog* (* i 2))
                       (ash (aref *dsp-b115-prog* (+ (* i 2) 1)) 8))))
        (declare (type u32 w))
        (lle-write16 0 #x10103000 w)))

    ;;    3b) TMIO0 SD card sector 2 (LBA 2 -> #x400..#x5FF, SHA-256 H0 = #x63A0AE29)
    (tmio-sd-clear)
    (sd-write-word #x400 #x53443132)        ; header "SD12"
    (dotimes (i 126)
      (let ((idx (+ i 1)))
        (declare (type u32 idx))
        (sd-write-word (+ #x400 (* idx 4)) (+ #x11200000 (* idx #x00010005)))))
    (sd-write-word #x5FC #xCAFE112F)        ; footer
    (tmio-sd-set-inserted 1)

    ;;    3c) NDMA0 8-word source block & Gamecard ROM + Chip ID (#xC2FA1140)
    (lle-phys-write32 0 (+ ndma-src #x00) #x1140A001)
    (lle-phys-write32 0 (+ ndma-src #x04) #x2241B002)
    (lle-phys-write32 0 (+ ndma-src #x08) #x3342C003)
    (lle-phys-write32 0 (+ ndma-src #x0C) #x4443D004)
    (lle-phys-write32 0 (+ ndma-src #x10) #x5544E005)
    (lle-phys-write32 0 (+ ndma-src #x14) #x6645F006)
    (lle-phys-write32 0 (+ ndma-src #x18) #x77461007)
    (lle-phys-write32 0 (+ ndma-src #x1C) #x88472008)
    (lle-phys-write32 0 (+ rom-stage #x000) #x114CA001)
    (lle-phys-write32 0 (+ rom-stage #x004) #x114CA002)
    (card-load-rom rom-stage #x400 1)
    (card-set-chip-id chip-id)

    ;;    3d) PICA200 Command List A (viewport, scissor, color/depth FB, jump to List B) + List B (P3D IRQ #x101)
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
    (pica-emit pica-listb 0 #x00000101 (pica-hdr #x020 #xF 0 0))
    (pica-emit pica-listb 1 #x00000101 (pica-hdr #x010 #xF 0 0))

    ;;    3e) Y2R 8x8 YUV420 planes, CSND PCM16 samples, HID buttons, and MCU RTC
    (dotimes (y 8)
      (dotimes (x 8)
        (let ((idx (+ (* y 8) x)))
          (declare (type u32 idx))
          (lle-phys-write8 0 (+ y2r-y-buf idx) (logand (+ 16 (* y 28) (* x 4)) #xFF)))))
    (dotimes (cy 4)
      (dotimes (cx 4)
        (let ((cidx (+ (* cy 4) cx)))
          (declare (type u32 cidx))
          (lle-phys-write8 0 (+ y2r-u-buf cidx) (logand (+ 48 (* cy 48) (* cx 32)) #xFF))
          (lle-phys-write8 0 (+ y2r-v-buf cidx) (logand (- 224 (* cy 40) (* cx 24)) #xFF)))))
    (lle-phys-write8 0 (+ y2r-y-buf 63) 240)
    (lle-phys-write8 0 (+ y2r-u-buf 15) 240)
    (lle-phys-write8 0 (+ y2r-v-buf 15) 240)
    (lle-phys-write32 0 (+ csnd-ch0 #x00) #x20001000)
    (lle-phys-write32 0 (+ csnd-ch0 #x04) #x6000F800)
    (lle-phys-write32 0 (+ csnd-ch1 #x00) #xF0000800)
    (lle-phys-write32 0 (+ csnd-ch1 #x04) #x5000FC00)
    (rtc-set-epoch *rtc* (+ (* 12 3600) (* 34 60) 45))
    (hid-set-buttons #x0405)

    ;; 4) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM + Shared WRAM): AP=3 User+Kernel (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x180 (VRAM), #x101 (DSP/Y2R/CSND/I2C1/HID/PXI11),
    ;;      #x104 (PSC0/PDC0/PPF/PICA200), #x17E (GIC): AP=1 Kernel-only
    ;;    - #xFFF -> L2 l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x180 2)) #x18000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x104 2)) #x10400402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))

    ;; 5) Assemble Plaintext FIRM Section 0: ARM9 Process9 at #x08006000 (1536B, lit +0x480)
    ;; --- BEGIN FIRM_S0 ---
    (setq *emit-arm9* 1 *emit-pc* a9-entry *emit-lit* (+ a9-entry #x480))
    (emit-mov 8 0)                          ; r8  = Process9 on-CPU mismatch accumulator
    (emit-mov 12 0)                         ; r12 = running p9-digest accumulator
    (emit-lit 4  #x10008000)                ; r4  = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08002000)
    (emit-lit 0  a9-entry)
    (emit-str 0 11 #x00)                    ; p9-log[0x00] = a9-entry marker
    ;; Enable IRQ9 #0 (NDMA0), #12 (PXI_SYNC11), #16 (TMIO0), #21 (SHA), #22 (RSA), #23 (NTRCARD)
    (emit-lit 1 #xFFFFFFFF)
    (emit-str 1 10 #x04)                    ; clear stale IRQ9_IF
    (emit-lit 1 #x00E11001)
    (emit-str 1 10 #x00)                    ; IRQ9_IE
    ;; Wait in WFI for Core 0 SVC #0x32 PXI_SYNC11 (IRQ9 #12, sync #xB5)
    (emit-wfi)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x04)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xB5
    (emit-str 2 11 #x08)
    (emit-chk-reg 2 #xB5)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV9 word 0 = #x00080080
    (emit-str 2 11 #x0C)
    (emit-chk-reg 2 #x00080080)
    (emit-ldr 9 4 #x0C)                     ; r9 = req-token (#x1130CAFE, RSA msg word 0)
    (emit-str 9 11 #x10)
    (emit-chk-reg 9 req-token)
    (emit-ldr 7 4 #x0C)                     ; r7 = SD LBA (2)
    (emit-str 7 11 #x14)
    (emit-chk-reg 7 2)
    (emit-ldr 6 4 #x0C)                     ; r6 = fcram-sd (#x20008000)
    (emit-str 6 11 #x18)
    (emit-chk-reg 6 fcram-sd)
    ;; 5a) Live TMIO0 (#x10006000) SD CMD18 512B sector read (2 x 256B = 128 words)
    (emit-lit 5 #x10006000)                 ; r5 = TMIO0 base
    (emit-lit 1 #x0000FFFA)
    (emit-strh 1 5 #x20)                    ; SD_MASK0: unmask CMD_RESP_END & DATA_END
    (emit-strh 1 5 #x1C)                    ; clear SD_STAT0 bits 0 & 2
    (emit-mov 1 0)
    (emit-strh 1 5 #x02)                    ; SD_PORTSEL = 0 (SD)
    (emit-mov 1 2)
    (emit-str 1 5 #x100)                    ; SD_DATA32_CTL = bit 1
    (emit-lit 1 #x00000100)
    (emit-str 1 5 #x104)                    ; SD_DATA32_BLKLEN = 256
    (emit-mov 1 2)
    (emit-str 1 5 #x108)                    ; SD_DATA32_BLKCNT = 2 blocks (512B)
    (emit-str 7 5 #x004)                    ; SD_ARG0/1 = LBA 2
    (emit-mov 1 18)
    (emit-strh 1 5 #x00)                    ; SD_CMD = CMD18 -> IRQ9 #16
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)                    ; clear CMD_RESP_END
    (emit-lit 3 #x00010000)
    (emit-str 3 10 #x04)                    ; W1C ack CMD_RESP_END IRQ9 #16
    (emit-mov-reg 2 6)
    (emit-mov 7 32)                         ; 32 iterations x 4 words = 128 words
    (let ((sd-loop *emit-pc*))
      (declare (type u32 sd-loop))
      (dotimes (u 4)
        (emit-ldr 1 5 #x10C)
        (emit-str-post 1 2 4))
      (emit-subs-imm 7 7 1)
      (emit-bne sd-loop))
    (emit-ldr 2 5 #x108)                    ; SD_DATA32_BLKCNT -> 0
    (emit-str 2 11 #x1C)
    (emit-chk-reg 2 0)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00010000 (bit 16)
    (emit-str 3 11 #x20)
    (emit-lit 1 #x0000FFFA)
    (emit-strh 1 5 #x1C)                    ; clear SD_STAT0 bits 0 & 2
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #16
    (emit-chk-reg 3 #x00010000)
    (emit-ldr 2 6 #x000)
    (emit-chk-reg 2 #x53443132)             ; "SD12"
    (emit-ldr 2 6 #x1FC)
    (emit-chk-reg 2 #xCAFE112F)
    ;; 5b) Hardware SHA-256 (#x1000A000) over 512B SD sector at fcram-sd (r6)
    (emit-lit 7 #x1000A000)
    (emit-mov-reg 5 6)
    (emit-mov 4 32)                         ; 32 x 16B = 512B (preserves r9!)
    (emit-mov 0 #x0D)                       ; INIT | IRQ_EN | OUT_BE | MODE=0
    (emit-str 0 7 #x00)
    (let ((sha-loop *emit-pc*))
      (declare (type u32 sha-loop))
      (emit-ldmia-wb 5 #x000F)
      (emit-str 0 7 #x80)
      (emit-str 1 7 #x80)
      (emit-str 2 7 #x80)
      (emit-str 3 7 #x80)
      (emit-subs-imm 4 4 1)
      (emit-bne sha-loop))
    (emit-mov 0 #x0E)                       ; FINAL | IRQ_EN | OUT_BE -> IRQ9 #21
    (emit-str 0 7 #x00)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000
    (emit-str 3 11 #x24)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 7 #x04)                     ; SHA_BLKCNT -> 9
    (emit-str 2 11 #x28)
    (emit-chk-reg 2 9)
    (emit-ldr 2 7 #x40)                     ; SHA-256 H0 (#x63A0AE29)
    (emit-str 2 11 #x2C)
    (emit-chk-reg 2 sd-h0)
    (emit-eor 12 12 2)                      ; r12 = sd-h0
    ;; 5c) Live NDMA0 (#x10002000) 8-word immediate FCRAM block copy + IRQ9 #0
    (emit-lit 4 #x10002000)
    (emit-lit 5 ndma-src)
    (emit-lit 6 ndma-dst)
    (emit-mov 1 1)
    (emit-str 1 4 #x00)                     ; NDMA_GCNT = 1
    (emit-str 5 4 #x04)                     ; NDMA0_SAD
    (emit-str 6 4 #x08)                     ; NDMA0_DAD
    (emit-mov 1 8)
    (emit-str 1 4 #x0C)                     ; NDMA0_TCNT = 8
    (emit-str 1 4 #x10)                     ; NDMA0_WCNT = 8
    (emit-lit 1 #xD0000000)                 ; ENABLE | IRQ_EN | IMMEDIATE
    (emit-str 1 4 #x1C)                     ; NDMA0_CNT -> IRQ9 #0
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00000001
    (emit-str 3 11 #x30)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #0
    (emit-chk-reg 3 #x00000001)
    (emit-ldr 3 4 #x1C)                     ; NDMA0_CNT -> #x50000000
    (emit-str 3 11 #x34)
    (emit-chk-reg 3 #x50000000)
    (emit-mov 5 0)                          ; r5 = ndma_xor
    (emit-mov 7 8)
    (let ((xor-loop *emit-pc*))
      (declare (type u32 xor-loop))
      (emit-ldr-post 2 6 4)
      (emit-eor 5 5 2)
      (emit-subs-imm 7 7 1)
      (emit-bne xor-loop))
    (emit-str 5 11 #x38)
    (emit-chk-reg 5 ndma-xor)
    (emit-eor 12 12 5)                      ; r12 ^= ndma-xor
    ;; 5d) Live NTRCARD (#x10004000, IRQ9 #23) & CTRCARD (#x10164000) Chip ID (#xC2FA1140)
    (emit-lit 4 #x10004000)
    (emit-lit 1 #x0000C000)
    (emit-str 1 4 #x00)                     ; AUXSPICNT = EN | IRQ9 #23 EN
    (emit-mov 1 #x90)
    (emit-str 1 4 #x08)                     ; CMD_LO = #x90 (Chip ID)
    (emit-mov 1 0)
    (emit-str 1 4 #x0C)                     ; CMD_HI = 0
    (emit-lit 1 #x80000000)
    (emit-str 1 4 #x04)                     ; ROMCTRL START
    (emit-ldr 6 4 #x10)                     ; NTRCARD Chip ID -> IRQ9 #23
    (emit-str 6 11 #x3C)
    (emit-chk-reg 6 chip-id)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00800000 (bit 23)
    (emit-str 3 11 #x40)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #23
    (emit-chk-reg 3 #x00800000)
    (emit-lit 4 #x10164000)
    (emit-lit 1 #x82000000)
    (emit-str 1 4 #x20)                     ; CTRCARD_CMD0 = #x82000000
    (emit-mov 1 0)
    (emit-str 1 4 #x24)                     ; CTRCARD_CMD1 = 0
    (emit-lit 1 #x80000000)
    (emit-str 1 4 #x00)                     ; CTRCARD_CNT START
    (emit-ldr 3 4 #x30)                     ; CTRCARD_FIFO -> chip-id
    (emit-str 3 11 #x44)
    (emit-chk-reg 3 chip-id)
    (emit-eor 12 12 6)                      ; r12 ^= chip-id
    ;; 5e) Hardware RSA-128 (#x1000B000, M^65537 mod N, IRQ9 #22) & PRNG (#x10011000)
    (emit-lit 5 #x1000B000)
    (emit-lit 6 fcram-ps)
    (emit-mov 1 0)
    (emit-str 1 5 #x000)                    ; RSA_CNT: slot 0
    (emit-lit 1 #x00010001)
    (emit-str 1 5 #x200)                    ; RSA_EXPFIFO = 65537
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 5 #x4F0)
    (emit-lit 1 #xFFFFFF72) (emit-str 1 5 #x4F4)
    (emit-mov 1 0)          (emit-str 1 5 #x4F8)
    (emit-lit 1 #x00001321) (emit-str 1 5 #x4FC)
    (emit-str 9 5 #x8F0)                    ; RSA_TXT[60] = #x1130CAFE
    (emit-lit 1 #x12345678) (emit-str 1 5 #x8F4)
    (emit-lit 1 #x9ABCDEF0) (emit-str 1 5 #x8F8)
    (emit-lit 1 #xBAADF00D) (emit-str 1 5 #x8FC)
    (emit-mov 1 #x03)                       ; START | IRQ_EN -> IRQ9 #22
    (emit-str 1 5 #x000)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00400000 (bit 22)
    (emit-str 3 11 #x48)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #22
    (emit-chk-reg 3 #x00400000)
    (dotimes (i 4)
      (emit-ldr 2 5 (+ #x8F0 (* i 4)))
      (emit-str 2 6 (+ #x00 (* i 4))))
    (emit-ldr 7 6 #x00)                     ; RSA C[0] (#x3935574A)
    (emit-str 7 11 #x4C)
    (emit-chk-reg 7 rsa-c0)
    (emit-eor 12 12 7)                      ; r12 ^= rsa-c0
    (emit-lit 5 #x10011000)                 ; PRNG base
    (emit-ldr 2 5 #x000)                    ; PRNG[0] (#x87985AA5)
    (emit-str 2 11 #x50)
    (emit-chk-reg 2 prng-w0)
    (emit-eor 12 12 2)                      ; r12 ^= prng-w0 == p9-digest (#x97F7928E)
    (emit-ldr 3 5 #x000)                    ; PRNG[1] (#x155B24A3)
    (emit-str 3 11 #x54)
    (emit-chk-reg 3 prng-w1)
    (emit-str 12 11 #x58)                   ; p9-log[0x58] = p9-digest
    (emit-chk-reg 12 p9-digest)
    (emit-str 8 11 #x5C)                    ; p9-log[0x5C] = Process9 on-CPU diff (0)
    ;; 5f) Reply (result=r8, p9-digest=r12) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x95)
    (emit-lit 4 #x10008000)
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 12 4 #x08)                    ; PXI_SEND9 word 1 = p9-digest (#x97F7928E)
    (emit-lit 1 #xA0009500)                 ; IRQ_EN | SPI #x50 | sync #x95
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    ;; --- END FIRM_S0 ---
    (when (> *emit-pc* (+ a9-entry #x480))
      (error "FIRM Section 0 Process9 code overflow"))
    (when (> *emit-lit* (+ a9-entry #x600))
      (error "FIRM Section 0 Process9 literal pool overflow"))

    ;; 6) Assemble Plaintext FIRM Section 1: Quad-ARM11 NATIVE_FIRM Kernel Init at #x1FF84000 (256B, lit +0xC0)
    ;; --- BEGIN FIRM_S1 ---
    (setq *emit-arm9* 0 *emit-pc* a11-entry *emit-lit* (+ a11-entry #xC0))
    ;; Read MPIDR core_id (0..3) into r5
    (emit-mrc-p15 5 0 0 5)
    ;; Set per-core Kernel SVC stack: SP_svc = svc-sp0 + (core_id + 1) * #x200
    (emit-add-imm 6 5 1)
    (emit-lit 13 svc-sp0)
    (emit-add-reg-lsl 13 13 6 9)            ; #x200 = 1 << 9
    ;; Enable ARM11 VMSA MMU + HIVECS (#xFFFF0000 -> PA #x1FFF4000)
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)                  ; TTBCR = 0
    (emit-lit 0 ttbr0)
    (emit-mcr-p15 0 2 0 0)                  ; TTBR0 = #x20000000
    (emit-mov 0 #x01)
    (emit-mcr-p15 0 3 0 0)                  ; DACR = #x00000001 (Dom0=Client)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)                  ; TLBIALL
    (emit-lit 0 #x00052079)                 ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)
    ;; Configure per-core TPIDRURO (c13,c0,3) = tls-base + core_id * #x100
    (emit-lit 2 tls-base)
    (emit-add-reg-lsl 2 2 5 8)              ; #x100 = 1 << 8
    (emit-mcr-p15 2 13 0 3)
    (emit-str 5 2 #x00)                     ; [TLS + #x00] = core_id (0..3)
    ;; Only Core 0 enables PXI11 FIFO + PXI_SYNC11 IRQ_EN
    (emit-cmp-imm 5 0)
    (let ((skip-pxi (+ *emit-pc* 24)))
      (declare (type u32 skip-pxi))
      (emit-bne skip-pxi)
      (emit-lit 4 #x10163000)
      (emit-lit 0 #x00008000)
      (emit-str 0 4 #x04)                   ; PXI_CNT11 FIFO enable
      (emit-lit 0 #x80000000)
      (emit-str 0 4 #x00)                   ; PXI_SYNC11 IRQ_EN
      (when (/= *emit-pc* skip-pxi)
        (error "skip-pxi offset mismatch")))
    ;; Compute per-core SP_usr = user-sp0 + (core_id + 1) * #x100 and drop to User mode (#xD0)
    (emit-lit 3 user-sp0)
    (emit-add-reg-lsl 3 3 6 8)
    (emit-lit 1 a11-user)
    (emit-msr-cpsr-c #xD0)
    (emit-mov-reg 13 3)
    (emit-bx 1)
    ;; --- END FIRM_S1 ---
    (when (> *emit-pc* (+ a11-entry #xC0))
      (error "FIRM Section 1 ARM11 kernel code overflow"))
    (when (> *emit-lit* (+ a11-entry #x100))
      (error "FIRM Section 1 ARM11 kernel literal pool overflow"))

    ;; 7) Copy plaintext Section 0 (1536B) & Section 1 (256B) into FCRAM FIRM buffer,
    ;;    AES-128-CBC encrypt in-place, and ZERO target RAM so only Boot9 can restore them!
    (dotimes (i 384)
      (lle-phys-write32 1 (+ firm-s0 (* i 4)) (lle-phys-read32 1 (+ a9-entry (* i 4))))
      (lle-phys-write32 1 (+ a9-entry (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ firm-s1 (* i 4)) (lle-phys-read32 0 (+ a11-entry (* i 4))))
      (lle-phys-write32 0 (+ a11-entry (* i 4)) 0))

    (mem-write 32 (+ key-ea 0)  #x2B7E1516 :be)
    (mem-write 32 (+ key-ea 4)  #x28AED2A6 :be)
    (mem-write 32 (+ key-ea 8)  #xABF71588 :be)
    (mem-write 32 (+ key-ea 12) #x09CF4F3C :be)
    (aes-set-key key-ea 128)
    (mem-write 32 (+ iv-ea 0)   #x00010203 :be)
    (mem-write 32 (+ iv-ea 4)   #x04050607 :be)
    (mem-write 32 (+ iv-ea 8)   #x08090A0B :be)
    (mem-write 32 (+ iv-ea 12)  #x0C0D0E0F :be)
    (aes-set-iv iv-ea)
    (dotimes (b 96)
      (aes-cbc-encrypt (+ firm-s0 (* b 16)) 16))
    (mem-write 32 (+ iv-ea 0)   #x10111213 :be)
    (mem-write 32 (+ iv-ea 4)   #x14151617 :be)
    (mem-write 32 (+ iv-ea 8)   #x18191A1B :be)
    (mem-write 32 (+ iv-ea 12)  #x1C1D1E1F :be)
    (aes-set-iv iv-ea)
    (dotimes (b 16)
      (aes-cbc-encrypt (+ firm-s1 (* b 16)) 16))

    ;; Cross-check encrypted FCRAM ciphertexts against Python-verified AES-128-CBC vectors
    (check-eq 1 (lle-phys-read32 1 (+ firm-s0 0)) #xA2475377)
    (check-eq 2 (lle-phys-read32 1 (+ firm-s0 4)) #x9311A17C)
    (check-eq 3 (lle-phys-read32 0 (+ firm-s1 0)) #x16F37D1A)
    (check-eq 4 (lle-phys-read32 0 (+ firm-s1 4)) #x6603BE0E)
    ;; Confirm target RAM is zeroed before Boot9 runs
    (check-eq 5 (lle-phys-read32 1 a9-entry)  0)
    (check-eq 6 (lle-phys-read32 0 a11-entry) 0)

    ;; 8) Populate Real 3DS FIRM Header at #x20020000 with Python-verified SHA-256 hashes
    (lle-phys-write32 1 (+ firm-base #x00) #x4D524946) ; "FIRM"
    (lle-phys-write32 1 (+ firm-base #x04) 0)          ; boot_priority
    (lle-phys-write32 1 (+ firm-base #x08) a11-entry)  ; arm11_entry = #x1FF84000
    (lle-phys-write32 1 (+ firm-base #x0C) a9-entry)   ; arm9_entry  = #x08006000
    ;; Section 0 descriptor (+0x40..+0x6F): ARM9 WRAM #x08006000, 1536 bytes (#x600)
    (lle-phys-write32 1 (+ firm-base #x40) #x00000200)
    (lle-phys-write32 1 (+ firm-base #x44) a9-entry)
    (lle-phys-write32 1 (+ firm-base #x48) #x00000600)
    (lle-phys-write32 1 (+ firm-base #x4C) 0)
    (lle-phys-write32 1 (+ firm-base #x50) s0-h0)
    (lle-phys-write32 1 (+ firm-base #x54) s0-h1)
    (lle-phys-write32 1 (+ firm-base #x58) s0-h2)
    (lle-phys-write32 1 (+ firm-base #x5C) s0-h3)
    (lle-phys-write32 1 (+ firm-base #x60) s0-h4)
    (lle-phys-write32 1 (+ firm-base #x64) s0-h5)
    (lle-phys-write32 1 (+ firm-base #x68) s0-h6)
    (lle-phys-write32 1 (+ firm-base #x6C) s0-h7)
    ;; Section 1 descriptor (+0x70..+0x9F): AXI WRAM #x1FF84000, 256 bytes (#x100)
    (lle-phys-write32 1 (+ firm-base #x70) #x00000800)
    (lle-phys-write32 1 (+ firm-base #x74) a11-entry)
    (lle-phys-write32 1 (+ firm-base #x78) #x00000100)
    (lle-phys-write32 1 (+ firm-base #x7C) 1)
    (lle-phys-write32 1 (+ firm-base #x80) s1-h0)
    (lle-phys-write32 1 (+ firm-base #x84) s1-h1)
    (lle-phys-write32 1 (+ firm-base #x88) s1-h2)
    (lle-phys-write32 1 (+ firm-base #x8C) s1-h3)
    (lle-phys-write32 1 (+ firm-base #x90) s1-h4)
    (lle-phys-write32 1 (+ firm-base #x94) s1-h5)
    (lle-phys-write32 1 (+ firm-base #x98) s1-h6)
    (lle-phys-write32 1 (+ firm-base #x9C) s1-h7)

    ;; 9) Assemble Live Boot9 ROM at ARM9 #xFFFF0000 (lit pool #xFFFF0600)
    (setq *emit-arm9* 1 *emit-pc* #xFFFF0000 *emit-lit* #xFFFF0600)
    (emit-mov 8 0)                          ; r8  = Boot9 mismatch accumulator
    (emit-lit 9  firm-base)                 ; r9  = FIRM header base (#x20020000)
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 log9)                      ; r11 = log9
    (emit-lit 4  #x10009000)                ; r4  = ARM9 AES base
    (emit-ldr 2 9 #x00)
    (emit-str 2 11 #x00)
    (emit-chk-reg 2 #x4D524946)             ; verify "FIRM"
    ;; Load AES-128 FIRM key into keyslot #x11
    (emit-mov 2 #x91)
    (emit-strb 2 4 #x011)
    (emit-lit 2 #x2B7E1516) (emit-str 2 4 #x100)
    (emit-lit 2 #x28AED2A6) (emit-str 2 4 #x100)
    (emit-lit 2 #xABF71588) (emit-str 2 4 #x100)
    (emit-lit 2 #x09CF4F3C) (emit-str 2 4 #x100)
    (emit-mov 2 #x11)
    (emit-strb 2 4 #x010)
    ;; Decrypt & SHA-256 verify Section 0 (1536B -> SHA_BLKCNT=25)
    (emit-boot9-load-verify-section #x40 #x00010203 #x04050607 #x08090A0B #x0C0D0E0F
                                    25 #x04 #x08 #x0C #x10)
    ;; Decrypt & SHA-256 verify Section 1 (256B -> SHA_BLKCNT=5)
    (emit-boot9-load-verify-section #x70 #x10111213 #x14151617 #x18191A1B #x1C1D1E1F
                                    5 #x30 #x34 #x38 #x3C)
    (emit-str 8 11 #x5C)                    ; Boot9 on-CPU diff == 0
    ;; Write arm11_entry (#x1FF84000) to Boot11 handoff mailbox (#x1FFFFFF8)
    (emit-ldr 2 9 #x08)
    (emit-lit 3 b11-mbox)
    (emit-str 2 3 #x00)
    ;; Enable PXI9 FIFO and wake Boot11 Core 0 via PXI_SYNC9 (GIC SPI #x50, sync #xB1)
    (emit-lit 4 #x10008000)
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)
    (emit-lit 0 #xA000B100) (emit-str 0 4 #x00)
    ;; Jump via BX to decrypted NATIVE_FIRM ARM9 Process9 (#x08006000)
    (emit-ldr 0 9 #x0C)
    (emit-bx 0)

    ;; 10) Assemble Live Boot11 ROM at ARM11 #xFFFF0000 (lit pool #xFFFF0200)
    (setq *emit-arm9* 0 *emit-pc* #xFFFF0000 *emit-lit* #xFFFF0200)
    (emit-mrc-p15 5 0 0 5)                  ; r5 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 boot11-log)                ; r11 = boot11-log
    (emit-cmp-imm 5 0)
    (emit-bne #xFFFF0080)                   ; Cores 1..3 -> secondary Boot11 wait
    ;; Boot11 Core 0: wait for Boot9 PXI_SYNC9 (GIC SPI #x50), wake Cores 1..3 via SGI #1, BX
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)                     ; PXI_SYNC11 IRQ_EN
    (emit-wfi)                              ; wait for Boot9 SPI #x50
    (emit-ldr 3 10 #x0C)
    (emit-str 3 11 #x00)                    ; boot11-log[0x00] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)
    (emit-str 2 11 #x04)                    ; boot11-log[0x04] = #xB1
    (emit-lit 6 b11-mbox)
    (emit-ldr 0 6 #x00)                     ; r0 = arm11_entry (#x1FF84000)
    (emit-str 0 11 #x08)                    ; boot11-log[0x08] = #x1FF84000
    (emit-lit 4 #x17E01000)                 ; GICD base
    (emit-lit 1 #x000E0001)                 ; SGI #1 -> Cores 1..3 (#x0E)
    (emit-str 1 4 #xF00)                    ; GICD_SGIR -> wakes Cores 1..3 in Boot11!
    (emit-bx 0)                             ; jump to decrypted NATIVE_FIRM ARM11 kernel
    (when (> *emit-pc* #xFFFF0080)
      (error "Boot11 Core 0 overflow"))
    ;; Boot11 Cores 1..3 (#xFFFF0080): wait for Core 0 SGI #1, read #x1FFFFFF8, BX
    (setq *emit-pc* #xFFFF0080)
    (emit-wfi)                              ; wait for Core 0 SGI #1
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR == 1
    (emit-add-imm 4 11 #x10)
    (emit-str-idx4 3 4 5)                   ; boot11-log[0x10 + core*4] = 1
    (emit-str 3 10 #x10)                    ; GICC_EOIR = 1
    (emit-lit 6 b11-mbox)
    (emit-ldr 0 6 #x00)                     ; r0 = arm11_entry (#x1FF84000)
    (emit-bx 0)

    ;; 11) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handlers at PA #x1FFF4000 (VA #xFFFF0000, 4KB)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xB00))
    (setq *emit-pc* (+ hivecs-pa #x08))
    (emit-b (+ hivecs-pa #x40))             ; HIVECS SVC vector (+0x08) -> #xFFFF0040

    ;; SVC Dispatcher at PA #x1FFF4040
    (setq *emit-pc* (+ hivecs-pa #x40))
    (emit-w #xE92D4FFE)                     ; STMFD sp!, {r1-r11, lr}
    (emit-w #xE51E1004)                     ; LDR r1, [lr, #-4]
    (emit-and-imm 1 1 #xFF)                 ; r1 = SVC number
    (emit-mrs-spsr 2)                       ; r2 = SPSR_svc
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)                 ; r3 = #x13 (SVC mode)
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log (#x1FF82200)
    (emit-cmp-imm 1 #x32)
    (emit-beq (+ hivecs-pa #xA0))           ; SVC #0x32 -> SendSyncRequest (Process9)
    (emit-cmp-imm 1 #x24)
    (emit-beq (+ hivecs-pa #x180))          ; SVC #0x24 -> WaitSynchronization1 (SGI #2)
    (emit-cmp-imm 1 #x18)
    (emit-beq (+ hivecs-pa #x240))          ; SVC #0x18 -> SignalEvent (SGI #2 broadcast)
    (emit-cmp-imm 1 #x25)
    (emit-beq (+ hivecs-pa #x2E0))          ; SVC #0x25 -> DSP1 + Y2R + CSND + HID + I2C1-MCU
    (emit-cmp-imm 1 #x26)
    (emit-beq (+ hivecs-pa #x740))          ; SVC #0x26 -> PSC0 + PICA200 + PPF + PDC0 VBlank
    (emit-mov 0 1)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xA0))
      (error "SVC dispatcher overflow"))

    ;; SVC #0x32 Handler (+0xA0): SendSyncRequest -> Decrypted ARM9 Process9
    (setq *emit-pc* (+ hivecs-pa #xA0))
    (emit-str 1 11 #x00)                    ; kern-log[0x00] = #x32
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; kern-log[0x04] = #x10 (User SPSR)
    (emit-str 3 11 #x08)                    ; kern-log[0x08] = #x13 (SVC CPSR)
    (emit-str 0 11 #x0C)                    ; kern-log[0x0C] = pxi-handle
    (emit-ldr 6 5 #x80)                     ; cmdbuf[0] = #x00080080
    (emit-ldr 7 5 #x84)                     ; cmdbuf[1] = req-token (#x1130CAFE)
    (emit-lit 4 #x10163000)
    (emit-str 6 4 #x08)                     ; PXI_SEND11 word 0 = IPC header
    (emit-str 7 4 #x08)                     ; PXI_SEND11 word 1 = req-token
    (emit-mov 1 2)
    (emit-str 1 4 #x08)                     ; PXI_SEND11 word 2 = SD LBA 2
    (emit-lit 1 fcram-sd)
    (emit-str 1 4 #x08)                     ; PXI_SEND11 word 3 = fcram-sd
    (emit-lit 1 #xA000B500)                 ; IRQ_EN | ARM9 IRQ9 #12 | sync #xB5
    (emit-str 1 4 #x00)
    (emit-wfi)                              ; wait for Process9 PXI_SYNC9 (GIC SPI #x50)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x10)
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x95
    (emit-str 2 11 #x14)
    (emit-ldr 6 4 #x0C)                     ; result (0)
    (emit-ldr 7 4 #x0C)                     ; p9-digest (#x97F7928E)
    (emit-str 6 11 #x18)
    (emit-str 7 11 #x1C)
    (emit-lit 1 #x000800C0)
    (emit-str 1 5 #x80)
    (emit-str 6 5 #x84)
    (emit-str 7 5 #x88)
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x180))
      (error "SVC #0x32 handler overflow"))

    ;; SVC #0x24 Handler (+0x180): WaitSynchronization1 (Cores 1..3 -> SGI #2)
    (setq *emit-pc* (+ hivecs-pa #x180))
    (emit-add-imm 4 11 #x30)
    (emit-str-idx4 1 4 9)                   ; kern-log[0x30 + core*4] = #x24
    (emit-and-imm 2 2 #x1F)
    (emit-add-imm 4 11 #x40)
    (emit-str-idx4 2 4 9)                   ; kern-log[0x40 + core*4] = #x10
    (emit-add-imm 4 11 #x60)
    (emit-str-idx4 0 4 9)                   ; kern-log[0x60 + core*4] = evt-handle
    (emit-lit 4 shared)
    (let ((w-inc *emit-pc*))
      (declare (type u32 w-inc))
      (emit-ldrex 6 4)
      (emit-add-imm 6 6 1)
      (emit-strex 7 6 4)
      (emit-cmp-imm 7 0)
      (emit-bne w-inc))
    (emit-dmb)
    (emit-wfi)                              ; wait for Core 0 SGI #2
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> 2
    (emit-add-imm 4 11 #x50)
    (emit-str-idx4 3 4 9)                   ; kern-log[0x50 + core*4] = 2
    (emit-str 3 10 #x10)                    ; GICC_EOIR = 2
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x240))
      (error "SVC #0x24 handler overflow"))

    ;; SVC #0x18 Handler (+0x240): SignalEvent (Core 0 -> SGI #2 to Cores 1..3)
    (setq *emit-pc* (+ hivecs-pa #x240))
    (emit-str 1 11 #x20)                    ; kern-log[0x20] = #x18
    (emit-str 0 11 #x24)                    ; kern-log[0x24] = evt-handle
    (emit-lit 4 shared)
    (let ((wait3 *emit-pc*))
      (declare (type u32 wait3))
      (emit-ldr 6 4 #x00)
      (emit-cmp-imm 6 3)
      (emit-bne wait3))
    (emit-str 6 11 #x28)                    ; kern-log[0x28] = 3
    (emit-mov 6 1)
    (emit-str 6 4 #x04)                     ; shared.event_signaled = 1
    (emit-dmb)
    (emit-lit 4 #x17E01000)
    (emit-lit 6 #x000E0002)                 ; SGI #2 -> Cores 1..3
    (emit-str 6 11 #x2C)
    (emit-str 6 4 #xF00)                    ; GICD_SGIR
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x2E0))
      (error "SVC #0x18 handler overflow"))

    ;; SVC #0x25 Handler (+0x2E0): CEVA DSP1 + Y2R + CSND + HID + I2C1-MCU
    (setq *emit-pc* (+ hivecs-pa #x2E0))
    (emit-str 1 11 #x70)                    ; kern-log[0x70] = #x25
    (emit-str 0 11 #x74)                    ; kern-log[0x74] = svc25-hdl
    ;; 11a) Live CEVA XpertTeak DSP1 via Shared WRAM (#x1FF40000) + APBP (#x10103000) -> SPI #x4A
    (emit-lit 6 #x1FF40000)
    (emit-lit 1 #x00002108) (emit-strh 1 6 #x20)
    (emit-lit 1 #x00000345) (emit-strh 1 6 #x22)
    (emit-lit 1 #x000000B7) (emit-strh 1 6 #x24)
    (emit-lit 4 #x10103000)
    (emit-lit 1 #x0000A801) (emit-strh 1 4 #x20) ; DSP_PCOM0
    (emit-lit 1 #x00000400) (emit-strh 1 4 #x28) ; DSP_PCOM1
    (emit-lit 1 #x0000006C) (emit-strh 1 4 #x30) ; DSP_PCOM2
    (emit-mov 1 #x07)       (emit-strh 1 4 #x10) ; DSP_PSEM
    (emit-lit 1 #x0000FFFB) (emit-strh 1 4 #x14) ; DSP_PMASK
    (emit-lit 1 #x00000E02) (emit-strh 1 4 #x08) ; DSP_PCFG: release reset + REP0..2 IRQ_EN
    (emit-wfi)                                   ; wake on CEVA DSP1 GIC SPI #x4A
    (emit-mov 9 0)
    (emit-ldr 3 10 #x0C)    (emit-str 3 11 #x78) ; kern-log[0x78] = #x4A
    (emit-ldrh 2 4 #x0C)    (emit-str 2 11 #x7C) ; kern-log[0x7C] = DSP_PSTS (#x1D24)
    (emit-ldrh 2 4 #x24)    (emit-str 2 11 #x80) (emit-eor 9 9 2)
    (emit-ldrh 2 4 #x2C)    (emit-str 2 11 #x84) (emit-eor 9 9 2)
    (emit-ldrh 2 4 #x34)    (emit-str 2 11 #x88) (emit-eor 9 9 2)
    (emit-mov 1 #x04)       (emit-strh 1 4 #x18) ; DSP_PCLEAR bit 2
    (emit-str 3 10 #x10)                         ; GICC_EOIR = #x4A
    (emit-ldrh 2 6 #x40)    (emit-str 2 11 #x8C) ; Shared WRAM 0 (#x284D)
    (emit-ldrh 2 6 #x42)    (emit-str 2 11 #x90) ; Shared WRAM 1 (#x1D74)
    (emit-ldrh 2 6 #x44)    (emit-str 2 11 #x94) ; Shared WRAM 2 (#xA88D)
    (emit-str 9 11 #x98)                         ; kern-log[0x98] = dsp-digest (#x00009DB4)
    (emit-str 9 5 #x98)                          ; cmdbuf[6] = dsp-digest
    ;; 11b) Live Y2R (#x10102000) 8x8 YUV420 -> RGBA8888 + GIC SPI #x4B
    (emit-lit 4 #x10102000)
    (emit-lit 1 #x10000000) (emit-str 1 4 #x000)
    (emit-lit 1 #x00080008) (emit-str 1 4 #x004)
    (emit-ldr 1 5 #x84)     (emit-str 1 4 #x008) ; alpha = #xFF
    (emit-lit 1 #x00000100) (emit-str 1 4 #x010)
    (emit-lit 1 #x00000166) (emit-str 1 4 #x014)
    (emit-lit 1 #x000000B6) (emit-str 1 4 #x018)
    (emit-lit 1 #x00000058) (emit-str 1 4 #x01C)
    (emit-lit 1 #x000001C5) (emit-str 1 4 #x020)
    (emit-lit 1 #x0000E998) (emit-str 1 4 #x024)
    (emit-lit 1 #x000010E0) (emit-str 1 4 #x028)
    (emit-lit 1 #x0000E3A8) (emit-str 1 4 #x02C)
    (emit-lit 6 y2r-y-buf)
    (emit-lit 7 y2r-u-buf)
    (emit-lit 8 y2r-v-buf)
    (emit-mov 3 0)
    (let ((push-loop *emit-pc*))
      (declare (type u32 push-loop))
      (emit-ldrb-reg 0 6 3)
      (emit-str 0 4 #x030)
      (emit-mov-lsr-imm 1 3 4)
      (emit-and-imm 2 3 6)
      (emit-mov-lsr-imm 2 2 1)
      (emit-orr-lsl 1 2 1 2)
      (emit-ldrb-reg 0 7 1)
      (emit-str 0 4 #x034)
      (emit-ldrb-reg 0 8 1)
      (emit-str 0 4 #x038)
      (emit-add-imm 3 3 1)
      (emit-cmp-imm 3 64)
      (emit-bne push-loop))
    (emit-lit 1 #xA0000000) (emit-str 1 4 #x000) ; START | IRQ_EN -> SPI #x4B
    (emit-ldr 3 10 #x00C)   (emit-str 3 11 #x9C) ; kern-log[0x9C] = #x4B
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #xA0) ; kern-log[0xA0] = #x60000000
    (emit-lit 1 #x20000000) (emit-str 1 4 #x000) ; clear IRQ_FLAG
    (emit-str 3 10 #x010)                        ; GICC_EOIR (#x4B)
    (emit-lit 9 y2r-rgb-buf)
    (emit-mov 3 0)
    (let ((pop-loop *emit-pc*))
      (declare (type u32 pop-loop))
      (emit-ldr 0 4 #x040)
      (emit-str-post 0 9 4)
      (emit-add-imm 3 3 1)
      (emit-cmp-imm 3 64)
      (emit-bne pop-loop))
    (emit-lit 9 y2r-rgb-buf)
    (emit-ldr 1 9 #x000) (emit-str 1 11 #xA4)    ; px[0]  = #x960000FF
    (emit-ldr 6 9 #x0FC) (emit-str 6 11 #xA8)    ; px[63] = #xFF7AFFFF (saved in r6)
    ;; 11c) Live CSND (#x10103400 Ch0/Ch1 + #x10103800 Cap0/Cap1)
    (emit-lit 4 #x10103400)
    (emit-lit 1 #x40008000) (emit-str 1 4 #x004)
    (emit-lit 1 csnd-ch0)   (emit-str 1 4 #x008)
    (emit-mov 1 #x08)       (emit-str 1 4 #x00C)
    (emit-lit 1 #x80001800) (emit-str 1 4 #x000)
    (emit-lit 1 #x80004000) (emit-str 1 4 #x014)
    (emit-lit 1 csnd-ch1)   (emit-str 1 4 #x018)
    (emit-mov 1 #x08)       (emit-str 1 4 #x01C)
    (emit-lit 1 #x80001800) (emit-str 1 4 #x010)
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #xAC)
    (emit-ldr 1 4 #x010)    (emit-str 1 11 #xB0)
    (emit-lit 7 #x10103800)
    (emit-lit 1 csnd-cap0)  (emit-str 1 7 #x004)
    (emit-mov 1 #x08)       (emit-str 1 7 #x008)
    (emit-lit 1 #x80000000) (emit-str 1 7 #x000)
    (emit-lit 1 csnd-cap1)  (emit-str 1 7 #x014)
    (emit-mov 1 #x08)       (emit-str 1 7 #x018)
    (emit-lit 1 #x80000000) (emit-str 1 7 #x010)
    (emit-lit 1 #x00001800) (emit-str 1 4 #x000)
    (emit-str 1 4 #x010)
    (emit-ldr 1 4 #x000)    (emit-str 1 11 #xB4)
    (emit-lit 9 csnd-cap0)
    (emit-ldr 7 9 #x000)    (emit-str 7 11 #xB8) ; Cap0[0] = #x18001400 (saved in r7)
    (emit-ldr 1 9 #x010)    (emit-str 1 11 #xBC) ; Cap1[0] = #x00001000
    ;; 11d) Live HID_PAD (#x10146000) + HID_PADIRQ GIC SPI #x68
    (emit-lit 4 #x10146000)
    (emit-ldrh 8 4 #x00)    (emit-str 8 11 #xC0) ; HID_PAD = #x0BFA (saved in r8)
    (emit-lit 1 #x0000C405) (emit-strh 1 4 #x02)
    (emit-ldr 3 10 #x00C)   (emit-str 3 11 #xC4) ; GICC_IAR = #x68
    (emit-mov 1 0)          (emit-strh 1 4 #x02)
    (emit-str 3 10 #x010)                        ; GICC_EOIR (#x68)
    ;; 11e) Live I2C1 (#x10144000) MCU (#x4A) FW (SPI #x55), batt%/volt, RTC sec
    (emit-lit 4 #x10144000)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008000) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0)       (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    (emit-str 1 11 #xCC) ; FW major = #x01
    (emit-mov 1 #xE1)       (emit-strb 1 4 #x01) ; STOP + IRQ -> SPI #x55
    (emit-ldrb 2 4 #x00)    (emit-str 2 11 #xD0) ; FW minor = #x00
    (emit-ldr 3 10 #x00C)   (emit-str 3 11 #xC8) ; GICC_IAR = #x55
    (emit-str 3 10 #x010)                        ; GICC_EOIR (#x55)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x0000800B) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0)       (emit-strb 1 4 #x01)
    (emit-ldrb 2 4 #x00)    (emit-str 2 11 #xD4) ; batt% = #x50
    (emit-mov 1 #xB0)       (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)
    (emit-mov 1 #xA1)       (emit-strb 1 4 #x01)
    (emit-ldrb 3 4 #x00)    (emit-str 3 11 #xD8) ; volt = #x26
    (emit-mov 9 0)
    (emit-orr-lsl 9 9 2 16)
    (emit-orr-lsl 9 9 3 8)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008030) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xA1)       (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)    (emit-str 1 11 #xDC) ; RTC sec = #x45
    (emit-orr 9 9 1)                             ; r9 = #x00502645
    ;; Write reply into userland TLS cmdbuf ([r5 + #x80..#x98])
    (emit-lit 1 #x00090080) (emit-str 1 5 #x80)
    (emit-mov 1 0)          (emit-str 1 5 #x84)
    (emit-str 6 5 #x88)                          ; Y2R px[63]
    (emit-str 7 5 #x8C)                          ; CSND Cap0[0]
    (emit-str 8 5 #x90)                          ; HID_PAD
    (emit-str 9 5 #x94)                          ; MCU summary
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x740))
      (error "SVC #0x25 handler overflow"))

    ;; SVC #0x26 Handler (+0x740): PSC0 + PICA200 + PPF + PDC0 VBlank WFI
    (setq *emit-pc* (+ hivecs-pa #x740))
    (emit-str 1 11 #xE0)                    ; kern-log[0xE0] = #x26
    (emit-str 0 11 #xE4)                    ; kern-log[0xE4] = gsp-handle
    (emit-ldr 6 5 #x84)                     ; clear color (#x48B4C8FF)
    ;; 11f) Live PSC0 VRAM Clear -> GIC SPI #x2C
    (emit-lit 4 #x10400000)
    (emit-lit 1 (ash psc0-vram -3))         (emit-str 1 4 #x10)
    (emit-lit 1 (ash (+ psc0-vram 256) -3)) (emit-str 1 4 #x14)
    (emit-str 6 4 #x18)
    (emit-lit 1 #x00000201)                 (emit-str 1 4 #x1C)
    (emit-ldr 3 10 #x0C)                    (emit-str 3 11 #xE8)
    (emit-mov 1 0)                          (emit-str 1 4 #x1C)
    (emit-str 3 10 #x10)
    (emit-lit 7 psc0-vram)
    (emit-ldr 1 7 #x00)                     (emit-str 1 11 #xEC)
    (emit-ldr 1 7 #xFC)                     (emit-str 1 11 #xF0)
    ;; 11g) Live PICA200 3D Command List A->B -> GIC SPI #x2F
    (emit-lit 4 #x10401800)
    (emit-mov 1 pica-n)                     (emit-str 1 4 #xE0)
    (emit-lit 1 (ash pica-lista -3))        (emit-str 1 4 #xE8)
    (emit-mov 1 1)                          (emit-str 1 4 #xF0)
    (emit-ldr 3 10 #x0C)                    (emit-str 3 11 #xF4)
    (emit-lit 4 #x10401000)
    (emit-mov 1 1)                          (emit-str 1 4 #x44)
    (emit-str 3 10 #x10)
    (emit-ldr 1 4 (* #x041 4))              (emit-str 1 11 #xF8)
    (emit-ldr 1 4 (* #x11D 4))              (emit-str 1 11 #xFC)
    (emit-ldr 1 4 (* #x020 4))              (emit-str 1 11 #x100)
    ;; 11h) Live PPF RGBA8 -> RGB565 (#x4DB94DB9) -> GIC SPI #x2E
    (emit-lit 4 #x10400C00)
    (emit-lit 1 (ash psc0-vram -3))         (emit-str 1 4 #x00)
    (emit-lit 1 (ash ppf-vram -3))          (emit-str 1 4 #x04)
    (emit-lit 1 #x00080008)                 (emit-str 1 4 #x08)
    (emit-str 1 4 #x0C)
    (emit-lit 1 #x00002022)                 (emit-str 1 4 #x10)
    (emit-mov 1 1)                          (emit-str 1 4 #x18)
    (emit-ldr 3 10 #x0C)                    (emit-str 3 11 #x104)
    (emit-mov 1 0)                          (emit-str 1 4 #x18)
    (emit-str 3 10 #x10)
    (emit-lit 7 ppf-vram)
    (emit-ldr 6 7 #x00)                     (emit-str 6 11 #x108)
    (emit-ldr 1 7 #x7C)                     (emit-str 1 11 #x10C)
    ;; 11i) Live PDC0 Top LCD Config + VBlank WFI -> GIC SPI #x2A
    (emit-lit 4 #x10400400)
    (emit-lit 1 #x019000F0)                 (emit-str 1 4 #x05C)
    (emit-lit 1 #x18000000)                 (emit-str 1 4 #x068)
    (emit-lit 1 ppf-vram)                   (emit-str 1 4 #x06C)
    (emit-mov 1 #x02)                       (emit-str 1 4 #x070)
    (emit-lit 1 #x000001E0)                 (emit-str 1 4 #x090)
    (emit-mov 1 #x01)                       (emit-str 1 4 #x078)
    (emit-lit 1 #x00000500)                 (emit-str 1 4 #x074)
    (emit-lit 1 #x00000700)                 (emit-str 1 4 #x174)
    (emit-wfi)                              ; wake on pdc-on-vblank -> GIC SPI #x2A
    (emit-ldr 3 10 #x0C)                    (emit-str 3 11 #x110)
    (emit-ldr 7 4 #x078)                    (emit-str 7 11 #x114)
    (emit-lit 1 #x00020001)                 (emit-str 1 4 #x078)
    (emit-str 3 10 #x10)                    ; GICC_EOIR (#x2A)
    (emit-lit 1 #x000C0080)                 (emit-str 1 5 #x80)
    (emit-mov 1 0)                          (emit-str 1 5 #x84)
    (emit-str 6 5 #x88)                     ; PPF RGB565 (#x4DB94DB9)
    (emit-str 7 5 #x8C)                     ; PDC0_SEL (#x00020011)
    (emit-mov 0 0)
    (emit-w #xE8BD4FFE)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xB00))
      (error "SVC #0x26 handler overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS literal pool overflow"))

    ;; 12) Assemble Shared Quad-ARM11 Userland Threads at #x1FF81000 (2KB, lit +0x500)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x500))
    (emit-mov 8 0)                          ; r8 = per-core userland on-CPU mismatch accum
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (0..3)
    (emit-lit 11 user-log)
    (emit-add-reg-lsl 11 11 5 6)            ; r11 = user-log + core_id * #x40
    (emit-lit 9 shared)                     ; r9  = shared (#x1FF82400)
    ;; Verify initial User Mode (#x10) & distinct TPIDRURO
    (emit-str 5 11 #x00)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)
    (emit-lit 0 tls-base)
    (emit-add-reg-lsl 0 0 5 8)
    (emit-eor 1 4 0)
    (emit-orr 8 8 1)
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-user #x240))           ; Cores 1..3 -> worker-wait

    ;; --- Core 0 Userland Path ---
    ;; 12a) SVC #0x32 -> Process9 (TMIO0 + SHA-256 + NDMA0 + NTRCARD/CTRCARD + RSA-128 + PRNG)
    (emit-lit 2 #x00080080) (emit-str 2 4 #x80)
    (emit-lit 2 req-token)  (emit-str 2 4 #x84)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0)      (emit-str 2 11 #x10) (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)       (emit-and-imm 2 2 #x1F) (emit-str 2 11 #x0C) (emit-chk-reg 2 #x10)
    (emit-ldr 2 4 #x80)     (emit-chk-reg 2 #x000800C0)
    (emit-ldr 2 4 #x84)     (emit-chk-reg 2 0)
    (emit-ldr 6 4 #x88)     (emit-chk-reg 6 p9-digest) ; r6 = p9-digest (#x97F7928E)
    ;; 12b) SVC #0x25 -> CEVA DSP1 + Y2R + CSND + HID + I2C1-MCU
    (emit-lit 2 #x00090040) (emit-str 2 4 #x80)
    (emit-mov 2 #xFF)       (emit-str 2 4 #x84) ; Y2R alpha = #xFF
    (emit-lit 0 svc25-hdl)
    (emit-swi #x25)
    (emit-mov-reg 2 0)      (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80)     (emit-chk-reg 2 #x00090080)
    (emit-ldr 2 4 #x84)     (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x88)     (emit-chk-reg 2 #xFF7AFFFF)
    (emit-ldr 2 4 #x8C)     (emit-chk-reg 2 #x18001400)
    (emit-ldr 2 4 #x90)     (emit-chk-reg 2 #x00000BFA)
    (emit-ldr 2 4 #x94)     (emit-chk-reg 2 mcu-summary)
    (emit-ldr 7 4 #x98)     (emit-chk-reg 7 dsp-digest) ; r7 = dsp-digest (#x00009DB4)
    ;; 12c) SVC #0x26 -> PSC0 + PICA200 + PPF + PDC0 VBlank
    (emit-lit 2 #x000C0040) (emit-str 2 4 #x80)
    (emit-lit 2 #x48B4C8FF) (emit-str 2 4 #x84)
    (emit-lit 0 gsp-handle)
    (emit-swi #x26)
    (emit-mov-reg 2 0)      (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80)     (emit-chk-reg 2 #x000C0080)
    (emit-ldr 2 4 #x84)     (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x88)     (emit-chk-reg 2 #x4DB94DB9)
    (emit-ldr 2 4 #x8C)     (emit-chk-reg 2 #x00020011)
    ;; 12d) Publish grand_digest = p9_digest ^ dsp_digest (#x97F70F3A) & SignalEvent (SVC #0x18)
    (emit-eor 3 6 7)
    (emit-str 3 11 #x14)
    (emit-chk-reg 3 grand-dig)
    (emit-str 3 9 #x08)                     ; shared.shared_digest = grand-dig
    (emit-lit 0 evt-handle)
    (emit-swi #x18)                         ; SignalEvent -> GIC SGI #2 -> Cores 1..3
    (emit-mov-reg 2 0)      (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)       (emit-and-imm 2 2 #x1F) (emit-chk-reg 2 #x10)
    (emit-b (+ a11-user #x300))             ; -> mutex-phase
    (when (> *emit-pc* (+ a11-user #x240))
      (error "ARM11 Core 0 userland overflow"))

    ;; --- Cores 1..3 Userland Path (worker-wait at a11-user + #x240) ---
    (setq *emit-pc* (+ a11-user #x240))
    (emit-lit 0 evt-handle)
    (emit-swi #x24)                         ; WaitSynchronization1 -> WFI -> SGI #2
    (emit-mov-reg 2 0)      (emit-str 2 11 #x10) (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)       (emit-and-imm 2 2 #x1F) (emit-str 2 11 #x0C) (emit-chk-reg 2 #x10)
    (emit-ldr 2 9 #x04)     (emit-chk-reg 2 1)
    (emit-ldr 3 9 #x08)     (emit-str 3 11 #x14) (emit-chk-reg 3 grand-dig)
    (when (> *emit-pc* (+ a11-user #x300))
      (error "ARM11 worker-wait overflow"))

    ;; --- All 4 Userland Threads (mutex-phase at a11-user + #x300): Contended LDREX/STREX ---
    (setq *emit-pc* (+ a11-user #x300))
    (emit-mov 6 8)                          ; 8 iterations per core
    (emit-add-imm 7 5 1)                    ; core_id + 1 (1..4)
    (emit-add-imm 10 9 #x0C)                ; &shared.user_mutex
    (let ((iter-pc *emit-pc*))
      (declare (type u32 iter-pc))
      (let ((lock-pc *emit-pc*))
        (declare (type u32 lock-pc))
        (emit-ldrex 0 10)
        (emit-cmp-imm 0 0)
        (emit-bne lock-pc)
        (emit-mov 2 1)
        (emit-strex 3 2 10)
        (emit-cmp-imm 3 0)
        (emit-bne lock-pc))
      (emit-ldr 0 9 #x10)
      (emit-add-imm 0 0 1)
      (emit-str 0 9 #x10)                   ; shared.user_cnt += 1
      (emit-ldr 0 9 #x14)
      (emit-add-reg 0 0 7)
      (emit-str 0 9 #x14)                   ; shared.user_sum += (core_id + 1)
      (emit-mov 0 0)
      (emit-str 0 10 #x00)                  ; release user_mutex
      (emit-sub-imm 6 6 1)
      (emit-cmp-imm 6 0)
      (emit-bne iter-pc))
    ;; Atomically increment shared.user_done ([shared + #x18])
    (emit-add-imm 10 9 #x18)
    (let ((done-pc *emit-pc*))
      (declare (type u32 done-pc))
      (emit-ldrex 0 10)
      (emit-add-imm 0 0 1)
      (emit-strex 3 0 10)
      (emit-cmp-imm 3 0)
      (emit-bne done-pc))
    ;; Log final User mode (#x10) & per-core on-CPU diff (0), then park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x18)
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x1C)
    (setq a11-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x500))
      (error "ARM11 userland code overflow"))
    (when (> *emit-lit* (+ a11-user #x800))
      (error "ARM11 userland literal pool overflow"))

    ;; 13) Cold-boot ARM946E-S from Boot9 (#xFFFF0000) & all 4 ARM11 cores from Boot11 (#xFFFF0000)
    (setf (arm-pc *arm9*)    #xFFFF0000 (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    0
          (arm-pc *arm11-0*) #xFFFF0000 (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) #xFFFF0000 (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) #xFFFF0000 (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) #xFFFF0000 (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; 14) Phase 1: Boot9 + Boot11 -> FIRM decrypt/verify -> Quad-ARM11 NATIVE_FIRM ->
    ;;     Process9 + CEVA DSP1 + Y2R/CSND/HID/MCU + PSC0/PICA200/PPF -> PDC0 VBlank WFI
    (dotimes (i 12000) (lle-step))
    (check-eq 7  (arm-halted *arm11-0*) 1)                  ; Core 0 in SVC #0x26 WFI for PDC0 VBlank
    (check-eq 8  (logand (arm-cpsr *arm11-0*) #x1F) #x13)   ; Core 0 currently in SVC mode
    (check-eq 9  (arm-halted *arm11-1*) 1)                  ; Cores 1..3 in SVC #0x24 WFI for SGI #2
    (check-eq 10 (arm-halted *arm11-2*) 1)
    (check-eq 11 (arm-halted *arm11-3*) 1)
    (check-eq 12 (arm-pc *arm9*) a9-park)                   ; ARM9 Process9 already parked cleanly
    (check-eq 13 (arm-halted *arm9*) 0)
    (check-eq 14 (ceva-stop *dsp*) 1)                       ; CEVA DSP1 already halted cleanly

    ;; 15) Trigger live PDC0 VBlank pulse -> raises GIC SPI #x2A, waking Core 0 SVC #0x26
    (pdc-on-vblank)

    ;; 16) Phase 2: Complete PDC0 VBlank -> SVC #0x18 SGI #2 -> 4-core LDREX/STREX -> park
    (dotimes (i 3000) (lle-step))

    ;; 17) Verify all 6 processors executed live code and parked cleanly
    (check-eq 15 (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 16 (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 17 (if (= (- *lle-dsp-insns* insnsdsp-0) 24) 1 0) 1)
    (check-eq 18 (ceva-stop *dsp*) 1)
    (check-eq 19 (arm-pc *arm11-0*) a11-park)
    (check-eq 20 (arm-pc *arm11-1*) a11-park)
    (check-eq 21 (arm-pc *arm11-2*) a11-park)
    (check-eq 22 (arm-pc *arm11-3*) a11-park)
    (check-eq 23 (arm-pc *arm9*)    a9-park)
    (check-eq 24 (arm-halted *arm11-0*) 0)
    (check-eq 25 (arm-halted *arm11-1*) 0)
    (check-eq 26 (arm-halted *arm11-2*) 0)
    (check-eq 27 (arm-halted *arm11-3*) 0)
    (check-eq 28 (arm-halted *arm9*)    0)
    (check-eq 29 (logand (arm-cpsr *arm11-0*) #x1F) #x10)
    (check-eq 30 (logand (arm-cpsr *arm11-1*) #x1F) #x10)
    (check-eq 31 (logand (arm-cpsr *arm11-2*) #x1F) #x10)
    (check-eq 32 (logand (arm-cpsr *arm11-3*) #x1F) #x10)
    (check-eq 33 (logand (arm-cpsr *arm9*)    #x1F) #x13)

    ;; 18) Verify Boot9 FIRM Chain-of-Trust, AES-128-CBC Decrypt, SHA-256 Digests, & Boot11 Handoff
    (check-eq 34 (lle-phys-read32 1 (+ a9-entry  0)) #xE3A08000)
    (check-eq 35 (lle-phys-read32 1 (+ a9-entry  4)) #xE3A0C000)
    (check-eq 36 (lle-phys-read32 0 (+ a11-entry 0)) #xEE105FB0)
    (check-eq 37 (lle-phys-read32 0 (+ a11-entry 4)) #xE2856001)
    (check-eq 38 (lle-phys-read32 1 (+ log9 #x00)) #x4D524946) ; "FIRM"
    (check-eq 39 (lle-phys-read32 1 (+ log9 #x04)) #x00008000) ; S0 AES IRQ9 #15
    (check-eq 40 (lle-phys-read32 1 (+ log9 #x08)) #x00200000) ; S0 SHA IRQ9 #21
    (check-eq 41 (lle-phys-read32 1 (+ log9 #x0C)) 25)         ; S0 SHA_BLKCNT == 25
    (check-eq 42 (lle-phys-read32 1 (+ log9 #x10)) s0-h0)
    (check-eq 43 (lle-phys-read32 1 (+ log9 #x2C)) s0-h7)
    (check-eq 44 (lle-phys-read32 1 (+ log9 #x30)) #x00008000) ; S1 AES IRQ9 #15
    (check-eq 45 (lle-phys-read32 1 (+ log9 #x34)) #x00200000) ; S1 SHA IRQ9 #21
    (check-eq 46 (lle-phys-read32 1 (+ log9 #x38)) 5)          ; S1 SHA_BLKCNT == 5
    (check-eq 47 (lle-phys-read32 1 (+ log9 #x3C)) s1-h0)
    (check-eq 48 (lle-phys-read32 1 (+ log9 #x58)) s1-h7)
    (check-eq 49 (lle-phys-read32 1 (+ log9 #x5C)) 0)          ; Boot9 on-CPU diff == 0
    (check-eq 50 (lle-phys-read32 0 b11-mbox)      a11-entry)
    (check-eq 51 (lle-phys-read32 0 (+ boot11-log #x00)) #x00000050)
    (check-eq 52 (lle-phys-read32 0 (+ boot11-log #x04)) #x000000B1)
    (check-eq 53 (lle-phys-read32 0 (+ boot11-log #x08)) a11-entry)
    (check-eq 54 (lle-phys-read32 0 (+ boot11-log #x14)) 1)    ; Core 1 Boot11 SGI #1
    (check-eq 55 (lle-phys-read32 0 (+ boot11-log #x18)) 1)    ; Core 2 Boot11 SGI #1
    (check-eq 56 (lle-phys-read32 0 (+ boot11-log #x1C)) 1)    ; Core 3 Boot11 SGI #1

    ;; 19) Verify ARM11 Kernel HIVECS SVC (#x32, #x24, #x18, #x25, #x26) Telemetry
    (check-eq 57 (lle-phys-read32 0 (+ kern-log #x00)) #x00000032)
    (check-eq 58 (lle-phys-read32 0 (+ kern-log #x04)) #x00000010)
    (check-eq 59 (lle-phys-read32 0 (+ kern-log #x08)) #x00000013)
    (check-eq 60 (lle-phys-read32 0 (+ kern-log #x10)) #x00000050)
    (check-eq 61 (lle-phys-read32 0 (+ kern-log #x14)) #x00000095)
    (check-eq 62 (lle-phys-read32 0 (+ kern-log #x18)) 0)
    (check-eq 63 (lle-phys-read32 0 (+ kern-log #x1C)) p9-digest)
    (check-eq 64 (lle-phys-read32 0 (+ kern-log #x20)) #x00000018)
    (check-eq 65 (lle-phys-read32 0 (+ kern-log #x28)) 3)
    (check-eq 66 (lle-phys-read32 0 (+ kern-log #x2C)) #x000E0002)
    (dotimes (i 3)
      (let* ((c (+ i 1))
             (off (* c 4)))
        (declare (type u32 c off))
        (check-eq (+ 67 (* i 3)) (lle-phys-read32 0 (+ kern-log #x30 off)) #x00000024)
        (check-eq (+ 68 (* i 3)) (lle-phys-read32 0 (+ kern-log #x40 off)) #x00000010)
        (check-eq (+ 69 (* i 3)) (lle-phys-read32 0 (+ kern-log #x50 off)) #x00000002)))
    ;; SVC #0x25: CEVA DSP1 + Y2R + CSND + HID + I2C1-MCU
    (check-eq 76 (lle-phys-read32 0 (+ kern-log #x70)) #x00000025)
    (check-eq 77 (lle-phys-read32 0 (+ kern-log #x78)) #x0000004A)
    (check-eq 78 (lle-phys-read32 0 (+ kern-log #x7C)) #x00001D24)
    (check-eq 79 (lle-phys-read32 0 (+ kern-log #x80)) #x0000284D)
    (check-eq 80 (lle-phys-read32 0 (+ kern-log #x84)) #x00001D74)
    (check-eq 81 (lle-phys-read32 0 (+ kern-log #x88)) #x0000A88D)
    (check-eq 82 (lle-phys-read32 0 (+ kern-log #x98)) dsp-digest)
    (check-eq 83 (lle-phys-read32 0 (+ kern-log #x9C)) #x0000004B)
    (check-eq 84 (lle-phys-read32 0 (+ kern-log #xA0)) #x60000000)
    (check-eq 85 (lle-phys-read32 0 (+ kern-log #xA4)) #x960000FF)
    (check-eq 86 (lle-phys-read32 0 (+ kern-log #xA8)) #xFF7AFFFF)
    (check-eq 87 (lle-phys-read32 0 (+ kern-log #xB8)) #x18001400)
    (check-eq 88 (lle-phys-read32 0 (+ kern-log #xBC)) #x00001000)
    (check-eq 89 (lle-phys-read32 0 (+ kern-log #xC0)) #x00000BFA)
    (check-eq 90 (lle-phys-read32 0 (+ kern-log #xC4)) #x00000068)
    (check-eq 91 (lle-phys-read32 0 (+ kern-log #xC8)) #x00000055)
    (check-eq 92 (lle-phys-read32 0 (+ kern-log #xCC)) #x00000001)
    (check-eq 93 (lle-phys-read32 0 (+ kern-log #xD4)) #x00000050)
    (check-eq 94 (lle-phys-read32 0 (+ kern-log #xD8)) #x00000026)
    (check-eq 95 (lle-phys-read32 0 (+ kern-log #xDC)) #x00000045)
    ;; SVC #0x26: PSC0 + PICA200 + PPF + PDC0 VBlank
    (check-eq 96  (lle-phys-read32 0 (+ kern-log #xE0))  #x00000026)
    (check-eq 97  (lle-phys-read32 0 (+ kern-log #xE8))  #x0000002C)
    (check-eq 98  (lle-phys-read32 0 (+ kern-log #xEC))  #x48B4C8FF)
    (check-eq 99  (lle-phys-read32 0 (+ kern-log #xF4))  #x0000002F)
    (check-eq 100 (lle-phys-read32 0 (+ kern-log #xF8))  #x0032F000)
    (check-eq 101 (lle-phys-read32 0 (+ kern-log #xFC))  #x03000000)
    (check-eq 102 (lle-phys-read32 0 (+ kern-log #x100)) #x00000101)
    (check-eq 103 (lle-phys-read32 0 (+ kern-log #x104)) #x0000002E)
    (check-eq 104 (lle-phys-read32 0 (+ kern-log #x108)) #x4DB94DB9)
    (check-eq 105 (lle-phys-read32 0 (+ kern-log #x110)) #x0000002A)
    (check-eq 106 (lle-phys-read32 0 (+ kern-log #x114)) #x00020011)

    ;; 20) Verify Shared Sync, Contended LDREX/STREX Userland Mutex, & Per-Core Userland Logs
    (check-eq 107 (lle-phys-read32 0 (+ shared #x00)) 3)
    (check-eq 108 (lle-phys-read32 0 (+ shared #x04)) 1)
    (check-eq 109 (lle-phys-read32 0 (+ shared #x08)) grand-dig)
    (check-eq 110 (lle-phys-read32 0 (+ shared #x0C)) 0)
    (check-eq 111 (lle-phys-read32 0 (+ shared #x10)) 32)
    (check-eq 112 (lle-phys-read32 0 (+ shared #x14)) 80)
    (check-eq 113 (lle-phys-read32 0 (+ shared #x18)) 4)
    (dotimes (c 4)
      (let ((base (+ user-log (* c #x40)))
            (exp-tls (+ tls-base (* c #x100))))
        (declare (type u32 base exp-tls))
        (check-eq (+ 114 (* c 6)) (lle-phys-read32 0 (+ base #x00)) c)
        (check-eq (+ 115 (* c 6)) (lle-phys-read32 0 (+ base #x04)) #x10)
        (check-eq (+ 116 (* c 6)) (lle-phys-read32 0 (+ base #x08)) exp-tls)
        (check-eq (+ 117 (* c 6)) (lle-phys-read32 0 (+ base #x14)) grand-dig)
        (check-eq (+ 118 (* c 6)) (lle-phys-read32 0 (+ base #x18)) #x10)
        (check-eq (+ 119 (* c 6)) (lle-phys-read32 0 (+ base #x1C)) 0)))

    ;; 21) Verify Decrypted ARM9 Process9 Telemetry (TMIO0, SHA-256, NDMA0, Card, RSA-128, PRNG)
    (check-eq 138 (lle-phys-read32 1 (+ p9-log #x00)) a9-entry)
    (check-eq 139 (lle-phys-read32 1 (+ p9-log #x04)) #x00001000)
    (check-eq 140 (lle-phys-read32 1 (+ p9-log #x08)) #x000000B5)
    (check-eq 141 (lle-phys-read32 1 (+ p9-log #x20)) #x00010000) ; TMIO0 IRQ9 #16
    (check-eq 142 (lle-phys-read32 1 (+ p9-log #x24)) #x00200000) ; SHA IRQ9 #21
    (check-eq 143 (lle-phys-read32 1 (+ p9-log #x2C)) sd-h0)
    (check-eq 144 (lle-phys-read32 1 (+ p9-log #x30)) #x00000001) ; NDMA0 IRQ9 #0
    (check-eq 145 (lle-phys-read32 1 (+ p9-log #x38)) ndma-xor)
    (check-eq 146 (lle-phys-read32 1 (+ p9-log #x3C)) chip-id)
    (check-eq 147 (lle-phys-read32 1 (+ p9-log #x40)) #x00800000) ; NTRCARD IRQ9 #23
    (check-eq 148 (lle-phys-read32 1 (+ p9-log #x44)) chip-id)
    (check-eq 149 (lle-phys-read32 1 (+ p9-log #x48)) #x00400000) ; RSA IRQ9 #22
    (check-eq 150 (lle-phys-read32 1 (+ p9-log #x4C)) rsa-c0)
    (check-eq 151 (lle-phys-read32 1 (+ p9-log #x50)) prng-w0)
    (check-eq 152 (lle-phys-read32 1 (+ p9-log #x54)) prng-w1)
    (check-eq 153 (lle-phys-read32 1 (+ p9-log #x58)) p9-digest)
    (check-eq 154 (lle-phys-read32 1 (+ p9-log #x5C)) 0)
    (check-eq 155 (lle-phys-read32 0 (+ fcram-ps #x04)) rsa-c1)
    (check-eq 156 (lle-phys-read32 0 (+ fcram-ps #x08)) rsa-c2)
    (check-eq 157 (lle-phys-read32 0 (+ fcram-ps #x0C)) rsa-c3)
    (check-eq 158 (lle-phys-read32 0 (+ ndma-dst #x00)) #x1140A001)
    (check-eq 159 (lle-phys-read32 0 (+ ndma-dst #x1C)) #x88472008)

    ;; 22) Verify Clean Final Hardware State across all 6 Processors
    (check-eq 160 *lle-fault* 0)
    (check-eq 161 (arm-irq-line *arm11-0*) 0)
    (check-eq 162 (arm-irq-line *arm11-1*) 0)
    (check-eq 163 (arm-irq-line *arm11-2*) 0)
    (check-eq 164 (arm-irq-line *arm11-3*) 0)
    (check-eq 165 (arm-irq-line *arm9*)    0)
    (check-eq 166 (lle-phys-read32 1 #x10001004) 0)                ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 167 c) (lle-phys-read32 0 #x17E0010C) 1023))    ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 171 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-grand-milestone-batch115)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_grand_milestone_batch115 failed"))
  (say 0 "ctr_lle_live_native_firm_grand_milestone_batch115: PASS")
  nil)

(main)
