;;;; live_boot9_boot11_firm_chain_of_trust_batch111.lisp - 3DS (CTR) LLE Batch 111:
;;;;   Live Boot9 + Boot11 -> FIRM (NATIVE_FIRM) Chain-of-Trust Load, Verify,
;;;;   Dual-CPU Handoff & CEVA XpertTeak DSP1 Bringup:
;;;;   1) Live Boot9 (ARM946E-S at #xFFFF0000):
;;;;      - Reads a real 3DS FIRM header at FCRAM #x20020000 (magic="FIRM",
;;;;        arm11_entry=#x1FF84000, arm9_entry=#x08006000, Section 0 -> ARM9 WRAM
;;;;        #x08006000 [256B], Section 1 -> AXI WRAM #x1FF84000 [640B], each with
;;;;        its Python-verified 32-byte SHA-256 hash).
;;;;      - Loads AES-128 key into hardware keyslot #x11 (#x10009000) and uses
;;;;        hardware AES-128-CBC decrypt (MODE=4, IN_LE/OUT_LE, IRQ9 #15) to
;;;;        decrypt Section 0 into #x08006000 and Section 1 into #x1FF84000
;;;;        (both target RAM regions are zeroed prior to boot).
;;;;      - Uses hardware SHA-256 (#x1000A000, MODE=0, OUT_BE, IRQ9 #21) to hash
;;;;        both decrypted sections in target RAM and verifies all 8 digest words
;;;;        (16 total) on-CPU against the FIRM header hashes.
;;;;      - Writes arm11_entry (#x1FF84000) to the real 3DS Boot11 handoff mailbox
;;;;        (#x1FFFFFF8, AXI WRAM), signals Boot11 via PXI_SYNC9 (GIC SPI #x50,
;;;;        sync #xB1), and jumps via BX to arm9_entry (#x08006000).
;;;;   2) Live Boot11 (ARM11 Core 0 at #xFFFF0000) -> NATIVE_FIRM ARM11 Kernel (#x1FF84000):
;;;;      - Boot11 enables PXI_SYNC11 IRQ_EN, waits in WFI for PXI_SYNC9 (GIC SPI #x50),
;;;;        acks GICC_IAR/EOIR, verifies sync #xB1, reads arm11_entry from #x1FFFFFF8,
;;;;        and jumps via BX to #x1FF84000.
;;;;      - NATIVE_FIRM ARM11 kernel initializes GIC for CEVA DSP (SPI #x4A), kicks a
;;;;        live 24-instruction CEVA XpertTeak DSP program via Shared WRAM + APBP
;;;;        (#x10103000), wakes on SPI #x4A, verifies DSP_PSTS/PREP0..2/Shared WRAM,
;;;;        and completes a bidirectional PXI11->9 (#xC1) + PXI9->11 (#xC2) handshake
;;;;        with the decrypted NATIVE_FIRM ARM9 kernel (#x08006000).
;;;;   3) Final State Verification:
;;;;      - ARM11 Core 0 and ARM9 parked cleanly inside their decrypted NATIVE_FIRM
;;;;        kernels, CEVA DSP halted cleanly (ceva-stop == 1, 24 insns), *lle-fault* == 0,
;;;;        arm-irq-line == 0, IRQ9_IF == 0, GICC_IAR == 1023, *lle-unmapped* == u0.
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

;;; Live CEVA XpertTeak DSP program (24 instructions, 92 bytes = 46 halfwords):
;;;   REP0 / DMEM[#x0020] = DMEM[#x0010] + DMEM[#x0011] + CMD1 = #x2108 + #x0345 + #x0400 = #x284D
;;;   REP1 / DMEM[#x0021] = (DMEM[#x0010] - DMEM[#x0011]) ^ DMEM[#x0012] = (#x2108 - #x0345) ^ #x00B7 = #x1D74
;;;   REP2 / DMEM[#x0022] = (CMD0 ^ CMD2) + #x20 = (#xA801 ^ #x006C) + #x20 = #xA88D
(declaim (type (simple-array u8 (92)) *dsp-b111-prog*))
(defparameter *dsp-b111-prog*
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

(defun emit-mov-lsl-imm (rd rm imm5)
  (declare (type u32 rd rm imm5))
  (emit-w (logior #xE1A00000 (ash (logand rd #xF) 12) (ash (logand imm5 #x1F) 7) (logand rm #xF)))
  nil)

(defun emit-mov-lsr-imm (rd rm imm5)
  (declare (type u32 rd rm imm5))
  (emit-w (logior #xE1A00020 (ash (logand rd #xF) 12) (ash (logand imm5 #x1F) 7) (logand rm #xF)))
  nil)

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-ldmia-wb (rn reglist)
  (declare (type u32 rn reglist))
  (emit-w (logior #xE8B00000 (ash (logand rn #xF) 16) (logand reglist #xFFFF)))
  nil)

(defun emit-stmia-wb (rn reglist)
  (declare (type u32 rn reglist))
  (emit-w (logior #xE8A00000 (ash (logand rn #xF) 16) (logand reglist #xFFFF)))
  nil)

(defun emit-bne (target)
  (declare (type u32 target))
  (let* ((t64 target)
         (p64 (+ *emit-pc* 8))
         (delta (- t64 p64))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s64 t64 p64 delta) (type u32 imm24))
    (emit-w (logior #x1A000000 imm24)))
  nil)

(defun emit-bx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF10 (logand rm #xF)))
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

;;; ---- Main Batch 111 Live Execution Test ----------------------------------

(defun test-live-boot9-boot11-firm-chain-of-trust-batch111 ()
  (lle-reset)
  (let ((u0         *lle-unmapped*)
        (insns11-0  *lle-insns*)
        (insns9-0   *lle-arm9-insns*)
        (insnsdsp-0 *lle-dsp-insns*)
        ;; Memory layout
        (firm-base  #x20020000)             ; FIRM header in FCRAM (0x200 bytes)
        (firm-s0    #x20020200)             ; Encrypted Section 0 payload (256 bytes)
        (firm-s1    #x20020300)             ; Encrypted Section 1 payload (640 bytes)
        (a9-entry   #x08006000)             ; NATIVE_FIRM ARM9 kernel target (ARM9 WRAM)
        (a11-entry  #x1FF84000)             ; NATIVE_FIRM ARM11 kernel target (AXI WRAM)
        (b11-mbox   #x1FFFFFF8)             ; Real 3DS Boot11 handoff mailbox (AXI WRAM)
        (log9       #x08001000)             ; ARM9 telemetry log (ARM9 WRAM)
        (log11      #x1FF82000)             ; ARM11 telemetry log (AXI WRAM)
        (key-ea     (+ +crypto-buf+ #x300))
        (iv-ea      (+ +crypto-buf+ #x310))
        ;; Python-verified SHA-256 digests of decrypted Section 0 (ARM9) and Section 1 (ARM11)
        (s0-h0 #x55A1A8FA) (s0-h1 #x8DF839FD) (s0-h2 #xCEB17480) (s0-h3 #x650AA9AF)
        (s0-h4 #xE876BEF2) (s0-h5 #x75375DB5) (s0-h6 #x591CD508) (s0-h7 #x4ACCE719)
        (s1-h0 #xBBCA802A) (s1-h1 #x41A24087) (s1-h2 #x550BFB54) (s1-h3 #xA80E12E7)
        (s1-h4 #x776710EB) (s1-h5 #x06F3F9AF) (s1-h6 #x84E7E022) (s1-h7 #x8B90C980)
        ;; Captured park PCs
        (a9-park  0)
        (a11-park 0))
    (declare (type u64 u0 insns11-0 insns9-0 insnsdsp-0)
             (type u32 firm-base firm-s0 firm-s1 a9-entry a11-entry b11-mbox
                   log9 log11 key-ea iv-ea
                   s0-h0 s0-h1 s0-h2 s0-h3 s0-h4 s0-h5 s0-h6 s0-h7
                   s1-h0 s1-h1 s1-h2 s1-h3 s1-h4 s1-h5 s1-h6 s1-h7
                   a9-park a11-park))

    ;; 1) Zero FIRM image area, logs, handoff mailbox, and target RAM
    (lle-zero-range firm-base #x1000)
    (dotimes (i 64)
      (lle-phys-write32 1 (+ log9 (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ log11 (* i 4)) 0))
    (lle-phys-write32 0 b11-mbox 0)
    (dotimes (i 64)
      (lle-phys-write32 1 (+ a9-entry (* i 4)) 0))
    (dotimes (i 160)
      (lle-phys-write32 0 (+ a11-entry (* i 4)) 0))

    ;; 2) Enable GIC SPI #x50 (PXI_SYNC9) for Boot11 Core 0 WFI wakeup
    ;;    (NATIVE_FIRM ARM11 kernel enables SPI #x4A for CEVA DSP live on-CPU!)
    (gic-enable-core-id #x50 0)

    ;; 3) Map Shared WRAM Data slot 0 -> ARM11 (#x1FF40000) and load CEVA DSP code (held in reset)
    (lle-write8 0 #x10140008 #x81)
    (dotimes (i 16)
      (lle-phys-write32 0 (+ #x1FF40020 (* i 4)) 0))
    (lle-write16 0 #x10103008 #x4003)       ; DSP_PCFG: code bank 0 + auto-inc + hold reset
    (lle-write16 0 #x10103004 0)             ; DSP_PADR = 0
    (dotimes (i 46)
      (let ((w (logior (aref *dsp-b111-prog* (* i 2))
                       (ash (aref *dsp-b111-prog* (+ (* i 2) 1)) 8))))
        (declare (type u32 w))
        (lle-write16 0 #x10103000 w)))

    ;; 4) Assemble Plaintext NATIVE_FIRM Section 0 (ARM9 Kernel at #x08006000, 256B, lit +0xB0)
    (setq *emit-arm9* 1 *emit-pc* a9-entry *emit-lit* (+ a9-entry #xB0))
    (emit-mov 8 0)
    (emit-lit 4  #x10008000)                ; r4  = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 log9)                      ; r11 = log9
    (emit-lit 0  a9-entry)
    (emit-str 0 11 #x60)                    ; log9[0x60] = ARM9 kernel entry marker
    (emit-lit 1 #x00001000)
    (emit-str 1 10 #x00)                    ; IRQ9_IE = bit 12 (PXI_SYNC11)
    (emit-wfi)                              ; wait for NATIVE_FIRM ARM11 kernel PXI_SYNC11
    (emit-ldr 3 10 #x04)
    (emit-str 3 11 #x64)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)
    (emit-str 2 11 #x68)                    ; PXI_SYNC9 byte 0 == #xC1
    (emit-chk-reg 2 #x000000C1)
    (emit-ldr 2 4 #x0C)
    (emit-str 2 11 #x6C)                    ; PXI_RECV9 word 0 == #x11F10001
    (emit-chk-reg 2 #x11F10001)
    (emit-ldr 9 4 #x0C)
    (emit-str 9 11 #x70)                    ; PXI_RECV9 word 1 == DSP digest (#x00009DB4)
    (emit-chk-reg 9 #x00009DB4)
    (emit-str 8 11 #x74)                    ; log9[0x74] = 0 on exact match
    (emit-lit 2 #x99F10001)
    (emit-str 2 4 #x08)                     ; PXI_SEND9 word 0 = ARM9 kernel ACK
    (emit-lit 2 #x5A5A0000)
    (emit-eor 2 2 9)
    (emit-eor 2 2 8)                        ; PXI_SEND9 word 1 = (#x5A5A0000 ^ dsp_digest) ^ r8
    (emit-str 2 4 #x08)
    (emit-lit 1 #xA000C200)
    (emit-str 1 4 #x00)                     ; PXI_SYNC9: IRQ_EN | SPI #x50 | sync #xC2
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; 5) Assemble Plaintext NATIVE_FIRM Section 1 (ARM11 Kernel at #x1FF84000, 640B, lit +0x1F0)
    (setq *emit-arm9* 0 *emit-pc* a11-entry *emit-lit* (+ a11-entry #x1F0))
    (emit-mov 8 0)
    (emit-mov 9 0)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 log11)                     ; r11 = log11
    (emit-lit 0  a11-entry)
    (emit-str 0 11 #x0C)                    ; log11[0x0C] = ARM11 kernel entry marker
    ;; Initialize GIC for CEVA DSP APBP (GIC SPI #x4A) on-CPU
    (emit-lit 4 #x17E01000)                 ; r4 = GICD base
    (emit-mov 0 1)
    (emit-str 0 4 #x000)                    ; GICD_CTLR = 1
    (emit-lit 0 #x00000400)                 ; bit 10 -> SPI #x4A
    (emit-str 0 4 #x108)                    ; GICD_ISENABLER2
    (emit-ldr 0 4 #x848)                    ; GICD_ITARGETSR18
    (emit-lit 1 #x00010000)                 ; target Core 0 on byte 2 (#x4A)
    (emit-orr 0 0 1)
    (emit-str 0 4 #x848)
    (emit-mov 0 #xF0)
    (emit-str 0 10 #x04)                    ; GICC_PMR = #xF0
    (emit-mov 0 1)
    (emit-str 0 10 #x00)                    ; GICC_CTLR = 1
    ;; Kick live CEVA XpertTeak DSP via Shared WRAM + APBP (#x10103000)
    (emit-lit 5 #x1FF40000)
    (emit-lit 1 #x00002108) (emit-strh 1 5 #x20)
    (emit-lit 1 #x00000345) (emit-strh 1 5 #x22)
    (emit-lit 1 #x000000B7) (emit-strh 1 5 #x24)
    (emit-lit 4 #x10103000)
    (emit-lit 1 #x0000A801) (emit-strh 1 4 #x20) ; DSP_PCOM0
    (emit-lit 1 #x00000400) (emit-strh 1 4 #x28) ; DSP_PCOM1
    (emit-lit 1 #x0000006C) (emit-strh 1 4 #x30) ; DSP_PCOM2
    (emit-mov 1 #x07)       (emit-strh 1 4 #x10) ; DSP_PSEM
    (emit-lit 1 #x0000FFFB) (emit-strh 1 4 #x14) ; DSP_PMASK
    (emit-lit 1 #x00000E02) (emit-strh 1 4 #x08) ; DSP_PCFG: release reset + REP0..2 IRQ_EN
    (emit-wfi)                                   ; wake on CEVA DSP GIC SPI #x4A
    (emit-ldr 3 10 #x0C)    (emit-str 3 11 #x10) (emit-chk-reg 3 #x0000004A)
    (emit-ldrh 2 4 #x0C)    (emit-str 2 11 #x14) (emit-chk-reg 2 #x00001D24)
    (emit-ldrh 2 4 #x24)    (emit-str 2 11 #x18) (emit-eor 9 9 2) (emit-chk-reg 2 #x0000284D)
    (emit-ldrh 2 4 #x2C)    (emit-str 2 11 #x1C) (emit-eor 9 9 2) (emit-chk-reg 2 #x00001D74)
    (emit-ldrh 2 4 #x34)    (emit-str 2 11 #x20) (emit-eor 9 9 2) (emit-chk-reg 2 #x0000A88D)
    (emit-mov 1 #x04)       (emit-strh 1 4 #x18) ; DSP_PCLEAR bit 2
    (emit-str 3 10 #x10)                         ; GICC_EOIR = #x4A
    (emit-ldrh 2 5 #x40)    (emit-str 2 11 #x24) (emit-chk-reg 2 #x0000284D)
    (emit-ldrh 2 5 #x42)    (emit-str 2 11 #x28) (emit-chk-reg 2 #x00001D74)
    (emit-ldrh 2 5 #x44)    (emit-str 2 11 #x2C) (emit-chk-reg 2 #x0000A88D)
    (emit-str 9 11 #x30)    (emit-chk-reg 9 #x00009DB4)
    ;; Final PXI11->9 + PXI9->11 Handshake with NATIVE_FIRM ARM9 Kernel
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)  ; PXI_CNT11 FIFO enable
    (emit-lit 0 #x11F10001) (emit-str 0 4 #x08)  ; PXI_SEND11 word 0 = ARM11 kernel ready
    (emit-str 9 4 #x08)                          ; PXI_SEND11 word 1 = DSP digest (#x00009DB4)
    (emit-lit 0 #xA000C100) (emit-str 0 4 #x00)  ; PXI_SYNC11: IRQ_EN | ARM9 IRQ #12 | sync #xC1
    (emit-wfi)                                   ; wake on ARM9 kernel PXI_SYNC9 -> GIC SPI #x50
    (emit-ldr 3 10 #x0C)    (emit-str 3 10 #x10) ; GICC_IAR == #x50, GICC_EOIR = #x50
    (emit-str 3 11 #x34)    (emit-chk-reg 3 #x00000050)
    (emit-ldrb 2 4 #x00)    (emit-str 2 11 #x38) (emit-chk-reg 2 #x000000C2)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x3C) (emit-chk-reg 2 #x99F10001)
    (emit-ldr 2 4 #x0C)     (emit-str 2 11 #x40) (emit-chk-reg 2 #x5A5A9DB4)
    (emit-str 8 11 #x44)                         ; log11[0x44] = 0 on exact match
    (setq a11-park *emit-pc*)
    (emit-park)

    ;; 6) Copy plaintext Section 0 & Section 1 into FCRAM FIRM buffer, AES-128-CBC encrypt
    ;;    in-place, and ZERO target RAM (#x08006000 and #x1FF84000) so only Boot9 can restore them!
    (dotimes (i 64)
      (lle-phys-write32 1 (+ firm-s0 (* i 4)) (lle-phys-read32 1 (+ a9-entry (* i 4))))
      (lle-phys-write32 1 (+ a9-entry (* i 4)) 0))
    (dotimes (i 160)
      (lle-phys-write32 0 (+ firm-s1 (* i 4)) (lle-phys-read32 0 (+ a11-entry (* i 4))))
      (lle-phys-write32 0 (+ a11-entry (* i 4)) 0))

    ;; Encrypt Section 0 (16 blocks) & Section 1 (40 blocks) with AES-128-CBC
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
    (dotimes (b 16)
      (aes-cbc-encrypt (+ firm-s0 (* b 16)) 16))
    (mem-write 32 (+ iv-ea 0)   #x10111213 :be)
    (mem-write 32 (+ iv-ea 4)   #x14151617 :be)
    (mem-write 32 (+ iv-ea 8)   #x18191A1B :be)
    (mem-write 32 (+ iv-ea 12)  #x1C1D1E1F :be)
    (aes-set-iv iv-ea)
    (dotimes (b 40)
      (aes-cbc-encrypt (+ firm-s1 (* b 16)) 16))

    ;; Cross-check encrypted FCRAM ciphertexts against Python-verified AES-128-CBC vectors
    (check-eq 1 (lle-phys-read32 1 (+ firm-s0 0)) #x21AA1803)
    (check-eq 2 (lle-phys-read32 1 (+ firm-s0 4)) #x598C41A8)
    (check-eq 3 (lle-phys-read32 0 (+ firm-s1 0)) #xC46F4E9E)
    (check-eq 4 (lle-phys-read32 0 (+ firm-s1 4)) #x75C60FD4)
    ;; Confirm target RAM is zeroed before Boot9 runs
    (check-eq 5 (lle-phys-read32 1 a9-entry)  0)
    (check-eq 6 (lle-phys-read32 0 a11-entry) 0)

    ;; 7) Populate Real 3DS FIRM Header at #x20020000 with Python-verified SHA-256 hashes
    (lle-phys-write32 1 (+ firm-base #x00) #x4D524946) ; "FIRM"
    (lle-phys-write32 1 (+ firm-base #x04) 0)          ; boot_priority
    (lle-phys-write32 1 (+ firm-base #x08) a11-entry)  ; arm11_entry = #x1FF84000
    (lle-phys-write32 1 (+ firm-base #x0C) a9-entry)   ; arm9_entry  = #x08006000
    ;; Section 0 descriptor (+0x40..+0x6F): ARM9 WRAM #x08006000, 256 bytes
    (lle-phys-write32 1 (+ firm-base #x40) #x00000200) ; offset
    (lle-phys-write32 1 (+ firm-base #x44) a9-entry)   ; address
    (lle-phys-write32 1 (+ firm-base #x48) #x00000100) ; size = 256B
    (lle-phys-write32 1 (+ firm-base #x4C) 0)          ; copy_method = ARM9
    (lle-phys-write32 1 (+ firm-base #x50) s0-h0)
    (lle-phys-write32 1 (+ firm-base #x54) s0-h1)
    (lle-phys-write32 1 (+ firm-base #x58) s0-h2)
    (lle-phys-write32 1 (+ firm-base #x5C) s0-h3)
    (lle-phys-write32 1 (+ firm-base #x60) s0-h4)
    (lle-phys-write32 1 (+ firm-base #x64) s0-h5)
    (lle-phys-write32 1 (+ firm-base #x68) s0-h6)
    (lle-phys-write32 1 (+ firm-base #x6C) s0-h7)
    ;; Section 1 descriptor (+0x70..+0x9F): AXI WRAM #x1FF84000, 640 bytes
    (lle-phys-write32 1 (+ firm-base #x70) #x00000300) ; offset
    (lle-phys-write32 1 (+ firm-base #x74) a11-entry)  ; address
    (lle-phys-write32 1 (+ firm-base #x78) #x00000280) ; size = 640B
    (lle-phys-write32 1 (+ firm-base #x7C) 1)          ; copy_method = ARM11
    (lle-phys-write32 1 (+ firm-base #x80) s1-h0)
    (lle-phys-write32 1 (+ firm-base #x84) s1-h1)
    (lle-phys-write32 1 (+ firm-base #x88) s1-h2)
    (lle-phys-write32 1 (+ firm-base #x8C) s1-h3)
    (lle-phys-write32 1 (+ firm-base #x90) s1-h4)
    (lle-phys-write32 1 (+ firm-base #x94) s1-h5)
    (lle-phys-write32 1 (+ firm-base #x98) s1-h6)
    (lle-phys-write32 1 (+ firm-base #x9C) s1-h7)

    ;; 8) Assemble Live Boot9 ROM at ARM9 #xFFFF0000 (lit pool #xFFFF0600)
    (setq *emit-arm9* 1 *emit-pc* #xFFFF0000 *emit-lit* #xFFFF0600)
    (emit-mov 8 0)                          ; r8  = Boot9 mismatch accumulator
    (emit-lit 9  firm-base)                 ; r9  = FIRM header base (#x20020000)
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 log9)                      ; r11 = log9
    (emit-lit 4  #x10009000)                ; r4  = ARM9 AES base
    ;; Verify FIRM magic == "FIRM" (#x4D524946)
    (emit-ldr 2 9 #x00)
    (emit-str 2 11 #x00)
    (emit-chk-reg 2 #x4D524946)
    ;; Load AES-128 FIRM key into keyslot #x11
    (emit-mov 2 #x91)                       ; AES_KEYCNT = slot #x11 | FIFO flush
    (emit-strb 2 4 #x011)
    (emit-lit 2 #x2B7E1516) (emit-str 2 4 #x100)
    (emit-lit 2 #x28AED2A6) (emit-str 2 4 #x100)
    (emit-lit 2 #xABF71588) (emit-str 2 4 #x100)
    (emit-lit 2 #x09CF4F3C) (emit-str 2 4 #x100)
    (emit-mov 2 #x11)
    (emit-strb 2 4 #x010)                   ; AES_KEYSEL = slot #x11
    ;; Decrypt & SHA-256 verify Section 0 (ARM9 WRAM #x08006000, 256B -> SHA_BLKCNT=5)
    (emit-boot9-load-verify-section #x40 #x00010203 #x04050607 #x08090A0B #x0C0D0E0F
                                    5 #x04 #x08 #x0C #x10)
    ;; Decrypt & SHA-256 verify Section 1 (AXI WRAM #x1FF84000, 640B -> SHA_BLKCNT=11)
    (emit-boot9-load-verify-section #x70 #x10111213 #x14151617 #x18191A1B #x1C1D1E1F
                                    11 #x30 #x34 #x38 #x3C)
    ;; Record Boot9 verification status (must be 0)
    (emit-str 8 11 #x5C)
    ;; Write arm11_entry (#x1FF84000) to real 3DS Boot11 handoff mailbox (#x1FFFFFF8)
    (emit-ldr 2 9 #x08)
    (emit-lit 3 b11-mbox)
    (emit-str 2 3 #x00)
    ;; Enable PXI9 FIFO and wake Boot11 via PXI_SYNC9 (GIC SPI #x50, sync #xB1)
    (emit-lit 4 #x10008000)
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04) ; PXI_CNT9 FIFO enable
    (emit-lit 0 #xA000B100) (emit-str 0 4 #x00) ; PXI_SYNC9: IRQ_EN | SPI #x50 | sync #xB1
    ;; Jump to verified NATIVE_FIRM ARM9 kernel entry (#x08006000)
    (emit-ldr 0 9 #x0C)
    (emit-bx 0)

    ;; 9) Assemble Live Boot11 ROM at ARM11 #xFFFF0000 (lit pool #xFFFF0200)
    (setq *emit-arm9* 0 *emit-pc* #xFFFF0000 *emit-lit* #xFFFF0200)
    (emit-lit 4  #x10163000)                ; r4  = PXI11 base
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 log11)                     ; r11 = log11
    (emit-lit 0  #x80000000)
    (emit-str 0 4 #x00)                     ; PXI_SYNC11 IRQ_EN so Boot9 PXI_SYNC9 raises SPI #x50
    (emit-wfi)                              ; wait in Boot11 for Boot9 PXI_SYNC9 (GIC SPI #x50)
    (emit-ldr 3 10 #x0C)
    (emit-str 3 11 #x00)                    ; log11[0x00] = GICC_IAR (#x50)
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)
    (emit-str 2 11 #x04)                    ; log11[0x04] = PXI_SYNC11 byte 0 (#xB1)
    (emit-lit 5 b11-mbox)
    (emit-ldr 0 5 #x00)                     ; read arm11_entry (#x1FF84000) from #x1FFFFFF8
    (emit-str 0 11 #x08)                    ; log11[0x08] = arm11_entry
    (emit-bx 0)                             ; jump to verified NATIVE_FIRM ARM11 kernel!

    ;; 10) Cold-boot ARM946E-S from Boot9 (#xFFFF0000) and ARM11 Core 0 from Boot11 (#xFFFF0000)
    (setf (arm-pc *arm9*)    #xFFFF0000 (arm-cpsr *arm9*)    #xDF (arm-halted *arm9*)    0
          (arm-pc *arm11-0*) #xFFFF0000 (arm-cpsr *arm11-0*) #xDF (arm-halted *arm11-0*) 0)
    (setq *bus-master* 0)

    ;; 11) Step live Boot9 + Boot11 -> FIRM decrypt/verify -> NATIVE_FIRM + CEVA DSP execution
    (dotimes (i 3000) (lle-step))

    ;; 12) Verify all 3 processors (ARM9, ARM11 Core 0, CEVA DSP) completed & parked cleanly
    (check-eq 7  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 8  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 9  (if (= (- *lle-dsp-insns* insnsdsp-0) 24) 1 0) 1)
    (check-eq 10 (ceva-stop *dsp*) 1)
    (check-eq 11 (arm-pc *arm9*)    a9-park)
    (check-eq 12 (arm-pc *arm11-0*) a11-park)
    (check-eq 13 (arm-halted *arm9*)    0)
    (check-eq 14 (arm-halted *arm11-0*) 0)

    ;; 13) Verify Boot9 decrypted Section 0 & Section 1 into target RAM bit-for-bit
    (check-eq 15 (lle-phys-read32 1 (+ a9-entry 0))  #xE3A08000)
    (check-eq 16 (lle-phys-read32 1 (+ a9-entry 4))  #xE59F40A4)
    (check-eq 17 (lle-phys-read32 0 (+ a11-entry 0)) #xE3A08000)
    (check-eq 18 (lle-phys-read32 0 (+ a11-entry 4)) #xE3A09000)

    ;; 14) Verify Boot9 FIRM Header, AES-128-CBC IRQs, SHA-256 Digests (all 16 words), & Handoff
    (check-eq 19 (lle-phys-read32 1 (+ log9 #x00)) #x4D524946) ; "FIRM"
    (check-eq 20 (lle-phys-read32 1 (+ log9 #x04)) #x00008000) ; S0 AES IRQ9 #15
    (check-eq 21 (lle-phys-read32 1 (+ log9 #x08)) #x00200000) ; S0 SHA IRQ9 #21
    (check-eq 22 (lle-phys-read32 1 (+ log9 #x0C)) 5)          ; S0 SHA_BLKCNT == 5
    (check-eq 23 (lle-phys-read32 1 (+ log9 #x10)) s0-h0)
    (check-eq 24 (lle-phys-read32 1 (+ log9 #x14)) s0-h1)
    (check-eq 25 (lle-phys-read32 1 (+ log9 #x18)) s0-h2)
    (check-eq 26 (lle-phys-read32 1 (+ log9 #x1C)) s0-h3)
    (check-eq 27 (lle-phys-read32 1 (+ log9 #x20)) s0-h4)
    (check-eq 28 (lle-phys-read32 1 (+ log9 #x24)) s0-h5)
    (check-eq 29 (lle-phys-read32 1 (+ log9 #x28)) s0-h6)
    (check-eq 30 (lle-phys-read32 1 (+ log9 #x2C)) s0-h7)
    (check-eq 31 (lle-phys-read32 1 (+ log9 #x30)) #x00008000) ; S1 AES IRQ9 #15
    (check-eq 32 (lle-phys-read32 1 (+ log9 #x34)) #x00200000) ; S1 SHA IRQ9 #21
    (check-eq 33 (lle-phys-read32 1 (+ log9 #x38)) 11)         ; S1 SHA_BLKCNT == 11
    (check-eq 34 (lle-phys-read32 1 (+ log9 #x3C)) s1-h0)
    (check-eq 35 (lle-phys-read32 1 (+ log9 #x40)) s1-h1)
    (check-eq 36 (lle-phys-read32 1 (+ log9 #x44)) s1-h2)
    (check-eq 37 (lle-phys-read32 1 (+ log9 #x48)) s1-h3)
    (check-eq 38 (lle-phys-read32 1 (+ log9 #x4C)) s1-h4)
    (check-eq 39 (lle-phys-read32 1 (+ log9 #x50)) s1-h5)
    (check-eq 40 (lle-phys-read32 1 (+ log9 #x54)) s1-h6)
    (check-eq 41 (lle-phys-read32 1 (+ log9 #x58)) s1-h7)
    (check-eq 42 (lle-phys-read32 1 (+ log9 #x5C)) 0)          ; Boot9 on-CPU diff == 0
    (check-eq 43 (lle-phys-read32 0 b11-mbox)      a11-entry)  ; Mailbox #x1FFFFFF8 == #x1FF84000

    ;; 15) Verify Boot11 Wakeup, NATIVE_FIRM ARM11 Kernel, CEVA DSP, & Final PXI Handshake
    (check-eq 44 (lle-phys-read32 0 (+ log11 #x00)) #x00000050) ; Boot11 GICC_IAR == #x50
    (check-eq 45 (lle-phys-read32 0 (+ log11 #x04)) #x000000B1) ; Boot11 PXI_SYNC11 == #xB1
    (check-eq 46 (lle-phys-read32 0 (+ log11 #x08)) a11-entry)  ; Boot11 mailbox read
    (check-eq 47 (lle-phys-read32 0 (+ log11 #x0C)) a11-entry)  ; ARM11 kernel entry
    (check-eq 48 (lle-phys-read32 0 (+ log11 #x10)) #x0000004A) ; DSP GICC_IAR == #x4A
    (check-eq 49 (lle-phys-read32 0 (+ log11 #x14)) #x00001D24) ; DSP_PSTS
    (check-eq 50 (lle-phys-read32 0 (+ log11 #x18)) #x0000284D) ; DSP_PREP0
    (check-eq 51 (lle-phys-read32 0 (+ log11 #x1C)) #x00001D74) ; DSP_PREP1
    (check-eq 52 (lle-phys-read32 0 (+ log11 #x20)) #x0000A88D) ; DSP_PREP2
    (check-eq 53 (lle-phys-read32 0 (+ log11 #x24)) #x0000284D) ; Shared WRAM 0
    (check-eq 54 (lle-phys-read32 0 (+ log11 #x28)) #x00001D74) ; Shared WRAM 1
    (check-eq 55 (lle-phys-read32 0 (+ log11 #x2C)) #x0000A88D) ; Shared WRAM 2
    (check-eq 56 (lle-phys-read32 0 (+ log11 #x30)) #x00009DB4) ; DSP XOR digest
    (check-eq 57 (lle-phys-read32 0 (+ log11 #x34)) #x00000050) ; Final PXI GICC_IAR
    (check-eq 58 (lle-phys-read32 0 (+ log11 #x38)) #x000000C2) ; Final PXI_SYNC11 == #xC2
    (check-eq 59 (lle-phys-read32 0 (+ log11 #x3C)) #x99F10001) ; ARM9 kernel ACK
    (check-eq 60 (lle-phys-read32 0 (+ log11 #x40)) #x5A5A9DB4) ; ARM9 echoed XOR token
    (check-eq 61 (lle-phys-read32 0 (+ log11 #x44)) 0)          ; ARM11 kernel on-CPU diff == 0

    ;; 16) Verify NATIVE_FIRM ARM9 Kernel Execution & PXI Handshake
    (check-eq 62 (lle-phys-read32 1 (+ log9 #x60)) a9-entry)    ; ARM9 kernel entry
    (check-eq 63 (lle-phys-read32 1 (+ log9 #x64)) #x00001000)  ; ARM9 PXI_SYNC11 IRQ9 #12
    (check-eq 64 (lle-phys-read32 1 (+ log9 #x68)) #x000000C1)  ; ARM9 PXI_SYNC9 == #xC1
    (check-eq 65 (lle-phys-read32 1 (+ log9 #x6C)) #x11F10001)  ; ARM9 PXI_RECV9 word 0
    (check-eq 66 (lle-phys-read32 1 (+ log9 #x70)) #x00009DB4)  ; ARM9 PXI_RECV9 word 1
    (check-eq 67 (lle-phys-read32 1 (+ log9 #x74)) 0)           ; ARM9 kernel on-CPU diff == 0

    ;; 17) Verify Clean Final Hardware State
    (check-eq 68 *lle-fault* 0)
    (check-eq 69 (arm-irq-line *arm11-0*) 0)
    (check-eq 70 (arm-irq-line *arm9*)    0)
    (check-eq 71 (lle-phys-read32 1 #x10001004) 0)               ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 72 (lle-phys-read32 0 #x17E0010C) 1023)            ; GICC_IAR == 1023
    (check-eq 73 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-boot9-boot11-firm-chain-of-trust-batch111)
  (when (/= *fail* 0)
    (error "ctr_lle_live_boot9_boot11_firm_chain_of_trust_batch111 failed"))
  (say 0 "ctr_lle_live_boot9_boot11_firm_chain_of_trust_batch111: PASS")
  nil)

(main)
