;;;; live_native_firm_svc_process9_pica200_pdc_batch112.lisp - 3DS (CTR) LLE Batch 112:
;;;;   Live NATIVE_FIRM ARM11 Kernel HIVECS SVC + Userland Process (User Mode #x10 +
;;;;   TLS TPIDRURO) + ARM9 Process9 PXI Service (TMIO0 SD/eMMC + Hardware SHA-256) +
;;;;   PICA200 3D Command List + PSC0 + PPF + PDC0 VBlank (SPI #x2A):
;;;;   1) ARM11 Core 0 NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - Configures ARMv6 VMSA L1/L2 MMU (AXI WRAM AP=3 User+Kernel; FCRAM, VRAM,
;;;;        PXI11, GPU/PSC0/PPF/PDC0/PICA200, GIC, and HIVECS VA #xFFFF0000 -> PA
;;;;        #x1FFF4000 all AP=1 Kernel-only) + SCTLR M=1, V=1 (HIVECS).
;;;;      - Configures TPIDRURO (c13,c0,3) = #x1FF83000 (userland TLS base, 3DS IPC
;;;;        cmdbuf at TLS+#x80 = #x1FF83080), initializes SP_svc, enables PXI11,
;;;;        drops to User Mode (#xD0, CPSR[4:0]=#x10), and branches to HomeMenu-style
;;;;        userland (#x1FF81000).
;;;;   2) Userland -> SVC #0x32 (SendSyncRequest pxi:fs) -> ARM9 Process9:
;;;;      - Userland verifies CPSR[4:0]==#x10, reads TPIDRURO via MRC p15 c13,c0,3,
;;;;        writes 3DS IPC cmdbuf (#x00010080, LBA=2, len=512), and calls SVC #0x32.
;;;;      - Kernel HIVECS SVC #0x32 handler forwards FS request over PXI11->9 +
;;;;        PXI_SYNC11 (IRQ9 #12, sync #xF5) and waits in WFI for GIC SPI #x50.
;;;;      - ARM9 Process9 (#x08000000) wakes on IRQ9 #12, runs live TMIO0 (#x10006000)
;;;;        CMD18 512-byte SD sector 2 read into FCRAM #x20008000 (IRQ9 #16), hashes
;;;;        the 512-byte sector with hardware SHA-256 (#x1000A000, IRQ9 #21, BLKCNT=9,
;;;;        Python-verified H0=#x63A0AE29), verifies header/footer on-CPU, and replies
;;;;        result=0 + SHA-256 H0 over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x95).
;;;;      - Kernel writes Process9 reply into userland TLS cmdbuf and returns via
;;;;        MOVS pc, lr; userland verifies result==0 and SHA-256 H0==#x63A0AE29.
;;;;   3) Userland -> SVC #0x24 (GSPGPU) -> PSC0 + PICA200 + PPF + PDC0 VBlank (SPI #x2A):
;;;;      - Userland writes GSPGPU submit cmdbuf (RGBA8 clear #x48B4C8FF) and calls
;;;;        SVC #0x24.
;;;;      - Kernel HIVECS SVC #0x24 handler executes live PSC0 VRAM fill (8x8 RGBA8
;;;;        #x48B4C8FF at #x18020000, SPI #x2C), live PICA200 3D command list
;;;;        (List A -> List B P3D IRQ #x101, SPI #x2F), live PPF display transfer
;;;;        (RGBA8 -> RGB565 #x4DB9 at #x18040000, SPI #x2E), configures PDC0 Top LCD
;;;;        (#x10400400, A1=#x18040000, RGB565), and waits in WFI for live pdc-on-vblank
;;;;        (GIC SPI #x2A).
;;;;      - Kernel acks PDC0 SPI #x2A, writes reply to userland TLS, and returns to
;;;;        User Mode (#x10); userland verifies all replies and parks cleanly in User Mode.
;;;;   4) Final State Verification:
;;;;      - Both CPUs parked cleanly (ARM11 in User mode #x10, ARM9 in SVC mode #x13),
;;;;        *lle-fault* == 0, arm-irq-line == 0, IRQ9_IF == 0, GICC_IAR == 1023,
;;;;        *lle-unmapped* == u0.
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

;;; ---- A32 Emitters --------------------------------------------------------

(defun emit-w (word)
  (declare (type u32 word))
  (lle-phys-write32 *emit-arm9* *emit-pc* word)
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
    (lle-phys-write32 *emit-arm9* *emit-lit* val)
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

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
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

;;; ---- Main Batch 112 Live Execution Test ----------------------------------

(defun test-live-native-firm-svc-process9-pica200-pdc-batch112 ()
  (lle-reset)
  (let ((u0         *lle-unmapped*)
        (insns11-0  *lle-insns*)
        (insns9-0   *lle-arm9-insns*)
        ;; VMSA Page Tables (FCRAM)
        (ttbr0      #x20000000)
        (l2-vec     #x20004000)
        ;; FCRAM buffers (privileged-only AP=1)
        (fcram-sd   #x20008000)             ; 512-byte TMIO0 SD sector 2 buffer
        (pica-lista #x2000B000)             ; PICA200 Command List A
        (pica-listb #x2000B200)             ; PICA200 Command List B (P3D IRQ #x101)
        ;; VRAM buffers (privileged-only AP=1)
        (psc0-vram  #x18020000)             ; PSC0 8x8 RGBA8 clear target (256B)
        (ppf-vram   #x18040000)             ; PPF 8x8 RGB565 output (128B) & PDC0 FB A1
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern   #x1FF80000)             ; NATIVE_FIRM ARM11 kernel init
        (a11-user   #x1FF81000)             ; HomeMenu-style userland process (mode #x10)
        (kern-log   #x1FF82000)             ; Kernel SVC telemetry log
        (user-log   #x1FF82800)             ; Userland telemetry log
        (user-tls   #x1FF83000)             ; TPIDRURO TLS base (IPC cmdbuf at +0x80)
        (user-sp    #x1FF83800)             ; Userland SP_usr
        (svc-sp     #x1FFF0800)             ; Kernel SP_svc
        (hivecs-pa  #x1FFF4000)             ; PA backing HIVECS VA #xFFFF0000 (AP=1)
        ;; ARM946E-S Process9 layout
        (p9-entry   #x08000000)             ; Process9 PXI service entry
        (p9-log     #x08002000)             ; Process9 telemetry log
        ;; Python-verified SHA-256 digest of seeded 512-byte SD sector 2
        (sd-h0 #x63A0AE29) (sd-h1 #x924FD5C2) (sd-h2 #x69DCC703) (sd-h3 #x8CF94381)
        (sd-h4 #x20A1A281) (sd-h5 #x1AC21ECA) (sd-h6 #x8C7FF58C) (sd-h7 #xD5055CC8)
        ;; Assembly-time trackers
        (pica-n   0)
        (a11-park 0)
        (a9-park  0)
        (p9-sd-loop 0)
        (p9-sha-loop 0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec fcram-sd pica-lista pica-listb
                   psc0-vram ppf-vram a11-kern a11-user kern-log user-log
                   user-tls user-sp svc-sp hivecs-pa p9-entry p9-log
                   sd-h0 sd-h1 sd-h2 sd-h3 sd-h4 sd-h5 sd-h6 sd-h7
                   pica-n a11-park a9-park p9-sd-loop p9-sha-loop))

    ;; 1) Configure ARM11 Core 0 GIC SPIs:
    ;;    #x2A (PDC0 VBlank), #x2C (PSC0), #x2E (PPF), #x2F (PICA200 P3D), #x50 (PXI_SYNC9)
    (gic-enable-core-id #x2A 0)
    (gic-enable-core-id #x2C 0)
    (gic-enable-core-id #x2E 0)
    (gic-enable-core-id #x2F 0)
    (gic-enable-core-id #x50 0)

    ;; 2) Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11), #16 (TMIO0), #21 (SHA)
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 16) (ash 1 21)))
    ;; Pre-enable PXI9 FIFO + PXI_SYNC9 IRQ_EN so ARM11 PXI_SYNC11 wakes WFI-halted ARM9 Process9
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, FCRAM buffers, VRAM targets, TLS, and logs
    (lle-zero-range ttbr0 #x5000)
    (dotimes (i 128)
      (lle-phys-write32 0 (+ fcram-sd (* i 4)) 0)
      (lle-phys-write32 0 (+ psc0-vram (* i 4)) 0)
      (lle-phys-write32 0 (+ ppf-vram (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user-tls (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log (* i 4)) 0))

    ;; 4) Seed TMIO0 SD card sector 2 (LBA 2 -> byte offset #x400..#x5FF, 512 bytes = 128 words)
    ;;    SHA-256 = 63A0AE29 924FD5C2 69DCC703 8CF94381 20A1A281 1AC21ECA 8C7FF58C D5055CC8
    (tmio-sd-clear)
    (sd-write-word #x400 #x53443132)        ; header "SD12"
    (dotimes (i 126)
      (let ((idx (+ i 1)))
        (declare (type u32 idx))
        (sd-write-word (+ #x400 (* idx 4)) (+ #x11200000 (* idx #x00010005)))))
    (sd-write-word #x5FC #xCAFE112F)        ; footer
    (tmio-sd-set-inserted 1)

    ;; 5) Stage PICA200 Command List A (viewport, scissor, color/depth FB, jump to List B) + List B (P3D IRQ #x101)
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

    ;; 6) Build ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x180 (VRAM), #x101 (PXI11), #x104 (GPU/PSC0/PPF/PDC0/PICA200),
    ;;      #x17E (GIC): AP=1 Kernel-only (#x...00402)
    ;;    - #xFFF -> L2 l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x180 2)) #x18000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x104 2)) #x10400402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))

    ;; 7) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handler at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #x600))
    (setq *emit-pc* (+ hivecs-pa #x08))
    (emit-b (+ hivecs-pa #x40))             ; HIVECS SVC vector (+0x08) -> #xFFFF0040

    ;; SVC Dispatcher at PA #x1FFF4040 (VA #xFFFF0040)
    (setq *emit-pc* (+ hivecs-pa #x40))
    (emit-w #xE92D4FFE)                     ; STMFD sp!, {r1-r11, lr}
    (emit-w #xE51E1004)                     ; LDR r1, [lr, #-4] -> SVC opcode
    (emit-and-imm 1 1 #xFF)                 ; r1 = SVC number (#x32 or #x24)
    (emit-mrs-spsr 2)                       ; r2 = SPSR_svc
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)                 ; r3 = #x13 (SVC mode)
    (emit-mrc-p15 5 13 0 3)                 ; r5 = TPIDRURO (#x1FF83000)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 1 #x32)
    (emit-beq (+ hivecs-pa #x80))           ; SVC #0x32 -> SendSyncRequest (pxi:fs)
    (emit-cmp-imm 1 #x24)
    (emit-beq (+ hivecs-pa #x180))          ; SVC #0x24 -> GSPGPU (PSC0+PICA200+PPF+PDC0)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x80))
      (error "SVC dispatcher overflow"))

    ;; SVC #0x32 Handler at PA #x1FFF4080 (VA #xFFFF0080): SendSyncRequest -> ARM9 Process9 (pxi:fs)
    (setq *emit-pc* (+ hivecs-pa #x80))
    (emit-str 1 11 #x00)                    ; kern-log[0x00] = #x32
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; kern-log[0x04] = SPSR_svc mode (#x10 User)
    (emit-str 3 11 #x08)                    ; kern-log[0x08] = CPSR mode (#x13 SVC)
    (emit-str 0 11 #x0C)                    ; kern-log[0x0C] = session handle (#x00010001)
    ;; Read userland IPC cmdbuf from [TPIDRURO + #x80] and forward over PXI11->9
    (emit-ldr 6 5 #x80)                     ; cmdbuf[0] = #x00010080 (pxi:fs ReadSector)
    (emit-ldr 7 5 #x84)                     ; cmdbuf[1] = 2 (SD LBA)
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-str 6 4 #x08)                     ; PXI_SEND11 word 0 = IPC header
    (emit-str 7 4 #x08)                     ; PXI_SEND11 word 1 = SD LBA
    (emit-lit 1 fcram-sd)
    (emit-str 1 4 #x08)                     ; PXI_SEND11 word 2 = FCRAM destination
    (emit-lit 1 #xA000F500)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xF5
    (emit-str 1 4 #x00)                     ; PXI_SYNC11 -> wakes ARM9 Process9
    ;; Wait in WFI for ARM9 Process9 reply (PXI_SYNC9 -> GIC SPI #x50)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x10)                    ; kern-log[0x10] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x95
    (emit-str 2 11 #x14)                    ; kern-log[0x14] = #x95
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11 word 0 = Process9 result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11 word 1 = SHA-256 H0 (#x63A0AE29)
    (emit-str 6 11 #x18)                    ; kern-log[0x18] = result (0)
    (emit-str 7 11 #x1C)                    ; kern-log[0x1C] = SHA-256 H0
    ;; Write reply into userland TLS cmdbuf ([r5 + #x80])
    (emit-lit 1 #x000100C0)                 ; IPC reply header
    (emit-str 1 5 #x80)                     ; cmdbuf[0] = #x000100C0
    (emit-str 6 5 #x84)                     ; cmdbuf[1] = result (0)
    (emit-str 7 5 #x88)                     ; cmdbuf[2] = SHA-256 H0
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x180))
      (error "SVC #0x32 handler overflow"))

    ;; SVC #0x24 Handler at PA #x1FFF4180 (VA #xFFFF0180): GSPGPU (PSC0 + PICA200 + PPF + PDC0 VBlank)
    (setq *emit-pc* (+ hivecs-pa #x180))
    (emit-str 1 11 #x20)                    ; kern-log[0x20] = #x24
    (emit-str 0 11 #x24)                    ; kern-log[0x24] = GSP handle (#x00020001)
    (emit-ldr 6 5 #x84)                     ; r6 = userland clear color (#x48B4C8FF)

    ;; 7a) Live PSC0 VRAM Clear (#x10400010..#x1040001C: 8x8 RGBA8 #x48B4C8FF) -> GIC SPI #x2C
    (emit-lit 4 #x10400000)
    (emit-lit 1 (ash psc0-vram -3))
    (emit-str 1 4 #x10)                     ; PSC0 start (#x18020000 >> 3)
    (emit-lit 1 (ash (+ psc0-vram 256) -3))
    (emit-str 1 4 #x14)                     ; PSC0 end (256 bytes = 64 RGBA8 pixels)
    (emit-str 6 4 #x18)                     ; PSC0 fill value (#x48B4C8FF)
    (emit-lit 1 #x00000201)
    (emit-str 1 4 #x1C)                     ; PSC0 32-bit trigger -> SPI #x2C
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x2C
    (emit-str 3 11 #x28)                    ; kern-log[0x28] = #x2C
    (emit-mov 1 0)
    (emit-str 1 4 #x1C)                     ; clear PSC0 IRQ latch + SPI #x2C
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-lit 7 psc0-vram)
    (emit-ldr 1 7 #x00)
    (emit-str 1 11 #x2C)                    ; kern-log[0x2C] = psc0_vram[0x00] (#x48B4C8FF)
    (emit-ldr 1 7 #xFC)
    (emit-str 1 11 #x30)                    ; kern-log[0x30] = psc0_vram[0xFC] (#x48B4C8FF)

    ;; 7b) Live PICA200 3D Command List (#x104018E0..#x104018F0, List A -> List B) -> GIC SPI #x2F
    (emit-lit 4 #x10401800)
    (emit-mov 1 pica-n)
    (emit-str 1 4 #xE0)                     ; CMDBUF_SIZE0 = pica-n
    (emit-lit 1 (ash pica-lista -3))
    (emit-str 1 4 #xE8)                     ; CMDBUF_ADDR0 = pica-lista >> 3
    (emit-mov 1 1)
    (emit-str 1 4 #xF0)                     ; CMDBUF_TRIGGER0 = 1 -> SPI #x2F
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x2F
    (emit-str 3 11 #x34)                    ; kern-log[0x34] = #x2F
    (emit-lit 4 #x10401000)
    (emit-mov 1 1)
    (emit-str 1 4 #x44)                     ; clear P3D IRQ latch + SPI #x2F
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-ldr 1 4 (* #x041 4))              ; viewport half-width (#x0032F000)
    (emit-str 1 11 #x38)                    ; kern-log[0x38]
    (emit-ldr 1 4 (* #x11D 4))              ; color FB addr (#x03000000)
    (emit-str 1 11 #x3C)                    ; kern-log[0x3C]
    (emit-ldr 1 4 (* #x020 4))              ; IRQ_COMPARE (#x00000101)
    (emit-str 1 11 #x40)                    ; kern-log[0x40]

    ;; 7c) Live PPF VRAM-to-VRAM Display Transfer (RGBA8 -> RGB565 #x4DB9) -> GIC SPI #x2E
    (emit-lit 4 #x10400C00)
    (emit-lit 1 (ash psc0-vram -3))
    (emit-str 1 4 #x00)                     ; PPF input VRAM PA >> 3
    (emit-lit 1 (ash ppf-vram -3))
    (emit-str 1 4 #x04)                     ; PPF output VRAM PA >> 3
    (emit-lit 1 #x00080008)
    (emit-str 1 4 #x08)                     ; PPF outsize = 8x8
    (emit-str 1 4 #x0C)                     ; PPF insize  = 8x8
    (emit-lit 1 #x00002022)                 ; linear=1, no-swizzle=1, in=RGBA8, out=RGB565
    (emit-str 1 4 #x10)                     ; PPF flags
    (emit-mov 1 1)
    (emit-str 1 4 #x18)                     ; PPF trigger -> SPI #x2E
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x2E
    (emit-str 3 11 #x44)                    ; kern-log[0x44] = #x2E
    (emit-mov 1 0)
    (emit-str 1 4 #x18)                     ; clear PPF IRQ latch + SPI #x2E
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-lit 7 ppf-vram)
    (emit-ldr 6 7 #x00)                     ; r6 = ppf_vram[0x00] (#x4DB94DB9)
    (emit-str 6 11 #x48)                    ; kern-log[0x48] = #x4DB94DB9
    (emit-ldr 1 7 #x7C)
    (emit-str 1 11 #x4C)                    ; kern-log[0x4C] = #x4DB94DB9

    ;; 7d) Live PDC0 Top LCD Config (#x10400400, A1=ppf-vram) + VBlank WFI -> GIC SPI #x2A
    (emit-lit 4 #x10400400)                 ; PDC0 base (PDC1 at +0x100)
    (emit-lit 1 #x019000F0)                 ; Top 400x240
    (emit-str 1 4 #x05C)                    ; PDC0_FB_SIZE
    (emit-lit 1 #x18000000)
    (emit-str 1 4 #x068)                    ; PDC0_FB_A0
    (emit-lit 1 ppf-vram)
    (emit-str 1 4 #x06C)                    ; PDC0_FB_A1 = #x18040000
    (emit-mov 1 #x02)
    (emit-str 1 4 #x070)                    ; PDC0_FB_FMT = RGB565 (2)
    (emit-lit 1 #x000001E0)                 ; stride 480 (240*2)
    (emit-str 1 4 #x090)                    ; PDC0_FB_STEP
    (emit-mov 1 #x01)
    (emit-str 1 4 #x078)                    ; PDC0_SEL = 1 (select A1)
    (emit-lit 1 #x00000500)                 ; unmask VBlank (bit 1), mask HBlank/Err
    (emit-str 1 4 #x074)                    ; PDC0_INT
    (emit-lit 1 #x00000700)                 ; mask all PDC1 IRQs so SPI #x2B stays inactive
    (emit-str 1 4 #x174)                    ; PDC1_INT
    ;; Halt in WFI waiting for live PDC0 VBlank (pdc-on-vblank -> GIC SPI #x2A)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x2A
    (emit-str 3 11 #x50)                    ; kern-log[0x50] = #x2A
    (emit-ldr 7 4 #x078)                    ; r7 = PDC0_SEL (#x00020011: sel=1, VBlank bit 17)
    (emit-str 7 11 #x54)                    ; kern-log[0x54] = #x00020011
    (emit-lit 1 #x00020001)                 ; W1C VBlank stat bit 17, keep sel=1 -> deasserts SPI #x2A
    (emit-str 1 4 #x078)
    (emit-str 3 10 #x10)                    ; GICC_EOIR (#x2A)

    ;; Write GSPGPU reply into userland TLS cmdbuf ([r5 + #x80])
    (emit-lit 1 #x000C0080)
    (emit-str 1 5 #x80)                     ; cmdbuf[0] = #x000C0080
    (emit-mov 1 0)
    (emit-str 1 5 #x84)                     ; cmdbuf[1] = 0 (result)
    (emit-str 6 5 #x88)                     ; cmdbuf[2] = #x4DB94DB9 (PPF RGB565)
    (emit-str 7 5 #x8C)                     ; cmdbuf[3] = #x00020011 (PDC0_SEL)
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x600))
      (error "SVC #0x24 handler overflow"))

    ;; 8) Assemble NATIVE_FIRM ARM11 Kernel Init at #x1FF80000 (literal pool #x1FF80300)
    (setq *emit-arm9* 0 *emit-pc* a11-kern *emit-lit* (+ a11-kern #x300))
    (emit-lit 13 svc-sp)                    ; SP_svc = #x1FFF0800
    ;; Enable ARM11 VMSA MMU + HIVECS (#xFFFF0000)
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
    ;; Configure userland TLS pointer TPIDRURO (c13, c0, 3) = #x1FF83000
    (emit-lit 0 user-tls)
    (emit-mcr-p15 0 13 0 3)
    ;; Enable PXI11 FIFO + PXI_SYNC11 IRQ_EN
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)                     ; PXI_CNT11 FIFO enable
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)                     ; PXI_SYNC11 IRQ_EN
    ;; Drop to User Mode (USR, CPSR[4:0]=#x10, I=1, F=1 -> #xD0) and jump to userland
    (emit-lit 1 a11-user)
    (emit-msr-cpsr-c #xD0)
    (emit-lit 13 user-sp)                   ; SP_usr = #x1FF83800
    (emit-bx 1)

    ;; 9) Assemble HomeMenu-style Userland Process at #x1FF81000 (literal pool #x1FF81300)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x300))
    (emit-mov 8 0)                          ; r8 = userland on-CPU mismatch accumulator
    (emit-lit 11 user-log)                  ; r11 = user-log (#x1FF82800)
    ;; Verify User Mode (#x10) and read TLS pointer via TPIDRURO (MRC p15, 0, r4, c13, c0, 3)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x00)                    ; user-log[0x00] = #x10 (User mode)
    (emit-chk-reg 2 #x10)
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO (#x1FF83000)
    (emit-str 4 11 #x04)                    ; user-log[0x04] = #x1FF83000
    (emit-chk-reg 4 user-tls)
    ;; Write 3DS IPC command header for pxi:fs ReadSector (LBA=2, len=512) into [TLS + #x80]
    (emit-lit 2 #x00010080)
    (emit-str 2 4 #x80)                     ; cmdbuf[0] = #x00010080
    (emit-mov 2 2)
    (emit-str 2 4 #x84)                     ; cmdbuf[1] = 2 (SD LBA)
    (emit-lit 2 512)
    (emit-str 2 4 #x88)                     ; cmdbuf[2] = 512 bytes
    (emit-lit 0 #x00010001)                 ; r0 = pxi:fs session handle
    (emit-swi #x32)                         ; SVC #0x32 (SendSyncRequest)
    ;; Verify return to User Mode (#x10), r0 == 0, cmdbuf reply, result == 0, SHA-256 H0
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)                      ; SVC #0x32 return code == 0
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x08)                    ; user-log[0x08] = #x10 (still User mode)
    (emit-chk-reg 2 #x10)
    (emit-ldr 2 4 #x80)
    (emit-chk-reg 2 #x000100C0)             ; reply header
    (emit-ldr 2 4 #x84)
    (emit-str 2 11 #x0C)                    ; user-log[0x0C] = Process9 result (0)
    (emit-chk-reg 2 0)
    (emit-ldr 3 4 #x88)
    (emit-str 3 11 #x10)                    ; user-log[0x10] = SHA-256 H0 (#x63A0AE29)
    (emit-chk-reg 3 sd-h0)
    ;; Write GSPGPU SubmitGxCommand IPC request (PSC0 RGBA8 clear #x48B4C8FF) into [TLS + #x80]
    (emit-lit 2 #x000C0040)
    (emit-str 2 4 #x80)                     ; cmdbuf[0] = #x000C0040
    (emit-lit 2 #x48B4C8FF)
    (emit-str 2 4 #x84)                     ; cmdbuf[1] = RGBA8 clear color
    (emit-lit 0 #x00020001)                 ; r0 = GSPGPU handle
    (emit-swi #x24)                         ; SVC #0x24 (GSPGPU submit + PDC0 VBlank)
    ;; Verify return to User Mode (#x10), r0 == 0, PPF RGB565 #x4DB94DB9, PDC0_SEL #x00020011
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)                      ; SVC #0x24 return code == 0
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-chk-reg 2 #x10)
    (emit-ldr 2 4 #x80)
    (emit-chk-reg 2 #x000C0080)
    (emit-ldr 2 4 #x84)
    (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x88)
    (emit-str 2 11 #x14)                    ; user-log[0x14] = PPF RGB565 (#x4DB94DB9)
    (emit-chk-reg 2 #x4DB94DB9)
    (emit-ldr 2 4 #x8C)
    (emit-str 2 11 #x18)                    ; user-log[0x18] = PDC0_SEL (#x00020011)
    (emit-chk-reg 2 #x00020011)
    (emit-str 8 11 #x1C)                    ; user-log[0x1C] = userland on-CPU diff (0)
    (setq a11-park *emit-pc*)
    (emit-park)

    ;; 10) Assemble ARM946E-S Process9 PXI Service at #x08000000 (literal pool #x08000400)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x400))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08002000)
    ;; Woken from WFI on PXI_SYNC11 (IRQ9 #12): ack IRQ9_IF, read sync & FS request
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xF5
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xF5
    (emit-chk-reg 2 #xF5)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV9 word 0 = #x00010080
    (emit-str 2 11 #x08)                    ; p9-log[0x08] = #x00010080
    (emit-chk-reg 2 #x00010080)
    (emit-ldr 9 4 #x0C)                     ; r9 = SD LBA (2)
    (emit-str 9 11 #x0C)                    ; p9-log[0x0C] = 2
    (emit-chk-reg 9 2)
    (emit-ldr 6 4 #x0C)                     ; r6 = fcram-sd (#x20008000)
    (emit-str 6 11 #x10)                    ; p9-log[0x10] = #x20008000
    (emit-chk-reg 6 fcram-sd)

    ;; Live TMIO0 (#x10006000) SD CMD18 512-byte sector read (2 x 256B = 128 words)
    (emit-lit 5 #x10006000)                 ; r5 = TMIO0 base
    (emit-lit 1 #x0000FFFA)                 ; unmask CMD_RESP_END (bit 0) & DATA_END (bit 2)
    (emit-strh 1 5 #x20)                    ; SD_MASK0
    (emit-strh 1 5 #x1C)                    ; clear SD_STAT0 bits 0 & 2
    (emit-mov 1 0)
    (emit-strh 1 5 #x02)                    ; SD_PORTSEL = 0 (SD)
    (emit-mov 1 2)
    (emit-str 1 5 #x100)                    ; SD_DATA32_CTL = bit 1 (DATA32 enable)
    (emit-lit 1 #x00000100)
    (emit-str 1 5 #x104)                    ; SD_DATA32_BLKLEN = 256 bytes
    (emit-mov 1 2)
    (emit-str 1 5 #x108)                    ; SD_DATA32_BLKCNT = 2 blocks (512 bytes)
    (emit-str 9 5 #x004)                    ; SD_ARG0/1 = LBA 2
    (emit-mov 1 18)
    (emit-strh 1 5 #x00)                    ; SD_CMD = CMD18 (READ_MULTIPLE_BLOCK) -> IRQ9 #16
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)                    ; clear CMD_RESP_END
    (emit-lit 3 #x00010000)
    (emit-str 3 10 #x04)                    ; W1C ack CMD_RESP_END IRQ9 #16
    ;; Drain 128 words (512 bytes) into fcram-sd (r2 = r6)
    (emit-mov-reg 2 6)
    (emit-mov 7 32)                         ; 32 iterations x 4 words = 128 words
    (setq p9-sd-loop *emit-pc*)
    (dotimes (u 4)
      (emit-ldr 1 5 #x10C)
      (emit-str-post 1 2 4))
    (emit-subs-imm 7 7 1)
    (emit-bne p9-sd-loop)
    ;; Verify SD_DATA32_BLKCNT == 0 and DATA_END IRQ9 #16
    (emit-ldr 2 5 #x108)                    ; SD_DATA32_BLKCNT -> 0
    (emit-str 2 11 #x14)                    ; p9-log[0x14] = 0
    (emit-chk-reg 2 0)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00010000 (bit 16)
    (emit-str 3 11 #x18)                    ; p9-log[0x18] = #x00010000
    (emit-lit 1 #x0000FFFA)
    (emit-strh 1 5 #x1C)                    ; clear SD_STAT0 bits 0 & 2
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #16
    (emit-chk-reg 3 #x00010000)
    ;; Verify SD sector header ("SD12") and footer (#xCAFE112F) on-CPU
    (emit-ldr 2 6 #x000)
    (emit-chk-reg 2 #x53443132)
    (emit-ldr 2 6 #x1FC)
    (emit-chk-reg 2 #xCAFE112F)

    ;; Hardware SHA-256 (#x1000A000, MODE=0, OUT_BE, IRQ_EN) over 512 bytes at fcram-sd (r6)
    (emit-lit 7 #x1000A000)                 ; r7 = ARM9 SHA base
    (emit-mov-reg 5 6)                      ; r5 = fcram-sd
    (emit-mov 9 32)                         ; r9 = 32 x 16-byte chunks = 512 bytes
    (emit-mov 0 #x0D)                       ; INIT | IRQ_EN | OUT_BE | MODE=0 (SHA-256)
    (emit-str 0 7 #x00)
    (setq p9-sha-loop *emit-pc*)
    (emit-ldmia-wb 5 #x000F)
    (emit-str 0 7 #x80)
    (emit-str 1 7 #x80)
    (emit-str 2 7 #x80)
    (emit-str 3 7 #x80)
    (emit-subs-imm 9 9 1)
    (emit-bne p9-sha-loop)
    (emit-mov 0 #x0E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=0 -> IRQ9 #21
    (emit-str 0 7 #x00)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000 (bit 21)
    (emit-str 3 11 #x1C)                    ; p9-log[0x1C] = #x00200000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 7 #x04)                     ; SHA_BLKCNT -> 9 (512B + 64B pad = 9 * 64B)
    (emit-str 2 11 #x20)                    ; p9-log[0x20] = 9
    (emit-chk-reg 2 9)
    ;; Log all 8 SHA-256 digest words to p9-log[0x24..0x40]
    (dotimes (i 8)
      (emit-ldr 2 7 (+ #x40 (* i 4)))
      (emit-str 2 11 (+ #x24 (* i 4))))
    (emit-ldr 6 7 #x40)                     ; r6 = SHA-256 H0 (#x63A0AE29)
    (emit-chk-reg 6 sd-h0)
    (emit-str 8 11 #x44)                    ; p9-log[0x44] = Process9 result / diff (0)

    ;; Send reply (result=r8, SHA-256 H0=r6) to ARM11 over PXI9->11 + PXI_SYNC9 (SPI #x50)
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 6 4 #x08)                     ; PXI_SEND9 word 1 = SHA-256 H0
    (emit-lit 1 #xA0009500)                 ; IRQ_EN | trigger ARM11 SPI #x50 | sync #x95
    (emit-str 1 4 #x00)                     ; PXI_SYNC9 -> wakes ARM11 SVC #0x32
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; 11) Launch ARM11 Core 0 in NATIVE_FIRM SVC (#xD3) and ARM9 Process9 halted in WFI
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (setq *bus-master* 0)

    ;; 12) Phase 1: Kernel init -> User mode -> SVC #0x32 -> Process9 TMIO0+SHA-256 ->
    ;;     User verify -> SVC #0x24 -> PSC0+PICA200+PPF+PDC0 config -> WFI for VBlank
    (dotimes (i 2500) (lle-step))
    (check-eq 1 (arm-halted *arm11-0*) 1)   ; ARM11 halted in SVC #0x24 WFI for PDC0 VBlank
    (check-eq 2 (logand (arm-cpsr *arm11-0*) #x1F) #x13) ; currently in SVC mode
    (check-eq 3 (arm-pc *arm9*) a9-park)    ; ARM9 Process9 already completed & parked
    (check-eq 4 (arm-halted *arm9*) 0)

    ;; 13) Trigger live PDC0 VBlank pulse -> raises GIC SPI #x2A, waking ARM11 SVC #0x24
    (pdc-on-vblank)

    ;; 14) Phase 2: Complete PDC0 VBlank ack -> return to User mode -> verify -> park
    (dotimes (i 500) (lle-step))

    ;; 15) Verify both CPUs executed live code and parked cleanly (ARM11 in User mode #x10!)
    (check-eq 5  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 6  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 7  (arm-pc *arm11-0*) a11-park)
    (check-eq 8  (arm-pc *arm9*)    a9-park)
    (check-eq 9  (arm-halted *arm11-0*) 0)
    (check-eq 10 (arm-halted *arm9*)    0)
    (check-eq 11 (logand (arm-cpsr *arm11-0*) #x1F) #x10) ; ARM11 parked in User mode #x10!

    ;; 16) Verify ARM11 Kernel HIVECS SVC #0x32 & SVC #0x24 Telemetry
    (check-eq 12 (lle-phys-read32 0 (+ kern-log #x00)) #x00000032) ; SVC #0x32
    (check-eq 13 (lle-phys-read32 0 (+ kern-log #x04)) #x00000010) ; SPSR_svc User mode
    (check-eq 14 (lle-phys-read32 0 (+ kern-log #x08)) #x00000013) ; CPSR SVC mode
    (check-eq 15 (lle-phys-read32 0 (+ kern-log #x0C)) #x00010001) ; pxi:fs session handle
    (check-eq 16 (lle-phys-read32 0 (+ kern-log #x10)) #x00000050) ; PXI_SYNC9 GIC SPI #x50
    (check-eq 17 (lle-phys-read32 0 (+ kern-log #x14)) #x00000095) ; PXI_SYNC11 byte #x95
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x18)) #x00000000) ; Process9 result == 0
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x1C)) sd-h0)      ; SHA-256 H0
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x20)) #x00000024) ; SVC #0x24
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x24)) #x00020001) ; GSPGPU handle
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x28)) #x0000002C) ; PSC0 GIC SPI #x2C
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x2C)) #x48B4C8FF) ; PSC0 VRAM[0x00]
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x30)) #x48B4C8FF) ; PSC0 VRAM[0xFC]
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x34)) #x0000002F) ; PICA200 P3D GIC SPI #x2F
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x38)) #x0032F000) ; PICA200 viewport #x041
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x3C)) #x03000000) ; PICA200 color FB #x11D
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x40)) #x00000101) ; PICA200 IRQ compare #x020
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x44)) #x0000002E) ; PPF GIC SPI #x2E
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x48)) #x4DB94DB9) ; PPF RGB565 VRAM[0x00]
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x4C)) #x4DB94DB9) ; PPF RGB565 VRAM[0x7C]
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x50)) #x0000002A) ; PDC0 VBlank GIC SPI #x2A
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x54)) #x00020011) ; PDC0_SEL (sel=1, VBlank bit 17)

    ;; 17) Verify ARM11 Userland Process Telemetry & TLS Replies
    (check-eq 34 (lle-phys-read32 0 (+ user-log #x00)) #x00000010) ; User mode before SVC
    (check-eq 35 (lle-phys-read32 0 (+ user-log #x04)) user-tls)   ; TPIDRURO TLS pointer
    (check-eq 36 (lle-phys-read32 0 (+ user-log #x08)) #x00000010) ; User mode after SVC #0x32
    (check-eq 37 (lle-phys-read32 0 (+ user-log #x0C)) #x00000000) ; pxi:fs result == 0
    (check-eq 38 (lle-phys-read32 0 (+ user-log #x10)) sd-h0)      ; pxi:fs SHA-256 H0
    (check-eq 39 (lle-phys-read32 0 (+ user-log #x14)) #x4DB94DB9) ; GSPGPU PPF RGB565
    (check-eq 40 (lle-phys-read32 0 (+ user-log #x18)) #x00020011) ; GSPGPU PDC0_SEL
    (check-eq 41 (lle-phys-read32 0 (+ user-log #x1C)) #x00000000) ; Userland on-CPU diff == 0

    ;; 18) Verify ARM9 Process9 Telemetry (PXI, TMIO0 SD CMD18, Hardware SHA-256 all 8 words)
    (check-eq 42 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)   ; PXI_SYNC11 IRQ9 #12
    (check-eq 43 (lle-phys-read32 1 (+ p9-log #x04)) #x000000F5)   ; PXI_SYNC9 byte #xF5
    (check-eq 44 (lle-phys-read32 1 (+ p9-log #x08)) #x00010080)   ; IPC header
    (check-eq 45 (lle-phys-read32 1 (+ p9-log #x0C)) #x00000002)   ; SD LBA == 2
    (check-eq 46 (lle-phys-read32 1 (+ p9-log #x10)) fcram-sd)     ; FCRAM SD buffer
    (check-eq 47 (lle-phys-read32 1 (+ p9-log #x14)) #x00000000)   ; SD_DATA32_BLKCNT == 0
    (check-eq 48 (lle-phys-read32 1 (+ p9-log #x18)) #x00010000)   ; TMIO0 DATA_END IRQ9 #16
    (check-eq 49 (lle-phys-read32 1 (+ p9-log #x1C)) #x00200000)   ; SHA-256 FINAL IRQ9 #21
    (check-eq 50 (lle-phys-read32 1 (+ p9-log #x20)) 9)            ; SHA_BLKCNT == 9
    (check-eq 51 (lle-phys-read32 1 (+ p9-log #x24)) sd-h0)
    (check-eq 52 (lle-phys-read32 1 (+ p9-log #x28)) sd-h1)
    (check-eq 53 (lle-phys-read32 1 (+ p9-log #x2C)) sd-h2)
    (check-eq 54 (lle-phys-read32 1 (+ p9-log #x30)) sd-h3)
    (check-eq 55 (lle-phys-read32 1 (+ p9-log #x34)) sd-h4)
    (check-eq 56 (lle-phys-read32 1 (+ p9-log #x38)) sd-h5)
    (check-eq 57 (lle-phys-read32 1 (+ p9-log #x3C)) sd-h6)
    (check-eq 58 (lle-phys-read32 1 (+ p9-log #x40)) sd-h7)
    (check-eq 59 (lle-phys-read32 1 (+ p9-log #x44)) #x00000000)   ; Process9 on-CPU diff == 0
    (check-eq 60 (lle-phys-read32 0 (+ fcram-sd #x000)) #x53443132) ; SD sector header "SD12"
    (check-eq 61 (lle-phys-read32 0 (+ fcram-sd #x1FC)) #xCAFE112F) ; SD sector footer

    ;; 19) Verify Clean Final Hardware State
    (check-eq 62 *lle-fault* 0)
    (check-eq 63 (arm-irq-line *arm11-0*) 0)
    (check-eq 64 (arm-irq-line *arm9*)    0)
    (check-eq 65 (lle-phys-read32 1 #x10001004) 0)                 ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 66 (lle-phys-read32 0 #x17E0010C) 1023)              ; GICC_IAR == 1023
    (check-eq 67 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-svc-process9-pica200-pdc-batch112)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_svc_process9_pica200_pdc_batch112 failed"))
  (say 0 "ctr_lle_live_native_firm_svc_process9_pica200_pdc_batch112: PASS")
  nil)

(main)
