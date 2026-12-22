;;;; live_native_firm_y2r_csnd_hid_mcu_process9_rsa_batch113.lisp - 3DS (CTR) LLE Batch 113:
;;;;   Live NATIVE_FIRM ARM11 Kernel HIVECS SVC + Userland Process (User Mode #x10 +
;;;;   TLS TPIDRURO) + Multi-Service IPC (pxi:ps, y2r:u, csnd:SND, hid:USER, mcu::HWC) +
;;;;   ARM9 Process9 Hardware Crypto (AES-128-ECB, RSA-128 ModExp, PRNG):
;;;;   1) ARM11 Core 0 NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - Configures ARMv6 VMSA L1/L2 MMU (AXI WRAM AP=3 User+Kernel; FCRAM, PXI11,
;;;;        Y2R, CSND, I2C1, HID, GIC, and HIVECS VA #xFFFF0000 -> PA #x1FFF4000 all
;;;;        AP=1 Kernel-only) + SCTLR M=1, V=1 (HIVECS).
;;;;      - Configures TPIDRURO (c13,c0,3) = #x1FF83000 (userland TLS base, 3DS IPC
;;;;        cmdbuf at TLS+#x80 = #x1FF83080), initializes SP_svc, enables PXI11,
;;;;        drops to User Mode (#xD0, CPSR[4:0]=#x10), and branches to userland (#x1FF81000).
;;;;   2) Userland -> SVC #0x32 (SendSyncRequest pxi:ps) -> ARM9 Process9:
;;;;      - Userland verifies CPSR[4:0]==#x10, reads TPIDRURO via MRC p15 c13,c0,3,
;;;;        writes 3DS IPC cmdbuf (#x00050080, token #x1130CAFE, 2 AES blocks), and
;;;;        calls SVC #0x32.
;;;;      - Kernel HIVECS SVC #0x32 handler forwards pxi:ps request over PXI11->9 +
;;;;        PXI_SYNC11 (IRQ9 #12, sync #xB3) and waits in WFI for GIC SPI #x50.
;;;;      - ARM9 Process9 (#x08000000) wakes on IRQ9 #12, runs hardware AES-128-ECB
;;;;        (#x10009000, NIST SP 800-38A F.1.1 2-block encrypt + decrypt round-trip,
;;;;        IRQ9 #15 x2), hardware RSA-128 modexp (#x1000B000, M^65537 mod N, IRQ9 #22,
;;;;        Python-verified C[0]=#x3935574A), and reads hardware PRNG (#x10011000:
;;;;        #x87985AA5, #x155B24A3), computes verification digest (RSA_C[0] ^ AES_C1[0] ^
;;;;        PRNG[0] = #x847A765B), and replies over PXI9->11 + PXI_SYNC9 (GIC SPI #x50,
;;;;        sync #x93).
;;;;      - Kernel writes Process9 reply into userland TLS cmdbuf and returns via
;;;;        MOVS pc, lr; userland verifies result==0 and digest==#x847A765B.
;;;;   3) Userland -> SVC #0x25 (y2r:u + csnd:SND + hid:USER + mcu::HWC):
;;;;      - Kernel HIVECS SVC #0x25 handler executes live Y2R (#x10102000) 8x8 YUV420 ->
;;;;        RGBA8888 conversion (GIC SPI #x4B), live CSND (#x10103400/#x10103800) dual-
;;;;        channel PCM16 playback + stereo Cap0/Cap1 capture, reads seeded HID_PAD
;;;;        (#x10146000 -> #x0BFA) with HID_PADIRQ AND-mode GIC SPI #x68 ack, and reads
;;;;        I2C1 (#x10144000) MCU (#x4A) FW version (GIC SPI #x55), battery %/voltage
;;;;        (#x50/#x26), and RTC seconds (#x45).
;;;;      - Kernel writes multi-service summary into userland TLS cmdbuf and returns to
;;;;        User Mode (#x10); userland verifies all results and parks cleanly in User Mode.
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

(defun emit-mov-lsr (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00020
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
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

;;; ---- Main Batch 113 Live Execution Test ----------------------------------

(defun test-live-native-firm-y2r-csnd-hid-mcu-process9-rsa-batch113 ()
  (lle-reset)
  (let ((u0           *lle-unmapped*)
        (insns11-0    *lle-insns*)
        (insns9-0     *lle-arm9-insns*)
        ;; VMSA Page Tables (FCRAM)
        (ttbr0        #x20000000)
        (l2-vec       #x20004000)
        ;; FCRAM buffers (privileged-only AP=1 on ARM11, direct on ARM9)
        (fcram-ps     #x20008000)           ; Process9 RSA/AES/PRNG output struct
        (y2r-y-buf    #x20009000)           ; Y2R 8x8 Y plane (64B)
        (y2r-u-buf    #x20009040)           ; Y2R 4x4 U plane (16B)
        (y2r-v-buf    #x20009080)           ; Y2R 4x4 V plane (16B)
        (y2r-rgb-buf  #x20009100)           ; Y2R 8x8 RGBA8888 output (256B)
        (csnd-ch0-src #x20009300)           ; CSND Ch0 PCM16 source (8B)
        (csnd-ch1-src #x20009310)           ; CSND Ch1 PCM16 source (8B)
        (csnd-cap0    #x20009320)           ; CSND Cap0 Left capture (8B)
        (csnd-cap1    #x20009330)           ; CSND Cap1 Right capture (8B)
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern     #x1FF80000)           ; NATIVE_FIRM ARM11 kernel init
        (a11-user     #x1FF81000)           ; Userland process (mode #x10)
        (kern-log     #x1FF82000)           ; Kernel SVC telemetry log
        (user-log     #x1FF82800)           ; Userland telemetry log
        (user-tls     #x1FF83000)           ; TPIDRURO TLS base (IPC cmdbuf at +0x80)
        (user-sp      #x1FF83800)           ; Userland SP_usr
        (svc-sp       #x1FFF0800)           ; Kernel SP_svc
        (hivecs-pa    #x1FFF4000)           ; PA backing HIVECS VA #xFFFF0000 (AP=1)
        ;; ARM946E-S Process9 layout
        (p9-entry     #x08000000)           ; Process9 PXI service entry
        (p9-log       #x08002000)           ; Process9 telemetry log
        ;; Python-verified ARM9 Process9 crypto constants:
        ;;   RSA-128: M = 0x1130CAFE_12345678_9ABCDEF0_BAADF00D, e = 65537,
        ;;            N = (2^64-59)*(2^64-83) = 0xFFFFFFFF_FFFFFF72_00000000_00001321
        ;;            C = 0x3935574A_0266C479_309419A6_6EA67432
        ;;   AES-128-ECB (NIST SP 800-38A F.1.1): C1[0] = #x3AD77BB4
        ;;   PRNG: PRNG[0] = #x87985AA5, PRNG[1] = #x155B24A3
        ;;   Digest = RSA_C[0] ^ AES_C1[0] ^ PRNG[0] = #x847A765B
        (rsa-c0       #x3935574A)
        (rsa-c1       #x0266C479)
        (rsa-c2       #x309419A6)
        (rsa-c3       #x6EA67432)
        (prng-w0      #x87985AA5)
        (prng-w1      #x155B24A3)
        (ps-digest    #x847A765B)
        ;; Packed MCU summary: (batt% #x50 << 16) | (volt #x26 << 8) | rtc_sec #x45
        (mcu-summary  #x00502645)
        ;; Assembly-time trackers
        (a11-park     0)
        (a9-park      0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec fcram-ps y2r-y-buf y2r-u-buf y2r-v-buf
                   y2r-rgb-buf csnd-ch0-src csnd-ch1-src csnd-cap0 csnd-cap1
                   a11-kern a11-user kern-log user-log user-tls user-sp svc-sp
                   hivecs-pa p9-entry p9-log rsa-c0 rsa-c1 rsa-c2 rsa-c3
                   prng-w0 prng-w1 ps-digest mcu-summary a11-park a9-park))

    ;; 1) Configure ARM11 Core 0 GIC SPIs:
    ;;    #x4B (Y2R), #x50 (PXI_SYNC9), #x55 (I2C1 MCU), #x68 (HID_PADIRQ)
    (gic-enable-core-id #x4B 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x55 0)
    (gic-enable-core-id #x68 0)

    ;; 2) Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11), #15 (AES), #22 (RSA)
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 22)))
    ;; Pre-enable PXI9 FIFO + PXI_SYNC9 IRQ_EN so ARM11 PXI_SYNC11 wakes WFI-halted ARM9 Process9
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, FCRAM buffers, TLS, and logs
    (lle-zero-range ttbr0 #x5000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ fcram-ps (* i 4)) 0)
      (lle-phys-write32 0 (+ y2r-rgb-buf (* i 4)) 0)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user-tls (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log (* i 4)) 0))
    (lle-phys-write32 0 (+ csnd-cap0 #x00) 0)
    (lle-phys-write32 0 (+ csnd-cap0 #x04) 0)
    (lle-phys-write32 0 (+ csnd-cap1 #x00) 0)
    (lle-phys-write32 0 (+ csnd-cap1 #x04) 0)

    ;; 4) Seed Y2R 8x8 YUV420 planes, CSND PCM16 samples, HID buttons, and MCU RTC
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

    (lle-phys-write32 0 (+ csnd-ch0-src #x00) #x20001000)
    (lle-phys-write32 0 (+ csnd-ch0-src #x04) #x6000F800)
    (lle-phys-write32 0 (+ csnd-ch1-src #x00) #xF0000800)
    (lle-phys-write32 0 (+ csnd-ch1-src #x04) #x5000FC00)

    ;; Seed MCU RTC epoch = 12:34:45 UTC (BCD seconds #x45 at MCU reg #x30)
    (rtc-set-epoch *rtc* (+ (* 12 3600) (* 34 60) 45))
    ;; Seed HID button state (bits 0, 2, 10 -> active-low HID_PAD = #x0BFA)
    (hid-set-buttons #x0405)

    ;; 5) Build ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (Y2R/CSND/I2C1/HID/PXI11), #x17E (GIC): AP=1 Kernel-only
    ;;    - #xFFF -> L2 l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))

    ;; 6) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handler at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #x700))
    (setq *emit-pc* (+ hivecs-pa #x08))
    (emit-b (+ hivecs-pa #x40))             ; HIVECS SVC vector (+0x08) -> #xFFFF0040

    ;; SVC Dispatcher at PA #x1FFF4040 (VA #xFFFF0040)
    (setq *emit-pc* (+ hivecs-pa #x40))
    (emit-w #xE92D4FFE)                     ; STMFD sp!, {r1-r11, lr}
    (emit-w #xE51E1004)                     ; LDR r1, [lr, #-4] -> SVC opcode
    (emit-and-imm 1 1 #xFF)                 ; r1 = SVC number (#x32 or #x25)
    (emit-mrs-spsr 2)                       ; r2 = SPSR_svc
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)                 ; r3 = #x13 (SVC mode)
    (emit-mrc-p15 5 13 0 3)                 ; r5 = TPIDRURO (#x1FF83000)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 1 #x32)
    (emit-beq (+ hivecs-pa #x80))           ; SVC #0x32 -> SendSyncRequest (pxi:ps)
    (emit-cmp-imm 1 #x25)
    (emit-beq (+ hivecs-pa #x180))          ; SVC #0x25 -> y2r:u + csnd:SND + hid:USER + mcu::HWC
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x80))
      (error "SVC dispatcher overflow"))

    ;; SVC #0x32 Handler at PA #x1FFF4080 (VA #xFFFF0080): SendSyncRequest -> ARM9 Process9 (pxi:ps)
    (setq *emit-pc* (+ hivecs-pa #x80))
    (emit-str 1 11 #x00)                    ; kern-log[0x00] = #x32
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; kern-log[0x04] = SPSR_svc mode (#x10 User)
    (emit-str 3 11 #x08)                    ; kern-log[0x08] = CPSR mode (#x13 SVC)
    (emit-str 0 11 #x0C)                    ; kern-log[0x0C] = session handle (#x00030001)
    ;; Read userland IPC cmdbuf from [TPIDRURO + #x80] and forward over PXI11->9
    (emit-ldr 6 5 #x80)                     ; cmdbuf[0] = #x00050080 (pxi:ps CryptoOp)
    (emit-ldr 7 5 #x84)                     ; cmdbuf[1] = #x1130CAFE (RSA message word 0)
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-str 6 4 #x08)                     ; PXI_SEND11 word 0 = IPC header
    (emit-str 7 4 #x08)                     ; PXI_SEND11 word 1 = RSA message word 0
    (emit-lit 1 fcram-ps)
    (emit-str 1 4 #x08)                     ; PXI_SEND11 word 2 = FCRAM output struct
    (emit-lit 1 #xA000B300)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xB3
    (emit-str 1 4 #x00)                     ; PXI_SYNC11 -> wakes ARM9 Process9
    ;; Wait in WFI for ARM9 Process9 reply (PXI_SYNC9 -> GIC SPI #x50)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x10)                    ; kern-log[0x10] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x93
    (emit-str 2 11 #x14)                    ; kern-log[0x14] = #x93
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11 word 0 = Process9 result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11 word 1 = ps-digest (#x847A765B)
    (emit-str 6 11 #x18)                    ; kern-log[0x18] = result (0)
    (emit-str 7 11 #x1C)                    ; kern-log[0x1C] = ps-digest
    ;; Write reply into userland TLS cmdbuf ([r5 + #x80])
    (emit-lit 1 #x000500C0)                 ; IPC reply header
    (emit-str 1 5 #x80)                     ; cmdbuf[0] = #x000500C0
    (emit-str 6 5 #x84)                     ; cmdbuf[1] = result (0)
    (emit-str 7 5 #x88)                     ; cmdbuf[2] = ps-digest (#x847A765B)
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x180))
      (error "SVC #0x32 handler overflow"))

    ;; SVC #0x25 Handler at PA #x1FFF4180 (VA #xFFFF0180): y2r:u + csnd:SND + hid:USER + mcu::HWC
    (setq *emit-pc* (+ hivecs-pa #x180))
    (emit-str 1 11 #x20)                    ; kern-log[0x20] = #x25
    (emit-str 0 11 #x24)                    ; kern-log[0x24] = service handle (#x00040001)

    ;; 6a) Live Y2R (#x10102000) 8x8 YUV420 -> RGBA8888 + GIC SPI #x4B ack
    ;;     (Preserve r5 = TPIDRURO, r10 = GICC, r11 = kern-log throughout!)
    (emit-lit 4 #x10102000)                 ; r4 = Y2R base
    (emit-lit 1 #x10000000)                 ; FIFO flush
    (emit-str 1 4 #x000)                    ; Y2R_CNT
    (emit-lit 1 #x00080008)
    (emit-str 1 4 #x004)                    ; Y2R_DIM = 8x8
    (emit-ldr 1 5 #x84)                     ; userland requested alpha (#xFF)
    (emit-str 1 4 #x008)                    ; Y2R_ALPHA = #xFF
    ;; Standard ITU-R BT.601 Y2R coefficients
    (emit-lit 1 #x00000100) (emit-str 1 4 #x010) ; COEFF[0] = +256
    (emit-lit 1 #x00000166) (emit-str 1 4 #x014) ; COEFF[1] = +358
    (emit-lit 1 #x000000B6) (emit-str 1 4 #x018) ; COEFF[2] = +182
    (emit-lit 1 #x00000058) (emit-str 1 4 #x01C) ; COEFF[3] = +88
    (emit-lit 1 #x000001C5) (emit-str 1 4 #x020) ; COEFF[4] = +453
    (emit-lit 1 #x0000E998) (emit-str 1 4 #x024) ; COEFF[5] = -5736
    (emit-lit 1 #x000010E0) (emit-str 1 4 #x028) ; COEFF[6] = +4320
    (emit-lit 1 #x0000E3A8) (emit-str 1 4 #x02C) ; COEFF[7] = -7256
    ;; Feed 64 YUV420 pixels into Y2R Y/U/V FIFOs
    (emit-lit 6 y2r-y-buf)                  ; r6 = Y plane (8x8)
    (emit-lit 7 y2r-u-buf)                  ; r7 = U plane (4x4)
    (emit-lit 8 y2r-v-buf)                  ; r8 = V plane (4x4)
    (emit-mov 3 0)                          ; r3 = pixel index 0..63
    (let ((push-loop *emit-pc*))
      (declare (type u32 push-loop))
      (emit-ldrb-reg 0 6 3)                 ; r0 = Y[idx]
      (emit-str 0 4 #x030)                  ; Y2R_Y_FIFO
      (emit-mov-lsr 1 3 4)                  ; r1 = y >> 1
      (emit-and-imm 2 3 6)                  ; r2 = x & 6
      (emit-mov-lsr 2 2 1)                  ; r2 = x >> 1
      (emit-orr-lsl 1 2 1 2)                ; r1 = ((y >> 1) << 2) | (x >> 1)
      (emit-ldrb-reg 0 7 1)                 ; r0 = U[cidx]
      (emit-str 0 4 #x034)                  ; Y2R_U_FIFO
      (emit-ldrb-reg 0 8 1)                 ; r0 = V[cidx]
      (emit-str 0 4 #x038)                  ; Y2R_V_FIFO
      (emit-add-imm 3 3 1)
      (emit-cmp-imm 3 64)
      (emit-bne push-loop))
    ;; Start Y2R conversion: START | IRQ_EN | RGBA8888 -> GIC SPI #x4B
    (emit-lit 1 #xA0000000)
    (emit-str 1 4 #x000)                    ; Y2R_CNT
    (emit-ldr 3 10 #x00C)                   ; GICC_IAR -> #x4B
    (emit-str 3 11 #x28)                    ; kern-log[0x28] = #x4B
    (emit-ldr 1 4 #x000)                    ; Y2R_CNT -> #x60000000
    (emit-str 1 11 #x2C)                    ; kern-log[0x2C] = #x60000000
    (emit-lit 1 #x20000000)                 ; clear IRQ_FLAG -> deasserts SPI #x4B
    (emit-str 1 4 #x000)
    (emit-str 3 10 #x010)                   ; GICC_EOIR (#x4B)
    ;; Pop all 64 converted RGBA8888 pixels into y2r-rgb-buf
    (emit-lit 9 y2r-rgb-buf)
    (emit-mov 3 0)
    (let ((pop-loop *emit-pc*))
      (declare (type u32 pop-loop))
      (emit-ldr 0 4 #x040)                  ; Y2R_RGB_FIFO
      (emit-str-post 0 9 4)
      (emit-add-imm 3 3 1)
      (emit-cmp-imm 3 64)
      (emit-bne pop-loop))
    (emit-lit 9 y2r-rgb-buf)
    (emit-ldr 1 9 #x000)                    ; px[0] = #x960000FF
    (emit-str 1 11 #x30)                    ; kern-log[0x30]
    (emit-ldr 6 9 #x0FC)                    ; r6 = px[63] = #xFF7AFFFF
    (emit-str 6 11 #x34)                    ; kern-log[0x34]

    ;; 6b) Live CSND (#x10103400 Ch0/Ch1 + #x10103800 Cap0/Cap1)
    (emit-lit 4 #x10103400)
    (emit-lit 1 #x40008000) (emit-str 1 4 #x004) ; CH0_VOL
    (emit-lit 1 csnd-ch0-src) (emit-str 1 4 #x008) ; CH0_SAD
    (emit-mov 1 #x08) (emit-str 1 4 #x00C)         ; CH0_SIZE = 8
    (emit-lit 1 #x80001800) (emit-str 1 4 #x000)   ; CH0_CNT = START | PCM16 | one-shot
    (emit-lit 1 #x80004000) (emit-str 1 4 #x014) ; CH1_VOL
    (emit-lit 1 csnd-ch1-src) (emit-str 1 4 #x018) ; CH1_SAD
    (emit-mov 1 #x08) (emit-str 1 4 #x01C)         ; CH1_SIZE = 8
    (emit-lit 1 #x80001800) (emit-str 1 4 #x010)   ; CH1_CNT = START | PCM16 | one-shot
    (emit-ldr 1 4 #x000) (emit-str 1 11 #x38)      ; kern-log[0x38] = #x80001800
    (emit-ldr 1 4 #x010) (emit-str 1 11 #x3C)      ; kern-log[0x3C] = #x80001800
    ;; Trigger one-shot stereo captures Cap0 (Left) & Cap1 (Right)
    (emit-lit 7 #x10103800)
    (emit-lit 1 csnd-cap0) (emit-str 1 7 #x004)
    (emit-mov 1 #x08) (emit-str 1 7 #x008)
    (emit-lit 1 #x80000000) (emit-str 1 7 #x000)
    (emit-lit 1 csnd-cap1) (emit-str 1 7 #x014)
    (emit-mov 1 #x08) (emit-str 1 7 #x018)
    (emit-lit 1 #x80000000) (emit-str 1 7 #x010)
    ;; Stop Ch0 & Ch1 cleanly
    (emit-lit 1 #x00001800)
    (emit-str 1 4 #x000)
    (emit-str 1 4 #x010)
    (emit-ldr 1 4 #x000) (emit-str 1 11 #x40)      ; kern-log[0x40] = #x00001800
    (emit-lit 9 csnd-cap0)
    (emit-ldr 7 9 #x000)                           ; r7 = csnd_cap0[0] = #x18001400
    (emit-str 7 11 #x44)                           ; kern-log[0x44]
    (emit-ldr 1 9 #x010)                           ; csnd_cap1[0] = #x00001000
    (emit-str 1 11 #x48)                           ; kern-log[0x48]

    ;; 6c) Live HID_PAD (#x10146000) button read + HID_PADIRQ AND-mode GIC SPI #x68 ack
    (emit-lit 4 #x10146000)
    (emit-ldrh 8 4 #x00)                    ; r8 = HID_PAD = #x0BFA
    (emit-str 8 11 #x4C)                    ; kern-log[0x4C] = #x00000BFA
    (emit-lit 1 #x0000C405)                 ; AND | EN | mask #x0405 -> GIC SPI #x68
    (emit-strh 1 4 #x02)
    (emit-ldr 3 10 #x00C)                   ; GICC_IAR -> #x68
    (emit-str 3 11 #x50)                    ; kern-log[0x50] = #x68
    (emit-mov 1 0)
    (emit-strh 1 4 #x02)                    ; clear HID_PADIRQ -> deasserts SPI #x68
    (emit-str 3 10 #x010)                   ; GICC_EOIR (#x68)

    ;; 6d) Live I2C1 (#x10144000) MCU (#x4A) FW version (SPI #x55), battery %/volt, RTC seconds
    (emit-lit 4 #x10144000)
    ;; FW major (#x00 -> #x01) + FW minor (#x01 -> #x00, raises SPI #x55)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008000) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0) (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)                    ; FW major = #x01
    (emit-str 1 11 #x58)                    ; kern-log[0x58]
    (emit-mov 1 #xE1) (emit-strb 1 4 #x01)  ; ENABLE|IRQ_EN|DIR_READ|STOP -> SPI #x55
    (emit-ldrb 2 4 #x00)                    ; FW minor = #x00
    (emit-str 2 11 #x5C)                    ; kern-log[0x5C]
    (emit-ldr 3 10 #x00C)                   ; GICC_IAR -> #x55
    (emit-str 3 11 #x54)                    ; kern-log[0x54] = #x55
    (emit-str 3 10 #x010)                   ; GICC_EOIR (#x55)
    ;; Battery % (#x0B -> #x50), skip frac (#x0C), voltage (#x0D -> #x26)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x0000800B) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xB0) (emit-strb 1 4 #x01)
    (emit-ldrb 2 4 #x00)                    ; r2 = batt% (#x50)
    (emit-str 2 11 #x60)                    ; kern-log[0x60]
    (emit-mov 1 #xB0) (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)                    ; frac (discard)
    (emit-mov 1 #xA1) (emit-strb 1 4 #x01)
    (emit-ldrb 3 4 #x00)                    ; r3 = voltage (#x26)
    (emit-str 3 11 #x64)                    ; kern-log[0x64]
    ;; Pack r9 = (batt% << 16) | (voltage << 8)
    (emit-mov 9 0)
    (emit-orr-lsl 9 9 2 16)
    (emit-orr-lsl 9 9 3 8)
    ;; RTC seconds (#x30 -> #x45)
    (emit-lit 1 #x00008294) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008030) (emit-strh 1 4 #x00)
    (emit-lit 1 #x00008295) (emit-strh 1 4 #x00)
    (emit-mov 1 #xA1) (emit-strb 1 4 #x01)
    (emit-ldrb 1 4 #x00)                    ; r1 = RTC sec (#x45)
    (emit-str 1 11 #x68)                    ; kern-log[0x68]
    (emit-orr 9 9 1)                        ; r9 = #x00502645

    ;; Write multi-service reply into userland TLS cmdbuf ([r5 + #x80..#x94])
    (emit-lit 1 #x00090080)
    (emit-str 1 5 #x80)                     ; cmdbuf[0] = #x00090080
    (emit-mov 1 0)
    (emit-str 1 5 #x84)                     ; cmdbuf[1] = 0 (result)
    (emit-str 6 5 #x88)                     ; cmdbuf[2] = Y2R px[63] (#xFF7AFFFF)
    (emit-str 7 5 #x8C)                     ; cmdbuf[3] = CSND Cap0[0] (#x18001400)
    (emit-str 8 5 #x90)                     ; cmdbuf[4] = HID_PAD (#x00000BFA)
    (emit-str 9 5 #x94)                     ; cmdbuf[5] = MCU summary (#x00502645)
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x700))
      (error "SVC #0x25 handler overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS literal pool overflow"))

    ;; 7) Assemble NATIVE_FIRM ARM11 Kernel Init at #x1FF80000 (literal pool #x1FF80300)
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

    ;; 8) Assemble Userland Process at #x1FF81000 (literal pool #x1FF81300)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x300))
    (emit-mov 8 0)                          ; r8 = userland on-CPU mismatch accumulator
    (emit-lit 11 user-log)                  ; r11 = user-log (#x1FF82800)
    ;; Verify User Mode (#x10) and read TLS pointer via TPIDRURO
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x00)                    ; user-log[0x00] = #x10
    (emit-chk-reg 2 #x10)
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO (#x1FF83000)
    (emit-str 4 11 #x04)                    ; user-log[0x04] = #x1FF83000
    (emit-chk-reg 4 user-tls)
    ;; Write 3DS IPC command for pxi:ps CryptoOp into [TLS + #x80]
    (emit-lit 2 #x00050080)
    (emit-str 2 4 #x80)                     ; cmdbuf[0] = #x00050080
    (emit-lit 2 #x1130CAFE)
    (emit-str 2 4 #x84)                     ; cmdbuf[1] = RSA message word 0
    (emit-mov 2 2)
    (emit-str 2 4 #x88)                     ; cmdbuf[2] = 2 AES blocks
    (emit-lit 0 #x00030001)                 ; r0 = pxi:ps session handle
    (emit-swi #x32)                         ; SVC #0x32 (SendSyncRequest)
    ;; Verify return to User Mode (#x10), r0 == 0, cmdbuf reply, result == 0, ps-digest
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x08)                    ; user-log[0x08] = #x10
    (emit-chk-reg 2 #x10)
    (emit-ldr 2 4 #x80)
    (emit-chk-reg 2 #x000500C0)
    (emit-ldr 2 4 #x84)
    (emit-str 2 11 #x0C)                    ; user-log[0x0C] = Process9 result (0)
    (emit-chk-reg 2 0)
    (emit-ldr 3 4 #x88)
    (emit-str 3 11 #x10)                    ; user-log[0x10] = ps-digest (#x847A765B)
    (emit-chk-reg 3 ps-digest)
    ;; Write multi-service IPC request (y2r:u + csnd:SND + hid:USER + mcu::HWC)
    (emit-lit 2 #x00090040)
    (emit-str 2 4 #x80)                     ; cmdbuf[0] = #x00090040
    (emit-mov 2 #xFF)
    (emit-str 2 4 #x84)                     ; cmdbuf[1] = Y2R alpha (#xFF)
    (emit-lit 0 #x00040001)                 ; r0 = multi-service handle
    (emit-swi #x25)                         ; SVC #0x25
    ;; Verify return to User Mode (#x10), r0 == 0, and all 4 service outputs
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-chk-reg 2 #x10)
    (emit-ldr 2 4 #x80)
    (emit-chk-reg 2 #x00090080)
    (emit-ldr 2 4 #x84)
    (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x88)
    (emit-str 2 11 #x14)                    ; user-log[0x14] = Y2R px[63] (#xFF7AFFFF)
    (emit-chk-reg 2 #xFF7AFFFF)
    (emit-ldr 2 4 #x8C)
    (emit-str 2 11 #x18)                    ; user-log[0x18] = CSND Cap0[0] (#x18001400)
    (emit-chk-reg 2 #x18001400)
    (emit-ldr 2 4 #x90)
    (emit-str 2 11 #x1C)                    ; user-log[0x1C] = HID_PAD (#x00000BFA)
    (emit-chk-reg 2 #x00000BFA)
    (emit-ldr 2 4 #x94)
    (emit-str 2 11 #x20)                    ; user-log[0x20] = MCU summary (#x00502645)
    (emit-chk-reg 2 mcu-summary)
    (emit-str 8 11 #x24)                    ; user-log[0x24] = userland on-CPU diff (0)
    (setq a11-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x300))
      (error "ARM11 userland overflow"))

    ;; 9) Assemble ARM946E-S Process9 PXI Service at #x08000000 (literal pool #x08000500)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x500))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08002000)
    ;; Woken from WFI on PXI_SYNC11 (IRQ9 #12): ack IRQ9_IF, read sync & pxi:ps request
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xB3
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xB3
    (emit-chk-reg 2 #xB3)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV9 word 0 = #x00050080
    (emit-str 2 11 #x08)                    ; p9-log[0x08] = #x00050080
    (emit-chk-reg 2 #x00050080)
    (emit-ldr 9 4 #x0C)                     ; r9 = RSA message word 0 (#x1130CAFE)
    (emit-str 9 11 #x0C)                    ; p9-log[0x0C] = #x1130CAFE
    (emit-chk-reg 9 #x1130CAFE)
    (emit-ldr 6 4 #x0C)                     ; r6 = fcram-ps (#x20008000)
    (emit-str 6 11 #x10)                    ; p9-log[0x10] = #x20008000
    (emit-chk-reg 6 fcram-ps)

    ;; 9a) Hardware AES-128-ECB (#x10009000) 2-block Encrypt (mode 7) + Decrypt (mode 6) Round-Trip
    (emit-lit 5 #x10009000)                 ; r5 = AES base
    (emit-mov 2 #x93)                       ; AES_KEYCNT = slot #x13 | FIFO flush
    (emit-strb 2 5 #x011)
    (emit-lit 2 #x2B7E1516) (emit-str 2 5 #x100) ; KEY[0]
    (emit-lit 2 #x28AED2A6) (emit-str 2 5 #x100) ; KEY[1]
    (emit-lit 2 #xABF71588) (emit-str 2 5 #x100) ; KEY[2]
    (emit-lit 2 #x09CF4F3C) (emit-str 2 5 #x100) ; KEY[3]
    (emit-mov 2 #x13)
    (emit-strb 2 5 #x010)                   ; AES_KEYSEL = slot #x13
    ;; Encrypt 2 blocks (NIST SP 800-38A F.1.1)
    (emit-lit 2 #x00020000)
    (emit-str 2 5 #x004)                    ; AES_BLKCNT = 2
    (emit-lit 2 #xF8C00C00)                 ; START | IRQ_EN | MODE=7 (ECB-ENC) | IN_BE | OUT_BE | FLUSH_R/W
    (emit-str 2 5 #x000)
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 5 #x008) ; P1[0]
    (emit-lit 2 #x2E409F96) (emit-str 2 5 #x008) ; P1[1]
    (emit-lit 2 #xE93D7E11) (emit-str 2 5 #x008) ; P1[2]
    (emit-lit 2 #x7393172A) (emit-str 2 5 #x008) ; P1[3]
    (emit-lit 2 #xAE2D8A57) (emit-str 2 5 #x008) ; P2[0]
    (emit-lit 2 #x1E03AC9C) (emit-str 2 5 #x008) ; P2[1]
    (emit-lit 2 #x9EB76FAC) (emit-str 2 5 #x008) ; P2[2]
    (emit-lit 2 #x45AF8E51) (emit-str 2 5 #x008) ; P2[3]
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 11 #x14)                    ; p9-log[0x14] = #x00008000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-chk-reg 3 #x00008000)
    (dotimes (i 8)
      (emit-ldr 2 5 #x00C)
      (emit-str 2 6 (+ #x10 (* i 4))))      ; fcram-ps +0x10..+0x2C = C1, C2
    ;; Decrypt 2 blocks back to plaintext and verify on-CPU
    (emit-lit 2 #x00020000)
    (emit-str 2 5 #x004)
    (emit-lit 2 #xF0C00C00)                 ; START | IRQ_EN | MODE=6 (ECB-DEC) | IN_BE | OUT_BE | FLUSH_R/W
    (emit-str 2 5 #x000)
    (dotimes (i 8)
      (emit-ldr 2 6 (+ #x10 (* i 4)))
      (emit-str 2 5 #x008))
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 11 #x18)                    ; p9-log[0x18] = #x00008000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-chk-reg 3 #x00008000)
    (emit-ldr 2 5 #x00C) (emit-str 2 6 #x30) (emit-chk-reg 2 #x6BC1BEE2)
    (emit-ldr 2 5 #x00C) (emit-str 2 6 #x34) (emit-chk-reg 2 #x2E409F96)
    (emit-ldr 2 5 #x00C) (emit-str 2 6 #x38) (emit-chk-reg 2 #xE93D7E11)
    (emit-ldr 2 5 #x00C) (emit-str 2 6 #x3C) (emit-chk-reg 2 #x7393172A)
    (emit-ldr 2 5 #x00C) (emit-str 2 6 #x40) (emit-chk-reg 2 #xAE2D8A57)
    (emit-ldr 2 5 #x00C) (emit-str 2 6 #x44) (emit-chk-reg 2 #x1E03AC9C)
    (emit-ldr 2 5 #x00C) (emit-str 2 6 #x48) (emit-chk-reg 2 #x9EB76FAC)
    (emit-ldr 2 5 #x00C) (emit-str 2 6 #x4C) (emit-chk-reg 2 #x45AF8E51)

    ;; 9b) Hardware RSA-128 (#x1000B000): M^65537 mod N (4x32-bit BE limbs) + IRQ9 #22 ack
    (emit-lit 5 #x1000B000)                 ; r5 = RSA base
    (emit-mov 1 0)
    (emit-str 1 5 #x000)                    ; RSA_CNT: select slot 0
    (emit-lit 1 #x00010001)
    (emit-str 1 5 #x200)                    ; RSA_EXPFIFO = 65537
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 5 #x4F0) ; RSA_MOD[60]
    (emit-lit 1 #xFFFFFF72) (emit-str 1 5 #x4F4) ; RSA_MOD[61]
    (emit-mov 1 0)          (emit-str 1 5 #x4F8) ; RSA_MOD[62]
    (emit-lit 1 #x00001321) (emit-str 1 5 #x4FC) ; RSA_MOD[63]
    (emit-str 9 5 #x8F0)                         ; RSA_TXT[60] = #x1130CAFE
    (emit-lit 1 #x12345678) (emit-str 1 5 #x8F4) ; RSA_TXT[61]
    (emit-lit 1 #x9ABCDEF0) (emit-str 1 5 #x8F8) ; RSA_TXT[62]
    (emit-lit 1 #xBAADF00D) (emit-str 1 5 #x8FC) ; RSA_TXT[63]
    (emit-mov 1 #x03)                       ; START | IRQ_EN -> raises IRQ9 #22
    (emit-str 1 5 #x000)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00400000 (bit 22)
    (emit-str 3 11 #x1C)                    ; p9-log[0x1C] = #x00400000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #22
    (emit-chk-reg 3 #x00400000)
    (dotimes (i 4)
      (emit-ldr 2 5 (+ #x8F0 (* i 4)))
      (emit-str 2 6 (+ #x00 (* i 4))))      ; fcram-ps +0x00..+0x0C = RSA C[0..3]
    (emit-ldr 7 6 #x00)                     ; r7 = RSA C[0] (#x3935574A)
    (emit-chk-reg 7 rsa-c0)

    ;; 9c) Hardware PRNG (#x10011000) + verification digest = RSA_C[0] ^ AES_C1[0] ^ PRNG[0]
    (emit-lit 5 #x10011000)
    (emit-ldr 2 5 #x000)                    ; r2 = PRNG[0] (#x87985AA5)
    (emit-str 2 6 #x50)                     ; fcram-ps +0x50
    (emit-str 2 11 #x20)                    ; p9-log[0x20] = PRNG[0]
    (emit-chk-reg 2 prng-w0)
    (emit-ldr 3 5 #x000)                    ; r3 = PRNG[1] (#x155B24A3)
    (emit-str 3 6 #x54)                     ; fcram-ps +0x54
    (emit-str 3 11 #x24)                    ; p9-log[0x24] = PRNG[1]
    (emit-chk-reg 3 prng-w1)
    (emit-ldr 3 6 #x10)                     ; r3 = AES C1[0] (#x3AD77BB4)
    (emit-eor 7 7 3)                        ; r7 = RSA_C[0] ^ AES_C1[0]
    (emit-eor 7 7 2)                        ; r7 = RSA_C[0] ^ AES_C1[0] ^ PRNG[0] (#x847A765B)
    (emit-str 7 6 #x58)                     ; fcram-ps +0x58
    (emit-str 7 11 #x28)                    ; p9-log[0x28] = ps-digest
    (emit-chk-reg 7 ps-digest)
    (emit-str 8 11 #x2C)                    ; p9-log[0x2C] = Process9 on-CPU diff (0)

    ;; Send reply (result=r8, ps-digest=r7) to ARM11 over PXI9->11 + PXI_SYNC9 (SPI #x50)
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 7 4 #x08)                     ; PXI_SEND9 word 1 = ps-digest (#x847A765B)
    (emit-lit 1 #xA0009300)                 ; IRQ_EN | trigger ARM11 SPI #x50 | sync #x93
    (emit-str 1 4 #x00)                     ; PXI_SYNC9 -> wakes ARM11 SVC #0x32
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x500))
      (error "ARM9 Process9 overflow"))

    ;; 10) Launch ARM11 Core 0 in NATIVE_FIRM SVC (#xD3) and ARM9 Process9 halted in WFI
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (setq *bus-master* 0)

    ;; 11) Step live dual-CPU execution until both CPUs finish and park cleanly
    (dotimes (i 4000) (lle-step))

    ;; 12) Verify both CPUs executed live code and parked cleanly (ARM11 in User mode #x10!)
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park)
    (check-eq 4  (arm-pc *arm9*)    a9-park)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm9*)    0)
    (check-eq 7  (logand (arm-cpsr *arm11-0*) #x1F) #x10) ; ARM11 parked in User mode #x10!
    (check-eq 8  (logand (arm-cpsr *arm9*) #x1F) #x13)    ; ARM9 parked in SVC mode #x13

    ;; 13) Verify ARM11 Kernel HIVECS SVC #0x32 & SVC #0x25 Telemetry
    (check-eq 9  (lle-phys-read32 0 (+ kern-log #x00)) #x00000032) ; SVC #0x32
    (check-eq 10 (lle-phys-read32 0 (+ kern-log #x04)) #x00000010) ; SPSR_svc User mode
    (check-eq 11 (lle-phys-read32 0 (+ kern-log #x08)) #x00000013) ; CPSR SVC mode
    (check-eq 12 (lle-phys-read32 0 (+ kern-log #x0C)) #x00030001) ; pxi:ps handle
    (check-eq 13 (lle-phys-read32 0 (+ kern-log #x10)) #x00000050) ; PXI_SYNC9 SPI #x50
    (check-eq 14 (lle-phys-read32 0 (+ kern-log #x14)) #x00000093) ; PXI_SYNC11 byte #x93
    (check-eq 15 (lle-phys-read32 0 (+ kern-log #x18)) #x00000000) ; Process9 result == 0
    (check-eq 16 (lle-phys-read32 0 (+ kern-log #x1C)) ps-digest)  ; ps-digest
    (check-eq 17 (lle-phys-read32 0 (+ kern-log #x20)) #x00000025) ; SVC #0x25
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x24)) #x00040001) ; multi-service handle
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x28)) #x0000004B) ; Y2R GIC SPI #x4B
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x2C)) #x60000000) ; Y2R_CNT IRQ_FLAG|IRQ_EN
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x30)) #x960000FF) ; Y2R px[0]
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x34)) #xFF7AFFFF) ; Y2R px[63]
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x38)) #x80001800) ; CSND Ch0 active
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x3C)) #x80001800) ; CSND Ch1 active
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x40)) #x00001800) ; CSND Ch0 stopped
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x44)) #x18001400) ; CSND Cap0[0]
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x48)) #x00001000) ; CSND Cap1[0]
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x4C)) #x00000BFA) ; HID_PAD
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x50)) #x00000068) ; HID_PADIRQ SPI #x68
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x54)) #x00000055) ; I2C1 MCU SPI #x55
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x58)) #x00000001) ; MCU FW major
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x5C)) #x00000000) ; MCU FW minor
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050) ; MCU battery %
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x64)) #x00000026) ; MCU voltage
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x68)) #x00000045) ; MCU RTC seconds

    ;; 14) Verify ARM11 Userland Process Telemetry & TLS Replies
    (check-eq 36 (lle-phys-read32 0 (+ user-log #x00)) #x00000010) ; User mode before SVC
    (check-eq 37 (lle-phys-read32 0 (+ user-log #x04)) user-tls)   ; TPIDRURO TLS pointer
    (check-eq 38 (lle-phys-read32 0 (+ user-log #x08)) #x00000010) ; User mode after SVC #0x32
    (check-eq 39 (lle-phys-read32 0 (+ user-log #x0C)) #x00000000) ; pxi:ps result == 0
    (check-eq 40 (lle-phys-read32 0 (+ user-log #x10)) ps-digest)  ; pxi:ps digest
    (check-eq 41 (lle-phys-read32 0 (+ user-log #x14)) #xFF7AFFFF) ; Y2R px[63]
    (check-eq 42 (lle-phys-read32 0 (+ user-log #x18)) #x18001400) ; CSND Cap0[0]
    (check-eq 43 (lle-phys-read32 0 (+ user-log #x1C)) #x00000BFA) ; HID_PAD
    (check-eq 44 (lle-phys-read32 0 (+ user-log #x20)) mcu-summary) ; MCU summary
    (check-eq 45 (lle-phys-read32 0 (+ user-log #x24)) #x00000000) ; Userland on-CPU diff == 0

    ;; 15) Verify ARM9 Process9 Telemetry & Hardware RSA-128 / AES-128-ECB / PRNG Outputs
    (check-eq 46 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)   ; PXI_SYNC11 IRQ9 #12
    (check-eq 47 (lle-phys-read32 1 (+ p9-log #x04)) #x000000B3)   ; PXI_SYNC9 byte #xB3
    (check-eq 48 (lle-phys-read32 1 (+ p9-log #x08)) #x00050080)   ; IPC header
    (check-eq 49 (lle-phys-read32 1 (+ p9-log #x0C)) #x1130CAFE)   ; RSA message word 0
    (check-eq 50 (lle-phys-read32 1 (+ p9-log #x10)) fcram-ps)     ; FCRAM output struct
    (check-eq 51 (lle-phys-read32 1 (+ p9-log #x14)) #x00008000)   ; AES-ECB enc IRQ9 #15
    (check-eq 52 (lle-phys-read32 1 (+ p9-log #x18)) #x00008000)   ; AES-ECB dec IRQ9 #15
    (check-eq 53 (lle-phys-read32 1 (+ p9-log #x1C)) #x00400000)   ; RSA-128 IRQ9 #22
    (check-eq 54 (lle-phys-read32 1 (+ p9-log #x20)) prng-w0)      ; PRNG[0]
    (check-eq 55 (lle-phys-read32 1 (+ p9-log #x24)) prng-w1)      ; PRNG[1]
    (check-eq 56 (lle-phys-read32 1 (+ p9-log #x28)) ps-digest)    ; ps-digest
    (check-eq 57 (lle-phys-read32 1 (+ p9-log #x2C)) #x00000000)   ; Process9 on-CPU diff == 0
    ;; Exact RSA-128 4-limb output in FCRAM
    (check-eq 58 (lle-phys-read32 0 (+ fcram-ps #x00)) rsa-c0)
    (check-eq 59 (lle-phys-read32 0 (+ fcram-ps #x04)) rsa-c1)
    (check-eq 60 (lle-phys-read32 0 (+ fcram-ps #x08)) rsa-c2)
    (check-eq 61 (lle-phys-read32 0 (+ fcram-ps #x0C)) rsa-c3)
    ;; Exact AES-128-ECB ciphertext (NIST SP 800-38A F.1.1) & decrypted plaintext in FCRAM
    (check-eq 62 (lle-phys-read32 0 (+ fcram-ps #x10)) #x3AD77BB4) ; C1[0]
    (check-eq 63 (lle-phys-read32 0 (+ fcram-ps #x1C)) #x2466EF97) ; C1[3]
    (check-eq 64 (lle-phys-read32 0 (+ fcram-ps #x20)) #xF5D3D585) ; C2[0]
    (check-eq 65 (lle-phys-read32 0 (+ fcram-ps #x2C)) #x96FDBAAF) ; C2[3]
    (check-eq 66 (lle-phys-read32 0 (+ fcram-ps #x30)) #x6BC1BEE2) ; Decrypted P1[0]
    (check-eq 67 (lle-phys-read32 0 (+ fcram-ps #x4C)) #x45AF8E51) ; Decrypted P2[3]
    ;; Y2R mid-image pixels & CSND Cap0/Cap1 second words
    (check-eq 68 (lle-phys-read32 0 (+ y2r-rgb-buf #x06C)) #x9D5A70FF) ; Y2R px[27]
    (check-eq 69 (lle-phys-read32 0 (+ y2r-rgb-buf #x090)) #x638CFFFF) ; Y2R px[36]
    (check-eq 70 (lle-phys-read32 0 (+ csnd-cap0 #x04)) #x7FFFF600)    ; CSND Cap0[1]
    (check-eq 71 (lle-phys-read32 0 (+ csnd-cap1 #x04)) #x7FFFF800)    ; CSND Cap1[1]

    ;; 16) Verify Clean Final Hardware State
    (check-eq 72 *lle-fault* 0)
    (check-eq 73 (arm-irq-line *arm11-0*) 0)
    (check-eq 74 (arm-irq-line *arm9*)    0)
    (check-eq 75 (lle-phys-read32 1 #x10001004) 0)                 ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 76 (lle-phys-read32 0 #x17E0010C) 1023)              ; GICC_IAR == 1023
    (check-eq 77 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-y2r-csnd-hid-mcu-process9-rsa-batch113)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_y2r_csnd_hid_mcu_process9_rsa_batch113 failed"))
  (say 0 "ctr_lle_live_native_firm_y2r_csnd_hid_mcu_process9_rsa_batch113: PASS")
  nil)

(main)
