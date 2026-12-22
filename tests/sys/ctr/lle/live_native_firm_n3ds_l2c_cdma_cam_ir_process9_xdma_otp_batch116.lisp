;;;; live_native_firm_n3ds_l2c_cdma_cam_ir_process9_xdma_otp_batch116.lisp - 3DS (CTR) LLE Batch 116:
;;;;   Live NATIVE_FIRM ARM11 Kernel HIVECS SVC + Userland Process (User Mode #x10 +
;;;;   TLS TPIDRURO) + New3DS Hardware Services (L2C-310, CFG11/PDN, PL330 CDMA0, CAM,
;;;;   IR, NSPI1/2) + ARM9 Process9 System Services (PL330 XDMA, OTP, AES Keyslot #x2C):
;;;;   1) ARM11 Core 0 NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - Configures ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel; FCRAM #x200,
;;;;        IO11 #x101, CDMA0/CAM #x102, GIC/L2C #x17E, and HIVECS VA #xFFFF0000 -> PA
;;;;        #x1FFF4000 all AP=1 Kernel-only) + SCTLR M=1, V=1 (HIVECS).
;;;;      - Configures TPIDRURO (c13,c0,3) = #x1FF83000 (userland TLS base, 3DS IPC cmdbuf
;;;;        at TLS+#x80 = #x1FF83080), initializes SP_svc, enables PXI11, drops to User
;;;;        Mode (#xD0, CPSR[4:0]=#x10), and branches to userland (#x1FF81000).
;;;;   2) Userland -> SVC #0x32 (SendSyncRequest pxi:sys) -> ARM9 Process9:
;;;;      - Userland verifies CPSR[4:0]==#x10, reads TPIDRURO via MRC p15 c13,c0,3,
;;;;        writes 3DS IPC cmdbuf (#x00060080, token #x1160CAFE), and calls SVC #0x32.
;;;;      - Kernel HIVECS SVC #0x32 handler forwards pxi:sys request over PXI11->9 +
;;;;        PXI_SYNC11 (IRQ9 #12, sync #xB6) and waits in WFI for GIC SPI #x50.
;;;;      - ARM9 Process9 (#x08000000) wakes on IRQ9 #12, executes live PL330 XDMA
;;;;        (#x1000C000, ch 2, 16B ARM9 WRAM -> FCRAM #x20008000, event 3 -> IRQ9 #28),
;;;;        reads seeded OTP hardware registers (#x10012000..#x10012004: #x4F545033,
;;;;        #x334453B6), derives NormalKey via 3DS AES hardware keyslot #x2C scrambler
;;;;        (#x10009000), runs AES-128-ECB encrypt + decrypt round-trip (IRQ9 #15 x2),
;;;;        verifies plaintext recovery on-CPU, computes verification digest
;;;;        (CT0 ^ CT1 ^ CT2 ^ CT3 ^ OTP[0] ^ OTP[1] ^ token = #xEECFBE37), and replies
;;;;        over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x96).
;;;;      - Kernel writes Process9 reply into userland TLS cmdbuf and returns via
;;;;        MOVS pc, lr; userland verifies result==0 and digest==#xEECFBE37.
;;;;   3) Userland -> SVC #0x27 (New3DS System Services):
;;;;      - Kernel HIVECS SVC #0x27 handler enables New3DS L2C-310 (#x17E10000, CACHE_ID
;;;;        #x410000C8, CACHE_TYPE #x1C100100, cache maint INV_BY_WAY/CACHE_SYNC, EV_VAL0
;;;;        -> GIC SPI #x76), reads CFG11_SOCINFO (#x10140FFC -> 7) & triggers New3DS
;;;;        PDN_LGR_SOCMODE (0 -> 5, GIC SPI #x59), executes live PL330 CDMA0 (#x10200000,
;;;;        16B FCRAM copy, DMASEV 0 -> GIC SPI #x40), drains 4 seeded CAM pixels
;;;;        (#x10205000, GIC SPI #x4E), runs IR loopback (#x1014B000, GIC SPI #x6D ->
;;;;        #x5B4A1116), and probes NSPI1 (#x10142000 NVRAM RDID GIC SPI #x58 -> #x00124020,
;;;;        CODEC reg 5 -> #xB6) + NSPI2 (#x10143000 -> #x1162AA55).
;;;;      - Kernel writes summary into userland TLS cmdbuf and returns to User Mode (#x10);
;;;;        userland verifies all replies on-CPU and parks cleanly in User Mode (#x10).
;;;;   4) Final Clean State:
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

;;; ---- PL330 Microcode Helpers ---------------------------------------------

(defun pl330-emit (arm9-p addr byte)
  (declare (type u8 arm9-p byte) (type u32 addr))
  (lle-phys-write8 arm9-p addr byte)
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

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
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

;;; ---- Main Batch 116 Live Execution Test ----------------------------------

(defun test-live-native-firm-n3ds-l2c-cdma-cam-ir-process9-xdma-otp-batch116 ()
  (lle-reset)
  (let ((u0           *lle-unmapped*)
        (insns11-0    *lle-insns*)
        (insns9-0     *lle-arm9-insns*)
        ;; VMSA Page Tables (FCRAM)
        (ttbr0        #x20000000)
        (l2-vec       #x20004000)
        ;; FCRAM buffers (privileged-only AP=1 on ARM11, direct on ARM9)
        (fcram-sys    #x20008000)           ; Process9 XDMA dst + OTP + AES output struct
        (cdma-src     #x2000B400)           ; PL330 CDMA0 16B source
        (cdma-dst     #x2000B420)           ; PL330 CDMA0 16B destination
        (cdma-prog    #x2000B500)           ; PL330 CDMA0 microcode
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
        (xdma-mc      #x08001000)           ; PL330 XDMA microcode in ARM9 WRAM
        (xdma-src     #x08001100)           ; PL330 XDMA 16B source in ARM9 WRAM
        (p9-log       #x08002000)           ; Process9 telemetry log
        ;; Python-verified ARM9 Process9 digest:
        ;;   AES keyslot #x2C (KeyX/KeyY scrambler, ECB encrypt of XDMA block):
        ;;     CT = [#x2463D295, #x6F29BD31, #xC02860C3, #x08DD782B]
        ;;   OTP[0..1] = [#x4F545033, #x334453B6], token = #x1160CAFE
        ;;   sys-digest = CT0 ^ CT1 ^ CT2 ^ CT3 ^ OTP[0] ^ OTP[1] ^ token = #xEECFBE37
        (otp-w0       #x4F545033)
        (otp-w1       #x334453B6)
        (req-token    #x1160CAFE)
        (sys-digest   #xEECFBE37)
        ;; Assembly-time trackers
        (a11-park     0)
        (a9-park      0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec fcram-sys cdma-src cdma-dst cdma-prog
                   a11-kern a11-user kern-log user-log user-tls user-sp svc-sp
                   hivecs-pa p9-entry xdma-mc xdma-src p9-log
                   otp-w0 otp-w1 req-token sys-digest a11-park a9-park))

    ;; 1) Configure ARM11 Core 0 GIC SPIs:
    ;;    #x40 (CDMA0 ch0), #x4E (CAM), #x50 (PXI_SYNC9), #x58 (NSPI1),
    ;;    #x59 (PDN_LGR_SOCMODE), #x6D (IR), #x76 (L2C-310)
    (gic-enable-core-id #x40 0)
    (gic-enable-core-id #x4E 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x58 0)
    (gic-enable-core-id #x59 0)
    (gic-enable-core-id #x6D 0)
    (gic-enable-core-id #x76 0)

    ;; 2) Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11), #15 (AES), #28 (XDMA)
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 28)))
    ;; Pre-enable PXI9 FIFO + PXI_SYNC9 IRQ_EN so ARM11 PXI_SYNC11 wakes WFI-halted ARM9 Process9
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, FCRAM buffers, TLS, and logs
    (lle-zero-range ttbr0 #x5000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ fcram-sys (* i 4)) 0)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user-tls (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log (* i 4)) 0))
    (dotimes (i 4)
      (lle-phys-write32 0 (+ cdma-dst (* i 4)) 0))

    ;; 4) Seed OTP fuse memory (read-only to ARM9 at #x10012000..#x100120FF),
    ;;    PL330 XDMA microcode/source in ARM9 WRAM, PL330 CDMA0 microcode/source in FCRAM,
    ;;    and 4 CAM FIFO pixel words
    (mem-write 32 (+ +otp+ #x00) otp-w0 :le)
    (mem-write 32 (+ +otp+ #x04) otp-w1 :le)

    ;; XDMA source (4 words in ARM9 WRAM #x08001100 -> copied to FCRAM fcram-sys)
    (lle-phys-write32 1 (+ xdma-src #x00) #x104E0100)
    (lle-phys-write32 1 (+ xdma-src #x04) #x104E0104)
    (lle-phys-write32 1 (+ xdma-src #x08) #xC2FA1041)
    (lle-phys-write32 1 (+ xdma-src #x0C) #x104D0A01)
    (let ((p xdma-mc))
      (declare (type u32 p))
      (setq p (pl330-emit-mov 1 p 0 xdma-src))   ; SAR = #x08001100
      (setq p (pl330-emit-mov 1 p 2 fcram-sys))  ; DAR = #x20008000
      (setq p (pl330-emit-mov 1 p 1 #x000D4035)) ; CCR: 4x4B inc->inc
      (setq p (pl330-emit 1 p #x04))             ; DMALD
      (setq p (pl330-emit 1 p #x08))             ; DMAST
      (setq p (pl330-emit 1 p #x34))             ; DMASEV 3 -> IRQ9 #28
      (setq p (pl330-emit 1 p #x18))             ; event 3 << 3
      (setq p (pl330-emit 1 p #x00)))            ; DMAEND

    ;; CDMA0 source & microcode (16 bytes #x2000B400 -> #x2000B420 + DMASEV 0 -> SPI #x40)
    (lle-phys-write32 0 (+ cdma-src #x00) #x116C0001)
    (lle-phys-write32 0 (+ cdma-src #x04) #x116C0002)
    (lle-phys-write32 0 (+ cdma-src #x08) #x116C0003)
    (lle-phys-write32 0 (+ cdma-src #x0C) #x116C0004)
    (let ((p cdma-prog))
      (declare (type u32 p))
      (setq p (pl330-emit-mov 0 p 0 cdma-src))   ; SAR = #x2000B400
      (setq p (pl330-emit-mov 0 p 2 cdma-dst))   ; DAR = #x2000B420
      (setq p (pl330-emit-mov 0 p 1 #x000D4035)) ; CCR: 4x4B inc->inc
      (setq p (pl330-emit 0 p #x04))             ; DMALD
      (setq p (pl330-emit 0 p #x08))             ; DMAST
      (setq p (pl330-emit 0 p #x34))             ; DMASEV 0 -> GIC SPI #x40
      (setq p (pl330-emit 0 p #x00))
      (setq p (pl330-emit 0 p #x00)))            ; DMAEND

    ;; Pre-push 4 camera pixel words into CAM FIFO (IRQ stays low until CAM_CNT enabled)
    (cam-push-word #xCA116001)
    (cam-push-word #xCA116002)
    (cam-push-word #xCA116003)
    (cam-push-word #xCA116004)

    ;; 5) Build ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (CFG11/PDN/NSPI/IR/PXI11), #x102 (CDMA0/CAM),
    ;;      #x17E (GIC/L2C-310): AP=1 Kernel-only
    ;;    - #xFFF -> L2 l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x102 2)) #x10200402)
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
    (emit-and-imm 1 1 #xFF)                 ; r1 = SVC number (#x32 or #x27)
    (emit-mrs-spsr 2)                       ; r2 = SPSR_svc
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)                 ; r3 = #x13 (SVC mode)
    (emit-mrc-p15 5 13 0 3)                 ; r5 = TPIDRURO (#x1FF83000)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 1 #x32)
    (emit-beq (+ hivecs-pa #x80))           ; SVC #0x32 -> SendSyncRequest (pxi:sys)
    (emit-cmp-imm 1 #x27)
    (emit-beq (+ hivecs-pa #x180))          ; SVC #0x27 -> New3DS system services
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x80))
      (error "SVC dispatcher overflow"))

    ;; SVC #0x32 Handler at PA #x1FFF4080 (VA #xFFFF0080): SendSyncRequest -> ARM9 Process9 (pxi:sys)
    (setq *emit-pc* (+ hivecs-pa #x80))
    (emit-str 1 11 #x00)                    ; kern-log[0x00] = #x32
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; kern-log[0x04] = SPSR_svc mode (#x10 User)
    (emit-str 3 11 #x08)                    ; kern-log[0x08] = CPSR mode (#x13 SVC)
    (emit-str 0 11 #x0C)                    ; kern-log[0x0C] = session handle (#x00060001)
    ;; Read userland IPC cmdbuf from [TPIDRURO + #x80] and forward over PXI11->9
    (emit-ldr 6 5 #x80)                     ; cmdbuf[0] = #x00060080 (pxi:sys)
    (emit-ldr 7 5 #x84)                     ; cmdbuf[1] = #x1160CAFE (request token)
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-str 6 4 #x08)                     ; PXI_SEND11 word 0 = IPC header
    (emit-str 7 4 #x08)                     ; PXI_SEND11 word 1 = request token
    (emit-lit 1 fcram-sys)
    (emit-str 1 4 #x08)                     ; PXI_SEND11 word 2 = FCRAM output struct
    (emit-lit 1 #xA000B600)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xB6
    (emit-str 1 4 #x00)                     ; PXI_SYNC11 -> wakes ARM9 Process9
    ;; Wait in WFI for ARM9 Process9 reply (PXI_SYNC9 -> GIC SPI #x50)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x10)                    ; kern-log[0x10] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x96
    (emit-str 2 11 #x14)                    ; kern-log[0x14] = #x96
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11 word 0 = Process9 result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11 word 1 = sys-digest (#xEECFBE37)
    (emit-str 6 11 #x18)                    ; kern-log[0x18] = result (0)
    (emit-str 7 11 #x1C)                    ; kern-log[0x1C] = sys-digest
    ;; Write reply into userland TLS cmdbuf ([r5 + #x80])
    (emit-lit 1 #x000600C0)                 ; IPC reply header
    (emit-str 1 5 #x80)                     ; cmdbuf[0] = #x000600C0
    (emit-str 6 5 #x84)                     ; cmdbuf[1] = result (0)
    (emit-str 7 5 #x88)                     ; cmdbuf[2] = sys-digest (#xEECFBE37)
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x180))
      (error "SVC #0x32 handler overflow"))

    ;; SVC #0x27 Handler at PA #x1FFF4180 (VA #xFFFF0180): New3DS System Services
    ;; (Preserve r5 = TPIDRURO, r10 = GICC, r11 = kern-log throughout!)
    (setq *emit-pc* (+ hivecs-pa #x180))
    (emit-str 1 11 #x20)                    ; kern-log[0x20] = #x27
    (emit-str 0 11 #x24)                    ; kern-log[0x24] = New3DS sys handle (#x00070001)

    ;; 6a) New3DS L2C-310 (#x17E10000): ID/type/config, cache maint, EV_VAL0 -> GIC SPI #x76
    (emit-lit 4 #x17E10000)                 ; r4 = L2C-310 base
    (emit-ldr 1 4 #x000)                    ; CACHE_ID = #x410000C8
    (emit-str 1 11 #x28)                    ; kern-log[0x28]
    (emit-ldr 1 4 #x004)                    ; CACHE_TYPE = #x1C100100
    (emit-str 1 11 #x2C)                    ; kern-log[0x2C]
    (emit-lit 1 #x00020000) (emit-str 1 4 #x104) ; AUX_CTRL
    (emit-lit 1 #x00000111) (emit-str 1 4 #x108) ; TAG_LAT
    (emit-lit 1 #x00000121) (emit-str 1 4 #x10C) ; DATA_LAT
    (emit-lit 1 #x30000007) (emit-str 1 4 #xF60) ; PREFETCH_CTRL
    (emit-mov 1 3)          (emit-str 1 4 #xF80) ; POWER_CTRL
    (emit-mov 1 1)          (emit-str 1 4 #x100) ; CTRL = 1 (enable L2C)
    (emit-ldr 1 4 #x100)                    ; readback CTRL = 1
    (emit-str 1 11 #x30)                    ; kern-log[0x30]
    (emit-ldr 1 4 #x104)                    ; readback AUX_CTRL = #x00020000
    (emit-str 1 11 #x34)                    ; kern-log[0x34]
    (emit-lit 1 #x0000FFFF) (emit-str 1 4 #x77C) ; INV_BY_WAY (all ways)
    (emit-ldr 1 4 #x77C)                    ; -> 0
    (emit-mov 2 0)          (emit-str 2 4 #x730) ; CACHE_SYNC
    (emit-ldr 2 4 #x730)                    ; -> 0
    (emit-orr 1 1 2)
    (emit-str 1 11 #x38)                    ; kern-log[0x38] = 0
    ;; Event counter overflow -> GIC SPI #x76
    (emit-mov 1 1)          (emit-str 1 4 #x214) ; INT_MASK = 1
    (emit-mov 1 5)          (emit-str 1 4 #x208) ; EV_CFG0
    (emit-mov 1 1)          (emit-str 1 4 #x200) ; EV_CTRL = 1
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 4 #x210) ; EV_VAL0 saturate -> SPI #x76
    (emit-ldr 1 4 #x218)                    ; INT_MASK_STAT = 1
    (emit-str 1 11 #x3C)                    ; kern-log[0x3C]
    (emit-ldr 2 10 #x00C)                   ; GICC_IAR -> #x76
    (emit-str 2 11 #x40)                    ; kern-log[0x40] = #x76
    (emit-mov 1 1)          (emit-str 1 4 #x220) ; INT_CLR = 1 -> deasserts SPI #x76
    (emit-str 2 10 #x010)                   ; GICC_EOIR = #x76
    (emit-ldr 1 4 #x21C)                    ; INT_RAW = 0
    (emit-str 1 11 #x44)                    ; kern-log[0x44] = 0

    ;; 6b) CFG11 (#x10140FFC) & PDN (#x10141200..#x10141300) + PDN_LGR_SOCMODE GIC SPI #x59
    (emit-lit 4 #x10140FFC)
    (emit-ldr 1 4 #x000)                    ; CFG11_SOCINFO -> #x00000007
    (emit-str 1 11 #x48)                    ; kern-log[0x48]
    (emit-lit 4 #x10141200)                 ; PDN peripheral power gates
    (emit-mov 1 #x07)       (emit-str 1 4 #x000) ; PDN_GPU_CNT = 7
    (emit-mov 1 #x03)       (emit-str 1 4 #x020) ; PDN_I2S_CNT = 3
    (emit-mov 1 #x01)       (emit-str 1 4 #x024) ; PDN_CAMERA_CNT = 1
    (emit-ldr 1 4 #x000)                    ; readback PDN_GPU_CNT = 7
    (emit-str 1 11 #x4C)                    ; kern-log[0x4C]
    (emit-ldr 1 5 #x84)                     ; userland requested PDN_LGR_SOCMODE (5)
    (emit-str 1 4 #x100)                    ; PDN_LGR_SOCMODE (0 -> 5) -> GIC SPI #x59
    (emit-ldr 2 10 #x00C)                   ; GICC_IAR -> #x59
    (emit-str 2 11 #x50)                    ; kern-log[0x50] = #x59
    (emit-ldr 1 4 #x100)                    ; readback PDN_LGR_SOCMODE = 5
    (emit-str 1 11 #x54)                    ; kern-log[0x54] = 5
    (emit-str 2 10 #x010)                   ; GICC_EOIR = #x59

    ;; 6c) Live PL330 CDMA0 (#x10200000): 16B FCRAM #x2000B400 -> #x2000B420 -> GIC SPI #x40
    (emit-lit 4 #x10200000)
    (emit-mov 1 1)          (emit-str 1 4 #x020) ; CDMA0 INTEN bit 0
    (emit-lit 1 #x00A00000) (emit-str 1 4 #xD08) ; DBGINST0 = DMAGO ch0
    (emit-lit 1 cdma-prog)  (emit-str 1 4 #xD0C) ; DBGINST1 = microcode addr
    (emit-mov 1 0)          (emit-str 1 4 #xD04) ; DBGCMD = 0 -> runs PL330 + SPI #x40
    (emit-ldr 2 10 #x00C)                   ; GICC_IAR -> #x40
    (emit-str 2 11 #x58)                    ; kern-log[0x58] = #x40
    (emit-mov 1 1)          (emit-str 1 4 #x02C) ; CDMA0 INTCLR bit 0
    (emit-str 2 10 #x010)                   ; GICC_EOIR = #x40
    (emit-lit 6 cdma-dst)
    (emit-ldr 1 6 #x00)                     ; cdma-dst[0] = #x116C0001
    (emit-str 1 11 #x5C)                    ; kern-log[0x5C]
    (emit-ldr 1 6 #x0C)                     ; cdma-dst[3] = #x116C0004
    (emit-str 1 11 #x60)                    ; kern-log[0x60]

    ;; 6d) CAM (#x10205000): trim + enable -> GIC SPI #x4E, drain 4 pixel words
    (emit-lit 4 #x10205000)
    (emit-lit 1 #x00100020) (emit-str 1 4 #x010) ; CAM_TRIM_START
    (emit-lit 1 #x00EF013F) (emit-str 1 4 #x014) ; CAM_TRIM_END
    (emit-lit 1 #x81000002) (emit-str 1 4 #x000) ; CAM_MCNT=#x0002, CAM_CNT=#x8100 -> SPI #x4E
    (emit-ldr 1 4 #x000)                    ; status with FIFO ready = #x89000022
    (emit-str 1 11 #x64)                    ; kern-log[0x64]
    (emit-ldr 2 10 #x00C)                   ; GICC_IAR -> #x4E
    (emit-str 2 11 #x68)                    ; kern-log[0x68] = #x4E
    (emit-ldr 6 4 #x004)                    ; CAM pixel 0 = #xCA116001
    (emit-ldr 7 4 #x004)                    ; CAM pixel 1 = #xCA116002
    (emit-ldr 8 4 #x004)                    ; CAM pixel 2 = #xCA116003
    (emit-ldr 9 4 #x004)                    ; CAM pixel 3 = #xCA116004 (empties FIFO -> SPI #x4E low)
    (emit-str 2 10 #x010)                   ; GICC_EOIR = #x4E
    (emit-str 6 11 #x6C)                    ; kern-log[0x6C] = #xCA116001
    (emit-str 9 11 #x70)                    ; kern-log[0x70] = #xCA116004
    (emit-ldr 1 4 #x000)                    ; status after drain = #x81000022
    (emit-str 1 11 #x74)                    ; kern-log[0x74]

    ;; 6e) IR (#x1014B000): baud + loopback 4 bytes -> GIC SPI #x6D, assemble #x5B4A1116
    (emit-lit 4 #x1014B000)
    (emit-mov 1 #x73)       (emit-str 1 4 #x00C) ; IR_BAUD = #x73
    (emit-lit 1 #x00000103) (emit-str 1 4 #x000) ; IR_CNT = EN | LOOPBACK | RX_IRQ_EN
    (emit-mov 1 #x16)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x11)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x4A)       (emit-strb 1 4 #x008)
    (emit-mov 1 #x5B)       (emit-strb 1 4 #x008)
    (emit-ldr 1 4 #x004)                    ; IR_STAT = #x80000405
    (emit-str 1 11 #x78)                    ; kern-log[0x78]
    (emit-ldr 2 10 #x00C)                   ; GICC_IAR -> #x6D
    (emit-str 2 11 #x7C)                    ; kern-log[0x7C] = #x6D
    (emit-ldrb 6 4 #x008)                   ; byte 0 = #x16
    (emit-ldrb 7 4 #x008)                   ; byte 1 = #x11
    (emit-orr-lsl 6 6 7 8)
    (emit-ldrb 7 4 #x008)                   ; byte 2 = #x4A
    (emit-orr-lsl 6 6 7 16)
    (emit-ldrb 7 4 #x008)                   ; byte 3 = #x5B (empties RX FIFO -> SPI #x6D low)
    (emit-orr-lsl 6 6 7 24)                 ; r6 = #x5B4A1116
    (emit-str 2 10 #x010)                   ; GICC_EOIR = #x6D
    (emit-mov 1 0)          (emit-str 1 4 #x000) ; disable IR
    (emit-str 6 11 #x80)                    ; kern-log[0x80] = #x5B4A1116

    ;; 6f) NSPI1 (#x10142000) NVRAM RDID + GIC SPI #x58 ack, CODEC reg 5, and NSPI2 (#x10143000)
    (emit-lit 4 #x10142000)                 ; NSPI1 base
    (emit-lit 1 #x0000A040) (emit-str 1 4 #x000) ; START | DIR=write | dev=1 (NVRAM) -> SPI #x58
    (emit-ldr 2 10 #x00C)                   ; GICC_IAR -> #x58
    (emit-str 2 11 #x84)                    ; kern-log[0x84] = #x58
    (emit-mov 1 1)          (emit-str 1 4 #x01C) ; W1C NSPI1 INT_STAT bit 0 -> deasserts SPI #x58
    (emit-str 2 10 #x010)                   ; GICC_EOIR = #x58
    (emit-mov 1 #x9F)       (emit-strb 1 4 #x00C) ; NVRAM RDID -> queues JEDEC #x00124020
    (emit-mov 1 1)          (emit-str 1 4 #x004) ; CS deassert
    (emit-ldr 1 4 #x00C)                    ; pop JEDEC ID #x00124020
    (emit-str 1 11 #x88)                    ; kern-log[0x88]
    ;; NSPI1 dev 0 (CODEC TSC2117): mask IRQ, write page 0 reg 5 = #xB6, read back
    (emit-mov 1 #x0F)       (emit-str 1 4 #x018) ; INT_MASK = #x0F
    (emit-mov 1 2)          (emit-str 1 4 #x008) ; BLKLEN = 2
    (emit-lit 1 #x0000A000) (emit-str 1 4 #x000) ; START | DIR=write | dev=0 (CODEC)
    (emit-lit 1 #x0000B60A) (emit-strh 1 4 #x00C) ; byte 0 = (5<<1)|0 (#x0A), byte 1 = #xB6
    (emit-mov 1 1)          (emit-str 1 4 #x004) ; CS deassert
    (emit-mov 1 1)          (emit-str 1 4 #x008) ; BLKLEN = 1
    (emit-lit 1 #x00008000) (emit-str 1 4 #x000) ; START | DIR=read | dev=0 (CODEC)
    (emit-mov 1 #x0B)       (emit-strb 1 4 #x00C) ; (5<<1)|1 (#x0B) -> queues reg 5 (#xB6)
    (emit-mov 1 1)          (emit-str 1 4 #x004) ; CS deassert
    (emit-ldr 1 4 #x00C)                    ; pop #x000000B6
    (emit-str 1 11 #x8C)                    ; kern-log[0x8C]
    (emit-mov 1 #x0F)       (emit-str 1 4 #x01C) ; W1C NSPI1 INT_STAT
    ;; NSPI2 (#x10143000) generic FIFO round-trip
    (emit-lit 4 #x10143000)
    (emit-lit 1 #x1162AA55) (emit-str 1 4 #x00C)
    (emit-ldr 1 4 #x00C)
    (emit-str 1 11 #x90)                    ; kern-log[0x90] = #x1162AA55

    ;; Write New3DS system service summary into userland TLS cmdbuf ([r5 + #x80..#x98])
    (emit-lit 1 #x000A0080)
    (emit-str 1 5 #x80)                     ; cmdbuf[0] = #x000A0080
    (emit-mov 1 0)
    (emit-str 1 5 #x84)                     ; cmdbuf[1] = 0 (result)
    (emit-ldr 1 11 #x28) (emit-str 1 5 #x88) ; cmdbuf[2] = L2C CACHE_ID (#x410000C8)
    (emit-ldr 1 11 #x60) (emit-str 1 5 #x8C) ; cmdbuf[3] = CDMA0 dst[3] (#x116C0004)
    (emit-ldr 1 11 #x70) (emit-str 1 5 #x90) ; cmdbuf[4] = CAM pixel 3 (#xCA116004)
    (emit-ldr 1 11 #x80) (emit-str 1 5 #x94) ; cmdbuf[5] = IR loopback (#x5B4A1116)
    (emit-ldr 1 11 #x88) (emit-str 1 5 #x98) ; cmdbuf[6] = NSPI1 JEDEC (#x00124020)
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x700))
      (error "SVC #0x27 handler overflow"))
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
    ;; Write 3DS IPC command for pxi:sys into [TLS + #x80]
    (emit-lit 2 #x00060080)
    (emit-str 2 4 #x80)                     ; cmdbuf[0] = #x00060080
    (emit-lit 2 req-token)
    (emit-str 2 4 #x84)                     ; cmdbuf[1] = #x1160CAFE
    (emit-lit 0 #x00060001)                 ; r0 = pxi:sys session handle
    (emit-swi #x32)                         ; SVC #0x32 (SendSyncRequest)
    ;; Verify return to User Mode (#x10), r0 == 0, cmdbuf reply, result == 0, sys-digest
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x08)                    ; user-log[0x08] = #x10
    (emit-chk-reg 2 #x10)
    (emit-ldr 2 4 #x80)
    (emit-chk-reg 2 #x000600C0)
    (emit-ldr 2 4 #x84)
    (emit-str 2 11 #x0C)                    ; user-log[0x0C] = Process9 result (0)
    (emit-chk-reg 2 0)
    (emit-ldr 3 4 #x88)
    (emit-str 3 11 #x10)                    ; user-log[0x10] = sys-digest (#xEECFBE37)
    (emit-chk-reg 3 sys-digest)
    ;; Write New3DS system services IPC request into [TLS + #x80]
    (emit-lit 2 #x000A0040)
    (emit-str 2 4 #x80)                     ; cmdbuf[0] = #x000A0040
    (emit-mov 2 5)
    (emit-str 2 4 #x84)                     ; cmdbuf[1] = requested PDN_LGR_SOCMODE (5)
    (emit-lit 0 #x00070001)                 ; r0 = New3DS sys handle
    (emit-swi #x27)                         ; SVC #0x27
    ;; Verify return to User Mode (#x10), r0 == 0, and all 5 New3DS service replies
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-chk-reg 2 #x10)
    (emit-ldr 2 4 #x80)
    (emit-chk-reg 2 #x000A0080)
    (emit-ldr 2 4 #x84)
    (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x88)
    (emit-str 2 11 #x14)                    ; user-log[0x14] = L2C CACHE_ID (#x410000C8)
    (emit-chk-reg 2 #x410000C8)
    (emit-ldr 2 4 #x8C)
    (emit-str 2 11 #x18)                    ; user-log[0x18] = CDMA0 dst[3] (#x116C0004)
    (emit-chk-reg 2 #x116C0004)
    (emit-ldr 2 4 #x90)
    (emit-str 2 11 #x1C)                    ; user-log[0x1C] = CAM pixel 3 (#xCA116004)
    (emit-chk-reg 2 #xCA116004)
    (emit-ldr 2 4 #x94)
    (emit-str 2 11 #x20)                    ; user-log[0x20] = IR loopback (#x5B4A1116)
    (emit-chk-reg 2 #x5B4A1116)
    (emit-ldr 2 4 #x98)
    (emit-str 2 11 #x24)                    ; user-log[0x24] = NSPI1 JEDEC (#x00124020)
    (emit-chk-reg 2 #x00124020)
    (emit-str 8 11 #x28)                    ; user-log[0x28] = userland on-CPU diff (0)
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
    ;; Woken from WFI on PXI_SYNC11 (IRQ9 #12): ack IRQ9_IF, read sync & pxi:sys request
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xB6
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xB6
    (emit-chk-reg 2 #xB6)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV9 word 0 = #x00060080
    (emit-str 2 11 #x08)                    ; p9-log[0x08] = #x00060080
    (emit-chk-reg 2 #x00060080)
    (emit-ldr 7 4 #x0C)                     ; r7 = request token (#x1160CAFE), digest init
    (emit-str 7 11 #x0C)                    ; p9-log[0x0C] = #x1160CAFE
    (emit-chk-reg 7 req-token)
    (emit-ldr 6 4 #x0C)                     ; r6 = fcram-sys (#x20008000)
    (emit-str 6 11 #x10)                    ; p9-log[0x10] = #x20008000
    (emit-chk-reg 6 fcram-sys)

    ;; 9a) Live PL330 XDMA (#x1000C000): copy 16B ARM9 WRAM #x08001100 -> FCRAM #x20008000
    (emit-lit 5 #x1000C000)                 ; r5 = XDMA base
    (emit-ldr 2 5 #xE00)                    ; CR0 = #x00038171
    (emit-str 2 11 #x14)                    ; p9-log[0x14]
    (emit-chk-reg 2 #x00038171)
    (emit-ldr 2 5 #xE0C)                    ; CR3 = #x000000FF
    (emit-str 2 11 #x18)                    ; p9-log[0x18]
    (emit-chk-reg 2 #x000000FF)
    (emit-mov 2 8)          (emit-str 2 5 #x020) ; INTEN = bit 3 (event 3)
    (emit-lit 2 #x02A00000) (emit-str 2 5 #xD08) ; DBGINST0 = DMAGO ch=2, op=#xA0
    (emit-lit 2 xdma-mc)    (emit-str 2 5 #xD0C) ; DBGINST1 = #x08001000
    (emit-mov 2 0)          (emit-str 2 5 #xD04) ; DBGCMD = 0 -> runs PL330 + IRQ9 #28
    (emit-ldr 2 5 #x024)                    ; INT_EVENT_RIS = #x08
    (emit-str 2 11 #x1C)                    ; p9-log[0x1C]
    (emit-chk-reg 2 #x08)
    (emit-mov 2 8)          (emit-str 2 5 #x02C) ; INTCLR = #x08
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF = #x10000000 (bit 28)
    (emit-str 3 11 #x20)                    ; p9-log[0x20]
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #28
    (emit-chk-reg 3 #x10000000)

    ;; 9b) Read OTP hardware registers (#x10012000..#x10012004)
    (emit-lit 5 #x10012000)
    (emit-ldr 2 5 #x00)                     ; OTP[0] = #x4F545033
    (emit-str 2 6 #x10)                     ; fcram-sys[0x10]
    (emit-str 2 11 #x24)                    ; p9-log[0x24]
    (emit-eor 7 7 2)                        ; digest ^= OTP[0]
    (emit-chk-reg 2 otp-w0)
    (emit-ldr 2 5 #x04)                     ; OTP[1] = #x334453B6
    (emit-str 2 6 #x14)                     ; fcram-sys[0x14]
    (emit-str 2 11 #x28)                    ; p9-log[0x28]
    (emit-eor 7 7 2)                        ; digest ^= OTP[1]
    (emit-chk-reg 2 otp-w1)

    ;; 9c) Hardware AES Keyslot #x2C Scrambler (#x10009000) + AES-128-ECB Encrypt & Decrypt
    (emit-lit 5 #x10009000)                 ; r5 = AES base
    (emit-lit 2 #x0000AC2C) (emit-str 2 5 #x010) ; KEYSEL=#x2C | KEYCNT=#xAC (flush|3DS|slot)
    ;; KeyX -> KEYXFIFO (#x104)
    (emit-lit 2 #x10402345) (emit-str 2 5 #x104)
    (emit-lit 2 #x6789ABCD) (emit-str 2 5 #x104)
    (emit-lit 2 #xEFFEDCBA) (emit-str 2 5 #x104)
    (emit-lit 2 #x98765432) (emit-str 2 5 #x104)
    ;; KeyY -> KEYYFIFO (#x108) -> triggers 3DS hardware scrambler into slot #x2C
    (emit-lit 2 #x10401122) (emit-str 2 5 #x108)
    (emit-lit 2 #x33445566) (emit-str 2 5 #x108)
    (emit-lit 2 #x778899AA) (emit-str 2 5 #x108)
    (emit-lit 2 #xBBCCDDEE) (emit-str 2 5 #x108)
    ;; AES-128-ECB Encrypt 1 block (XDMA-copied fcram-sys[0x00..0x0C])
    (emit-lit 2 #x00010000) (emit-str 2 5 #x004) ; BLKCNT = 1
    (emit-lit 2 #xF8C00C00) (emit-str 2 5 #x000) ; AES_CNT ECB encrypt + IRQ_EN
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 #x008))
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 11 #x2C)                    ; p9-log[0x2C]
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-chk-reg 3 #x00008000)
    ;; Pop 4 ciphertext words -> fcram-sys[0x20..0x2C] and fold into digest (r7)
    (dotimes (i 4)
      (emit-ldr 2 5 #x00C)
      (emit-str 2 6 (+ #x20 (* i 4)))
      (emit-eor 7 7 2))
    ;; AES-128-ECB Decrypt 1 block (fcram-sys[0x20..0x2C]) -> verify recovery against [0x00..0x0C]
    (emit-lit 2 #x00010000) (emit-str 2 5 #x004) ; BLKCNT = 1
    (emit-lit 2 #xF0C00C00) (emit-str 2 5 #x000) ; AES_CNT ECB decrypt + IRQ_EN
    (dotimes (i 4)
      (emit-ldr 2 6 (+ #x20 (* i 4)))
      (emit-str 2 5 #x008))
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 11 #x30)                    ; p9-log[0x30]
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-chk-reg 3 #x00008000)
    (dotimes (i 4)
      (emit-ldr 2 5 #x00C)
      (emit-str 2 6 (+ #x30 (* i 4)))
      (emit-ldr 3 6 (* i 4))
      (emit-eor 1 2 3)
      (emit-orr 8 8 1))
    ;; Verify digest on-CPU and log Process9 summary
    (emit-str 7 11 #x34)                    ; p9-log[0x34] = sys-digest (#xEECFBE37)
    (emit-chk-reg 7 sys-digest)
    (emit-str 8 11 #x38)                    ; p9-log[0x38] = Process9 on-CPU diff (0)

    ;; Send reply (result=r8, sys-digest=r7) to ARM11 over PXI9->11 + PXI_SYNC9 (SPI #x50)
    (emit-lit 4 #x10008000)
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 7 4 #x08)                     ; PXI_SEND9 word 1 = sys-digest (#xEECFBE37)
    (emit-lit 1 #xA0009600)                 ; IRQ_EN | trigger ARM11 SPI #x50 | sync #x96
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

    ;; 13) Verify ARM11 Kernel HIVECS SVC #0x32 & SVC #0x27 Telemetry
    (check-eq 9  (lle-phys-read32 0 (+ kern-log #x00)) #x00000032) ; SVC #0x32
    (check-eq 10 (lle-phys-read32 0 (+ kern-log #x04)) #x00000010) ; SPSR_svc User mode
    (check-eq 11 (lle-phys-read32 0 (+ kern-log #x08)) #x00000013) ; CPSR SVC mode
    (check-eq 12 (lle-phys-read32 0 (+ kern-log #x0C)) #x00060001) ; pxi:sys handle
    (check-eq 13 (lle-phys-read32 0 (+ kern-log #x10)) #x00000050) ; PXI_SYNC9 SPI #x50
    (check-eq 14 (lle-phys-read32 0 (+ kern-log #x14)) #x00000096) ; PXI_SYNC11 byte #x96
    (check-eq 15 (lle-phys-read32 0 (+ kern-log #x18)) #x00000000) ; Process9 result == 0
    (check-eq 16 (lle-phys-read32 0 (+ kern-log #x1C)) sys-digest) ; sys-digest
    (check-eq 17 (lle-phys-read32 0 (+ kern-log #x20)) #x00000027) ; SVC #0x27
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x24)) #x00070001) ; New3DS sys handle
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x28)) #x410000C8) ; L2C CACHE_ID
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x2C)) #x1C100100) ; L2C CACHE_TYPE
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x30)) #x00000001) ; L2C CTRL
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x34)) #x00020000) ; L2C AUX_CTRL
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x38)) #x00000000) ; L2C maint complete
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x3C)) #x00000001) ; L2C INT_MASK_STAT
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x40)) #x00000076) ; L2C GIC SPI #x76
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x44)) #x00000000) ; L2C INT_RAW cleared
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x48)) #x00000007) ; CFG11_SOCINFO
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x4C)) #x00000007) ; PDN_GPU_CNT
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x50)) #x00000059) ; PDN_LGR_SOCMODE SPI #x59
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x54)) #x00000005) ; PDN_LGR_SOCMODE == 5
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x58)) #x00000040) ; CDMA0 GIC SPI #x40
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x5C)) #x116C0001) ; CDMA0 dst[0]
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x60)) #x116C0004) ; CDMA0 dst[3]
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x64)) #x89000022) ; CAM FIFO ready
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x68)) #x0000004E) ; CAM GIC SPI #x4E
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x6C)) #xCA116001) ; CAM pixel 0
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x70)) #xCA116004) ; CAM pixel 3
    (check-eq 38 (lle-phys-read32 0 (+ kern-log #x74)) #x81000022) ; CAM post-drain
    (check-eq 39 (lle-phys-read32 0 (+ kern-log #x78)) #x80000405) ; IR_STAT
    (check-eq 40 (lle-phys-read32 0 (+ kern-log #x7C)) #x0000006D) ; IR GIC SPI #x6D
    (check-eq 41 (lle-phys-read32 0 (+ kern-log #x80)) #x5B4A1116) ; IR loopback word
    (check-eq 42 (lle-phys-read32 0 (+ kern-log #x84)) #x00000058) ; NSPI1 GIC SPI #x58
    (check-eq 43 (lle-phys-read32 0 (+ kern-log #x88)) #x00124020) ; NSPI1 JEDEC ID
    (check-eq 44 (lle-phys-read32 0 (+ kern-log #x8C)) #x000000B6) ; NSPI1 CODEC reg 5
    (check-eq 45 (lle-phys-read32 0 (+ kern-log #x90)) #x1162AA55) ; NSPI2 FIFO round-trip

    ;; 14) Verify ARM11 Userland Process Telemetry & TLS Replies
    (check-eq 46 (lle-phys-read32 0 (+ user-log #x00)) #x00000010) ; User mode before SVC
    (check-eq 47 (lle-phys-read32 0 (+ user-log #x04)) user-tls)   ; TPIDRURO TLS pointer
    (check-eq 48 (lle-phys-read32 0 (+ user-log #x08)) #x00000010) ; User mode after SVC #0x32
    (check-eq 49 (lle-phys-read32 0 (+ user-log #x0C)) #x00000000) ; pxi:sys result == 0
    (check-eq 50 (lle-phys-read32 0 (+ user-log #x10)) sys-digest) ; pxi:sys digest
    (check-eq 51 (lle-phys-read32 0 (+ user-log #x14)) #x410000C8) ; L2C CACHE_ID
    (check-eq 52 (lle-phys-read32 0 (+ user-log #x18)) #x116C0004) ; CDMA0 dst[3]
    (check-eq 53 (lle-phys-read32 0 (+ user-log #x1C)) #xCA116004) ; CAM pixel 3
    (check-eq 54 (lle-phys-read32 0 (+ user-log #x20)) #x5B4A1116) ; IR loopback word
    (check-eq 55 (lle-phys-read32 0 (+ user-log #x24)) #x00124020) ; NSPI1 JEDEC ID
    (check-eq 56 (lle-phys-read32 0 (+ user-log #x28)) #x00000000) ; Userland on-CPU diff == 0

    ;; 15) Verify ARM9 Process9 Telemetry & Hardware XDMA / OTP / AES Keyslot #x2C Outputs
    (check-eq 57 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)   ; PXI_SYNC11 IRQ9 #12
    (check-eq 58 (lle-phys-read32 1 (+ p9-log #x04)) #x000000B6)   ; PXI_SYNC9 byte #xB6
    (check-eq 59 (lle-phys-read32 1 (+ p9-log #x08)) #x00060080)   ; IPC header
    (check-eq 60 (lle-phys-read32 1 (+ p9-log #x0C)) req-token)    ; request token
    (check-eq 61 (lle-phys-read32 1 (+ p9-log #x10)) fcram-sys)    ; FCRAM output struct
    (check-eq 62 (lle-phys-read32 1 (+ p9-log #x14)) #x00038171)   ; XDMA CR0
    (check-eq 63 (lle-phys-read32 1 (+ p9-log #x18)) #x000000FF)   ; XDMA CR3
    (check-eq 64 (lle-phys-read32 1 (+ p9-log #x1C)) #x00000008)   ; XDMA INT_EVENT_RIS
    (check-eq 65 (lle-phys-read32 1 (+ p9-log #x20)) #x10000000)   ; XDMA IRQ9 #28
    (check-eq 66 (lle-phys-read32 1 (+ p9-log #x24)) otp-w0)       ; OTP[0]
    (check-eq 67 (lle-phys-read32 1 (+ p9-log #x28)) otp-w1)       ; OTP[1]
    (check-eq 68 (lle-phys-read32 1 (+ p9-log #x2C)) #x00008000)   ; AES enc IRQ9 #15
    (check-eq 69 (lle-phys-read32 1 (+ p9-log #x30)) #x00008000)   ; AES dec IRQ9 #15
    (check-eq 70 (lle-phys-read32 1 (+ p9-log #x34)) sys-digest)   ; sys-digest
    (check-eq 71 (lle-phys-read32 1 (+ p9-log #x38)) #x00000000)   ; Process9 on-CPU diff == 0
    ;; FCRAM XDMA block, OTP, AES Keyslot #x2C ciphertext & decrypted plaintext
    (check-eq 72 (lle-phys-read32 0 (+ fcram-sys #x00)) #x104E0100) ; XDMA[0]
    (check-eq 73 (lle-phys-read32 0 (+ fcram-sys #x0C)) #x104D0A01) ; XDMA[3]
    (check-eq 74 (lle-phys-read32 0 (+ fcram-sys #x10)) otp-w0)     ; OTP[0]
    (check-eq 75 (lle-phys-read32 0 (+ fcram-sys #x14)) otp-w1)     ; OTP[1]
    (check-eq 76 (lle-phys-read32 0 (+ fcram-sys #x20)) #x2463D295) ; AES CT[0]
    (check-eq 77 (lle-phys-read32 0 (+ fcram-sys #x24)) #x6F29BD31) ; AES CT[1]
    (check-eq 78 (lle-phys-read32 0 (+ fcram-sys #x28)) #xC02860C3) ; AES CT[2]
    (check-eq 79 (lle-phys-read32 0 (+ fcram-sys #x2C)) #x08DD782B) ; AES CT[3]
    (check-eq 80 (lle-phys-read32 0 (+ fcram-sys #x30)) #x104E0100) ; Decrypted PT[0]
    (check-eq 81 (lle-phys-read32 0 (+ fcram-sys #x3C)) #x104D0A01) ; Decrypted PT[3]
    ;; CDMA0 mid-buffer verification
    (check-eq 82 (lle-phys-read32 0 (+ cdma-dst #x04)) #x116C0002)
    (check-eq 83 (lle-phys-read32 0 (+ cdma-dst #x08)) #x116C0003)

    ;; 16) Verify Clean Final Hardware State
    (check-eq 84 *lle-fault* 0)
    (check-eq 85 (arm-irq-line *arm11-0*) 0)
    (check-eq 86 (arm-irq-line *arm9*)    0)
    (check-eq 87 (lle-phys-read32 1 #x10001004) 0)                 ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 88 (lle-phys-read32 0 #x17E0010C) 1023)              ; GICC_IAR == 1023
    (check-eq 89 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-n3ds-l2c-cdma-cam-ir-process9-xdma-otp-batch116)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_n3ds_l2c_cdma_cam_ir_process9_xdma_otp_batch116 failed"))
  (say 0 "ctr_lle_live_native_firm_n3ds_l2c_cdma_cam_ir_process9_xdma_otp_batch116: PASS")
  nil)

(main)
