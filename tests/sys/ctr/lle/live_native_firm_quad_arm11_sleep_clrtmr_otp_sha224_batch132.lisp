;;;; live_native_firm_quad_arm11_sleep_clrtmr_otp_sha224_batch132.lisp - 3DS (CTR) LLE Batch 132:
;;;;   Live NATIVE_FIRM Quad-ARM11 SleepThread (SVC #0x0A yield + timed per-core PTimer) +
;;;;   Full Kernel Timer Lifecycle (SVC #0x1A CreateTimer / SVC #0x1B SetTimer /
;;;;   SVC #0x1C CancelTimer / SVC #0x1D ClearTimer / SVC #0x24 WaitSynchronization1 /
;;;;   SVC #0x23 CloseHandle, backed by real ARM11 MPCore Private Timer #x17E00600 -> GIC PPI #x1D) +
;;;;   ARM9 Process9 Live Hardware OTP Read (#x10012000) + AES-128-CBC (#x10009000, mode 5,
;;;;   IRQ9 #15) + SHA-224 (#x1000A000, mode 1, OUT_BE, IRQ9 #21) over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC/PTimer #x17E AP=1 Kernel-only 1 MiB
;;;;        Sections; HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 #xFFF -> L2 #xF0 AP=1) +
;;;;        SCTLR M=1, V=1 (HIVECS) + per-core TPIDRURO TLS, then drop to User mode (#x10).
;;;;   2) Quad-ARM11 SVC #0x0A SleepThread (Yield + Timed Per-Core PTimer Wake Accounting):
;;;;      - All 4 cores execute SVC #0x0A SleepThread(0) (yield: increments yield_count -> 4,
;;;;        sets yield_mask -> #x0F, per-core yield == 1) and SVC #0x0A SleepThread(ticks_c)
;;;;        with distinct per-core PTimer loads (#x18, #x20, #x28, #x30; total #x90), blocking
;;;;        in kernel WFI until each core's own real ARM11 PTimer (#x17E00600) fires GIC PPI #x1D
;;;;        (timed_count -> 4, timed_mask -> #x0F).
;;;;      - Cores 1..3 record completion in work-st (done_mask -> #x0E, done_count -> 3) and park
;;;;        cleanly in User mode (#x10).
;;;;   3) Full Kernel Timer Lifecycle on Core 0 (Create / Set / Wait / Clear / Cancel / Close):
;;;;      - Core 0 creates a sticky Kernel Timer via SVC #0x1A CreateTimer(reset_type=1) ->
;;;;        #x00060001, arms it via SVC #0x1B SetTimer(load=#x20), waits via SVC #0x24
;;;;        WaitSynchronization1 (real PTimer GIC PPI #x1D fires, fire_count=1, signaled=1),
;;;;        confirms sticky immediate re-wait returns 0 (imm_wait_count=1), clears it via
;;;;        SVC #0x1D ClearTimer (clear_count=1, signaled=0), and confirms non-blocking SVC #0x24
;;;;        returns ERR_TIMEOUT (#x09401BFE, timeout_count=1).
;;;;      - Core 0 re-arms via SVC #0x1B SetTimer(load=#x400, arm_count=2), cancels immediately via
;;;;        SVC #0x1C CancelTimer (cancel_count=1, PTIMER_CTL=0, armed=0), confirms non-blocking
;;;;        SVC #0x24 returns ERR_TIMEOUT (timeout_count=2), and checks invalid handles on
;;;;        ClearTimer/CancelTimer return ERR_INVALID_HANDLE (#xD8E007F7).
;;;;   4) ARM9 Process9 Live Hardware OTP Read + AES-128-CBC + SHA-224 over PXI:
;;;;      - Core 0 waits for Cores 1..3 (done_mask == #x0E) and sends PXI11->9 (IRQ9 #12, sync #xD2)
;;;;        to ARM9 Process9.
;;;;      - ARM9 Process9 reads 4 live OTP hardware words from #x10012000..#x1001200C (seeded in
;;;;        +otp+ with CFG9_SYSPROT9 bit 1 clear), encrypts them with hardware AES-128-CBC
;;;;        (#x10009000, mode 5, keyslot #x11, IRQ9 #15), hashes the 16-byte ciphertext with
;;;;        hardware SHA-224 (#x1000A000, mode 1, OUT_BE, IRQ9 #21, SHA_BLKCNT=1), stores OTP[0..3],
;;;;        CT[0..3], and SHA-224 H0..H6 to FCRAM, and replies (0, ct0, H0) over PXI9->11
;;;;        (GIC SPI #x50, sync #x9C).
;;;;      - Core 0 verifies exact OTP[0..3], Python-verified AES-128-CBC CT[0..3], and SHA-224
;;;;        H0..H6 in User mode (#x10), closes Timer #x00060001 via SVC #0x23 CloseHandle (and
;;;;        confirms double-close returns ERR_INVALID_HANDLE), and parks cleanly in User #x10.
;;;;   5) Clean Final Hardware State:
;;;;      - All 4 ARM11 cores in User mode #x10, ARM9 in SVC mode #x13, *lle-fault* == 0,
;;;;        arm-irq-line == 0 on all 5 CPUs, IRQ9_IF == 0, GICC_IAR == 1023 on all 4 ARM11 cores,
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
    (format t "FAIL #~D: got=#x~8,'0X exp=#x~8,'0X~%" id got exp)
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

(defun emit-lsl-reg (rd rm rs)
  (declare (type u32 rd rm rs))
  (emit-w (logior #xE1A00010
                  (ash (logand rd #xF) 12)
                  (ash (logand rs #xF) 8)
                  (logand rm #xF)))
  nil)

(defun emit-lsr-imm (rd rm sh)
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

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-add-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE0800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (emit-w (logior #xE1500000 (ash (logand rn #xF) 16) (logand rm #xF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7900100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7800100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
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

(defun emit-dmb-reg (tmp)
  (declare (type u32 tmp))
  (emit-mov tmp 0)
  (emit-mcr-p15 tmp 7 10 5)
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

;;; ---- Main Batch 132 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-sleep-clrtmr-otp-sha224-batch132 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)
         ;; Process9 FCRAM buffers
         (fcram-otp       #x20016000)       ; 4 OTP words read from #x10012000..#x1001200C
         (fcram-ct        #x20017000)       ; 4 AES-128-CBC ciphertext words
         (sha-out         #x20017400)       ; 7 SHA-224 digest words H0..H6 (+0x00..+0x18)
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Per-core SP_usr = user-sp0 + (core+1)*#x100
         (a11-user        #x1FF82000)       ; Core 0 main (#x1FF82000) + Cores 1..3 worker (#x1FF82700)
         (a11-worker      (+ a11-user #x700))
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log
         (sleep-obj       #x1FF83200)       ; SleepThread yield/timed/wake accounting + spinlock (+0x00)
         (tmr-obj         #x1FF83300)       ; Kernel Timer object (#x00060001)
         (work-st         #x1FF83400)       ; Shared worker completion mask/count + spinlock (+0x00)
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000 (AP=1)
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 OTP + AES-128-CBC + SHA-224 PXI service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Kernel / Handle / Error constants
         (tmr-hdl         #x00060001)       ; Timer handle (SVC #0x1A CreateTimer)
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (err-timeout     #x09401BFE)       ; ERR_TIMEOUT
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         ;; Seeded OTP hardware words (#x10012000..#x1001200C via +otp+):
         ;;   OTP[0..3] = #x4F545032 #x1320CAFE #xBEEF2240 #x00C7132A
         ;; AES-128-CBC (mode 5, keyslot #x11, IN_BE | OUT_BE):
         ;;   Key = #x2B7E1516 #x28AED2A6 #xABF71588 #x09CF4F3C
         ;;   IV  = #x13200102 #x03040506 #x0708090A #x0B0C0D0E
         ;; Python-verified AES-128-CBC ciphertext CT[0..3]:
         ;;   CT[0..3]  = #x8F62E4F7 #xC4E533E6 #x4C97DF6F #xE87AFF9A
         ;; Python-verified SHA-224 over 16-byte BE CT[0..3] (mode 1, OUT_BE):
         ;;   H0..H6    = #x388C1929 #xBFDBF674 #xF1690493 #x53D14491
         ;;               #x6D1D96C3 #x153D86CF #x4077E53A
         (otp0            #x4F545032)
         (otp1            #x1320CAFE)
         (otp2            #xBEEF2240)
         (otp3            #x00C7132A)
         (aes-k0          #x2B7E1516)
         (aes-k1          #x28AED2A6)
         (aes-k2          #xABF71588)
         (aes-k3          #x09CF4F3C)
         (aes-iv0         #x13200102)
         (aes-iv1         #x03040506)
         (aes-iv2         #x0708090A)
         (aes-iv3         #x0B0C0D0E)
         (exp-ct0         #x8F62E4F7)
         (exp-ct1         #xC4E533E6)
         (exp-ct2         #x4C97DF6F)
         (exp-ct3         #xE87AFF9A)
         (exp-h0          #x388C1929)
         (exp-h1          #xBFDBF674)
         (exp-h2          #xF1690493)
         (exp-h3          #x53D14491)
         (exp-h4          #x6D1D96C3)
         (exp-h5          #x153D86CF)
         (exp-h6          #x4077E53A)
         (c0-park         0)
         (wk-park         0)
         (a9-park         0))
    (declare (type u32 u0 insns11-0 insns9-0 ttbr0 l2-vec
                   fcram-otp fcram-ct sha-out a11-kern tls-base user-sp0
                   a11-user a11-worker kern-log sleep-obj tmr-obj work-st user-log
                   svc-sp0 hivecs-pa p9-entry p9-log tmr-hdl pxi-handle
                   err-timeout err-inv-handle
                   otp0 otp1 otp2 otp3
                   aes-k0 aes-k1 aes-k2 aes-k3 aes-iv0 aes-iv1 aes-iv2 aes-iv3
                   exp-ct0 exp-ct1 exp-ct2 exp-ct3
                   exp-h0 exp-h1 exp-h2 exp-h3 exp-h4 exp-h5 exp-h6
                   c0-park wk-park a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9) + GIC PPI #x1D (Private Timer)
    ;;    - Cores 1..3: GIC PPI #x1D (per-core Private Timer for SVC #0x0A SleepThread)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x1D 0)
    (gic-enable-core-id #x1D 1)
    (gic-enable-core-id #x1D 2)
    (gic-enable-core-id #x1D 3)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11, #15 = AES, #21 = SHA) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 2b) Seed real OTP hardware region (+otp+ -> ARM9 #x10012000..#x1001200C)
    (mem-write 32 (+ +otp+ #x00) otp0 :le)
    (mem-write 32 (+ +otp+ #x04) otp1 :le)
    (mem-write 32 (+ +otp+ #x08) otp2 :le)
    (mem-write 32 (+ +otp+ #x0C) otp3 :le)

    ;; 3) Zero page tables, FCRAM buffers, TLS, kernel objects, and logs
    (lle-zero-range ttbr0 #x5000)
    (lle-zero-range fcram-otp #x2000)
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 32)
      (lle-phys-write32 0 (+ sleep-obj (* i 4)) 0)
      (lle-phys-write32 0 (+ tmr-obj   (* i 4)) 0)
      (lle-phys-write32 0 (+ work-st   (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))

    ;; 4) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM): AP=1 Kernel-only 1 MiB Section (#x20000402)
    ;;    - #x101 (PXI11): AP=1 Kernel-only 1 MiB Section (#x10100402)
    ;;    - #x17E (GIC/PTimer): AP=1 Kernel-only 1 MiB Section (#x17E00402)
    ;;    - #xFFF -> l2-vec -> #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))

    ;; 5) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handlers at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xB00))
    (setq *emit-pc* (+ hivecs-pa #x08))
    (emit-b (+ hivecs-pa #x040))            ; HIVECS SVC vector (+0x08) -> #xFFFF0040

    ;; 5a) SVC Dispatcher at +0x040:
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x0A)
    (emit-beq (+ hivecs-pa #x100))          ; SVC #0x0A -> SleepThread
    (emit-cmp-imm 4 #x1A)
    (emit-beq (+ hivecs-pa #x280))          ; SVC #0x1A -> CreateTimer
    (emit-cmp-imm 4 #x1B)
    (emit-beq (+ hivecs-pa #x300))          ; SVC #0x1B -> SetTimer
    (emit-cmp-imm 4 #x1C)
    (emit-beq (+ hivecs-pa #x3E0))          ; SVC #0x1C -> CancelTimer
    (emit-cmp-imm 4 #x1D)
    (emit-beq (+ hivecs-pa #x4A0))          ; SVC #0x1D -> ClearTimer
    (emit-cmp-imm 4 #x24)
    (emit-beq (+ hivecs-pa #x540))          ; SVC #0x24 -> WaitSynchronization1
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x6C0))          ; SVC #0x23 -> CloseHandle
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x780))          ; SVC #0x32 -> SendSyncRequest (PXI)
    (emit-b (+ hivecs-pa #xA80))
    (when (> *emit-pc* (+ hivecs-pa #x100))
      (error "SVC dispatcher overflow"))

    ;; 5b) SVC #0x0A (SleepThread) at +0x100:
    ;;     r0 = ns_lo (0 = yield, >0 = timed PTimer ticks on calling core), r1 = ns_hi
    (setq *emit-pc* (+ hivecs-pa #x100))
    (emit-lit 8 sleep-obj)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x0A
    (emit-cmp-imm 0 0)
    (emit-bne (+ hivecs-pa #x1A0))          ; ns_lo > 0 -> timed sleep path
    ;; Yield path (ns_lo == 0): spinlock-protected yield accounting
    (let ((yl-acq *emit-pc*))
      (declare (type u32 yl-acq))
      (emit-ldrex 2 8)
      (emit-cmp-imm 2 0)
      (emit-bne yl-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 8)
      (emit-cmp-imm 6 0)
      (emit-bne yl-acq))
    (emit-dmb-reg 2)
    (emit-ldr 2 8 #x04) (emit-add-imm 2 2 1) (emit-str 2 8 #x04) ; yield_count++
    (emit-mov 2 1) (emit-lsl-reg 2 2 9)
    (emit-ldr 3 8 #x08) (emit-orr 3 3 2) (emit-str 3 8 #x08)     ; yield_mask |= (1<<core)
    (emit-add-imm 6 8 #x20)
    (emit-ldr-idx4 2 6 9) (emit-add-imm 2 2 1) (emit-str-idx4 2 6 9) ; per_core_yield[core]++
    (emit-dmb-reg 2)
    (emit-mov 2 0) (emit-str 2 8 #x00)      ; release spinlock
    (emit-dmb-reg 2)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1A0))
      (error "SVC #0x0A yield path overflow"))
    ;; Timed sleep path at +0x1A0: program calling core's real ARM11 PTimer (#x17E00600 -> PPI #x1D)
    (setq *emit-pc* (+ hivecs-pa #x1A0))
    (emit-mov-reg 7 0)                      ; r7 = requested ticks
    (emit-lit 6 #x17E00600)                 ; r6 = per-core PTimer base
    (emit-mov 2 0) (emit-str 2 6 #x08)      ; PTIMER_CTL = 0 (stop)
    (emit-mov 2 1) (emit-str 2 6 #x0C)      ; PTIMER_ISR = 1 (W1C clear)
    (emit-str 7 6 #x00)                     ; PTIMER_LOAD = ticks
    (emit-mov 2 5) (emit-str 2 6 #x08)      ; PTIMER_CTL = 5 (enable | IRQ -> GIC PPI #x1D)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR (#x1D)
    (emit-mov 2 1) (emit-str 2 6 #x0C)      ; PTIMER_ISR = 1 (W1C clear)
    (emit-mov 2 0) (emit-str 2 6 #x08)      ; PTIMER_CTL = 0 (stop)
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x1D
    (emit-lit 6 #x000003FF)
    (emit-and-reg 3 3 6)                    ; r3 = #x1D
    (emit-add-imm 6 11 #x30)
    (emit-str-idx4 3 6 9)                   ; kern-log[0x30 + core*4] = #x1D
    ;; Spinlock-protected timed-sleep wake accounting
    (let ((tm-acq *emit-pc*))
      (declare (type u32 tm-acq))
      (emit-ldrex 2 8)
      (emit-cmp-imm 2 0)
      (emit-bne tm-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 8)
      (emit-cmp-imm 6 0)
      (emit-bne tm-acq))
    (emit-dmb-reg 2)
    (emit-ldr 2 8 #x0C) (emit-add-imm 2 2 1) (emit-str 2 8 #x0C) ; timed_count++
    (emit-mov 2 1) (emit-lsl-reg 2 2 9)
    (emit-ldr 3 8 #x10) (emit-orr 3 3 2) (emit-str 3 8 #x10)     ; timed_mask |= (1<<core)
    (emit-ldr 2 8 #x14) (emit-add-reg 2 2 7) (emit-str 2 8 #x14) ; total_ticks += ticks
    (emit-add-imm 6 8 #x30)
    (emit-str-idx4 7 6 9)                   ; per_core_ticks[core] = ticks
    (emit-dmb-reg 2)
    (emit-mov 2 0) (emit-str 2 8 #x00)      ; release spinlock
    (emit-dmb-reg 2)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x280))
      (error "SVC #0x0A timed path overflow"))

    ;; 5c) SVC #0x1A (CreateTimer) at +0x280:
    ;;     r1 = reset_type (1 = sticky/manual-reset) -> returns r0=0, r1=#x00060001
    (setq *emit-pc* (+ hivecs-pa #x280))
    (emit-lit 8 tmr-obj)
    (emit-lit 6 tmr-hdl)
    (emit-str 6 8 #x00)                     ; tmr.handle     = #x00060001
    (emit-mov 2 1)
    (emit-str 2 8 #x04)                     ; tmr.valid      = 1
    (emit-str 1 8 #x08)                     ; tmr.reset_type = r1 (1 = sticky)
    (emit-mov 2 0)
    (emit-str 2 8 #x0C)                     ; tmr.armed      = 0
    (emit-str 2 8 #x10)                     ; tmr.signaled   = 0
    (emit-str 4 11 #x04)                    ; kern-log[0x04] = #x1A
    (emit-str 6 11 #x08)                    ; kern-log[0x08] = #x00060001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x300))
      (error "SVC #0x1A handler overflow"))

    ;; 5d) SVC #0x1B (SetTimer) at +0x300:
    ;;     r0 = tmr-hdl, r1 = initial_ticks, r2 = interval
    (setq *emit-pc* (+ hivecs-pa #x300))
    (emit-lit 8 tmr-obj)
    (emit-ldr 3 8 #x04)
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-ldr 3 8 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-mov 3 1)
    (emit-str 3 8 #x0C)                     ; tmr.armed    = 1
    (emit-mov 3 0)
    (emit-str 3 8 #x10)                     ; tmr.signaled = 0
    (emit-str 1 8 #x14)                     ; tmr.load     = initial_ticks
    (emit-ldr 3 8 #x18) (emit-add-imm 3 3 1) (emit-str 3 8 #x18) ; tmr.arm_count++
    (emit-str 4 11 #x0C)                    ; kern-log[0x0C] = #x1B
    (emit-lit 6 #x17E00600)
    (emit-mov 3 0) (emit-str 3 6 #x08)      ; PTIMER_CTL = 0
    (emit-mov 3 1) (emit-str 3 6 #x0C)      ; PTIMER_ISR = 1
    (emit-str 1 6 #x00)                     ; PTIMER_LOAD = initial_ticks
    (emit-mov 3 5) (emit-str 3 6 #x08)      ; PTIMER_CTL = 5 (enable | IRQ -> PPI #x1D)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x3E0))
      (error "SVC #0x1B handler overflow"))

    ;; 5e) SVC #0x1C (CancelTimer) at +0x3E0:
    ;;     r0 = tmr-hdl -> stops PTimer (#x17E00600), clears armed & signaled flags.
    (setq *emit-pc* (+ hivecs-pa #x3E0))
    (emit-lit 8 tmr-obj)
    (emit-ldr 3 8 #x04)
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-ldr 3 8 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-lit 6 #x17E00600)
    (emit-mov 3 0) (emit-str 3 6 #x08)      ; PTIMER_CTL = 0
    (emit-mov 2 1) (emit-str 2 6 #x0C)      ; PTIMER_ISR = 1
    (emit-str 3 8 #x0C)                     ; tmr.armed    = 0
    (emit-str 3 8 #x10)                     ; tmr.signaled = 0
    (emit-ldr 3 8 #x20) (emit-add-imm 3 3 1) (emit-str 3 8 #x20) ; tmr.cancel_count++
    (emit-str 4 11 #x10)                    ; kern-log[0x10] = #x1C
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x4A0))
      (error "SVC #0x1C handler overflow"))

    ;; 5f) SVC #0x1D (ClearTimer) at +0x4A0:
    ;;     r0 = tmr-hdl -> clears tmr.signaled = 0, increments tmr.clear_count.
    (setq *emit-pc* (+ hivecs-pa #x4A0))
    (emit-lit 8 tmr-obj)
    (emit-ldr 3 8 #x04)
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-ldr 3 8 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-mov 3 0)
    (emit-str 3 8 #x10)                     ; tmr.signaled = 0
    (emit-ldr 3 8 #x24) (emit-add-imm 3 3 1) (emit-str 3 8 #x24) ; tmr.clear_count++
    (emit-str 4 11 #x14)                    ; kern-log[0x14] = #x1D
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x540))
      (error "SVC #0x1D handler overflow"))

    ;; 5g) SVC #0x24 (WaitSynchronization1 — Timer) at +0x540:
    ;;     r0 = tmr-hdl, r1 = timeout_lo
    (setq *emit-pc* (+ hivecs-pa #x540))
    (emit-lit 8 tmr-obj)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-ldr 2 8 #x00)
    (emit-cmp-reg 2 0)
    (emit-bne (+ hivecs-pa #xA80))
    ;; Already signaled (sticky)?
    (emit-ldr 2 8 #x10)
    (emit-cmp-imm 2 1)
    (emit-beq (+ hivecs-pa #x640))          ; immediate signaled return
    ;; Not signaled — check if armed
    (emit-ldr 2 8 #x0C)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x670))          ; unarmed/cleared/cancelled -> ERR_TIMEOUT
    ;; Armed! Wait in WFI for real ARM11 PTimer GIC PPI #x1D
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR (#x1D)
    (emit-lit 6 #x17E00600)
    (emit-mov 2 1) (emit-str 2 6 #x0C)      ; PTIMER_ISR = 1
    (emit-mov 2 0) (emit-str 2 6 #x08)      ; PTIMER_CTL = 0
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x1D
    (emit-lit 6 #x000003FF)
    (emit-and-reg 3 3 6)                    ; r3 = #x1D
    (emit-str 3 8 #x30)                     ; tmr.ptimer_iar = #x1D
    (emit-str 3 11 #x18)                    ; kern-log[0x18] = #x1D
    (emit-mov 2 0) (emit-str 2 8 #x0C)      ; tmr.armed    = 0
    (emit-mov 2 1) (emit-str 2 8 #x10)      ; tmr.signaled = 1 (sticky until ClearTimer)
    (emit-ldr 2 8 #x1C) (emit-add-imm 2 2 1) (emit-str 2 8 #x1C) ; tmr.fire_count++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x640))
      (error "SVC #0x24 timer wait path overflow"))
    ;; Sticky already-signaled path at +0x640
    (setq *emit-pc* (+ hivecs-pa #x640))
    (emit-ldr 2 8 #x28) (emit-add-imm 2 2 1) (emit-str 2 8 #x28) ; tmr.imm_wait_count++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x670))
      (error "SVC #0x24 sticky path overflow"))
    ;; Unarmed / cleared / cancelled timeout path at +0x670
    (setq *emit-pc* (+ hivecs-pa #x670))
    (emit-ldr 2 8 #x2C) (emit-add-imm 2 2 1) (emit-str 2 8 #x2C) ; tmr.timeout_count++
    (emit-lit 0 err-timeout)
    (emit-str 0 11 #x1C)                    ; kern-log[0x1C] = #x09401BFE
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x6C0))
      (error "SVC #0x24 handler overflow"))

    ;; 5h) SVC #0x23 (CloseHandle) at +0x6C0:
    (setq *emit-pc* (+ hivecs-pa #x6C0))
    (emit-lit 8 tmr-obj)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x740))          ; already closed -> inv_close_count++ + ERR_INVALID_HANDLE
    (emit-ldr 2 8 #x00)
    (emit-cmp-reg 2 0)
    (emit-bne (+ hivecs-pa #x740))
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; tmr.handle = 0
    (emit-str 2 8 #x04)                     ; tmr.valid  = 0
    (emit-ldr 2 8 #x34) (emit-add-imm 2 2 1) (emit-str 2 8 #x34) ; tmr.close_count++
    (emit-str 4 11 #x20)                    ; kern-log[0x20] = #x23
    (emit-str 0 11 #x24)                    ; kern-log[0x24] = #x00060001
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x740))
      (error "SVC #0x23 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x740))
    (emit-ldr 2 8 #x38) (emit-add-imm 2 2 1) (emit-str 2 8 #x38) ; tmr.inv_close_count++
    (emit-b (+ hivecs-pa #xA80))
    (when (> *emit-pc* (+ hivecs-pa #x780))
      (error "SVC #0x23 handler overflow"))

    ;; 5i) SVC #0x32 (SendSyncRequest — Core 0 -> ARM9 Process9 PXI) at +0x780:
    ;;     Sends (cmd=#x00030132, fcram-otp, fcram-ct, sha-out) over PXI11->9 (IRQ9 #12, #xD2),
    ;;     waits in WFI for ARM9 reply (GIC SPI #x50, #x9C), pops (result, ct0, sha224_h0), and
    ;;     copies OTP[0..3], CT[0..3], and SHA-224 H0..H6 into Core 0 TLS [0x90..0xC8].
    (setq *emit-pc* (+ hivecs-pa #x780))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-lit 2 #x00030132) (emit-str 2 4 #x08) ; PXI_SEND11[0] = cmd
    (emit-lit 2 fcram-otp)  (emit-str 2 4 #x08) ; PXI_SEND11[1] = fcram-otp
    (emit-lit 2 fcram-ct)   (emit-str 2 4 #x08) ; PXI_SEND11[2] = fcram-ct
    (emit-lit 2 sha-out)    (emit-str 2 4 #x08) ; PXI_SEND11[3] = sha-out
    (emit-lit 1 #xA000D200)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xD2
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x9C
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x9C
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = ct0
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11[2] = sha224_h0
    (emit-str 6 5 #x80)                     ; TLS[0x80] = result (0)
    (emit-str 7 5 #x84)                     ; TLS[0x84] = ct0
    (emit-str 8 5 #x88)                     ; TLS[0x88] = sha224_h0
    ;; Copy OTP[0..3] -> TLS [0x90..0x9C]
    (emit-lit 6 fcram-otp)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #x90 (* i 4))))
    ;; Copy CT[0..3] -> TLS [0xA0..0xAC]
    (emit-lit 6 fcram-ct)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xA0 (* i 4))))
    ;; Copy SHA-224 H0..H6 -> TLS [0xB0..0xC8]
    (emit-lit 6 sha-out)
    (dotimes (i 7)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xB0 (* i 4))))
    (emit-ldr 2 11 #x68) (emit-add-imm 2 2 1) (emit-str 2 11 #x68) ; kern-log[0x68] = pxi_count (1)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xA80))
      (error "SVC #0x32 handler overflow"))

    ;; 5j) Shared ERR_INVALID_HANDLE return at +0xA80:
    (setq *emit-pc* (+ hivecs-pa #xA80))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xB00))
      (error "Shared ERR_INVALID_HANDLE overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS literal pool overflow"))

    ;; 6) Assemble Shared Quad-ARM11 NATIVE_FIRM Kernel Init at #x1FF80000 (lit #x1FF80300)
    (setq *emit-arm9* 0 *emit-pc* a11-kern *emit-lit* (+ a11-kern #x300))
    (emit-mrc-p15 5 0 0 5)                  ; r5 = MPIDR core_id (0..3)
    (emit-add-imm 6 5 1)
    (emit-lit 13 svc-sp0)
    (emit-add-lsl 13 13 6 9)                ; SP_svc = svc-sp0 + (core+1)*#x200
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)                  ; TTBCR = 0
    (emit-lit 0 ttbr0)
    (emit-mcr-p15 0 2 0 0)                  ; TTBR0 = #x20000000
    (emit-mov 0 1)
    (emit-mcr-p15 0 3 0 0)                  ; DACR = 1 (Dom0=Client)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)                  ; TLBIALL
    (emit-lit 0 #x00052079)                 ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)
    ;; Set per-core TPIDRURO = tls-base (#x1FF81000) + core_id * #x100
    (emit-lit 2 tls-base)
    (emit-add-lsl 2 2 5 8)
    (emit-mcr-p15 2 13 0 3)
    (emit-str 5 2 #x00)                     ; [TLS + #x00] = core_id
    ;; Compute per-core SP_usr = user-sp0 + (core+1)*#x100
    (emit-lit 3 user-sp0)
    (emit-add-lsl 3 3 6 8)
    ;; Branch: Cores 1..3 -> drop directly to User mode #x10 at a11-worker
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-kern #x100))
    ;; Core 0: initialize PXI11 FIFO + PXI_SYNC11 IRQ_EN, drop to User mode #x10 -> a11-user
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)
    (emit-lit 1 a11-user)
    (emit-msr-cpsr-c #xD0)                  ; User mode (#x10)
    (emit-mov-reg 13 3)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x100))
      (error "ARM11 Core 0 kernel init overflow"))
    ;; Secondary cores (1..3): drop to User mode #x10 -> a11-worker
    (setq *emit-pc* (+ a11-kern #x100))
    (emit-lit 1 a11-worker)
    (emit-msr-cpsr-c #xD0)                  ; User mode (#x10)
    (emit-mov-reg 13 3)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x300))
      (error "ARM11 secondary kernel init overflow"))

    ;; 7) Assemble Quad-ARM11 Userland (Core 0 Main + Cores 1..3 Workers) at #x1FF82000 (lit #x1FF82B00)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #xB00))

    ;; 7a) Core 0 Userland Main (Mode #x10):
    (emit-mov 8 0)                          ; r8 = Core 0 on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO (#x1FF81000)
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (0)
    (emit-lit 11 user-log)                  ; r11 = user-log[0]
    (emit-str 5 11 #x00)                    ; user-log[0][0x00] = 0
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[0][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[0][0x08] = tls-base
    (emit-chk-reg 4 tls-base)

    ;; Step 1: Core 0 SVC #0x0A SleepThread(0) (yield) + SleepThread(#x18) (timed PTimer)
    (emit-mov 0 0) (emit-mov 1 0)
    (emit-swi #x0A)
    (emit-str 0 11 #x0C)                    ; user-log[0][0x0C] = 0 (yield rc)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov 0 #x18) (emit-mov 1 0)
    (emit-swi #x0A)
    (emit-str 0 11 #x10)                    ; user-log[0][0x10] = 0 (timed rc)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; Step 2: Full Kernel Timer Lifecycle (Create / Set / Wait / Sticky Wait / Clear / Timeout / Set / Cancel / Timeout)
    (emit-mov 1 1)                          ; reset_type = 1 (sticky)
    (emit-swi #x1A)                         ; CreateTimer -> r0=0, r1=#x00060001
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)   ; r6 = tmr-hdl
    (emit-str 6 11 #x14)                    ; user-log[0][0x14] = tmr-hdl
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 tmr-hdl)

    ;; SetTimer(#x00060001, load=#x20, interval=0)
    (emit-mov-reg 0 6) (emit-mov 1 #x20) (emit-mov 2 0)
    (emit-swi #x1B)
    (emit-str 0 11 #x18)                    ; user-log[0][0x18] = 0
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; WaitSynchronization1(#x00060001, -1) -> real PTimer PPI #x1D fires!
    (emit-mov-reg 0 6) (emit-lit 1 #xFFFFFFFF)
    (emit-swi #x24)
    (emit-str 0 11 #x1C)                    ; user-log[0][0x1C] = 0
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; Immediate re-wait on sticky timer -> returns 0 without blocking!
    (emit-mov-reg 0 6) (emit-mov 1 0)
    (emit-swi #x24)
    (emit-str 0 11 #x20)                    ; user-log[0][0x20] = 0 (sticky immediate)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; ClearTimer(#x00060001) -> clears signaled bit
    (emit-mov-reg 0 6)
    (emit-swi #x1D)
    (emit-str 0 11 #x24)                    ; user-log[0][0x24] = 0
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; Non-blocking wait after ClearTimer -> ERR_TIMEOUT (#x09401BFE)
    (emit-mov-reg 0 6) (emit-mov 1 0)
    (emit-swi #x24)
    (emit-str 0 11 #x28)                    ; user-log[0][0x28] = ERR_TIMEOUT
    (emit-mov-reg 2 0) (emit-chk-reg 2 err-timeout)

    ;; Re-arm with SetTimer(#x00060001, load=#x400), then immediately CancelTimer
    (emit-mov-reg 0 6) (emit-lit 1 #x400) (emit-mov 2 0)
    (emit-swi #x1B)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 6)
    (emit-swi #x1C)
    (emit-str 0 11 #x2C)                    ; user-log[0][0x2C] = 0
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; Non-blocking wait after CancelTimer -> ERR_TIMEOUT (#x09401BFE)
    (emit-mov-reg 0 6) (emit-mov 1 0)
    (emit-swi #x24)
    (emit-str 0 11 #x30)                    ; user-log[0][0x30] = ERR_TIMEOUT
    (emit-mov-reg 2 0) (emit-chk-reg 2 err-timeout)

    ;; Negative checks: ClearTimer / CancelTimer on invalid handle -> ERR_INVALID_HANDLE
    (emit-lit 0 #xDEADBEEF)
    (emit-swi #x1D)
    (emit-str 0 11 #x34)                    ; user-log[0][0x34] = ERR_INVALID_HANDLE
    (emit-mov-reg 2 0) (emit-chk-reg 2 err-inv-handle)
    (emit-lit 0 #xDEADBEEF)
    (emit-swi #x1C)
    (emit-str 0 11 #x38)                    ; user-log[0][0x38] = ERR_INVALID_HANDLE
    (emit-mov-reg 2 0) (emit-chk-reg 2 err-inv-handle)

    ;; Step 3: Wait for Cores 1..3 workers to finish their SleepThread (done_mask == #x0E)
    (emit-lit 7 work-st)
    (let ((w-done *emit-pc*))
      (declare (type u32 w-done))
      (emit-ldr 2 7 #x04)
      (emit-cmp-imm 2 #x0E)
      (emit-bne w-done))

    ;; Step 4: PXI SendSyncRequest to ARM9 Process9 (OTP + AES-128-CBC + SHA-224)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)       ; PXI reply result == 0
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x3C) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x88) (emit-str 2 11 #x40) (emit-chk-reg 2 exp-h0)
    ;; Verify OTP[0..3], CT[0..3], and SHA-224 H0..H6 copied into Core 0 TLS
    (emit-ldr 2 4 #x90) (emit-chk-reg 2 otp0)
    (emit-ldr 2 4 #x94) (emit-chk-reg 2 otp1)
    (emit-ldr 2 4 #x98) (emit-chk-reg 2 otp2)
    (emit-ldr 2 4 #x9C) (emit-chk-reg 2 otp3)
    (emit-ldr 2 4 #xA0) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #xA4) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 4 #xA8) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 4 #xAC) (emit-chk-reg 2 exp-ct3)
    (emit-ldr 2 4 #xB0) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #xB4) (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 4 #xB8) (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 4 #xBC) (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 4 #xC0) (emit-chk-reg 2 exp-h4)
    (emit-ldr 2 4 #xC4) (emit-chk-reg 2 exp-h5)
    (emit-ldr 2 4 #xC8) (emit-chk-reg 2 exp-h6)

    ;; Step 5: Close Timer handle (#x00060001) + verify double-close -> ERR_INVALID_HANDLE
    (emit-mov-reg 0 6)
    (emit-swi #x23)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 6)
    (emit-swi #x23)
    (emit-str 0 11 #x44)                    ; user-log[0][0x44] = ERR_INVALID_HANDLE
    (emit-mov-reg 2 0) (emit-chk-reg 2 err-inv-handle)

    ;; Final User mode check + park
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x48)                    ; user-log[0][0x48] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x4C)                    ; user-log[0][0x4C] = Core 0 on-CPU diff (0)
    (setq c0-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* a11-worker)
      (error "ARM11 Core 0 userland overflow"))

    ;; 7b) Cores 1..3 Worker Userland (Mode #x10) at a11-worker (#x1FF82700):
    (setq *emit-pc* a11-worker)
    (emit-mov 8 0)                          ; r8 = worker on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = per-core TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (1..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core_id * #x80
    (emit-str 5 11 #x00)                    ; user-log[c][0x00] = c
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[c][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[c][0x08] = per-core TPIDRURO

    ;; Yield SleepThread(0)
    (emit-mov 0 0) (emit-mov 1 0)
    (emit-swi #x0A)
    (emit-str 0 11 #x0C)                    ; user-log[c][0x0C] = 0
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; Timed SleepThread(#x18 + core_id * 8) -> Core 1=#x20, Core 2=#x28, Core 3=#x30
    (emit-mov 6 #x18)
    (emit-add-lsl 6 6 5 3)                  ; r6 = #x18 + (core_id << 3)
    (emit-mov-reg 0 6) (emit-mov 1 0)
    (emit-swi #x0A)
    (emit-str 0 11 #x10)                    ; user-log[c][0x10] = 0
    (emit-str 6 11 #x14)                    ; user-log[c][0x14] = ticks_c
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;; Atomically mark completion in work-st under LDREX/STREX spinlock
    (emit-lit 7 work-st)
    (let ((wk-acq *emit-pc*))
      (declare (type u32 wk-acq))
      (emit-ldrex 2 7)
      (emit-cmp-imm 2 0)
      (emit-bne wk-acq)
      (emit-mov 3 1)
      (emit-strex 9 3 7)
      (emit-cmp-imm 9 0)
      (emit-bne wk-acq))
    (emit-dmb-reg 2)
    (emit-mov 2 1) (emit-lsl-reg 2 2 5)
    (emit-ldr 3 7 #x04) (emit-orr 3 3 2) (emit-str 3 7 #x04) ; done_mask |= (1 << core)
    (emit-ldr 2 7 #x08) (emit-add-imm 2 2 1) (emit-str 2 7 #x08) ; done_count++
    (emit-dmb-reg 2)
    (emit-mov 2 0) (emit-str 2 7 #x00)      ; release spinlock
    (emit-dmb-reg 2)

    ;; Final User mode check + park
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x18)                    ; user-log[c][0x18] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x1C)                    ; user-log[c][0x1C] = worker on-CPU diff (0)
    (setq wk-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #xB00))
      (error "ARM11 worker userland overflow"))
    (when (> *emit-lit* (+ a11-user #xF80))
      (error "ARM11 userland literal pool overflow"))

    ;; 8) Assemble ARM946E-S Process9 Live Hardware OTP + AES-128-CBC + SHA-224 at #x08000000
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x600))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 controller
    (emit-lit 11 p9-log)                    ; r11 = p9-log
    ;; Woken from initial WFI on IRQ9 #12 (PXI_SYNC11)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xD2
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xD2
    (emit-chk-reg 2 #xD2)
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x08)  (emit-chk-reg 2 #x00030132)
    (emit-ldr 6 4 #x0C)  (emit-str 6 11 #x0C)  (emit-chk-reg 6 fcram-otp) ; r6  = fcram-otp
    (emit-ldr 9 4 #x0C)  (emit-str 9 11 #x10)  (emit-chk-reg 9 fcram-ct)  ; r9  = fcram-ct
    (emit-ldr 12 4 #x0C) (emit-str 12 11 #x14) (emit-chk-reg 12 sha-out)  ; r12 = sha-out

    ;; 8a) Live Hardware OTP Read (#x10012000..#x1001200C) -> fcram-otp
    (emit-lit 5 #x10012000)                 ; r5 = OTP hardware base
    (emit-ldr 2 5 #x00) (emit-str 2 6 #x00) (emit-chk-reg 2 otp0)
    (emit-ldr 2 5 #x04) (emit-str 2 6 #x04) (emit-chk-reg 2 otp1)
    (emit-ldr 2 5 #x08) (emit-str 2 6 #x08) (emit-chk-reg 2 otp2)
    (emit-ldr 2 5 #x0C) (emit-str 2 6 #x0C) (emit-chk-reg 2 otp3)

    ;; 8b) Hardware AES-128-CBC ENCRYPT (#x10009000, mode 5, IRQ9 #15): fcram-otp -> fcram-ct
    (emit-lit 5 #x10009000)                 ; r5 = AES engine base
    (emit-lit 0 #x00009111)                 ; KEYSEL=#x11 | KEYCNT=(#x80 | #x11)
    (emit-str 0 5 #x10)
    (emit-lit 0 aes-k0)  (emit-str 0 5 #x100)
    (emit-lit 0 aes-k1)  (emit-str 0 5 #x100)
    (emit-lit 0 aes-k2)  (emit-str 0 5 #x100)
    (emit-lit 0 aes-k3)  (emit-str 0 5 #x100)
    (emit-lit 0 aes-iv0) (emit-str 0 5 #x20)
    (emit-lit 0 aes-iv1) (emit-str 0 5 #x24)
    (emit-lit 0 aes-iv2) (emit-str 0 5 #x28)
    (emit-lit 0 aes-iv3) (emit-str 0 5 #x2C)
    (emit-lit 0 #x00010000)                 ; AES_BLKCNT = 1 block
    (emit-str 0 5 #x04)
    (emit-lit 0 #xE8C00C00)                 ; START | IRQ_EN | MODE=5 (CBC-ENC) | IN_BE | OUT_BE | FLUSH
    (emit-str 0 5 #x00)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 #x08))                  ; feed OTP[0..3] -> AES_WRFIFO
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-str 3 11 #x18)                    ; p9-log[0x18] = #x00008000 (AES IRQ9 #15)
    (emit-chk-reg 3 #x00008000)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x00) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x04) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x08) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x0C) (emit-chk-reg 2 exp-ct3)

    ;; 8c) Hardware SHA-224 (#x1000A000, mode 1, OUT_BE, IRQ9 #21) over CT[0..3] (BE bytes)
    (emit-lit 5 #x1000A000)                 ; r5 = ARM9 SHA base
    (emit-mov 0 #x1D)                       ; INIT | IRQ_EN | OUT_BE | MODE=1 (SHA-224)
    (emit-str 0 5 #x00)
    (dotimes (i 4)
      (emit-ldr 2 9 (* i 4))
      (emit-lsr-imm 1 2 24) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 16) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 8)  (emit-strb 1 5 #x80)
      (emit-strb 2 5 #x80))
    (emit-mov 0 #x1E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=1 -> IRQ9 #21
    (emit-str 0 5 #x00)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000 (bit 21)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-str 3 11 #x1C)                    ; p9-log[0x1C] = #x00200000 (SHA IRQ9 #21)
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 5 #x04)                     ; SHA_BLKCNT -> 1
    (emit-str 2 11 #x20)                    ; p9-log[0x20] = 1
    (emit-chk-reg 2 1)
    ;; Store SHA-224 H0..H6 to FCRAM sha-out and p9-log[0x24..0x3C]
    (dotimes (i 7)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (emit-str 2 12 (* i 4))
      (emit-str 2 11 (+ #x24 (* i 4))))
    (emit-ldr 2 5 #x40)
    (emit-chk-reg 2 exp-h0)
    (emit-str 8 11 #x40)                    ; p9-log[0x40] = Process9 on-CPU diff (0)

    ;; Reply (result=r8, ct0, sha224_h0) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x9C)
    (emit-ldr 6 9 #x00)                     ; r6 = ct0
    (emit-ldr 7 12 #x00)                    ; r7 = sha224_h0
    (emit-str 8 4 #x08)
    (emit-str 6 4 #x08)
    (emit-str 7 4 #x08)
    (emit-lit 1 #xA0009C00)                 ; IRQ_EN | GIC SPI #x50 | sync #x9C
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x600))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #xA00))
      (error "ARM9 literal pool overflow"))

    ;; 9) Launch all 4 ARM11 cores in NATIVE_FIRM SVC (#xD3) and ARM9 Process9 halted in WFI
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) a11-kern (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) a11-kern (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) a11-kern (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; 10) Step live 5-CPU execution with generous budget until all 5 CPUs park cleanly
    (dotimes (i 12000) (lle-step))

    ;; 11) Verify all 5 CPUs executed live code and parked cleanly (4x ARM11 User #x10, ARM9 SVC #x13)
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) c0-park)
    (check-eq 4  (arm-pc *arm11-1*) wk-park)
    (check-eq 5  (arm-pc *arm11-2*) wk-park)
    (check-eq 6  (arm-pc *arm11-3*) wk-park)
    (check-eq 7  (arm-pc *arm9*)    a9-park)
    (check-eq 8  (logand (arm-cpsr *arm11-0*) #x1F) #x10)
    (check-eq 9  (logand (arm-cpsr *arm11-1*) #x1F) #x10)
    (check-eq 10 (logand (arm-cpsr *arm11-2*) #x1F) #x10)
    (check-eq 11 (logand (arm-cpsr *arm11-3*) #x1F) #x10)
    (check-eq 12 (logand (arm-cpsr *arm9*)    #x1F) #x13)
    (check-eq 13 (arm-halted *arm11-0*) 0)
    (check-eq 14 (arm-halted *arm11-1*) 0)
    (check-eq 15 (arm-halted *arm11-2*) 0)
    (check-eq 16 (arm-halted *arm11-3*) 0)
    (check-eq 17 (arm-halted *arm9*)    0)

    ;; 12) Verify Kernel SVC Telemetry Log & Per-Core PTimer PPI #x1D Confirmation
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x0000000A)  ; SVC #0x0A SleepThread
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) #x0000001A)  ; SVC #0x1A CreateTimer
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) tmr-hdl)     ; #x00060001
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) #x0000001B)  ; SVC #0x1B SetTimer
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) #x0000001C)  ; SVC #0x1C CancelTimer
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) #x0000001D)  ; SVC #0x1D ClearTimer
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) #x0000001D)  ; Timer PTimer GIC PPI #x1D
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) err-timeout) ; ERR_TIMEOUT (#x09401BFE)
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) #x00000023)  ; SVC #0x23 CloseHandle
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x24)) tmr-hdl)     ; closed handle #x00060001
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x30)) #x0000001D)  ; Core 0 SleepThread PPI #x1D
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x34)) #x0000001D)  ; Core 1 SleepThread PPI #x1D
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x38)) #x0000001D)  ; Core 2 SleepThread PPI #x1D
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x3C)) #x0000001D)  ; Core 3 SleepThread PPI #x1D
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)  ; PXI_SYNC9 GIC SPI #x50
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x64)) #x0000009C)  ; PXI_SYNC11 byte #x9C
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x68)) 1)           ; pxi_count == 1

    ;; 13) Verify Quad-ARM11 SleepThread Accounting, Timer Final State & Worker Completion
    (check-eq 35 (lle-phys-read32 0 (+ sleep-obj #x00)) 0)          ; sleep.spin == 0
    (check-eq 36 (lle-phys-read32 0 (+ sleep-obj #x04)) 4)          ; yield_count == 4
    (check-eq 37 (lle-phys-read32 0 (+ sleep-obj #x08)) #x0F)       ; yield_mask == #x0F (all 4 cores)
    (check-eq 38 (lle-phys-read32 0 (+ sleep-obj #x0C)) 4)          ; timed_count == 4
    (check-eq 39 (lle-phys-read32 0 (+ sleep-obj #x10)) #x0F)       ; timed_mask == #x0F (all 4 cores)
    (check-eq 40 (lle-phys-read32 0 (+ sleep-obj #x14)) #x90)       ; total_ticks == #x18+#x20+#x28+#x30
    (check-eq 41 (lle-phys-read32 0 (+ sleep-obj #x20)) 1)          ; Core 0 yield == 1
    (check-eq 42 (lle-phys-read32 0 (+ sleep-obj #x24)) 1)          ; Core 1 yield == 1
    (check-eq 43 (lle-phys-read32 0 (+ sleep-obj #x28)) 1)          ; Core 2 yield == 1
    (check-eq 44 (lle-phys-read32 0 (+ sleep-obj #x2C)) 1)          ; Core 3 yield == 1
    (check-eq 45 (lle-phys-read32 0 (+ sleep-obj #x30)) #x18)       ; Core 0 timed ticks == #x18
    (check-eq 46 (lle-phys-read32 0 (+ sleep-obj #x34)) #x20)       ; Core 1 timed ticks == #x20
    (check-eq 47 (lle-phys-read32 0 (+ sleep-obj #x38)) #x28)       ; Core 2 timed ticks == #x28
    (check-eq 48 (lle-phys-read32 0 (+ sleep-obj #x3C)) #x30)       ; Core 3 timed ticks == #x30
    (check-eq 49 (lle-phys-read32 0 (+ tmr-obj   #x00)) 0)          ; tmr.handle == 0 (closed)
    (check-eq 50 (lle-phys-read32 0 (+ tmr-obj   #x04)) 0)          ; tmr.valid == 0 (closed)
    (check-eq 51 (lle-phys-read32 0 (+ tmr-obj   #x08)) 1)          ; tmr.reset_type == 1 (sticky)
    (check-eq 52 (lle-phys-read32 0 (+ tmr-obj   #x0C)) 0)          ; tmr.armed == 0
    (check-eq 53 (lle-phys-read32 0 (+ tmr-obj   #x10)) 0)          ; tmr.signaled == 0
    (check-eq 54 (lle-phys-read32 0 (+ tmr-obj   #x14)) #x400)      ; tmr.load == #x400
    (check-eq 55 (lle-phys-read32 0 (+ tmr-obj   #x18)) 2)          ; tmr.arm_count == 2
    (check-eq 56 (lle-phys-read32 0 (+ tmr-obj   #x1C)) 1)          ; tmr.fire_count == 1
    (check-eq 57 (lle-phys-read32 0 (+ tmr-obj   #x20)) 1)          ; tmr.cancel_count == 1
    (check-eq 58 (lle-phys-read32 0 (+ tmr-obj   #x24)) 1)          ; tmr.clear_count == 1
    (check-eq 59 (lle-phys-read32 0 (+ tmr-obj   #x28)) 1)          ; tmr.imm_wait_count == 1
    (check-eq 60 (lle-phys-read32 0 (+ tmr-obj   #x2C)) 2)          ; tmr.timeout_count == 2
    (check-eq 61 (lle-phys-read32 0 (+ tmr-obj   #x30)) #x1D)       ; tmr.ptimer_iar == #x1D
    (check-eq 62 (lle-phys-read32 0 (+ tmr-obj   #x34)) 1)          ; tmr.close_count == 1
    (check-eq 63 (lle-phys-read32 0 (+ tmr-obj   #x38)) 1)          ; tmr.inv_close_count == 1
    (check-eq 64 (lle-phys-read32 0 (+ work-st   #x00)) 0)          ; work-st.spin == 0
    (check-eq 65 (lle-phys-read32 0 (+ work-st   #x04)) #x0E)       ; done_mask == bits 1..3
    (check-eq 66 (lle-phys-read32 0 (+ work-st   #x08)) 3)          ; done_count == 3

    ;; 14) Verify Core 0 Userland Telemetry
    (check-eq 67 (lle-phys-read32 0 (+ user-log #x00)) 0)           ; core 0
    (check-eq 68 (lle-phys-read32 0 (+ user-log #x04)) #x10)        ; initial User mode #x10
    (check-eq 69 (lle-phys-read32 0 (+ user-log #x08)) tls-base)    ; TPIDRURO
    (check-eq 70 (lle-phys-read32 0 (+ user-log #x0C)) 0)           ; SleepThread yield rc
    (check-eq 71 (lle-phys-read32 0 (+ user-log #x10)) 0)           ; SleepThread timed rc
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x14)) tmr-hdl)     ; CreateTimer handle
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x18)) 0)           ; SetTimer rc
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x1C)) 0)           ; WaitSynchronization1 PTimer fire rc
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x20)) 0)           ; WaitSynchronization1 sticky imm rc
    (check-eq 76 (lle-phys-read32 0 (+ user-log #x24)) 0)           ; ClearTimer rc
    (check-eq 77 (lle-phys-read32 0 (+ user-log #x28)) err-timeout) ; WaitSynchronization1 post-clear timeout
    (check-eq 78 (lle-phys-read32 0 (+ user-log #x2C)) 0)           ; CancelTimer rc
    (check-eq 79 (lle-phys-read32 0 (+ user-log #x30)) err-timeout) ; WaitSynchronization1 post-cancel timeout
    (check-eq 80 (lle-phys-read32 0 (+ user-log #x34)) err-inv-handle) ; ClearTimer invalid handle
    (check-eq 81 (lle-phys-read32 0 (+ user-log #x38)) err-inv-handle) ; CancelTimer invalid handle
    (check-eq 82 (lle-phys-read32 0 (+ user-log #x3C)) exp-ct0)     ; PXI reply ct0
    (check-eq 83 (lle-phys-read32 0 (+ user-log #x40)) exp-h0)      ; PXI reply SHA-224 H0
    (check-eq 84 (lle-phys-read32 0 (+ user-log #x44)) err-inv-handle) ; CloseHandle double-close
    (check-eq 85 (lle-phys-read32 0 (+ user-log #x48)) #x10)        ; final User mode #x10
    (check-eq 86 (lle-phys-read32 0 (+ user-log #x4C)) 0)           ; Core 0 on-CPU diff == 0

    ;; 15) Verify Cores 1..3 Worker Userland Telemetry
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (tks  (+ #x18 (* c 8)))
             (base (+ 87 (* i 8))))
        (declare (type u32 c ul etls tks base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1) (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2) (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3) (lle-phys-read32 0 (+ ul #x0C)) 0)     ; SleepThread yield rc
        (check-eq (+ base 4) (lle-phys-read32 0 (+ ul #x10)) 0)     ; SleepThread timed rc
        (check-eq (+ base 5) (lle-phys-read32 0 (+ ul #x14)) tks)   ; timed ticks (#x20/#x28/#x30)
        (check-eq (+ base 6) (lle-phys-read32 0 (+ ul #x18)) #x10)  ; final User mode #x10
        (check-eq (+ base 7) (lle-phys-read32 0 (+ ul #x1C)) 0)))   ; worker on-CPU diff == 0

    ;; 16) Verify ARM9 Process9 Telemetry, Hardware OTP[0..3], AES-128-CBC CT[0..3], and SHA-224 H0..H6
    (check-eq 111 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)   ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 112 (lle-phys-read32 1 (+ p9-log #x04)) #x000000D2)   ; PXI_SYNC9 byte #xD2
    (check-eq 113 (lle-phys-read32 1 (+ p9-log #x08)) #x00030132)   ; cmd
    (check-eq 114 (lle-phys-read32 1 (+ p9-log #x0C)) fcram-otp)    ; fcram-otp (#x20016000)
    (check-eq 115 (lle-phys-read32 1 (+ p9-log #x10)) fcram-ct)     ; fcram-ct  (#x20017000)
    (check-eq 116 (lle-phys-read32 1 (+ p9-log #x14)) sha-out)      ; sha-out   (#x20017400)
    (check-eq 117 (lle-phys-read32 1 (+ p9-log #x18)) #x00008000)   ; AES-128-CBC IRQ9 #15
    (check-eq 118 (lle-phys-read32 1 (+ p9-log #x1C)) #x00200000)   ; SHA-224 IRQ9 #21
    (check-eq 119 (lle-phys-read32 1 (+ p9-log #x20)) 1)            ; SHA_BLKCNT == 1
    (check-eq 120 (lle-phys-read32 1 (+ p9-log #x40)) 0)            ; Process9 on-CPU diff == 0
    (check-eq 121 (lle-phys-read32 0 (+ fcram-otp #x00)) otp0)
    (check-eq 122 (lle-phys-read32 0 (+ fcram-otp #x04)) otp1)
    (check-eq 123 (lle-phys-read32 0 (+ fcram-otp #x08)) otp2)
    (check-eq 124 (lle-phys-read32 0 (+ fcram-otp #x0C)) otp3)
    (check-eq 125 (lle-phys-read32 0 (+ fcram-ct  #x00)) exp-ct0)
    (check-eq 126 (lle-phys-read32 0 (+ fcram-ct  #x04)) exp-ct1)
    (check-eq 127 (lle-phys-read32 0 (+ fcram-ct  #x08)) exp-ct2)
    (check-eq 128 (lle-phys-read32 0 (+ fcram-ct  #x0C)) exp-ct3)
    (check-eq 129 (lle-phys-read32 0 (+ sha-out   #x00)) exp-h0)
    (check-eq 130 (lle-phys-read32 0 (+ sha-out   #x04)) exp-h1)
    (check-eq 131 (lle-phys-read32 0 (+ sha-out   #x08)) exp-h2)
    (check-eq 132 (lle-phys-read32 0 (+ sha-out   #x0C)) exp-h3)
    (check-eq 133 (lle-phys-read32 0 (+ sha-out   #x10)) exp-h4)
    (check-eq 134 (lle-phys-read32 0 (+ sha-out   #x14)) exp-h5)
    (check-eq 135 (lle-phys-read32 0 (+ sha-out   #x18)) exp-h6)

    ;; 17) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 136 *lle-fault* 0)
    (check-eq 137 (arm-irq-line *arm11-0*) 0)
    (check-eq 138 (arm-irq-line *arm11-1*) 0)
    (check-eq 139 (arm-irq-line *arm11-2*) 0)
    (check-eq 140 (arm-irq-line *arm11-3*) 0)
    (check-eq 141 (arm-irq-line *arm9*)    0)
    (check-eq 142 (lle-phys-read32 1 #x10001004) 0)                 ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 143 c) (lle-phys-read32 0 #x17E0010C) 1023))     ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 147 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-sleep-clrtmr-otp-sha224-batch132)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_sleep_clrtmr_otp_sha224_batch132 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_sleep_clrtmr_otp_sha224_batch132: PASS")
  nil)

(main)
