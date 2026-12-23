;;;; live_native_firm_quad_arm11_prio_idealproc_prng_aesctr_batch133.lisp - 3DS (CTR) LLE Batch 133:
;;;;   Live NATIVE_FIRM Quad-ARM11 Thread & Process Kernel SVCs (SVC #0x0B GetThreadPriority /
;;;;   SVC #0x0C SetThreadPriority with bounds rejection / SVC #0x06 GetProcessIdealProcessor /
;;;;   SVC #0x0F GetThreadIdealProcessor / SVC #0x36 GetProcessIdOfThread /
;;;;   SVC #0x37 GetThreadId / SVC #0x38 GetResourceLimit across all 4 ARM11 cores + invalid-handle
;;;;   negative checks) + ARM9 Process9 Live Hardware PRNG (#x10011000) -> AES-128-CTR Encrypt &
;;;;   Decrypt Round-Trip (#x10009000, mode 2, IRQ9 #15) -> SHA-256 (#x1000A000, mode 0, OUT_BE,
;;;;   IRQ9 #21) over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC/PTimer #x17E AP=1 Kernel-only 1 MiB
;;;;        Sections; HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 #xFFF -> L2 #xF0 AP=1) +
;;;;        SCTLR M=1, V=1 (HIVECS) + per-core TPIDRURO TLS, then drop to User mode (#x10).
;;;;   2) Quad-ARM11 Thread & Process Kernel SVCs across all 4 cores:
;;;;      - All 4 cores read initial default thread priority (#x30) via SVC #0x0B GetThreadPriority,
;;;;        update per-core priority via SVC #0x0C SetThreadPriority(#x18 + core*4 -> #x18, #x1C,
;;;;        #x20, #x24; spinlock-protected prio_set_count -> 4, prio_set_mask -> #x0F), and read
;;;;        back live updated priority via SVC #0x0B GetThreadPriority.
;;;;      - All 4 cores query SVC #0x06 GetProcessIdealProcessor (#xFFFF8001 -> 0),
;;;;        SVC #0x0F GetThreadIdealProcessor (#xFFFF8000 -> core_id 0..3),
;;;;        SVC #0x36 GetProcessIdOfThread (#xFFFF8000 -> #x0000002A),
;;;;        SVC #0x37 GetThreadId (#xFFFF8000 -> #x00000100 + core_id), and
;;;;        SVC #0x38 GetResourceLimit (#xFFFF8001 -> #x00080001).
;;;;      - Core 0 verifies bounds rejection on SVC #0x0C SetThreadPriority(#xFFFF8000, #x40) ->
;;;;        ERR_OUT_OF_RANGE (#xD8E007FD) with priority preserved (#x18), and verifies
;;;;        ERR_INVALID_HANDLE (#xD8E007F7) on all 7 SVCs (#x06/#x0B/#x0C/#x0F/#x36/#x37/#x38)
;;;;        with handle #xDEADBEEF (inv_hdl_count -> 7).
;;;;      - Cores 1..3 record completion in work-st (done_mask -> #x0E, done_count -> 3) and park
;;;;        cleanly in User mode (#x10).
;;;;   3) ARM9 Process9 Live Hardware PRNG + AES-128-CTR Round-Trip + SHA-256 over PXI:
;;;;      - Core 0 waits for Cores 1..3 (done_mask == #x0E) and sends PXI11->9 (IRQ9 #12, sync #xD3)
;;;;        to ARM9 Process9.
;;;;      - ARM9 Process9 reads 4 live deterministic PRNG words from #x10011000 (16-byte nonce/block),
;;;;        encrypts them with hardware AES-128-CTR (#x10009000, mode 2, keyslot #x11, IRQ9 #15)
;;;;        and verifies 128-bit CTR low-word increment (#x0B0C0D0E -> #x0B0C0D0F), reloads the
;;;;        initial CTR and decrypts CT[0..3] back to PT[0..3] == PRNG[0..3] via hardware
;;;;        AES-128-CTR (round-trip verification), hashes CT[0..3] with hardware SHA-256
;;;;        (#x1000A000, mode 0, OUT_BE, IRQ9 #21, SHA_BLKCNT=1), stores PRNG[0..3], CT[0..3],
;;;;        PT[0..3], and SHA-256 H0..H7 to FCRAM, and replies (0, ct0, H0) over PXI9->11
;;;;        (GIC SPI #x50, sync #x9D).
;;;;      - Core 0 verifies exact PRNG[0..3], Python-verified AES-128-CTR CT[0..3], decrypted
;;;;        PT[0..3] == PRNG[0..3], and SHA-256 H0..H7 in User mode (#x10), then parks cleanly.
;;;;   4) Clean Final Hardware State:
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

(defun emit-bhi (target)
  (declare (type u32 target))
  (emit-branch #x8A000000 target))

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

(defun emit-chk-reg-reg (reg exp-reg)
  "XOR REG against EXP-REG into r1 and OR into mismatch accumulator r8 (clobbers r1)."
  (declare (type u32 reg exp-reg))
  (emit-eor 1 reg exp-reg)
  (emit-orr 8 8 1)
  nil)

;;; ---- Main Batch 133 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-prio-idealproc-prng-aesctr-batch133 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)
         ;; Process9 FCRAM buffers
         (fcram-prng      #x20016000)       ; +0x00..+0x0C PRNG[0..3], +0x10..+0x1C decrypted PT[0..3]
         (fcram-ct        #x20017000)       ; +0x00..+0x0C AES-128-CTR ciphertext CT[0..3]
         (sha-out         #x20017400)       ; +0x00..+0x1C SHA-256 digest H0..H7
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Per-core SP_usr = user-sp0 + (core+1)*#x100
         (a11-user        #x1FF82000)       ; Core 0 main (#x1FF82000) + Cores 1..3 worker (#x1FF82800)
         (a11-worker      (+ a11-user #x800))
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log
         (thr-tbl         #x1FF83200)       ; Thread/process kernel state + spinlock (+0x00)
         (work-st         #x1FF83400)       ; Shared worker completion mask/count + spinlock (+0x00)
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000 (AP=1)
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 PRNG + AES-128-CTR round-trip + SHA-256 PXI service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Authentic CTR Kernel pseudo-handles, IDs & error constants
         (cur-thr-hdl     #xFFFF8000)       ; Current thread pseudo-handle
         (cur-proc-hdl    #xFFFF8001)       ; Current process pseudo-handle
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (proc-id         #x0000002A)       ; Process ID (42)
         (tid-base        #x00000100)       ; Per-core Thread ID base (#x100..#x103)
         (reslim-hdl      #x00080001)       ; Process ResourceLimit handle
         (init-prio       #x00000030)       ; Default CTR app thread priority (#x30)
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         (err-out-range   #xD8E007FD)       ; ERR_OUT_OF_RANGE
         ;; Deterministic hardware PRNG (#x10011000, xorshift32 seeded at #x12345678):
         ;;   PRNG[0..3] = #x87985AA5 #x155B24A3 #x4820F4C4 #x81B3AC98
         ;; AES-128-CTR (mode 2, keyslot #x11, IN_BE | OUT_BE):
         ;;   Key = #x2B7E1516 #x28AED2A6 #xABF71588 #x09CF4F3C
         ;;   CTR = #x13300102 #x03040506 #x0708090A #x0B0C0D0E (post-encrypt CTR[3] = #x0B0C0D0F)
         ;; Python-verified AES-128-CTR ciphertext CT[0..3]:
         ;;   CT[0..3]  = #x23AB6149 #xE76A9934 #xC7F39572 #xC6233818
         ;; Python-verified SHA-256 over 16-byte BE CT[0..3] (mode 0, OUT_BE):
         ;;   H0..H7    = #x423C7A24 #x546CAD65 #x30898878 #x18097E86
         ;;               #x12FC572B #x9DCD4344 #x7DD7633A #x9ECCE613
         (prng0           #x87985AA5)
         (prng1           #x155B24A3)
         (prng2           #x4820F4C4)
         (prng3           #x81B3AC98)
         (aes-k0          #x2B7E1516)
         (aes-k1          #x28AED2A6)
         (aes-k2          #xABF71588)
         (aes-k3          #x09CF4F3C)
         (aes-ctr0        #x13300102)
         (aes-ctr1        #x03040506)
         (aes-ctr2        #x0708090A)
         (aes-ctr3        #x0B0C0D0E)
         (aes-ctr3-inc    #x0B0C0D0F)
         (exp-ct0         #x23AB6149)
         (exp-ct1         #xE76A9934)
         (exp-ct2         #xC7F39572)
         (exp-ct3         #xC6233818)
         (exp-h0          #x423C7A24)
         (exp-h1          #x546CAD65)
         (exp-h2          #x30898878)
         (exp-h3          #x18097E86)
         (exp-h4          #x12FC572B)
         (exp-h5          #x9DCD4344)
         (exp-h6          #x7DD7633A)
         (exp-h7          #x9ECCE613)
         (c0-park         0)
         (wk-park         0)
         (a9-park         0))
    (declare (type u32 u0 insns11-0 insns9-0 ttbr0 l2-vec
                   fcram-prng fcram-ct sha-out a11-kern tls-base user-sp0
                   a11-user a11-worker kern-log thr-tbl work-st user-log
                   svc-sp0 hivecs-pa p9-entry p9-log
                   cur-thr-hdl cur-proc-hdl pxi-handle proc-id tid-base reslim-hdl
                   init-prio err-inv-handle err-out-range
                   prng0 prng1 prng2 prng3
                   aes-k0 aes-k1 aes-k2 aes-k3
                   aes-ctr0 aes-ctr1 aes-ctr2 aes-ctr3 aes-ctr3-inc
                   exp-ct0 exp-ct1 exp-ct2 exp-ct3
                   exp-h0 exp-h1 exp-h2 exp-h3 exp-h4 exp-h5 exp-h6 exp-h7
                   c0-park wk-park a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9)
    (gic-enable-core-id #x50 0)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11, #15 = AES, #21 = SHA) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, FCRAM buffers, TLS, kernel objects, and logs
    (lle-zero-range ttbr0 #x5000)
    (lle-zero-range fcram-prng #x2000)
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 32)
      (lle-phys-write32 0 (+ thr-tbl (* i 4)) 0)
      (lle-phys-write32 0 (+ work-st (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))

    ;; 3b) Seed kernel thread/process table (thr-tbl):
    ;;     +0x14 proc_ideal_cpu = 0, +0x18 proc_id = #x2A, +0x1C reslim_hdl = #x00080001
    ;;     +0x20..+0x2C cur_prio[0..3] = #x30, +0x30..+0x3C tid[0..3] = #x100..#x103
    (lle-phys-write32 0 (+ thr-tbl #x14) 0)
    (lle-phys-write32 0 (+ thr-tbl #x18) proc-id)
    (lle-phys-write32 0 (+ thr-tbl #x1C) reslim-hdl)
    (dotimes (c 4)
      (lle-phys-write32 0 (+ thr-tbl #x20 (* c 4)) init-prio)
      (lle-phys-write32 0 (+ thr-tbl #x30 (* c 4)) (+ tid-base c)))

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
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xB80))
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
    (emit-cmp-imm 4 #x06)
    (emit-beq (+ hivecs-pa #x120))          ; SVC #0x06 -> GetProcessIdealProcessor
    (emit-cmp-imm 4 #x0B)
    (emit-beq (+ hivecs-pa #x1C0))          ; SVC #0x0B -> GetThreadPriority
    (emit-cmp-imm 4 #x0C)
    (emit-beq (+ hivecs-pa #x260))          ; SVC #0x0C -> SetThreadPriority
    (emit-cmp-imm 4 #x0F)
    (emit-beq (+ hivecs-pa #x3A0))          ; SVC #0x0F -> GetThreadIdealProcessor
    (emit-cmp-imm 4 #x36)
    (emit-beq (+ hivecs-pa #x440))          ; SVC #0x36 -> GetProcessIdOfThread
    (emit-cmp-imm 4 #x37)
    (emit-beq (+ hivecs-pa #x4E0))          ; SVC #0x37 -> GetThreadId
    (emit-cmp-imm 4 #x38)
    (emit-beq (+ hivecs-pa #x580))          ; SVC #0x38 -> GetResourceLimit
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x660))          ; SVC #0x32 -> SendSyncRequest (PXI)
    (emit-b (+ hivecs-pa #xA80))
    (when (> *emit-pc* (+ hivecs-pa #x120))
      (error "SVC dispatcher overflow"))

    ;; 5b) SVC #0x06 (GetProcessIdealProcessor) at +0x120:
    ;;     r1 = proc_handle (#xFFFF8001) -> r0 = 0, r1 = proc_ideal_cpu (0)
    (setq *emit-pc* (+ hivecs-pa #x120))
    (emit-lit 6 cur-proc-hdl)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-lit 8 thr-tbl)
    (emit-ldr 1 8 #x14)                     ; r1 = proc_ideal_cpu (0)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x06
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1C0))
      (error "SVC #0x06 handler overflow"))

    ;; 5c) SVC #0x0B (GetThreadPriority) at +0x1C0:
    ;;     r1 = thread_handle (#xFFFF8000) -> r0 = 0, r1 = cur_prio[core]
    (setq *emit-pc* (+ hivecs-pa #x1C0))
    (emit-lit 6 cur-thr-hdl)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-lit 8 thr-tbl)
    (emit-add-imm 6 8 #x20)
    (emit-ldr-idx4 1 6 9)                   ; r1 = cur_prio[core]
    (emit-str 4 11 #x04)                    ; kern-log[0x04] = #x0B
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x260))
      (error "SVC #0x0B handler overflow"))

    ;; 5d) SVC #0x0C (SetThreadPriority) at +0x260:
    ;;     r0 = thread_handle (#xFFFF8000), r1 = new_prio (0..#x3F) -> r0 = 0 / ERR_OUT_OF_RANGE
    (setq *emit-pc* (+ hivecs-pa #x260))
    (emit-lit 6 cur-thr-hdl)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-cmp-imm 1 #x3F)
    (emit-bhi (+ hivecs-pa #xB00))          ; new_prio > #x3F -> ERR_OUT_OF_RANGE (#xD8E007FD)
    (emit-lit 8 thr-tbl)
    (let ((sp-acq *emit-pc*))
      (declare (type u32 sp-acq))
      (emit-ldrex 2 8)
      (emit-cmp-imm 2 0)
      (emit-bne sp-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 8)
      (emit-cmp-imm 6 0)
      (emit-bne sp-acq))
    (emit-dmb-reg 2)
    (emit-add-imm 6 8 #x20)
    (emit-str-idx4 1 6 9)                   ; cur_prio[core] = new_prio
    (emit-ldr 2 8 #x04) (emit-add-imm 2 2 1) (emit-str 2 8 #x04) ; prio_set_count++
    (emit-mov 2 1) (emit-lsl-reg 2 2 9)
    (emit-ldr 3 8 #x08) (emit-orr 3 3 2) (emit-str 3 8 #x08)     ; prio_set_mask |= (1<<core)
    (emit-dmb-reg 2)
    (emit-mov 2 0) (emit-str 2 8 #x00)      ; release spinlock
    (emit-dmb-reg 2)
    (emit-str 4 11 #x08)                    ; kern-log[0x08] = #x0C
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x3A0))
      (error "SVC #0x0C handler overflow"))

    ;; 5e) SVC #0x0F (GetThreadIdealProcessor) at +0x3A0:
    ;;     r1 = thread_handle (#xFFFF8000) -> r0 = 0, r1 = core_id (0..3)
    (setq *emit-pc* (+ hivecs-pa #x3A0))
    (emit-lit 6 cur-thr-hdl)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-mov-reg 1 9)                      ; r1 = MPIDR core_id (0..3)
    (emit-str 4 11 #x0C)                    ; kern-log[0x0C] = #x0F
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x440))
      (error "SVC #0x0F handler overflow"))

    ;; 5f) SVC #0x36 (GetProcessIdOfThread) at +0x440:
    ;;     r1 = thread_handle (#xFFFF8000) -> r0 = 0, r1 = proc_id (#x0000002A)
    (setq *emit-pc* (+ hivecs-pa #x440))
    (emit-lit 6 cur-thr-hdl)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-lit 8 thr-tbl)
    (emit-ldr 1 8 #x18)                     ; r1 = proc_id (#x2A)
    (emit-str 4 11 #x10)                    ; kern-log[0x10] = #x36
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x4E0))
      (error "SVC #0x36 handler overflow"))

    ;; 5g) SVC #0x37 (GetThreadId) at +0x4E0:
    ;;     r1 = thread_handle (#xFFFF8000) -> r0 = 0, r1 = tid[core] (#x100 + core_id)
    (setq *emit-pc* (+ hivecs-pa #x4E0))
    (emit-lit 6 cur-thr-hdl)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-lit 8 thr-tbl)
    (emit-add-imm 6 8 #x30)
    (emit-ldr-idx4 1 6 9)                   ; r1 = tid[core]
    (emit-str 4 11 #x14)                    ; kern-log[0x14] = #x37
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x580))
      (error "SVC #0x37 handler overflow"))

    ;; 5h) SVC #0x38 (GetResourceLimit) at +0x580:
    ;;     r1 = proc_handle (#xFFFF8001) -> r0 = 0, r1 = reslim_hdl (#x00080001)
    (setq *emit-pc* (+ hivecs-pa #x580))
    (emit-lit 6 cur-proc-hdl)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-lit 8 thr-tbl)
    (emit-ldr 1 8 #x1C)                     ; r1 = reslim_hdl (#x00080001)
    (emit-str 4 11 #x18)                    ; kern-log[0x18] = #x38
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x660))
      (error "SVC #0x38 handler overflow"))

    ;; 5i) SVC #0x32 (SendSyncRequest — Core 0 -> ARM9 Process9 PXI) at +0x660:
    ;;     Sends (cmd=#x00030133, fcram-prng, fcram-ct, sha-out) over PXI11->9 (IRQ9 #12, #xD3),
    ;;     waits in WFI for ARM9 reply (GIC SPI #x50, #x9D), pops (result, ct0, sha256_h0), and
    ;;     copies PRNG[0..3], CT[0..3], decrypted PT[0..3], and SHA-256 H0..H7 into Core 0 TLS.
    (setq *emit-pc* (+ hivecs-pa #x660))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xA80))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-lit 2 #x00030133) (emit-str 2 4 #x08) ; PXI_SEND11[0] = cmd
    (emit-lit 2 fcram-prng) (emit-str 2 4 #x08) ; PXI_SEND11[1] = fcram-prng
    (emit-lit 2 fcram-ct)   (emit-str 2 4 #x08) ; PXI_SEND11[2] = fcram-ct
    (emit-lit 2 sha-out)    (emit-str 2 4 #x08) ; PXI_SEND11[3] = sha-out
    (emit-lit 1 #xA000D300)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xD3
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x9D
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x9D
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = ct0
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11[2] = sha256_h0
    (emit-str 6 5 #x80)                     ; TLS[0x80] = result (0)
    (emit-str 7 5 #x84)                     ; TLS[0x84] = ct0
    (emit-str 8 5 #x88)                     ; TLS[0x88] = sha256_h0
    ;; Copy PRNG[0..3] -> TLS [0x90..0x9C] and decrypted PT[0..3] -> TLS [0xB0..0xBC]
    (emit-lit 6 fcram-prng)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #x90 (* i 4)))
      (emit-ldr 2 6 (+ #x10 (* i 4)))
      (emit-str 2 5 (+ #xB0 (* i 4))))
    ;; Copy CT[0..3] -> TLS [0xA0..0xAC]
    (emit-lit 6 fcram-ct)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xA0 (* i 4))))
    ;; Copy SHA-256 H0..H7 -> TLS [0xC0..0xDC]
    (emit-lit 6 sha-out)
    (dotimes (i 8)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xC0 (* i 4))))
    (emit-ldr 2 11 #x68) (emit-add-imm 2 2 1) (emit-str 2 11 #x68) ; kern-log[0x68] = pxi_count (1)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xA80))
      (error "SVC #0x32 handler overflow"))

    ;; 5j) Shared ERR_INVALID_HANDLE return at +0xA80:
    (setq *emit-pc* (+ hivecs-pa #xA80))
    (emit-lit 8 thr-tbl)
    (emit-ldr 2 8 #x10) (emit-add-imm 2 2 1) (emit-str 2 8 #x10) ; inv_hdl_count++
    (emit-lit 0 err-inv-handle)
    (emit-str 0 11 #x1C)                    ; kern-log[0x1C] = ERR_INVALID_HANDLE
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xB00))
      (error "Shared ERR_INVALID_HANDLE overflow"))

    ;; 5k) Shared ERR_OUT_OF_RANGE return at +0xB00:
    (setq *emit-pc* (+ hivecs-pa #xB00))
    (emit-lit 8 thr-tbl)
    (emit-ldr 2 8 #x0C) (emit-add-imm 2 2 1) (emit-str 2 8 #x0C) ; prio_oor_count++
    (emit-lit 0 err-out-range)
    (emit-str 0 11 #x20)                    ; kern-log[0x20] = ERR_OUT_OF_RANGE
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xB80))
      (error "Shared ERR_OUT_OF_RANGE overflow"))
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

    ;; 7) Assemble Quad-ARM11 Userland (Core 0 Main + Cores 1..3 Workers) at #x1FF82000 (lit #x1FF82C00)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #xC00))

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

    ;; Step 1: Core 0 SVC #0x0B GetThreadPriority (initial #x30) + SVC #0x0C SetThreadPriority (#x18) + live readback
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x0B)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x0C)                    ; user-log[0][0x0C] = initial prio (#x30)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 init-prio)
    (emit-lit 0 cur-thr-hdl) (emit-mov 1 #x18)
    (emit-swi #x0C)
    (emit-mov-reg 2 0) (emit-str 2 11 #x10) ; user-log[0][0x10] = SetThreadPriority rc (0)
    (emit-chk-reg 2 0)
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x0B)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x14)                    ; user-log[0][0x14] = updated prio (#x18)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 #x18)

    ;; Step 2: Bounds rejection negative check on SVC #0x0C SetThreadPriority(#xFFFF8000, #x40) -> ERR_OUT_OF_RANGE
    (emit-lit 0 cur-thr-hdl) (emit-mov 1 #x40)
    (emit-swi #x0C)
    (emit-mov-reg 2 0) (emit-str 2 11 #x18) ; user-log[0][0x18] = ERR_OUT_OF_RANGE (#xD8E007FD)
    (emit-chk-reg 2 err-out-range)
    ;; Verify priority unchanged (#x18) after rejected SetThreadPriority
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x0B)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x1C)                    ; user-log[0][0x1C] = still #x18
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 #x18)

    ;; Step 3: Core 0 SVC #0x06 GetProcessIdealProcessor + SVC #0x0F GetThreadIdealProcessor
    (emit-lit 1 cur-proc-hdl)
    (emit-swi #x06)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x20)                    ; user-log[0][0x20] = proc ideal cpu (0)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 0)
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x0F)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x24)                    ; user-log[0][0x24] = thread ideal cpu (0)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 0)

    ;; Step 4: Core 0 SVC #0x36 GetProcessIdOfThread + SVC #0x37 GetThreadId + SVC #0x38 GetResourceLimit
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x36)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x28)                    ; user-log[0][0x28] = proc_id (#x2A)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 proc-id)
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x37)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x2C)                    ; user-log[0][0x2C] = tid (#x100)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 tid-base)
    (emit-lit 1 cur-proc-hdl)
    (emit-swi #x38)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x30)                    ; user-log[0][0x30] = reslim_hdl (#x00080001)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 reslim-hdl)

    ;; Step 5: Invalid-handle (#xDEADBEEF) negative checks on all 7 SVCs
    (emit-lit 6 #xDEADBEEF)
    (emit-mov-reg 1 6) (emit-swi #x06) (emit-mov-reg 2 0) (emit-str 2 11 #x34) (emit-chk-reg 2 err-inv-handle)
    (emit-mov-reg 1 6) (emit-swi #x0B) (emit-mov-reg 2 0) (emit-str 2 11 #x38) (emit-chk-reg 2 err-inv-handle)
    (emit-mov-reg 0 6) (emit-mov 1 #x20) (emit-swi #x0C) (emit-mov-reg 2 0) (emit-str 2 11 #x3C) (emit-chk-reg 2 err-inv-handle)
    (emit-mov-reg 1 6) (emit-swi #x0F) (emit-mov-reg 2 0) (emit-str 2 11 #x40) (emit-chk-reg 2 err-inv-handle)
    (emit-mov-reg 1 6) (emit-swi #x36) (emit-mov-reg 2 0) (emit-str 2 11 #x44) (emit-chk-reg 2 err-inv-handle)
    (emit-mov-reg 1 6) (emit-swi #x37) (emit-mov-reg 2 0) (emit-str 2 11 #x48) (emit-chk-reg 2 err-inv-handle)
    (emit-mov-reg 1 6) (emit-swi #x38) (emit-mov-reg 2 0) (emit-str 2 11 #x4C) (emit-chk-reg 2 err-inv-handle)

    ;; Step 6: Wait for Cores 1..3 workers to finish their SVCs (done_mask == #x0E)
    (emit-lit 7 work-st)
    (let ((w-done *emit-pc*))
      (declare (type u32 w-done))
      (emit-ldr 2 7 #x04)
      (emit-cmp-imm 2 #x0E)
      (emit-bne w-done))

    ;; Step 7: PXI SendSyncRequest to ARM9 Process9 (PRNG + AES-128-CTR round-trip + SHA-256)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)       ; PXI reply result == 0
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x50) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x88) (emit-str 2 11 #x54) (emit-chk-reg 2 exp-h0)
    ;; Verify PRNG[0..3], CT[0..3], decrypted PT[0..3] == PRNG[0..3], and SHA-256 H0..H7 in Core 0 TLS
    (emit-ldr 2 4 #x90) (emit-chk-reg 2 prng0)
    (emit-ldr 2 4 #x94) (emit-chk-reg 2 prng1)
    (emit-ldr 2 4 #x98) (emit-chk-reg 2 prng2)
    (emit-ldr 2 4 #x9C) (emit-chk-reg 2 prng3)
    (emit-ldr 2 4 #xA0) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #xA4) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 4 #xA8) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 4 #xAC) (emit-chk-reg 2 exp-ct3)
    (emit-ldr 2 4 #xB0) (emit-chk-reg 2 prng0)
    (emit-ldr 2 4 #xB4) (emit-chk-reg 2 prng1)
    (emit-ldr 2 4 #xB8) (emit-chk-reg 2 prng2)
    (emit-ldr 2 4 #xBC) (emit-chk-reg 2 prng3)
    (emit-ldr 2 4 #xC0) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #xC4) (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 4 #xC8) (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 4 #xCC) (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 4 #xD0) (emit-chk-reg 2 exp-h4)
    (emit-ldr 2 4 #xD4) (emit-chk-reg 2 exp-h5)
    (emit-ldr 2 4 #xD8) (emit-chk-reg 2 exp-h6)
    (emit-ldr 2 4 #xDC) (emit-chk-reg 2 exp-h7)

    ;; Final User mode check + park
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x58)                    ; user-log[0][0x58] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x5C)                    ; user-log[0][0x5C] = Core 0 on-CPU diff (0)
    (setq c0-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* a11-worker)
      (error "ARM11 Core 0 userland overflow"))

    ;; 7b) Cores 1..3 Worker Userland (Mode #x10) at a11-worker (#x1FF82800):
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

    ;; GetThreadPriority (initial #x30) + SetThreadPriority(#x18 + c*4) + GetThreadPriority readback
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x0B)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x0C)                    ; user-log[c][0x0C] = initial prio (#x30)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 init-prio)
    (emit-mov 9 #x18)
    (emit-add-lsl 9 9 5 2)                  ; r9 = #x18 + core_id * 4 (#x1C/#x20/#x24)
    (emit-lit 0 cur-thr-hdl) (emit-mov-reg 1 9)
    (emit-swi #x0C)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x0B)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x10)                    ; user-log[c][0x10] = updated prio (#x1C/#x20/#x24)
    (emit-chk-reg 2 0)
    (emit-chk-reg-reg 6 9)

    ;; GetProcessIdealProcessor (0) + GetThreadIdealProcessor (c)
    (emit-lit 1 cur-proc-hdl)
    (emit-swi #x06)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x14)                    ; user-log[c][0x14] = proc ideal cpu (0)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 0)
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x0F)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x18)                    ; user-log[c][0x18] = thread ideal cpu (c)
    (emit-chk-reg 2 0)
    (emit-chk-reg-reg 6 5)

    ;; GetProcessIdOfThread (#x2A) + GetThreadId (#x100 + c) + GetResourceLimit (#x00080001)
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x36)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x1C)                    ; user-log[c][0x1C] = proc_id (#x2A)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 proc-id)
    (emit-lit 1 cur-thr-hdl)
    (emit-swi #x37)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x20)                    ; user-log[c][0x20] = tid (#x100 + c)
    (emit-chk-reg 2 0)
    (emit-lit 9 tid-base) (emit-add-reg 9 9 5)
    (emit-chk-reg-reg 6 9)
    (emit-lit 1 cur-proc-hdl)
    (emit-swi #x38)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)
    (emit-str 6 11 #x24)                    ; user-log[c][0x24] = reslim_hdl (#x00080001)
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 reslim-hdl)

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
    (emit-str 2 11 #x28)                    ; user-log[c][0x28] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x2C)                    ; user-log[c][0x2C] = worker on-CPU diff (0)
    (setq wk-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #xC00))
      (error "ARM11 worker userland overflow"))
    (when (> *emit-lit* (+ a11-user #xFF8))
      (error "ARM11 userland literal pool overflow"))

    ;; 8) Assemble ARM946E-S Process9 Live Hardware PRNG + AES-128-CTR Round-Trip + SHA-256 at #x08000000
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x800))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 controller
    (emit-lit 11 p9-log)                    ; r11 = p9-log
    ;; Woken from initial WFI on IRQ9 #12 (PXI_SYNC11)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xD3
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xD3
    (emit-chk-reg 2 #xD3)
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x08)  (emit-chk-reg 2 #x00030133)
    (emit-ldr 6 4 #x0C)  (emit-str 6 11 #x0C)  (emit-chk-reg 6 fcram-prng) ; r6  = fcram-prng
    (emit-ldr 9 4 #x0C)  (emit-str 9 11 #x10)  (emit-chk-reg 9 fcram-ct)   ; r9  = fcram-ct
    (emit-ldr 12 4 #x0C) (emit-str 12 11 #x14) (emit-chk-reg 12 sha-out)   ; r12 = sha-out

    ;; 8a) Live Hardware PRNG Read (#x10011000) -> 16-byte nonce/block at fcram-prng[0x00..0x0C]
    (emit-lit 5 #x10011000)                 ; r5 = PRNG hardware base
    (emit-ldr 2 5 #x00) (emit-str 2 6 #x00) (emit-chk-reg 2 prng0)
    (emit-ldr 2 5 #x00) (emit-str 2 6 #x04) (emit-chk-reg 2 prng1)
    (emit-ldr 2 5 #x00) (emit-str 2 6 #x08) (emit-chk-reg 2 prng2)
    (emit-ldr 2 5 #x00) (emit-str 2 6 #x0C) (emit-chk-reg 2 prng3)

    ;; 8b) Hardware AES-128-CTR ENCRYPT (#x10009000, mode 2, IRQ9 #15): fcram-prng -> fcram-ct
    (emit-lit 5 #x10009000)                 ; r5 = AES engine base
    (emit-lit 0 #x00009111)                 ; KEYSEL=#x11 | KEYCNT=(#x80 | #x11)
    (emit-str 0 5 #x10)
    (emit-lit 0 aes-k0)   (emit-str 0 5 #x100)
    (emit-lit 0 aes-k1)   (emit-str 0 5 #x100)
    (emit-lit 0 aes-k2)   (emit-str 0 5 #x100)
    (emit-lit 0 aes-k3)   (emit-str 0 5 #x100)
    (emit-lit 0 aes-ctr0) (emit-str 0 5 #x20)
    (emit-lit 0 aes-ctr1) (emit-str 0 5 #x24)
    (emit-lit 0 aes-ctr2) (emit-str 0 5 #x28)
    (emit-lit 0 aes-ctr3) (emit-str 0 5 #x2C)
    (emit-lit 0 #x00010000)                 ; AES_BLKCNT = 1 block
    (emit-str 0 5 #x04)
    (emit-lit 0 #xD0C00C00)                 ; START | IRQ_EN | MODE=2 (CTR) | IN_BE | OUT_BE | FLUSH
    (emit-str 0 5 #x00)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 #x08))                  ; feed PRNG[0..3] -> AES_WRFIFO
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-str 3 11 #x18)                    ; p9-log[0x18] = #x00008000 (AES enc IRQ9 #15)
    (emit-chk-reg 3 #x00008000)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x00) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x04) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x08) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x0C) (emit-chk-reg 2 exp-ct3)
    ;; Verify hardware 128-bit CTR counter incremented (#x0B0C0D0E -> #x0B0C0D0F)
    (emit-ldr 2 5 #x2C)
    (emit-str 2 11 #x1C)                    ; p9-log[0x1C] = post-enc AES_CTR[3] (#x0B0C0D0F)
    (emit-chk-reg 2 aes-ctr3-inc)

    ;; 8c) Hardware AES-128-CTR DECRYPT ROUND-TRIP (#x10009000, mode 2, IRQ9 #15): fcram-ct -> fcram-prng+0x10
    (emit-lit 0 aes-ctr0) (emit-str 0 5 #x20)
    (emit-lit 0 aes-ctr1) (emit-str 0 5 #x24)
    (emit-lit 0 aes-ctr2) (emit-str 0 5 #x28)
    (emit-lit 0 aes-ctr3) (emit-str 0 5 #x2C)
    (emit-lit 0 #x00010000)                 ; AES_BLKCNT = 1 block
    (emit-str 0 5 #x04)
    (emit-lit 0 #xD0C00C00)                 ; START | IRQ_EN | MODE=2 (CTR) | IN_BE | OUT_BE | FLUSH
    (emit-str 0 5 #x00)
    (dotimes (i 4)
      (emit-ldr 2 9 (* i 4))
      (emit-str 2 5 #x08))                  ; feed CT[0..3] -> AES_WRFIFO
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-str 3 11 #x20)                    ; p9-log[0x20] = #x00008000 (AES dec IRQ9 #15)
    (emit-chk-reg 3 #x00008000)
    (emit-ldr 2 5 #x0C) (emit-str 2 6 #x10) (emit-chk-reg 2 prng0)
    (emit-ldr 2 5 #x0C) (emit-str 2 6 #x14) (emit-chk-reg 2 prng1)
    (emit-ldr 2 5 #x0C) (emit-str 2 6 #x18) (emit-chk-reg 2 prng2)
    (emit-ldr 2 5 #x0C) (emit-str 2 6 #x1C) (emit-chk-reg 2 prng3)

    ;; 8d) Hardware SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21) over CT[0..3] (16 BE bytes)
    (emit-lit 5 #x1000A000)                 ; r5 = ARM9 SHA base
    (emit-mov 0 #x0D)                       ; INIT | IRQ_EN | OUT_BE | MODE=0 (SHA-256)
    (emit-str 0 5 #x00)
    (dotimes (i 4)
      (emit-ldr 2 9 (* i 4))
      (emit-lsr-imm 1 2 24) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 16) (emit-strb 1 5 #x80)
      (emit-lsr-imm 1 2 8)  (emit-strb 1 5 #x80)
      (emit-strb 2 5 #x80))
    (emit-mov 0 #x0E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=0 -> IRQ9 #21
    (emit-str 0 5 #x00)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000 (bit 21)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-str 3 11 #x24)                    ; p9-log[0x24] = #x00200000 (SHA IRQ9 #21)
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 5 #x04)                     ; SHA_BLKCNT -> 1
    (emit-str 2 11 #x28)                    ; p9-log[0x28] = 1
    (emit-chk-reg 2 1)
    ;; Store SHA-256 H0..H7 to FCRAM sha-out and p9-log[0x2C..0x48]
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (emit-str 2 12 (* i 4))
      (emit-str 2 11 (+ #x2C (* i 4))))
    (emit-ldr 2 5 #x40)
    (emit-chk-reg 2 exp-h0)
    (emit-str 8 11 #x4C)                    ; p9-log[0x4C] = Process9 on-CPU diff (0)

    ;; Reply (result=r8, ct0, sha256_h0) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x9D)
    (emit-ldr 6 9 #x00)                     ; r6 = ct0
    (emit-ldr 7 12 #x00)                    ; r7 = sha256_h0
    (emit-str 8 4 #x08)
    (emit-str 6 4 #x08)
    (emit-str 7 4 #x08)
    (emit-lit 1 #xA0009D00)                 ; IRQ_EN | GIC SPI #x50 | sync #x9D
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x800))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #xE00))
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

    ;; 12) Verify Kernel SVC Telemetry Log & PXI Confirmation
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000006)    ; SVC #0x06 GetProcessIdealProcessor
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) #x0000000B)    ; SVC #0x0B GetThreadPriority
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) #x0000000C)    ; SVC #0x0C SetThreadPriority
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) #x0000000F)    ; SVC #0x0F GetThreadIdealProcessor
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) #x00000036)    ; SVC #0x36 GetProcessIdOfThread
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) #x00000037)    ; SVC #0x37 GetThreadId
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) #x00000038)    ; SVC #0x38 GetResourceLimit
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) err-inv-handle) ; ERR_INVALID_HANDLE
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) err-out-range) ; ERR_OUT_OF_RANGE
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)    ; PXI_SYNC9 GIC SPI #x50
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x64)) #x0000009D)    ; PXI_SYNC11 byte #x9D
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x68)) 1)             ; pxi_count == 1

    ;; 13) Verify Quad-ARM11 Kernel Thread/Process Table & Worker Completion
    (check-eq 30 (lle-phys-read32 0 (+ thr-tbl #x00)) 0)              ; thr-tbl.spin == 0
    (check-eq 31 (lle-phys-read32 0 (+ thr-tbl #x04)) 4)              ; prio_set_count == 4
    (check-eq 32 (lle-phys-read32 0 (+ thr-tbl #x08)) #x0F)           ; prio_set_mask == #x0F (all 4 cores)
    (check-eq 33 (lle-phys-read32 0 (+ thr-tbl #x0C)) 1)              ; prio_oor_count == 1
    (check-eq 34 (lle-phys-read32 0 (+ thr-tbl #x10)) 7)              ; inv_hdl_count == 7
    (check-eq 35 (lle-phys-read32 0 (+ thr-tbl #x20)) #x18)           ; Core 0 final prio == #x18
    (check-eq 36 (lle-phys-read32 0 (+ thr-tbl #x24)) #x1C)           ; Core 1 final prio == #x1C
    (check-eq 37 (lle-phys-read32 0 (+ thr-tbl #x28)) #x20)           ; Core 2 final prio == #x20
    (check-eq 38 (lle-phys-read32 0 (+ thr-tbl #x2C)) #x24)           ; Core 3 final prio == #x24
    (check-eq 39 (lle-phys-read32 0 (+ work-st #x00)) 0)              ; work-st.spin == 0
    (check-eq 40 (lle-phys-read32 0 (+ work-st #x04)) #x0E)           ; done_mask == bits 1..3
    (check-eq 41 (lle-phys-read32 0 (+ work-st #x08)) 3)              ; done_count == 3

    ;; 14) Verify Core 0 Userland Telemetry
    (check-eq 42 (lle-phys-read32 0 (+ user-log #x00)) 0)             ; core 0
    (check-eq 43 (lle-phys-read32 0 (+ user-log #x04)) #x10)          ; initial User mode #x10
    (check-eq 44 (lle-phys-read32 0 (+ user-log #x08)) tls-base)      ; TPIDRURO
    (check-eq 45 (lle-phys-read32 0 (+ user-log #x0C)) init-prio)     ; initial prio (#x30)
    (check-eq 46 (lle-phys-read32 0 (+ user-log #x10)) 0)             ; SetThreadPriority rc
    (check-eq 47 (lle-phys-read32 0 (+ user-log #x14)) #x18)          ; updated prio (#x18)
    (check-eq 48 (lle-phys-read32 0 (+ user-log #x18)) err-out-range) ; bounds rejection rc
    (check-eq 49 (lle-phys-read32 0 (+ user-log #x1C)) #x18)          ; prio preserved (#x18)
    (check-eq 50 (lle-phys-read32 0 (+ user-log #x20)) 0)             ; GetProcessIdealProcessor
    (check-eq 51 (lle-phys-read32 0 (+ user-log #x24)) 0)             ; GetThreadIdealProcessor
    (check-eq 52 (lle-phys-read32 0 (+ user-log #x28)) proc-id)       ; GetProcessIdOfThread
    (check-eq 53 (lle-phys-read32 0 (+ user-log #x2C)) tid-base)      ; GetThreadId (#x100)
    (check-eq 54 (lle-phys-read32 0 (+ user-log #x30)) reslim-hdl)    ; GetResourceLimit
    (check-eq 55 (lle-phys-read32 0 (+ user-log #x34)) err-inv-handle) ; #x06 invalid handle
    (check-eq 56 (lle-phys-read32 0 (+ user-log #x38)) err-inv-handle) ; #x0B invalid handle
    (check-eq 57 (lle-phys-read32 0 (+ user-log #x3C)) err-inv-handle) ; #x0C invalid handle
    (check-eq 58 (lle-phys-read32 0 (+ user-log #x40)) err-inv-handle) ; #x0F invalid handle
    (check-eq 59 (lle-phys-read32 0 (+ user-log #x44)) err-inv-handle) ; #x36 invalid handle
    (check-eq 60 (lle-phys-read32 0 (+ user-log #x48)) err-inv-handle) ; #x37 invalid handle
    (check-eq 61 (lle-phys-read32 0 (+ user-log #x4C)) err-inv-handle) ; #x38 invalid handle
    (check-eq 62 (lle-phys-read32 0 (+ user-log #x50)) exp-ct0)       ; PXI reply ct0
    (check-eq 63 (lle-phys-read32 0 (+ user-log #x54)) exp-h0)        ; PXI reply SHA-256 H0
    (check-eq 64 (lle-phys-read32 0 (+ user-log #x58)) #x10)          ; final User mode #x10
    (check-eq 65 (lle-phys-read32 0 (+ user-log #x5C)) 0)             ; Core 0 on-CPU diff == 0

    ;; 15) Verify Cores 1..3 Worker Userland Telemetry (12 checks x 3 = 36 checks: #66..#101)
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (epri (+ #x18 (* c 4)))
             (etid (+ tid-base c))
             (base (+ 66 (* i 12))))
        (declare (type u32 c ul etls epri etid base))
        (check-eq (+ base 0)  (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1)  (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2)  (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3)  (lle-phys-read32 0 (+ ul #x0C)) init-prio)
        (check-eq (+ base 4)  (lle-phys-read32 0 (+ ul #x10)) epri)
        (check-eq (+ base 5)  (lle-phys-read32 0 (+ ul #x14)) 0)
        (check-eq (+ base 6)  (lle-phys-read32 0 (+ ul #x18)) c)
        (check-eq (+ base 7)  (lle-phys-read32 0 (+ ul #x1C)) proc-id)
        (check-eq (+ base 8)  (lle-phys-read32 0 (+ ul #x20)) etid)
        (check-eq (+ base 9)  (lle-phys-read32 0 (+ ul #x24)) reslim-hdl)
        (check-eq (+ base 10) (lle-phys-read32 0 (+ ul #x28)) #x10)
        (check-eq (+ base 11) (lle-phys-read32 0 (+ ul #x2C)) 0)))

    ;; 16) Verify ARM9 Process9 Telemetry, Hardware PRNG[0..3], AES-128-CTR CT[0..3],
    ;;     Decrypted PT[0..3] == PRNG[0..3], and SHA-256 H0..H7 (#102..#133)
    (check-eq 102 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)     ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 103 (lle-phys-read32 1 (+ p9-log #x04)) #x000000D3)     ; PXI_SYNC9 byte #xD3
    (check-eq 104 (lle-phys-read32 1 (+ p9-log #x08)) #x00030133)     ; cmd
    (check-eq 105 (lle-phys-read32 1 (+ p9-log #x0C)) fcram-prng)     ; fcram-prng (#x20016000)
    (check-eq 106 (lle-phys-read32 1 (+ p9-log #x10)) fcram-ct)       ; fcram-ct   (#x20017000)
    (check-eq 107 (lle-phys-read32 1 (+ p9-log #x14)) sha-out)        ; sha-out    (#x20017400)
    (check-eq 108 (lle-phys-read32 1 (+ p9-log #x18)) #x00008000)     ; AES-128-CTR enc IRQ9 #15
    (check-eq 109 (lle-phys-read32 1 (+ p9-log #x1C)) aes-ctr3-inc)   ; post-enc AES_CTR[3] (#x0B0C0D0F)
    (check-eq 110 (lle-phys-read32 1 (+ p9-log #x20)) #x00008000)     ; AES-128-CTR dec IRQ9 #15
    (check-eq 111 (lle-phys-read32 1 (+ p9-log #x24)) #x00200000)     ; SHA-256 IRQ9 #21
    (check-eq 112 (lle-phys-read32 1 (+ p9-log #x28)) 1)              ; SHA_BLKCNT == 1
    (check-eq 113 (lle-phys-read32 1 (+ p9-log #x4C)) 0)              ; Process9 on-CPU diff == 0
    (check-eq 114 (lle-phys-read32 0 (+ fcram-prng #x00)) prng0)
    (check-eq 115 (lle-phys-read32 0 (+ fcram-prng #x04)) prng1)
    (check-eq 116 (lle-phys-read32 0 (+ fcram-prng #x08)) prng2)
    (check-eq 117 (lle-phys-read32 0 (+ fcram-prng #x0C)) prng3)
    (check-eq 118 (lle-phys-read32 0 (+ fcram-ct   #x00)) exp-ct0)
    (check-eq 119 (lle-phys-read32 0 (+ fcram-ct   #x04)) exp-ct1)
    (check-eq 120 (lle-phys-read32 0 (+ fcram-ct   #x08)) exp-ct2)
    (check-eq 121 (lle-phys-read32 0 (+ fcram-ct   #x0C)) exp-ct3)
    (check-eq 122 (lle-phys-read32 0 (+ fcram-prng #x10)) prng0)      ; decrypted PT[0] == PRNG[0]
    (check-eq 123 (lle-phys-read32 0 (+ fcram-prng #x14)) prng1)      ; decrypted PT[1] == PRNG[1]
    (check-eq 124 (lle-phys-read32 0 (+ fcram-prng #x18)) prng2)      ; decrypted PT[2] == PRNG[2]
    (check-eq 125 (lle-phys-read32 0 (+ fcram-prng #x1C)) prng3)      ; decrypted PT[3] == PRNG[3]
    (check-eq 126 (lle-phys-read32 0 (+ sha-out    #x00)) exp-h0)
    (check-eq 127 (lle-phys-read32 0 (+ sha-out    #x04)) exp-h1)
    (check-eq 128 (lle-phys-read32 0 (+ sha-out    #x08)) exp-h2)
    (check-eq 129 (lle-phys-read32 0 (+ sha-out    #x0C)) exp-h3)
    (check-eq 130 (lle-phys-read32 0 (+ sha-out    #x10)) exp-h4)
    (check-eq 131 (lle-phys-read32 0 (+ sha-out    #x14)) exp-h5)
    (check-eq 132 (lle-phys-read32 0 (+ sha-out    #x18)) exp-h6)
    (check-eq 133 (lle-phys-read32 0 (+ sha-out    #x1C)) exp-h7)

    ;; 17) Verify Clean Final Hardware State across all 5 CPUs (#134..#145)
    (check-eq 134 *lle-fault* 0)
    (check-eq 135 (arm-irq-line *arm11-0*) 0)
    (check-eq 136 (arm-irq-line *arm11-1*) 0)
    (check-eq 137 (arm-irq-line *arm11-2*) 0)
    (check-eq 138 (arm-irq-line *arm11-3*) 0)
    (check-eq 139 (arm-irq-line *arm9*)    0)
    (check-eq 140 (lle-phys-read32 1 #x10001004) 0)                   ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 141 c) (lle-phys-read32 0 #x17E0010C) 1023))       ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 145 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-prio-idealproc-prng-aesctr-batch133)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_prio_idealproc_prng_aesctr_batch133 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_prio_idealproc_prng_aesctr_batch133: PASS")
  nil)

(main)
