;;;; live_native_firm_quad_arm11_sysinfo_clearevt_cbc_rt_batch128.lisp - 3DS (CTR) LLE Batch 128:
;;;;   Live NATIVE_FIRM Quad-ARM11 Event Clear/Timeout (SVC #0x17/#0x18/#0x19/#0x24/#0x23) +
;;;;   Introspection SVCs (SVC #0x2B GetSystemInfo, SVC #0x2C GetProcessInfo,
;;;;   SVC #0x2E GetThreadInfo) + SVC #0x3B GetThreadContext Pause/Resume +
;;;;   ARM9 Process9 Live Hardware AES-128-CBC Encrypt -> Decrypt Round-Trip (#x10009000,
;;;;   mode 5 -> mode 4, IRQ9 #15) + Hardware SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21)
;;;;   over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC #x17E AP=1 Kernel-only 1 MiB Sections;
;;;;        HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 #xFFF -> L2 #xF0 AP=1; User plaintext
;;;;        buffer VA #x00104000 -> PA #x20008000 via L1 #x001 -> L2 #x04 AP=3 XN=1) +
;;;;        SCTLR M=1, V=1 (HIVECS) + per-core TPIDRURO TLS, then drop to User mode (#x10).
;;;;   2) Introspection SVCs (SVC #0x2B / #0x2C / #0x2E):
;;;;      - Core 0 queries SVC #0x2B GetSystemInfo (used FCRAM #x00400000, total FCRAM #x08000000,
;;;;        invalid type -> ERR_NOT_IMPLEMENTED #xD8C007F2), SVC #0x2C GetProcessInfo (private
;;;;        memory #x00100000, live open handle count 4 -> 5 -> 4, invalid type -> #xD8C007F2),
;;;;        and all 4 cores query SVC #0x2E GetThreadInfo (distinct TLS base #x1FF81000 + core*#x100,
;;;;        ideal core 0..3, invalid type -> #xD8C007F2).
;;;;   3) Event Signal -> Wait -> Clear -> Timeout + GetThreadContext Pause/Resume (Quad-ARM11):
;;;;      - Core 0 creates Event #x000E0001 (SVC #0x17), verifies handle count == 5, signals it
;;;;        (SVC #0x18), verifies immediate SVC #0x24 WaitSynchronization1 -> 0, clears it via
;;;;        SVC #0x19 ClearEvent, verifies non-blocking SVC #0x24 (timeout=0) -> ERR_TIMEOUT
;;;;        (#x09401BFE), then releases Cores 1..3 to park in blocking SVC #0x24 WFI (wait_mask=#x0E).
;;;;      - While Cores 1..3 are paused in WFI, Core 0 inspects Core 1's saved context via
;;;;        SVC #0x3B GetThreadContext(#x00040001) -> state=1 (PAUSED), TLS=#x1FF81100, core=1,
;;;;        CPSR=#x10, then re-signals Event #x000E0001 (SVC #0x18) -> wakes Cores 1..3 via GIC
;;;;        SGI #4 (#x000E0004). After Cores 1..3 resume and complete (done_mask=#x0E), Core 0
;;;;        re-inspects Core 1 via SVC #0x3B -> state=2 (RESUMED), verifies invalid handle ->
;;;;        ERR_INVALID_HANDLE (#xD8E007F7), closes Event #x000E0001 (SVC #0x23), and verifies
;;;;        handle count returns to 4.
;;;;   4) ARM9 Process9 Live Hardware AES-128-CBC Encrypt -> Decrypt Round-Trip + SHA-256 over PXI:
;;;;      - Core 0 writes a 16-byte plaintext ("R128" + 3 deterministic words) into FCRAM #x20008000
;;;;        (via VA #x00104000) and sends PXI11->9 (IRQ9 #12, sync #xC8) to ARM9 Process9.
;;;;      - ARM9 Process9 runs hardware AES-128-CBC encrypt (#x10009000, mode 5, IRQ9 #15) ->
;;;;        stores ct0..ct3 to FCRAM #x20009000; reloads the SAME IV and runs hardware AES-128-CBC
;;;;        decrypt (#x10009000, mode 4, IRQ9 #15) over ct0..ct3 -> stores dec0..dec3 to FCRAM
;;;;        #x20009100 (proving dec0..dec3 == pt0..pt3 bit-for-bit); hashes ct0..ct3 with hardware
;;;;        SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21, BLKCNT=1) -> stores H0..H7 to FCRAM
;;;;        #x20009400; and replies (0, ct0, dec0) over PXI9->11 (GIC SPI #x50, sync #x98).
;;;;      - Core 0 verifies exact Python-verified ct0..ct3, dec0..dec3 == pt0..pt3, and H0..H7
;;;;        in User mode (#x10) and parks cleanly.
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

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-sub-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-bic (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

;;; ---- Main Batch 128 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-sysinfo-clearevt-cbc-rt-batch128 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)
         (l2-usr          #x20005000)       ; L2 table for L1 #x001 (VA #x00104000 -> PA #x20008000)
         ;; FCRAM Process9 buffers (plaintext, AES-CBC ciphertext, AES-CBC decrypted, SHA-256)
         (fcram-pt        #x20008000)       ; 16-byte plaintext buffer (User RW via pt-va)
         (pt-va           #x00104000)       ; User-mapped VA for fcram-pt (L1 #x001, L2 #x04)
         (pt-pte          (logior fcram-pt #x33)) ; AP=3 User+Kernel RW + XN=1 Small Page
         (fcram-ct        #x20009000)       ; 16-byte AES-128-CBC ciphertext ct0..ct3 (AP=1)
         (fcram-dec       #x20009100)       ; 16-byte AES-128-CBC decrypted dec0..dec3 (AP=1)
         (sha-out         #x20009400)       ; 32-byte SHA-256(ct) digest H0..H7 (AP=1)
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Per-core SP_usr = user-sp0 + (core+1)*#x100
         (a11-user        #x1FF82000)       ; Core 0 main (#x1FF82000) + Cores 1..3 worker (#x1FF82700)
         (a11-worker      (+ a11-user #x700))
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log
         (evt-obj         #x1FF83200)       ; Kernel Event object (signaled, clear, timeout, wait_mask)
         (sys-tbl         #x1FF83280)       ; Kernel System/Process/Thread introspection table
         (evt-work        #x1FF83300)       ; Shared worker completion mask + count + sig_sum
         (thr-ctx         #x1FF83400)       ; Per-core saved thread context table (#x20B x 4)
         (ctx-out         #x1FF83500)       ; Userland GetThreadContext output buffer (5 words)
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000 (AP=1)
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 AES-128-CBC round-trip + SHA-256 PXI service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Handle / Error / Introspection constants
         (evt-hdl0        #x000E0001)       ; Event handle (SVC #0x17 CreateEvent)
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (thr-hdl-base    #x00040000)       ; Thread handle base (#x00040001..#x00040003)
         (thr-hdl1        #x00040001)       ; Core 1 thread handle for SVC #0x3B GetThreadContext
         (thr-hdl-inv     #x00040009)       ; Invalid thread handle for negative SVC #0x3B check
         (thr-cur         #xFFFF8000)       ; Current thread pseudo-handle (SVC #0x2E)
         (proc-cur        #xFFFF8001)       ; Current process pseudo-handle (SVC #0x2C)
         (err-timeout     #x09401BFE)       ; ERR_TIMEOUT (non-blocking WaitSynchronization1)
         (err-not-impl    #xD8C007F2)       ; ERR_NOT_IMPLEMENTED (invalid info type)
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         (fcram-used      #x00400000)       ; GetSystemInfo(0): used FCRAM = 4 MiB
         (fcram-total     #x08000000)       ; GetSystemInfo(1): total FCRAM = 128 MiB
         (proc-priv-mem   #x00100000)       ; GetProcessInfo(0): private memory = 1 MiB
         ;; Plaintext ("R128" + 3 deterministic words), NIST FIPS-197 AES-128 key (slot #x11) & CBC IV:
         ;;   pt  = #x52313238 #x12801122 #x12803344 #x12805566
         ;;   key = #x2B7E1516 #x28AED2A6 #xABF71588 #x09CF4F3C
         ;;   iv  = #x00010203 #x04050607 #x08090A0B #x0C0D0E0F
         ;;   Python-verified AES-128-CBC(key, iv, pt):
         ;;     ct = #x8B62C979 #x8BE4D253 #x6CAF2D84 #x66401905
         ;;   Python-verified SHA-256(ct):
         ;;     H0..H7 = #x0E0BAD0D #xE8EB9B6B #x78CAE9B6 #xA2B556C4
         ;;              #x671120F7 #x700DFC13 #xCF8E2643 #xC045CAD6
         (pt0             #x52313238)
         (pt1             #x12801122)
         (pt2             #x12803344)
         (pt3             #x12805566)
         (aes-k0          #x2B7E1516)
         (aes-k1          #x28AED2A6)
         (aes-k2          #xABF71588)
         (aes-k3          #x09CF4F3C)
         (aes-iv0         #x00010203)
         (aes-iv1         #x04050607)
         (aes-iv2         #x08090A0B)
         (aes-iv3         #x0C0D0E0F)
         (exp-ct0         #x8B62C979)
         (exp-ct1         #x8BE4D253)
         (exp-ct2         #x6CAF2D84)
         (exp-ct3         #x66401905)
         (exp-h0          #x0E0BAD0D)
         (exp-h1          #xE8EB9B6B)
         (exp-h2          #x78CAE9B6)
         (exp-h3          #xA2B556C4)
         (exp-h4          #x671120F7)
         (exp-h5          #x700DFC13)
         (exp-h6          #xCF8E2643)
         (exp-h7          #xC045CAD6)
         ;; Assembly-time park PCs
         (a11-park0       0)
         (a11-park-w      0)
         (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec l2-usr fcram-pt pt-va pt-pte fcram-ct fcram-dec sha-out
                   a11-kern tls-base user-sp0 a11-user a11-worker
                   kern-log evt-obj sys-tbl evt-work thr-ctx ctx-out user-log svc-sp0 hivecs-pa
                   p9-entry p9-log
                   evt-hdl0 pxi-handle thr-hdl-base thr-hdl1 thr-hdl-inv thr-cur proc-cur
                   err-timeout err-not-impl err-inv-handle fcram-used fcram-total proc-priv-mem
                   pt0 pt1 pt2 pt3
                   aes-k0 aes-k1 aes-k2 aes-k3 aes-iv0 aes-iv1 aes-iv2 aes-iv3
                   exp-ct0 exp-ct1 exp-ct2 exp-ct3
                   exp-h0 exp-h1 exp-h2 exp-h3 exp-h4 exp-h5 exp-h6 exp-h7
                   a11-park0 a11-park-w a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9)
    ;;    - Cores 1..3: GIC SGI #4 (Event signaled wakeup)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 4 1)
    (gic-enable-core-id 4 2)
    (gic-enable-core-id 4 3)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11, #15 = AES, #21 = SHA) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, FCRAM buffers, TLS, kernel tables, and logs
    (lle-zero-range ttbr0 #x6000)
    (lle-zero-range fcram-pt #x1000)
    (lle-zero-range fcram-ct #x1000)
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ evt-obj  (* i 4)) 0)
      (lle-phys-write32 0 (+ evt-work (* i 4)) 0)
      (lle-phys-write32 0 (+ thr-ctx  (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 32)
      (lle-phys-write32 0 (+ ctx-out  (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))

    ;; Seed System / Process Introspection Table
    (lle-phys-write32 0 (+ sys-tbl #x00) fcram-used)    ; mem_used = #x00400000
    (lle-phys-write32 0 (+ sys-tbl #x04) fcram-total)   ; mem_total = #x08000000
    (lle-phys-write32 0 (+ sys-tbl #x08) proc-priv-mem) ; proc_priv_mem = #x00100000
    (lle-phys-write32 0 (+ sys-tbl #x0C) 4)             ; initial proc_handle_count = 4

    ;; 4) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM): AP=1 Kernel-only 1 MiB Section (#x20000402)
    ;;    - #x101 (PXI11): AP=1 Kernel-only 1 MiB Section (#x10100402)
    ;;    - #x17E (GIC):   AP=1 Kernel-only 1 MiB Section (#x17E00402)
    ;;    - #xFFF -> l2-vec -> #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    ;;    - #x001 -> l2-usr -> #x04: VA #x00104000 -> PA #x20008000 (AP=3 RW + XN=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #x001 2)) (logior l2-usr 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))
    (lle-phys-write32 0 (+ l2-usr (ash #x04 2)) pt-pte)

    ;; 5) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handlers at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xC80))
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
    (emit-cmp-imm 4 #x17)
    (emit-beq (+ hivecs-pa #x120))          ; SVC #0x17 -> CreateEvent
    (emit-cmp-imm 4 #x18)
    (emit-beq (+ hivecs-pa #x1C0))          ; SVC #0x18 -> SignalEvent
    (emit-cmp-imm 4 #x19)
    (emit-beq (+ hivecs-pa #x2A0))          ; SVC #0x19 -> ClearEvent
    (emit-cmp-imm 4 #x24)
    (emit-beq (+ hivecs-pa #x360))          ; SVC #0x24 -> WaitSynchronization1
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x540))          ; SVC #0x23 -> CloseHandle
    (emit-cmp-imm 4 #x2B)
    (emit-beq (+ hivecs-pa #x600))          ; SVC #0x2B -> GetSystemInfo
    (emit-cmp-imm 4 #x2C)
    (emit-beq (+ hivecs-pa #x6C0))          ; SVC #0x2C -> GetProcessInfo
    (emit-cmp-imm 4 #x2E)
    (emit-beq (+ hivecs-pa #x7A0))          ; SVC #0x2E -> GetThreadInfo
    (emit-cmp-imm 4 #x3B)
    (emit-beq (+ hivecs-pa #x8A0))          ; SVC #0x3B -> GetThreadContext
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x9A0))          ; SVC #0x32 -> SendSyncRequest (PXI)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x120))
      (error "SVC dispatcher overflow"))

    ;; 5b) SVC #0x17 (CreateEvent) at +0x120:
    ;;     r1 = reset_type (1=sticky) -> creates Event #x000E0001, increments proc_handle_count
    ;;     (4 -> 5), returns r0=0, r1=#x000E0001.
    (setq *emit-pc* (+ hivecs-pa #x120))
    (emit-lit 8 evt-obj)
    (emit-lit 6 evt-hdl0)
    (emit-str 6 8 #x00)                     ; evt.hdl = #x000E0001
    (emit-mov 2 0)
    (emit-str 2 8 #x08)                     ; evt.signaled = 0
    (emit-str 1 8 #x0C)                     ; evt.reset_type = r1 (1)
    (emit-mov 3 1)
    (emit-dmb-reg 2)
    (emit-str 3 8 #x04)                     ; evt.valid = 1
    (emit-dmb-reg 2)
    ;; Increment proc_handle_count (sys-tbl + #x0C: 4 -> 5)
    (emit-lit 7 sys-tbl)
    (emit-ldr 2 7 #x0C)
    (emit-add-imm 2 2 1)
    (emit-str 2 7 #x0C)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x17
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = #x000E0001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1C0))
      (error "SVC #0x17 handler overflow"))

    ;; 5c) SVC #0x18 (SignalEvent) at +0x1C0:
    ;;     r0 = handle (#x000E0001). Sets signaled=1, sig_count++; fires GIC SGI #4 (#x000E0004)
    ;;     only when evt.wait_mask != 0 (no spurious SGI before Cores 1..3 enter WFI).
    (setq *emit-pc* (+ hivecs-pa #x1C0))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x04)                     ; evt.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x280))
    (emit-ldr 2 8 #x00)                     ; evt.hdl
    (emit-cmp-reg 0 2)
    (emit-bne (+ hivecs-pa #x280))
    (emit-add-imm 6 8 #x30)                 ; r6 = &evt.lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6)
      (emit-cmp-imm 2 0)
      (emit-bne spin)
      (emit-mov 3 1)
      (emit-strex 2 3 6)
      (emit-cmp-imm 2 0)
      (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x08)                     ; evt.signaled = 1
    (emit-ldr 3 8 #x10)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x10)                     ; evt.sig_count++
    (emit-ldr 7 8 #x2C)                     ; r7 = evt.wait_mask
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-str 4 11 #x08)                    ; kern-log[0x08] = #x18
    (emit-str 0 11 #x0C)                    ; kern-log[0x0C] = #x000E0001
    ;; If wait_mask != 0, fire GIC SGI #4 (#x000E0004) to wake Cores 1..3
    (emit-cmp-imm 7 0)
    (emit-beq (+ hivecs-pa #x26C))
    (emit-ldr 3 8 #x20)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x20)                     ; evt.sgi4_count++
    (emit-lit 6 #x17E01F00)
    (emit-lit 7 #x000E0004)
    (emit-str 7 6 #x00)                     ; GICD_SGIR = #x000E0004
    (emit-str 7 11 #x1C)                    ; kern-log[0x1C] = #x000E0004
    (when (> *emit-pc* (+ hivecs-pa #x26C))
      (error "SVC #0x18 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x26C))
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x280))
      (error "SVC #0x18 return overflow"))
    (setq *emit-pc* (+ hivecs-pa #x280))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x2A0))
      (error "SVC #0x18 handler overflow"))

    ;; 5d) SVC #0x19 (ClearEvent) at +0x2A0:
    ;;     r0 = handle (#x000E0001). Clears evt.signaled = 0, increments clear_count++, returns 0.
    (setq *emit-pc* (+ hivecs-pa #x2A0))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x04)                     ; evt.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x340))
    (emit-ldr 2 8 #x00)                     ; evt.hdl
    (emit-cmp-reg 0 2)
    (emit-bne (+ hivecs-pa #x340))
    (emit-add-imm 6 8 #x30)                 ; r6 = &evt.lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6)
      (emit-cmp-imm 2 0)
      (emit-bne spin)
      (emit-mov 3 1)
      (emit-strex 2 3 6)
      (emit-cmp-imm 2 0)
      (emit-bne spin))
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 8 #x08)                     ; evt.signaled = 0
    (emit-ldr 3 8 #x14)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x14)                     ; evt.clear_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-str 4 11 #x10)                    ; kern-log[0x10] = #x19
    (emit-str 0 11 #x14)                    ; kern-log[0x14] = #x000E0001
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x340))
      (error "SVC #0x19 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x340))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x360))
      (error "SVC #0x19 handler overflow"))

    ;; 5e) SVC #0x24 (WaitSynchronization1) at +0x360:
    ;;     r0 = handle (#x000E0001), r2 = timeout_lo (0=non-blocking, non-zero=blocking WFI).
    ;;     - If signaled == 1: imm_wait_count++, returns r0=0, r1=1.
    ;;     - If signaled == 0 & r2 == 0: timeout_count++, returns r0=ERR_TIMEOUT (#x09401BFE), r1=0.
    ;;     - If signaled == 0 & r2 != 0: snapshots thr-ctx[core] (state=1 PAUSED, pc=lr, tls=r5,
    ;;       core=r9, cpsr=#x10), sets wait_mask |= (1<<core), WFI, acks GIC SGI #4, sets
    ;;       thr-ctx[core].state=2 (RESUMED), clears wait_mask bit, returns r0=0, r1=1.
    (setq *emit-pc* (+ hivecs-pa #x360))
    (emit-lit 8 evt-obj)
    (emit-ldr 3 8 #x04)                     ; evt.valid
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #x520))
    (emit-ldr 3 8 #x00)                     ; evt.hdl
    (emit-cmp-reg 0 3)
    (emit-bne (+ hivecs-pa #x520))
    (emit-add-imm 6 8 #x30)                 ; r6 = &evt.lock
    (let ((spin1 *emit-pc*))
      (declare (type u32 spin1))
      (emit-ldrex 1 6)
      (emit-cmp-imm 1 0)
      (emit-bne spin1)
      (emit-mov 3 1)
      (emit-strex 1 3 6)
      (emit-cmp-imm 1 0)
      (emit-bne spin1))
    (emit-dmb-reg 3)
    (emit-ldr 1 8 #x08)                     ; r1 = evt.signaled
    (emit-cmp-imm 1 1)
    (emit-beq (+ hivecs-pa #x4B0))          ; already signaled -> immediate return r0=0, r1=1
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x4E0))          ; timeout == 0 & unsignaled -> ERR_TIMEOUT
    ;; Blocking WFI path: snapshot per-core thr-ctx[core] (state=1 PAUSED) before publishing wait_mask
    (emit-lit 7 thr-ctx)
    (emit-add-lsl 7 7 9 5)                  ; r7 = thr-ctx + core_id * #x20
    (emit-mov 3 1)
    (emit-str 3 7 #x00)                     ; state = 1 (PAUSED)
    (emit-str 14 7 #x04)                    ; saved_pc = lr (userland return PC)
    (emit-str 5 7 #x08)                     ; saved_tls = TPIDRURO
    (emit-str 9 7 #x0C)                     ; saved_core = core_id
    (emit-mov 3 #x10)
    (emit-str 3 7 #x10)                     ; saved_cpsr = #x10 (User mode)
    (emit-mov 7 1)
    (emit-lsl-reg 7 7 9)                    ; r7 = (1 << core_id)
    (emit-ldr 2 8 #x2C)                     ; evt.wait_mask
    (emit-orr 2 2 7)
    (emit-str 2 8 #x2C)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-wfi)                              ; sleep until Core 0 fires GIC SGI #4
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> 4
    (emit-str 3 10 #x10)                    ; GICC_EOIR = 4
    (emit-add-imm 2 11 #x30)
    (emit-str-idx4 3 2 9)                   ; kern-log[0x30 + core*4] = 4
    ;; Mark thr-ctx[core].state = 2 (RESUMED)
    (emit-lit 2 thr-ctx)
    (emit-add-lsl 2 2 9 5)
    (emit-mov 3 2)
    (emit-str 3 2 #x00)                     ; state = 2 (RESUMED)
    ;; Clear bit from wait_mask under lock and read evt.signaled into r1
    (let ((spin2 *emit-pc*))
      (declare (type u32 spin2))
      (emit-ldrex 2 6)
      (emit-cmp-imm 2 0)
      (emit-bne spin2)
      (emit-mov 3 1)
      (emit-strex 2 3 6)
      (emit-cmp-imm 2 0)
      (emit-bne spin2))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x2C)
    (emit-bic 2 2 7)
    (emit-str 2 8 #x2C)
    (emit-ldr 1 8 #x08)                     ; r1 = evt.signaled (1)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x4B0))
      (error "SVC #0x24 blocking path overflow"))
    ;; Already-signaled fast path at +0x4B0:
    (setq *emit-pc* (+ hivecs-pa #x4B0))
    (emit-ldr 3 8 #x18)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x18)                     ; evt.imm_wait_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x4E0))
      (error "SVC #0x24 fast path overflow"))
    ;; Non-blocking timeout path at +0x4E0:
    (setq *emit-pc* (+ hivecs-pa #x4E0))
    (emit-ldr 3 8 #x1C)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x1C)                     ; evt.timeout_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-lit 0 err-timeout)                ; r0 = ERR_TIMEOUT (#x09401BFE)
    (emit-str 0 11 #x18)                    ; kern-log[0x18] = ERR_TIMEOUT
    (emit-mov 1 0)                          ; r1 = 0 (unsignaled)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x520))
      (error "SVC #0x24 timeout path overflow"))
    ;; Invalid handle path at +0x520:
    (setq *emit-pc* (+ hivecs-pa #x520))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x540))
      (error "SVC #0x24 handler overflow"))

    ;; 5f) SVC #0x23 (CloseHandle) at +0x540:
    ;;     r0 = handle (#x000E0001). Destroys Event, decrements proc_handle_count (5 -> 4).
    (setq *emit-pc* (+ hivecs-pa #x540))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x5E0))
    (emit-ldr 2 8 #x00)
    (emit-cmp-reg 0 2)
    (emit-bne (+ hivecs-pa #x5E0))
    (emit-mov 3 0)
    (emit-str 3 8 #x00)                     ; evt.hdl = 0
    (emit-str 3 8 #x04)                     ; evt.valid = 0
    (emit-str 3 8 #x08)                     ; evt.signaled = 0
    (emit-ldr 3 8 #x24)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x24)                     ; evt.close_count++
    ;; Decrement proc_handle_count (sys-tbl + #x0C: 5 -> 4)
    (emit-lit 7 sys-tbl)
    (emit-ldr 3 7 #x0C)
    (emit-subs-imm 3 3 1)
    (emit-str 3 7 #x0C)
    (emit-str 4 11 #x20)                    ; kern-log[0x20] = #x23
    (emit-str 0 11 #x24)                    ; kern-log[0x24] = #x000E0001
    (emit-dmb-reg 3)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x5E0))
      (error "SVC #0x23 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x5E0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x600))
      (error "SVC #0x23 handler overflow"))

    ;; 5g) SVC #0x2B (GetSystemInfo) at +0x600:
    ;;     r1 = type (0=used FCRAM #x00400000, 1=total FCRAM #x08000000, else ERR_NOT_IMPLEMENTED).
    (setq *emit-pc* (+ hivecs-pa #x600))
    (emit-lit 7 sys-tbl)
    (emit-ldr 3 7 #x10)
    (emit-add-imm 3 3 1)
    (emit-str 3 7 #x10)                     ; sysinfo_calls++
    (emit-str 4 11 #x28)                    ; kern-log[0x28] = #x2B
    (emit-cmp-imm 1 0)
    (emit-beq (+ hivecs-pa #x678))
    (emit-cmp-imm 1 1)
    (emit-beq (+ hivecs-pa #x694))
    ;; Invalid type -> atomic inv_type_count++ & return ERR_NOT_IMPLEMENTED
    (emit-add-imm 6 7 #x20)                 ; r6 = &info_lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 2 6) (emit-cmp-imm 2 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 2 3 6) (emit-cmp-imm 2 0) (emit-bne spin))
    (emit-ldr 3 7 #x1C) (emit-add-imm 3 3 1) (emit-str 3 7 #x1C)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 0 err-not-impl)
    (emit-mov 1 0)
    (emit-mov 2 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x678))
      (error "SVC #0x2B invalid path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x678))
    (emit-ldr 1 7 #x00)                     ; mem_used = #x00400000
    (emit-mov 2 0)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x694))
      (error "SVC #0x2B type0 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x694))
    (emit-ldr 1 7 #x04)                     ; mem_total = #x08000000
    (emit-mov 2 0)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x6C0))
      (error "SVC #0x2B handler overflow"))

    ;; 5h) SVC #0x2C (GetProcessInfo) at +0x6C0:
    ;;     r1 = proc_handle (#xFFFF8001), r2 = type (0=priv_mem #x00100000, 1=handle_count,
    ;;     else ERR_NOT_IMPLEMENTED).
    (setq *emit-pc* (+ hivecs-pa #x6C0))
    (emit-lit 6 proc-cur)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #x780))
    (emit-lit 7 sys-tbl)
    (emit-ldr 3 7 #x14)
    (emit-add-imm 3 3 1)
    (emit-str 3 7 #x14)                     ; procinfo_calls++
    (emit-str 4 11 #x2C)                    ; kern-log[0x2C] = #x2C
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x748))
    (emit-cmp-imm 2 1)
    (emit-beq (+ hivecs-pa #x760))
    ;; Invalid type -> atomic inv_type_count++ & return ERR_NOT_IMPLEMENTED
    (emit-add-imm 6 7 #x20)
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 1 6) (emit-cmp-imm 1 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 1 3 6) (emit-cmp-imm 1 0) (emit-bne spin))
    (emit-ldr 3 7 #x1C) (emit-add-imm 3 3 1) (emit-str 3 7 #x1C)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 0 err-not-impl)
    (emit-mov 1 0)
    (emit-mov 2 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x748))
      (error "SVC #0x2C invalid path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x748))
    (emit-ldr 1 7 #x08)                     ; proc_priv_mem = #x00100000
    (emit-mov 2 0)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x760))
      (error "SVC #0x2C type0 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x760))
    (emit-ldr 1 7 #x0C)                     ; proc_handle_count (4 or 5)
    (emit-mov 2 0)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x780))
      (error "SVC #0x2C type1 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x780))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x7A0))
      (error "SVC #0x2C handler overflow"))

    ;; 5i) SVC #0x2E (GetThreadInfo) at +0x7A0:
    ;;     r1 = thr_handle (#xFFFF8000), r2 = type (0=TLS base r5, 1=ideal core r9,
    ;;     else ERR_NOT_IMPLEMENTED). Thread-safe across all 4 cores via info_lock.
    (setq *emit-pc* (+ hivecs-pa #x7A0))
    (emit-lit 6 thr-cur)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #x880))
    (emit-lit 7 sys-tbl)
    (emit-add-imm 6 7 #x20)                 ; r6 = &info_lock
    (let ((spin *emit-pc*))
      (declare (type u32 spin))
      (emit-ldrex 1 6) (emit-cmp-imm 1 0) (emit-bne spin)
      (emit-mov 3 1) (emit-strex 1 3 6) (emit-cmp-imm 1 0) (emit-bne spin))
    (emit-ldr 3 7 #x18) (emit-add-imm 3 3 1) (emit-str 3 7 #x18) ; threadinfo_calls++
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-str 4 11 #x40)                    ; kern-log[0x40] = #x2E
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x848))
    (emit-cmp-imm 2 1)
    (emit-beq (+ hivecs-pa #x864))
    ;; Invalid type -> atomic inv_type_count++ & return ERR_NOT_IMPLEMENTED
    (let ((spin2 *emit-pc*))
      (declare (type u32 spin2))
      (emit-ldrex 1 6) (emit-cmp-imm 1 0) (emit-bne spin2)
      (emit-mov 3 1) (emit-strex 1 3 6) (emit-cmp-imm 1 0) (emit-bne spin2))
    (emit-ldr 3 7 #x1C) (emit-add-imm 3 3 1) (emit-str 3 7 #x1C)
    (emit-mov 3 0) (emit-str 3 6 #x00)
    (emit-lit 0 err-not-impl)
    (emit-mov 1 0)
    (emit-mov 2 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x848))
      (error "SVC #0x2E invalid path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x848))
    (emit-mov-reg 1 5)                      ; r1 = TPIDRURO (#x1FF81000 + core*#x100)
    (emit-mov 2 0)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x864))
      (error "SVC #0x2E type0 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x864))
    (emit-mov-reg 1 9)                      ; r1 = ideal core (0..3)
    (emit-mov 2 0)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x880))
      (error "SVC #0x2E type1 overflow"))
    (setq *emit-pc* (+ hivecs-pa #x880))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x8A0))
      (error "SVC #0x2E handler overflow"))

    ;; 5j) SVC #0x3B (GetThreadContext) at +0x8A0:
    ;;     r0 = out_buf, r1 = thread_handle (#x00040001..#x00040003).
    ;;     Copies 5 words (state, saved_pc, saved_tls, saved_core, saved_cpsr) from thr-ctx[core]
    ;;     into out_buf; invalid handle -> ERR_INVALID_HANDLE.
    (setq *emit-pc* (+ hivecs-pa #x8A0))
    (emit-lit 6 thr-hdl-base)
    (emit-sub-reg 2 1 6)                    ; r2 = core_idx = handle - #x00040000
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x960))          ; must be 1..3
    (emit-cmp-imm 2 3)
    (emit-bhi (+ hivecs-pa #x960))
    (emit-lit 7 thr-ctx)
    (emit-add-lsl 7 7 2 5)                  ; r7 = thr-ctx + core_idx * #x20
    (dotimes (i 5)
      (emit-ldr 3 7 (* i 4))
      (emit-str 3 0 (* i 4)))
    (emit-str 4 11 #x44)                    ; kern-log[0x44] = #x3B
    (emit-str 1 11 #x48)                    ; kern-log[0x48] = thread_handle
    (emit-ldr 3 11 #x4C)
    (emit-add-imm 3 3 1)
    (emit-str 3 11 #x4C)                    ; kern-log[0x4C] = ctx_valid_calls++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x960))
      (error "SVC #0x3B main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x960))
    (emit-ldr 3 11 #x50)
    (emit-add-imm 3 3 1)
    (emit-str 3 11 #x50)                    ; kern-log[0x50] = ctx_inv_calls++
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x9A0))
      (error "SVC #0x3B handler overflow"))

    ;; 5k) SVC #0x32 (SendSyncRequest — Core 0 -> ARM9 Process9 AES-128-CBC Round-Trip + SHA-256) at +0x9A0:
    ;;     Forwards (cmd, fcram-pt, fcram-ct, fcram-dec, sha-out) from Core 0 TLS [0x80..0x90]
    ;;     over PXI11->9 (IRQ9 #12, sync #xC8), waits in WFI for GIC SPI #x50 (sync #x98), pops
    ;;     (result, ct0, dec0) into TLS [0x80..0x88], and copies ct0..ct3 (TLS [0x90..0x9C]),
    ;;     dec0..dec3 (TLS [0xA0..0xAC]), and H0..H7 (TLS [0xB0..0xCC]) from FCRAM.
    (setq *emit-pc* (+ hivecs-pa #x9A0))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xC40))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; PXI_SEND11[0] = #x00030080
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; PXI_SEND11[1] = fcram-pt (#x20008000)
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; PXI_SEND11[2] = fcram-ct (#x20009000)
    (emit-ldr 2 5 #x8C) (emit-str 2 4 #x08) ; PXI_SEND11[3] = fcram-dec (#x20009100)
    (emit-ldr 2 5 #x90) (emit-str 2 4 #x08) ; PXI_SEND11[4] = sha-out (#x20009400)
    (emit-lit 1 #xA000C800)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xC8
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x98
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x98
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = ct0
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11[2] = dec0
    (emit-str 6 5 #x80)                     ; TLS[0x80] = result (0)
    (emit-str 7 5 #x84)                     ; TLS[0x84] = ct0
    (emit-str 8 5 #x88)                     ; TLS[0x88] = dec0
    ;; Copy ct0..ct3 -> TLS [0x90..0x9C]
    (emit-lit 6 fcram-ct)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #x90 (* i 4))))
    ;; Copy dec0..dec3 -> TLS [0xA0..0xAC]
    (emit-lit 6 fcram-dec)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xA0 (* i 4))))
    ;; Copy H0..H7 -> TLS [0xB0..0xCC]
    (emit-lit 6 sha-out)
    (dotimes (i 8)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #xB0 (* i 4))))
    (emit-ldr 2 11 #x68)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x68)                    ; kern-log[0x68] = pxi_count (1)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xC40))
      (error "SVC #0x32 PXI path overflow"))
    (setq *emit-pc* (+ hivecs-pa #xC40))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xC80))
      (error "SVC #0x32 handler overflow"))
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

    ;; 7) Assemble Quad-ARM11 Userland (Core 0 Main + Cores 1..3 Workers) at #x1FF82000 (lit #x1FF82980)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x980))

    ;; 7a) Core 0 Userland Main (Mode #x10):
    (emit-mov 8 0)                          ; r8 = Core 0 on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO (#x1FF81000)
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (0)
    (emit-lit 11 user-log)                  ; r11 = user-log[0]
    (emit-str 5 11 #x00)                    ; user-log[0][0x00] = 0
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[0][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[0][0x08] = #x1FF81000
    (emit-chk-reg 4 tls-base)

    ;;     1. SVC #0x2B GetSystemInfo: used FCRAM (#x00400000), total FCRAM (#x08000000), invalid -> ERR_NOT_IMPLEMENTED
    (emit-mov 1 0) (emit-mov 2 0)
    (emit-swi #x2B)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x0C)                    ; user-log[0][0x0C] = fcram-used (#x00400000)
    (emit-chk-reg 2 0) (emit-chk-reg 3 fcram-used)

    (emit-mov 1 1) (emit-mov 2 0)
    (emit-swi #x2B)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x10)                    ; user-log[0][0x10] = fcram-total (#x08000000)
    (emit-chk-reg 2 0) (emit-chk-reg 3 fcram-total)

    (emit-mov 1 #x63) (emit-mov 2 0)        ; invalid type 99
    (emit-swi #x2B)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x14)                    ; user-log[0][0x14] = ERR_NOT_IMPLEMENTED
    (emit-chk-reg 2 err-not-impl)

    ;;     2. SVC #0x2C GetProcessInfo: priv_mem (#x00100000), initial handle_count (4), invalid -> ERR_NOT_IMPLEMENTED
    (emit-lit 1 proc-cur) (emit-mov 2 0)
    (emit-swi #x2C)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x18)                    ; user-log[0][0x18] = proc-priv-mem (#x00100000)
    (emit-chk-reg 2 0) (emit-chk-reg 3 proc-priv-mem)

    (emit-lit 1 proc-cur) (emit-mov 2 1)
    (emit-swi #x2C)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x1C)                    ; user-log[0][0x1C] = 4 (handles before CreateEvent)
    (emit-chk-reg 2 0) (emit-chk-reg 3 4)

    (emit-lit 1 proc-cur) (emit-mov 2 #x63) ; invalid type 99
    (emit-swi #x2C)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x20)                    ; user-log[0][0x20] = ERR_NOT_IMPLEMENTED
    (emit-chk-reg 2 err-not-impl)

    ;;     3. SVC #0x2E GetThreadInfo (Core 0): TLS base, ideal core (0), invalid -> ERR_NOT_IMPLEMENTED
    (emit-lit 1 thr-cur) (emit-mov 2 0)
    (emit-swi #x2E)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x24)                    ; user-log[0][0x24] = tls-base (#x1FF81000)
    (emit-chk-reg 2 0) (emit-chk-reg 3 tls-base)

    (emit-lit 1 thr-cur) (emit-mov 2 1)
    (emit-swi #x2E)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x28)                    ; user-log[0][0x28] = 0 (ideal core)
    (emit-chk-reg 2 0) (emit-chk-reg 3 0)

    (emit-lit 1 thr-cur) (emit-mov 2 #x63)  ; invalid type 99
    (emit-swi #x2E)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x2C)                    ; user-log[0][0x2C] = ERR_NOT_IMPLEMENTED
    (emit-chk-reg 2 err-not-impl)

    ;;     4. SVC #0x17 CreateEvent(reset_type=1) -> r6 = #x000E0001; verify handle_count == 5
    (emit-mov 1 1)
    (emit-swi #x17)
    (emit-mov-reg 2 0) (emit-mov-reg 6 1)    ; r6 = evt-hdl0 (#x000E0001)
    (emit-str 6 11 #x30)                    ; user-log[0][0x30] = #x000E0001
    (emit-chk-reg 2 0) (emit-chk-reg 6 evt-hdl0)

    (emit-lit 1 proc-cur) (emit-mov 2 1)
    (emit-swi #x2C)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x34)                    ; user-log[0][0x34] = 5 (handles with Event alive)
    (emit-chk-reg 2 0) (emit-chk-reg 3 5)

    ;;     5. Signal -> Immediate Wait1(0) -> ClearEvent -> Non-Blocking Wait1(0) -> ERR_TIMEOUT
    (emit-mov-reg 0 6)
    (emit-swi #x18)                         ; SignalEvent(#x000E0001)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    (emit-mov-reg 0 6) (emit-mov 2 0)       ; timeout=0 (non-blocking)
    (emit-swi #x24)                         ; WaitSynchronization1 -> immediate rc=0, r1=1
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 2 11 #x38)                    ; user-log[0][0x38] = 0
    (emit-chk-reg 2 0) (emit-chk-reg 3 1)

    (emit-mov-reg 0 6)
    (emit-swi #x19)                         ; ClearEvent(#x000E0001) -> signaled = 0
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x3C)                    ; user-log[0][0x3C] = 0
    (emit-chk-reg 2 0)

    (emit-mov-reg 0 6) (emit-mov 2 0)       ; timeout=0 (non-blocking)
    (emit-swi #x24)                         ; WaitSynchronization1 -> ERR_TIMEOUT (#x09401BFE), r1=0
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 2 11 #x40)                    ; user-log[0][0x40] = ERR_TIMEOUT
    (emit-chk-reg 2 err-timeout) (emit-chk-reg 3 0)

    ;;     6. Release phase gate so Cores 1..3 enter blocking SVC #0x24 WFI, wait until wait_mask == #x0E
    (emit-lit 9 evt-obj)
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 9 #x28)                     ; evt.phase_ready = 1
    (emit-dmb-reg 3)
    (let ((wait-w *emit-pc*))
      (declare (type u32 wait-w))
      (emit-ldr 2 9 #x2C)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-w))

    ;;     7. SVC #0x3B GetThreadContext(ctx-out, #x00040001) while Core 1 is PAUSED in WFI
    (emit-lit 0 ctx-out)
    (emit-lit 1 thr-hdl1)
    (emit-swi #x3B)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 7 ctx-out)
    (emit-ldr 2 7 #x00) (emit-str 2 11 #x44) (emit-chk-reg 2 1)                   ; state == 1 (PAUSED)
    (emit-ldr 2 7 #x08) (emit-str 2 11 #x48) (emit-chk-reg 2 (+ tls-base #x100))  ; saved_tls == #x1FF81100
    (emit-ldr 2 7 #x0C) (emit-str 2 11 #x4C) (emit-chk-reg 2 1)                   ; saved_core == 1
    (emit-ldr 2 7 #x10) (emit-chk-reg 2 #x10)                                     ; saved_cpsr == #x10

    ;;     8. Re-signal Event #x000E0001 (SVC #0x18) -> wakes Cores 1..3 via GIC SGI #4!
    (emit-mov-reg 0 6)
    (emit-swi #x18)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;;     9. Wait until Cores 1..3 finish and record done_mask == #x0E
    (emit-lit 9 evt-work)
    (let ((wait-d *emit-pc*))
      (declare (type u32 wait-d))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-d))

    ;;     10. Re-inspect Core 1 via SVC #0x3B -> state == 2 (RESUMED) + negative invalid handle check
    (emit-lit 0 ctx-out)
    (emit-lit 1 thr-hdl1)
    (emit-swi #x3B)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-lit 7 ctx-out)
    (emit-ldr 2 7 #x00) (emit-str 2 11 #x50) (emit-chk-reg 2 2)                   ; state == 2 (RESUMED)

    (emit-lit 0 ctx-out)
    (emit-lit 1 thr-hdl-inv)
    (emit-swi #x3B)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x54)                    ; user-log[0][0x54] = ERR_INVALID_HANDLE
    (emit-chk-reg 2 err-inv-handle)

    ;;     11. Close Event #x000E0001 (SVC #0x23) & verify proc_handle_count returns to 4
    (emit-mov-reg 0 6)
    (emit-swi #x23)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    (emit-lit 1 proc-cur) (emit-mov 2 1)
    (emit-swi #x2C)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x58)                    ; user-log[0][0x58] = 4 (handles after CloseHandle)
    (emit-chk-reg 2 0) (emit-chk-reg 3 4)

    ;;     12. Write 16-byte plaintext ("R128" + 3 deterministic words) into FCRAM via pt-va (#x00104000)
    (emit-lit 7 pt-va)
    (emit-lit 2 pt0) (emit-str 2 7 #x00)
    (emit-lit 2 pt1) (emit-str 2 7 #x04)
    (emit-lit 2 pt2) (emit-str 2 7 #x08)
    (emit-lit 2 pt3) (emit-str 2 7 #x0C)

    ;;     13. Send PXI11->9 request to ARM9 Process9: AES-128-CBC Enc -> Dec Round-Trip + SHA-256
    (emit-lit 2 #x00030080) (emit-str 2 4 #x80)
    (emit-lit 2 fcram-pt)   (emit-str 2 4 #x84)
    (emit-lit 2 fcram-ct)   (emit-str 2 4 #x88)
    (emit-lit 2 fcram-dec)  (emit-str 2 4 #x8C)
    (emit-lit 2 sha-out)    (emit-str 2 4 #x90)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)

    ;;     14. Verify PXI reply (0, ct0, dec0), ct0..ct3, dec0..dec3 == pt0..pt3, and SHA-256 H0..H7 in User mode
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x5C) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x88) (emit-str 2 11 #x60) (emit-chk-reg 2 pt0)
    (emit-ldr 2 4 #x90) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x94) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 4 #x98) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 4 #x9C) (emit-chk-reg 2 exp-ct3)
    (emit-ldr 2 4 #xA0) (emit-chk-reg 2 pt0)
    (emit-ldr 2 4 #xA4) (emit-chk-reg 2 pt1)
    (emit-ldr 2 4 #xA8) (emit-chk-reg 2 pt2)
    (emit-ldr 2 4 #xAC) (emit-chk-reg 2 pt3)
    (emit-ldr 2 4 #xB0) (emit-str 2 11 #x64) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #xB4) (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 4 #xB8) (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 4 #xBC) (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 4 #xC0) (emit-chk-reg 2 exp-h4)
    (emit-ldr 2 4 #xC4) (emit-chk-reg 2 exp-h5)
    (emit-ldr 2 4 #xC8) (emit-chk-reg 2 exp-h6)
    (emit-ldr 2 4 #xCC) (emit-chk-reg 2 exp-h7)

    ;;     15. Verify final User mode (#x10), log Core 0 on-CPU diff (r8 == 0), and park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x68)                    ; user-log[0][0x68] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x6C)                    ; user-log[0][0x6C] = Core 0 on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* a11-worker)
      (error "ARM11 Core 0 userland overflow"))

    ;; 7b) Cores 1..3 Userland Worker Body at #x1FF82700 (Mode #x10):
    (setq *emit-pc* a11-worker)
    (emit-mov 8 0)                          ; r8 = worker on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = per-core TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (1..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core_id * #x80
    (emit-str 5 11 #x00)                    ; user-log[c][0x00] = core_id
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[c][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[c][0x08] = TPIDRURO

    ;;     1. SVC #0x2E GetThreadInfo (Cores 1..3): TLS base, ideal core, invalid -> ERR_NOT_IMPLEMENTED
    (emit-lit 1 thr-cur) (emit-mov 2 0)
    (emit-swi #x2E)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x0C)                    ; user-log[c][0x0C] = TLS base
    (emit-chk-reg 2 0)
    (emit-eor 1 3 4) (emit-orr 8 8 1)       ; verify TLS == TPIDRURO

    (emit-lit 1 thr-cur) (emit-mov 2 1)
    (emit-swi #x2E)
    (emit-mov-reg 2 0) (emit-mov-reg 3 1)
    (emit-str 3 11 #x10)                    ; user-log[c][0x10] = ideal core (1..3)
    (emit-chk-reg 2 0)
    (emit-eor 1 3 5) (emit-orr 8 8 1)       ; verify ideal core == core_id

    (emit-lit 1 thr-cur) (emit-mov 2 #x63)  ; invalid type 99
    (emit-swi #x2E)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x14)                    ; user-log[c][0x14] = ERR_NOT_IMPLEMENTED
    (emit-chk-reg 2 err-not-impl)

    ;;     2. Spin until Core 0 finishes ClearEvent+Timeout test (evt.phase_ready == 1)
    (emit-lit 9 evt-obj)
    (let ((wait-p *emit-pc*))
      (declare (type u32 wait-p))
      (emit-ldr 2 9 #x28)
      (emit-cmp-imm 2 1)
      (emit-bne wait-p))

    ;;     3. Blocking Wait on Event via SVC #0x24 (timeout=1 -> WFI -> wakes on GIC SGI #4)
    (emit-lit 0 evt-hdl0)
    (emit-mov 2 1)                          ; blocking wait (timeout != 0)
    (emit-swi #x24)
    (emit-mov-reg 2 0) (emit-mov-reg 7 1)
    (emit-str 2 11 #x18)                    ; user-log[c][0x18] = Wait1 rc (0)
    (emit-str 7 11 #x1C)                    ; user-log[c][0x1C] = evt.signaled (1)
    (emit-chk-reg 2 0) (emit-chk-reg 7 1)

    ;;     4. Atomically update evt-work (done_mask, done_count, sig_sum) under spinlock
    (emit-lit 6 evt-work)
    (let ((wspin *emit-pc*))
      (declare (type u32 wspin))
      (emit-ldrex 2 6)
      (emit-cmp-imm 2 0)
      (emit-bne wspin)
      (emit-mov 3 1)
      (emit-strex 2 3 6)
      (emit-cmp-imm 2 0)
      (emit-bne wspin))
    (emit-ldr 2 6 #x08) (emit-add-imm 2 2 1) (emit-str 2 6 #x08) ; done_count++
    (emit-ldr 2 6 #x0C) (emit-add-reg 2 2 7) (emit-str 2 6 #x0C) ; sig_sum += 1
    (emit-mov 3 1)
    (emit-lsl-reg 3 3 5)                    ; 1 << core_id
    (emit-ldr 2 6 #x04) (emit-orr 2 2 3)     (emit-str 2 6 #x04) ; done_mask |= (1<<core)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt-work

    ;;     5. Verify final User mode (#x10), log worker on-CPU diff (r8 == 0), and park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x20)                    ; user-log[c][0x20] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x24)                    ; user-log[c][0x24] = worker on-CPU diff (0)
    (setq a11-park-w *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x980))
      (error "ARM11 worker userland overflow"))
    (when (> *emit-lit* (+ a11-user #x1000))
      (error "ARM11 userland literal pool overflow"))

    ;; 8) Assemble ARM946E-S Process9 Live AES-128-CBC Enc -> Dec Round-Trip + SHA-256 at #x08000000
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x600))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 5 #x10009000)                 ; r5 = AES engine base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 controller
    (emit-lit 11 p9-log)                    ; r11 = p9-log
    ;; Woken from initial WFI on IRQ9 #12 (PXI_SYNC11)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xC8
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xC8
    (emit-chk-reg 2 #xC8)
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x08)  (emit-chk-reg 2 #x00030080)
    (emit-ldr 6 4 #x0C)  (emit-str 6 11 #x0C)  (emit-chk-reg 6 fcram-pt)  ; r6  = fcram-pt
    (emit-ldr 9 4 #x0C)  (emit-str 9 11 #x10)  (emit-chk-reg 9 fcram-ct)  ; r9  = fcram-ct
    (emit-ldr 12 4 #x0C) (emit-str 12 11 #x48) (emit-chk-reg 12 fcram-dec) ; r12 = fcram-dec
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x54)  (emit-chk-reg 2 sha-out)   ; sha-out

    ;; 8a) Hardware AES-128-CBC ENCRYPT (#x10009000, mode 5, IRQ9 #15): fcram-pt -> fcram-ct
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
      (emit-str 2 5 #x08))                  ; feed pt0..pt3 -> AES_WRFIFO
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-str 3 11 #x14)                    ; p9-log[0x14] = #x00008000 (CBC-ENC)
    (emit-chk-reg 3 #x00008000)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x00) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x04) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x08) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 5 #x0C) (emit-str 2 9 #x0C) (emit-chk-reg 2 exp-ct3)

    ;; 8b) Hardware AES-128-CBC DECRYPT (#x10009000, mode 4, reloading SAME IV!): fcram-ct -> fcram-dec
    (emit-lit 0 aes-iv0) (emit-str 0 5 #x20)
    (emit-lit 0 aes-iv1) (emit-str 0 5 #x24)
    (emit-lit 0 aes-iv2) (emit-str 0 5 #x28)
    (emit-lit 0 aes-iv3) (emit-str 0 5 #x2C)
    (emit-lit 0 #x00010000)                 ; AES_BLKCNT = 1 block
    (emit-str 0 5 #x04)
    (emit-lit 0 #xE0C00C00)                 ; START | IRQ_EN | MODE=4 (CBC-DEC) | IN_BE | OUT_BE | FLUSH
    (emit-str 0 5 #x00)
    (dotimes (i 4)
      (emit-ldr 2 9 (* i 4))
      (emit-str 2 5 #x08))                  ; feed ct0..ct3 -> AES_WRFIFO
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00008000 (bit 15)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #15
    (emit-str 3 11 #x18)                    ; p9-log[0x18] = #x00008000 (CBC-DEC)
    (emit-chk-reg 3 #x00008000)
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x00) (emit-chk-reg 2 pt0)
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x04) (emit-chk-reg 2 pt1)
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x08) (emit-chk-reg 2 pt2)
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x0C) (emit-chk-reg 2 pt3)

    ;; 8c) Hardware SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21) over ct0..ct3 (BE bytes)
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
    (emit-str 3 11 #x1C)                    ; p9-log[0x1C] = #x00200000
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 5 #x04)                     ; SHA_BLKCNT -> 1 (16B + pad fits in 1 x 64B block)
    (emit-str 2 11 #x20)                    ; p9-log[0x20] = 1
    (emit-chk-reg 2 1)
    ;; Store H0..H7 to FCRAM sha-out and p9-log[0x24..0x40]
    (emit-lit 7 sha-out)
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (emit-str 2 7 (* i 4))
      (emit-str 2 11 (+ #x24 (* i 4))))
    (emit-ldr 2 5 #x40)
    (emit-chk-reg 2 exp-h0)
    (emit-str 8 11 #x44)                    ; p9-log[0x44] = Process9 on-CPU diff (0)

    ;; Reply (result=r8, ct0, dec0) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x98)
    (emit-ldr 6 9 #x00)                     ; r6 = ct0
    (emit-ldr 7 12 #x00)                    ; r7 = dec0
    (emit-str 8 4 #x08)
    (emit-str 6 4 #x08)
    (emit-str 7 4 #x08)
    (emit-lit 1 #xA0009800)                 ; IRQ_EN | GIC SPI #x50 | sync #x98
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
    (dotimes (i 8000) (lle-step))

    ;; 11) Verify all 5 CPUs executed live code and parked cleanly (4x ARM11 User #x10, ARM9 SVC #x13)
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park0)
    (check-eq 4  (arm-pc *arm11-1*) a11-park-w)
    (check-eq 5  (arm-pc *arm11-2*) a11-park-w)
    (check-eq 6  (arm-pc *arm11-3*) a11-park-w)
    (check-eq 7  (arm-pc *arm9*)    a9-park)
    (check-eq 8  (arm-halted *arm11-0*) 0)
    (check-eq 9  (arm-halted *arm11-1*) 0)
    (check-eq 10 (arm-halted *arm11-2*) 0)
    (check-eq 11 (arm-halted *arm11-3*) 0)
    (check-eq 12 (arm-halted *arm9*)    0)
    (check-eq 13 (logand (arm-cpsr *arm11-0*) #x1F) #x10)
    (check-eq 14 (logand (arm-cpsr *arm11-1*) #x1F) #x10)
    (check-eq 15 (logand (arm-cpsr *arm11-2*) #x1F) #x10)
    (check-eq 16 (logand (arm-cpsr *arm11-3*) #x1F) #x10)
    (check-eq 17 (logand (arm-cpsr *arm9*)    #x1F) #x13)

    ;; 12) Verify Kernel Event, Introspection, GetThreadContext & PXI Logs
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000017)   ; SVC #0x17 CreateEvent
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) evt-hdl0)     ; #x000E0001
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) #x00000018)   ; SVC #0x18 SignalEvent
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) evt-hdl0)     ; #x000E0001
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) #x00000019)   ; SVC #0x19 ClearEvent
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) evt-hdl0)     ; #x000E0001
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) err-timeout)  ; ERR_TIMEOUT (#x09401BFE)
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) #x000E0004)   ; GICD_SGIR SGI #4 -> Cores 1..3
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) #x00000023)   ; SVC #0x23 CloseHandle
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x24)) evt-hdl0)     ; #x000E0001
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x28)) #x0000002B)   ; SVC #0x2B GetSystemInfo
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x2C)) #x0000002C)   ; SVC #0x2C GetProcessInfo
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x34)) 4)            ; Core 1 SGI #4 acked
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x38)) 4)            ; Core 2 SGI #4 acked
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x3C)) 4)            ; Core 3 SGI #4 acked
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x40)) #x0000002E)   ; SVC #0x2E GetThreadInfo
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x44)) #x0000003B)   ; SVC #0x3B GetThreadContext
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x48)) thr-hdl1)     ; #x00040001
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x4C)) 2)            ; ctx valid calls (paused + resumed)
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x50)) 1)            ; ctx invalid handle calls
    (check-eq 38 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)   ; PXI_SYNC9 GIC SPI #x50
    (check-eq 39 (lle-phys-read32 0 (+ kern-log #x64)) #x00000098)   ; PXI_SYNC11 byte #x98
    (check-eq 40 (lle-phys-read32 0 (+ kern-log #x68)) 1)            ; pxi_count == 1

    ;; 13) Verify Kernel Event Final State, Introspection Counters & Worker Accumulator
    (check-eq 41 (lle-phys-read32 0 (+ evt-obj #x00)) 0)             ; evt.hdl == 0
    (check-eq 42 (lle-phys-read32 0 (+ evt-obj #x04)) 0)             ; evt.valid == 0
    (check-eq 43 (lle-phys-read32 0 (+ evt-obj #x08)) 0)             ; evt.signaled == 0
    (check-eq 44 (lle-phys-read32 0 (+ evt-obj #x0C)) 1)             ; evt.reset_type == 1
    (check-eq 45 (lle-phys-read32 0 (+ evt-obj #x10)) 2)             ; evt.sig_count == 2
    (check-eq 46 (lle-phys-read32 0 (+ evt-obj #x14)) 1)             ; evt.clear_count == 1
    (check-eq 47 (lle-phys-read32 0 (+ evt-obj #x18)) 1)             ; evt.imm_wait_count == 1
    (check-eq 48 (lle-phys-read32 0 (+ evt-obj #x1C)) 1)             ; evt.timeout_count == 1
    (check-eq 49 (lle-phys-read32 0 (+ evt-obj #x20)) 1)             ; evt.sgi4_count == 1
    (check-eq 50 (lle-phys-read32 0 (+ evt-obj #x24)) 1)             ; evt.close_count == 1
    (check-eq 51 (lle-phys-read32 0 (+ evt-obj #x2C)) 0)             ; evt.wait_mask == 0
    (check-eq 52 (lle-phys-read32 0 (+ sys-tbl #x0C)) 4)             ; final proc_handle_count == 4
    (check-eq 53 (lle-phys-read32 0 (+ sys-tbl #x10)) 3)             ; sysinfo_calls == 3
    (check-eq 54 (lle-phys-read32 0 (+ sys-tbl #x14)) 5)             ; procinfo_calls == 5
    (check-eq 55 (lle-phys-read32 0 (+ sys-tbl #x18)) 12)            ; threadinfo_calls == 12
    (check-eq 56 (lle-phys-read32 0 (+ sys-tbl #x1C)) 6)             ; inv_type_count == 6
    (check-eq 57 (lle-phys-read32 0 (+ evt-work #x04)) #x0000000E)   ; done_mask == bits 1..3
    (check-eq 58 (lle-phys-read32 0 (+ evt-work #x08)) 3)            ; done_count == 3
    (check-eq 59 (lle-phys-read32 0 (+ evt-work #x0C)) 3)            ; sig_sum == 3

    ;; 14) Verify Core 0 Userland Telemetry
    (check-eq 60 (lle-phys-read32 0 (+ user-log #x00)) 0)            ; core 0
    (check-eq 61 (lle-phys-read32 0 (+ user-log #x04)) #x10)         ; User mode #x10
    (check-eq 62 (lle-phys-read32 0 (+ user-log #x08)) tls-base)     ; TPIDRURO
    (check-eq 63 (lle-phys-read32 0 (+ user-log #x0C)) fcram-used)   ; GetSystemInfo used FCRAM
    (check-eq 64 (lle-phys-read32 0 (+ user-log #x10)) fcram-total)  ; GetSystemInfo total FCRAM
    (check-eq 65 (lle-phys-read32 0 (+ user-log #x14)) err-not-impl) ; GetSystemInfo invalid type
    (check-eq 66 (lle-phys-read32 0 (+ user-log #x18)) proc-priv-mem) ; GetProcessInfo priv mem
    (check-eq 67 (lle-phys-read32 0 (+ user-log #x1C)) 4)            ; handle count before CreateEvent
    (check-eq 68 (lle-phys-read32 0 (+ user-log #x20)) err-not-impl) ; GetProcessInfo invalid type
    (check-eq 69 (lle-phys-read32 0 (+ user-log #x24)) tls-base)     ; GetThreadInfo Core 0 TLS
    (check-eq 70 (lle-phys-read32 0 (+ user-log #x28)) 0)            ; GetThreadInfo Core 0 ideal core
    (check-eq 71 (lle-phys-read32 0 (+ user-log #x2C)) err-not-impl) ; GetThreadInfo invalid type
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x30)) evt-hdl0)     ; CreateEvent #x000E0001
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x34)) 5)            ; handle count with Event alive
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x38)) 0)            ; immediate Wait1 rc == 0
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x3C)) 0)            ; ClearEvent rc == 0
    (check-eq 76 (lle-phys-read32 0 (+ user-log #x40)) err-timeout)  ; post-clear Wait1 ERR_TIMEOUT
    (check-eq 77 (lle-phys-read32 0 (+ user-log #x44)) 1)            ; GetThreadContext PAUSED (1)
    (check-eq 78 (lle-phys-read32 0 (+ user-log #x48)) (+ tls-base #x100)) ; Core 1 saved TLS
    (check-eq 79 (lle-phys-read32 0 (+ user-log #x4C)) 1)            ; Core 1 saved core == 1
    (check-eq 80 (lle-phys-read32 0 (+ user-log #x50)) 2)            ; GetThreadContext RESUMED (2)
    (check-eq 81 (lle-phys-read32 0 (+ user-log #x54)) err-inv-handle) ; invalid GetThreadContext rc
    (check-eq 82 (lle-phys-read32 0 (+ user-log #x58)) 4)            ; handle count after CloseHandle
    (check-eq 83 (lle-phys-read32 0 (+ user-log #x5C)) exp-ct0)      ; PXI reply ct0
    (check-eq 84 (lle-phys-read32 0 (+ user-log #x60)) pt0)          ; PXI reply dec0 == pt0
    (check-eq 85 (lle-phys-read32 0 (+ user-log #x64)) exp-h0)       ; PXI SHA-256 H0
    (check-eq 86 (lle-phys-read32 0 (+ user-log #x68)) #x10)         ; final User mode #x10
    (check-eq 87 (lle-phys-read32 0 (+ user-log #x6C)) 0)            ; Core 0 on-CPU diff == 0

    ;; 15) Verify Cores 1..3 Worker Userland Telemetry
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (base (+ 88 (* i 10))))
        (declare (type u32 c ul etls base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1) (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2) (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3) (lle-phys-read32 0 (+ ul #x0C)) etls)        ; GetThreadInfo TLS
        (check-eq (+ base 4) (lle-phys-read32 0 (+ ul #x10)) c)           ; GetThreadInfo ideal core
        (check-eq (+ base 5) (lle-phys-read32 0 (+ ul #x14)) err-not-impl) ; GetThreadInfo invalid type
        (check-eq (+ base 6) (lle-phys-read32 0 (+ ul #x18)) 0)           ; Wait1 rc
        (check-eq (+ base 7) (lle-phys-read32 0 (+ ul #x1C)) 1)           ; evt.signaled == 1
        (check-eq (+ base 8) (lle-phys-read32 0 (+ ul #x20)) #x10)        ; final User mode #x10
        (check-eq (+ base 9) (lle-phys-read32 0 (+ ul #x24)) 0)))         ; worker on-CPU diff == 0

    ;; 16) Verify ARM9 Process9 Telemetry, AES-128-CBC Round-Trip (ct0..ct3, dec0..dec3 == pt0..pt3) & SHA-256 H0..H7
    (check-eq 118 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)    ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 119 (lle-phys-read32 1 (+ p9-log #x04)) #x000000C8)    ; PXI_SYNC9 byte #xC8
    (check-eq 120 (lle-phys-read32 1 (+ p9-log #x08)) #x00030080)    ; cmd
    (check-eq 121 (lle-phys-read32 1 (+ p9-log #x0C)) fcram-pt)      ; fcram-pt
    (check-eq 122 (lle-phys-read32 1 (+ p9-log #x10)) fcram-ct)      ; fcram-ct
    (check-eq 123 (lle-phys-read32 1 (+ p9-log #x48)) fcram-dec)     ; fcram-dec
    (check-eq 124 (lle-phys-read32 1 (+ p9-log #x54)) sha-out)       ; sha-out
    (check-eq 125 (lle-phys-read32 1 (+ p9-log #x14)) #x00008000)    ; AES CBC-ENC IRQ9 #15
    (check-eq 126 (lle-phys-read32 1 (+ p9-log #x18)) #x00008000)    ; AES CBC-DEC IRQ9 #15
    (check-eq 127 (lle-phys-read32 1 (+ p9-log #x1C)) #x00200000)    ; SHA-256 IRQ9 #21
    (check-eq 128 (lle-phys-read32 1 (+ p9-log #x20)) 1)             ; SHA_BLKCNT == 1
    (check-eq 129 (lle-phys-read32 1 (+ p9-log #x44)) 0)             ; Process9 on-CPU diff == 0
    (check-eq 130 (lle-phys-read32 0 (+ fcram-ct  #x00)) exp-ct0)
    (check-eq 131 (lle-phys-read32 0 (+ fcram-ct  #x04)) exp-ct1)
    (check-eq 132 (lle-phys-read32 0 (+ fcram-ct  #x08)) exp-ct2)
    (check-eq 133 (lle-phys-read32 0 (+ fcram-ct  #x0C)) exp-ct3)
    (check-eq 134 (lle-phys-read32 0 (+ fcram-dec #x00)) pt0)
    (check-eq 135 (lle-phys-read32 0 (+ fcram-dec #x04)) pt1)
    (check-eq 136 (lle-phys-read32 0 (+ fcram-dec #x08)) pt2)
    (check-eq 137 (lle-phys-read32 0 (+ fcram-dec #x0C)) pt3)
    (check-eq 138 (lle-phys-read32 0 (+ sha-out   #x00)) exp-h0)
    (check-eq 139 (lle-phys-read32 0 (+ sha-out   #x04)) exp-h1)
    (check-eq 140 (lle-phys-read32 0 (+ sha-out   #x08)) exp-h2)
    (check-eq 141 (lle-phys-read32 0 (+ sha-out   #x0C)) exp-h3)
    (check-eq 142 (lle-phys-read32 0 (+ sha-out   #x10)) exp-h4)
    (check-eq 143 (lle-phys-read32 0 (+ sha-out   #x14)) exp-h5)
    (check-eq 144 (lle-phys-read32 0 (+ sha-out   #x18)) exp-h6)
    (check-eq 145 (lle-phys-read32 0 (+ sha-out   #x1C)) exp-h7)

    ;; 17) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 146 *lle-fault* 0)
    (check-eq 147 (arm-irq-line *arm11-0*) 0)
    (check-eq 148 (arm-irq-line *arm11-1*) 0)
    (check-eq 149 (arm-irq-line *arm11-2*) 0)
    (check-eq 150 (arm-irq-line *arm11-3*) 0)
    (check-eq 151 (arm-irq-line *arm9*)    0)
    (check-eq 152 (lle-phys-read32 1 #x10001004) 0)                  ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 153 c) (lle-phys-read32 0 #x17E0010C) 1023))      ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 157 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-sysinfo-clearevt-cbc-rt-batch128)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_sysinfo_clearevt_cbc_rt_batch128 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_sysinfo_clearevt_cbc_rt_batch128: PASS")
  nil)

(main)
