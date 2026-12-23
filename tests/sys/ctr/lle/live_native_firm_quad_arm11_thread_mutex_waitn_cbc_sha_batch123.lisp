;;;; live_native_firm_quad_arm11_thread_mutex_waitn_cbc_sha_batch123.lisp - 3DS (CTR) LLE Batch 123:
;;;;   Live NATIVE_FIRM Quad-ARM11 Threading (SVC #0x08 CreateThread / SVC #0x09 ExitThread /
;;;;   SVC #0x0B GetThreadPriority / SVC #0x0C SetThreadPriority) +
;;;;   Kernel Mutex (SVC #0x13 CreateMutex / SVC #0x14 ReleaseMutex / SVC #0x24 WaitSynchronization1) +
;;;;   Multi-Handle SVC #0x25 WaitSynchronizationN (wait_all=1) + SVC #0x23 CloseHandle +
;;;;   ARM9 Process9 Chained Hardware AES-128-CBC (#x10009000, IRQ9 #15) +
;;;;   SHA-256 (#x1000A000, IRQ9 #21) over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC #x17E AP=1 Kernel-only 1 MiB Sections;
;;;;        HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 Coarse Page Table #xFFF -> L2 Small Page
;;;;        #xF0 AP=1 Kernel-only) + SCTLR M=1, V=1 (HIVECS).
;;;;      - Core 0 drops to User mode (#x10) with SP_usr; Cores 1..3 mark sched_ready=1 and wait in
;;;;        kernel WFI for GIC SGI #4 thread dispatch from Core 0's SVC #0x08 CreateThread.
;;;;   2) Kernel Mutex & Quad-Core Thread Dispatch:
;;;;      - Core 0 creates a kernel Mutex via SVC #0x13 CreateMutex(initially_locked=0 -> #x00030001).
;;;;      - Core 0 creates 3 worker threads (T1..T3) via SVC #0x08 CreateThread targeting Cores 1..3
;;;;        with distinct entry PCs, args (#xA1110001..#xA3330003), user stacks, and priorities
;;;;        (#x30, #x28, #x20) -> handles #x00040001..#x00040003, dispatched via GIC SGI #4.
;;;;      - Core 0 queries/updates T1's priority via SVC #0x0B (-> #x30), SVC #0x0C (-> #x18),
;;;;        SVC #0x0B (-> #x18), and negative SVC #0x0C (#x40 -> ERR_OUT_OF_RANGE #xE0E01BF5).
;;;;      - Each worker enters User mode (#x10) at its exact requested entry PC, r0=arg, sp=stack,
;;;;        acquires the Mutex via SVC #0x24 WaitSynchronization1 (blocking on contention and waking
;;;;        via GIC SGI #5), updates a shared non-atomic accumulator + XOR + counter inside a timed
;;;;        critical section, releases the Mutex via SVC #0x14 ReleaseMutex, and terminates via
;;;;        SVC #0x09 ExitThread (marking thread signaled, waking Core 0 via GIC SGI #2, and
;;;;        redirecting to User mode #x10 park PC without returning to caller).
;;;;   3) Multi-Handle SVC #0x25 WaitSynchronizationN (wait_all=1) & ARM9 Process9 AES-CBC + SHA-256:
;;;;      - Core 0 waits on [#x00040001, #x00040002, #x00040003] via SVC #0x25 (wait_all=1 -> rc=0).
;;;;      - Core 0 sends the accumulated 16-byte result block over PXI11->9 (IRQ9 #12, sync #xC3)
;;;;        to ARM9 Process9; ARM9 encrypts it with hardware AES-128-CBC (mode 5, IRQ9 #15), hashes
;;;;        the 16-byte ciphertext with hardware SHA-256 (mode 0, IRQ9 #21), stores ct0..ct3 and
;;;;        sha_h0..sha_h7 to FCRAM, and returns (0, ct0, sha_h0) over PXI9->11 (GIC SPI #x50).
;;;;      - Core 0 verifies all 4 ct0..ct3 and all 8 sha_h0..sha_h7 in User mode (#x10), closes all
;;;;        4 handles (T1..T3 + Mutex) via SVC #0x23 CloseHandle, verifies double-close returns
;;;;        ERR_INVALID_HANDLE (#xD8E007F7), and parks cleanly in User mode (#x10).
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

(defun emit-lsl-imm (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00000
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-lsr-imm (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00020
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-lsl-reg (rd rm rs)
  (declare (type u32 rd rm rs))
  (emit-w (logior #xE1A00010
                  (ash (logand rd #xF) 12)
                  (ash (logand rs #xF) 8)
                  (logand rm #xF)))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-subs-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2500000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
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

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-str-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7800100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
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

(defun emit-bcs (target)
  (declare (type u32 target))
  (emit-branch #x2A000000 target))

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

;;; ---- Main Batch 123 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-thread-mutex-waitn-cbc-sha-batch123 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)
         ;; FCRAM Process9 crypto output buffer (+0x00..+0x0C ct0..ct3, +0x10..+0x2C sha_h0..sha_h7)
         (crypto-out      #x20008000)
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init + SGI #4 dispatch
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Core 0 SP_usr = #x1FF81500; T1..T3 = #x1FF81600..#x1FF81800
         (a11-user        #x1FF82000)       ; Core 0 main + T1..T3 worker entry points & body
         (t1-entry        (+ a11-user #x480))
         (t2-entry        (+ a11-user #x4A0))
         (t3-entry        (+ a11-user #x4C0))
         (w-body          (+ a11-user #x4E0))
         (a11-park-w      (+ a11-user #x680)) ; Worker ExitThread target park PC (User mode #x10)
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log
         (mtx-tab         #x1FF83200)       ; Kernel Mutex object + spinlock + waitqueue
         (thr-tab         #x1FF83300)       ; Kernel Thread table (slot 0 ctrl + slots 1..3)
         (mtx-work        #x1FF83400)       ; Shared non-atomic accumulator + per-worker log
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000 (AP=1)
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 AES-128-CBC + SHA-256 PXI service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Handle / Error / Thread constants
         (mtx-handle      #x00030001)       ; SVC #0x13 CreateMutex handle
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (t1-handle       #x00040001)       ; SVC #0x08 CreateThread T1 handle
         (t2-handle       #x00040002)       ; SVC #0x08 CreateThread T2 handle
         (t3-handle       #x00040003)       ; SVC #0x08 CreateThread T3 handle
         (t1-arg          #xA1110001)
         (t2-arg          #xA2220002)
         (t3-arg          #xA3330003)
         (t1-sp           #x1FF81600)
         (t2-sp           #x1FF81700)
         (t3-sp           #x1FF81800)
         (err-out-range   #xE0E01BF5)       ; ERR_OUT_OF_RANGE (priority >= #x40)
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         ;; Accumulated worker plaintext block (order-independent sum + XOR + marker):
         ;;   pt0 = (A1110001 + A2220002 + A3330003) mod 2^32 = #xE6660006
         ;;   pt1 = (A1110001 ^ A2220002 ^ A3330003)          = #xA0000000
         ;;   pt2 = #xB1230003 (batch 123 | count=3)
         ;;   pt3 = #x33445323 ("3DS#")
         (exp-acc         #xE6660006)
         (exp-xor         #xA0000000)
         (pt2-const       #xB1230003)
         (pt3-const       #x33445323)
         ;; NIST FIPS-197 AES-128 key (slot #x11) & CBC IV
         (aes-k0          #x2B7E1516)
         (aes-k1          #x28AED2A6)
         (aes-k2          #xABF71588)
         (aes-k3          #x09CF4F3C)
         (aes-iv0         #x00010203)
         (aes-iv1         #x04050607)
         (aes-iv2         #x08090A0B)
         (aes-iv3         #x0C0D0E0F)
         ;; Python-verified AES-128-CBC(key, iv, pt0..pt3) ciphertext words (BE):
         (exp-ct0         #xCA496125)
         (exp-ct1         #xA4949DA5)
         (exp-ct2         #x1126AB89)
         (exp-ct3         #xAAE320C3)
         ;; Python-verified SHA-256(ct0..ct3 bytes) digest words (BE):
         (exp-sha0        #xBD969311)
         (exp-sha1        #x757133B0)
         (exp-sha2        #x0DD8DB6E)
         (exp-sha3        #x68D20583)
         (exp-sha4        #x6B575992)
         (exp-sha5        #x3BCA7433)
         (exp-sha6        #xF51F7143)
         (exp-sha7        #x10E9D5A7)
         ;; Assembly-time park PCs
         (a11-park0       0)
         (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec crypto-out a11-kern tls-base user-sp0 a11-user
                   t1-entry t2-entry t3-entry w-body a11-park-w
                   kern-log mtx-tab thr-tab mtx-work user-log svc-sp0 hivecs-pa
                   p9-entry p9-log mtx-handle pxi-handle t1-handle t2-handle t3-handle
                   t1-arg t2-arg t3-arg t1-sp t2-sp t3-sp err-out-range err-inv-handle
                   exp-acc exp-xor pt2-const pt3-const
                   aes-k0 aes-k1 aes-k2 aes-k3 aes-iv0 aes-iv1 aes-iv2 aes-iv3
                   exp-ct0 exp-ct1 exp-ct2 exp-ct3
                   exp-sha0 exp-sha1 exp-sha2 exp-sha3 exp-sha4 exp-sha5 exp-sha6 exp-sha7
                   a11-park0 a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9) + GIC SGI #2 (Worker ExitThread -> WaitN)
    ;;    - Cores 1..3: GIC SGI #4 (CreateThread dispatch) + GIC SGI #5 (ReleaseMutex wakeup)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 2 0)
    (gic-enable-core-id 4 1)
    (gic-enable-core-id 4 2)
    (gic-enable-core-id 4 3)
    (gic-enable-core-id 5 1)
    (gic-enable-core-id 5 2)
    (gic-enable-core-id 5 3)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11, #15 = AES, #21 = SHA) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, crypto buffer, TLS pages, kernel tables, and telemetry logs
    (lle-zero-range ttbr0 #x5000)
    (dotimes (i 16)
      (lle-phys-write32 0 (+ crypto-out (* i 4)) 0))
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ mtx-tab  (* i 4)) 0)
      (lle-phys-write32 0 (+ thr-tab  (* i 4)) 0)
      (lle-phys-write32 0 (+ mtx-work (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))

    ;; 4) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC): AP=1 Kernel-only 1 MiB Sections
    ;;    - #xFFF -> L2 l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))

    ;; 5) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handlers at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xC00))
    (setq *emit-pc* (+ hivecs-pa #x08))
    (emit-b (+ hivecs-pa #x040))            ; HIVECS SVC vector (+0x08) -> #xFFFF0040

    ;; 5a) SVC Dispatcher at PA #x1FFF4040 (VA #xFFFF0040):
    ;;     Preserves r4-r11, lr; [sp, #0] = caller r4, [sp, #32] = caller lr.
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x08)
    (emit-beq (+ hivecs-pa #x100))          ; SVC #0x08 -> CreateThread
    (emit-cmp-imm 4 #x09)
    (emit-beq (+ hivecs-pa #x1E0))          ; SVC #0x09 -> ExitThread
    (emit-cmp-imm 4 #x0B)
    (emit-beq (+ hivecs-pa #x2C0))          ; SVC #0x0B -> GetThreadPriority
    (emit-cmp-imm 4 #x0C)
    (emit-beq (+ hivecs-pa #x340))          ; SVC #0x0C -> SetThreadPriority
    (emit-cmp-imm 4 #x13)
    (emit-beq (+ hivecs-pa #x400))          ; SVC #0x13 -> CreateMutex
    (emit-cmp-imm 4 #x14)
    (emit-beq (+ hivecs-pa #x480))          ; SVC #0x14 -> ReleaseMutex
    (emit-cmp-imm 4 #x24)
    (emit-beq (+ hivecs-pa #x5A0))          ; SVC #0x24 -> WaitSynchronization1 (Mutex)
    (emit-cmp-imm 4 #x25)
    (emit-beq (+ hivecs-pa #x700))          ; SVC #0x25 -> WaitSynchronizationN (wait_all=1)
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x840))          ; SVC #0x23 -> CloseHandle
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x9A0))          ; SVC #0x32 -> SendSyncRequest (PXI)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x100))
      (error "SVC dispatcher overflow"))

    ;; 5b) SVC #0x08 (CreateThread) at +0x100:
    ;;     r0=priority (0..#x3F), r1=entry_pc, r2=arg, r3=stack_top, [sp,#0]=proc_id (1..3)
    ;;     Dispatches target core via GIC SGI #4; returns r0=0, r1=#x00040000+proc_id.
    (setq *emit-pc* (+ hivecs-pa #x100))
    (emit-cmp-imm 0 #x40)
    (emit-bcs (+ hivecs-pa #x1C0))          ; priority >= #x40 -> ERR_OUT_OF_RANGE
    (emit-ldr 6 13 #x00)                    ; r6 = proc_id (1..3) from saved caller r4
    (emit-lit 7 thr-tab)
    (emit-add-lsl 7 7 6 5)                  ; r7 = thr-tab + proc_id * #x20
    ;; Wait until target secondary core has completed MMU init (sched_ready == 1)
    (let ((wait-rdy *emit-pc*))
      (declare (type u32 wait-rdy))
      (emit-ldr 8 7 #x18)
      (emit-cmp-imm 8 1)
      (emit-bne wait-rdy))
    (emit-lit 8 #x00040000)
    (emit-add-reg 8 8 6)                    ; r8 = thread handle (#x00040001..#x00040003)
    (emit-str 8 7 #x00)                     ; thr.handle    = #x00040000 + proc_id
    (emit-str 1 7 #x08)                     ; thr.entry_pc  = entry_pc
    (emit-str 2 7 #x0C)                     ; thr.arg       = arg
    (emit-str 3 7 #x10)                     ; thr.stack_top = stack_top
    (emit-str 0 7 #x14)                     ; thr.priority  = priority
    (emit-mov 2 1)
    (emit-str 2 7 #x04)                     ; thr.state     = 1 (RUNNING)
    (emit-dmb-reg 2)
    (emit-add-imm 2 11 #x10)
    (emit-str-idx4 8 2 6)                   ; kern-log[0x10 + proc_id*4] = thread handle
    ;; Trigger GIC SGI #4 to target core: GICD_SGIR = (1 << (16 + proc_id)) | 4
    (emit-mov 2 1)
    (emit-lsl-reg 2 2 6)
    (emit-lsl-imm 2 2 16)
    (emit-mov 3 4)
    (emit-orr 2 2 3)
    (emit-lit 3 #x17E01000)
    (emit-str 2 3 #xF00)                    ; GICD_SGIR -> wakes target core from WFI!
    (emit-mov-reg 1 8)                      ; r1 = thread handle
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1C0))
      (error "SVC #0x08 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x1C0))
    (emit-lit 0 err-out-range)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1E0))
      (error "SVC #0x08 handler overflow"))

    ;; 5c) SVC #0x09 (ExitThread) at +0x1E0:
    ;;     Marks thread signaled (state=2), sets bit core_id in exited_mask, wakes Core 0 via
    ;;     GIC SGI #2 if Core 0 is waiting in WaitSynchronizationN and all target threads exited,
    ;;     and redirects saved lr to a11-park-w (User mode #x10) so ExitThread never returns.
    (setq *emit-pc* (+ hivecs-pa #x1E0))
    (emit-lit 8 thr-tab)                    ; r8 = thr-tab (ctrl block at +0x00)
    ;; Acquire thr_lock at [thr-tab + #x00]
    (let ((tl-acq *emit-pc*))
      (declare (type u32 tl-acq))
      (emit-ldrex 2 8)
      (emit-cmp-imm 2 0)
      (emit-bne tl-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 8)
      (emit-cmp-imm 6 0)
      (emit-bne tl-acq))
    (emit-dmb-reg 2)
    ;; Mark thr-tab[core].state = 2 (EXITED/signaled)
    (emit-add-lsl 7 8 9 5)
    (emit-mov 2 2)
    (emit-str 2 7 #x04)
    ;; Update exited_mask |= (1 << core_id) and exit_count++
    (emit-mov 2 1)
    (emit-lsl-reg 2 2 9)
    (emit-ldr 3 8 #x04)
    (emit-orr 3 3 2)
    (emit-str 3 8 #x04)                     ; thr-tab[0x04] = exited_mask
    (emit-ldr 6 8 #x08)
    (emit-add-imm 6 6 1)
    (emit-str 6 8 #x08)                     ; thr-tab[0x08] = exit_count
    ;; If Core 0 is waiting in WaitN and (exited_mask & target_mask) == target_mask, send SGI #2
    (emit-ldr 2 8 #x0C)                     ; waitn_waiting
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x280))
    (emit-ldr 6 8 #x10)                     ; waitn_target_mask (#x0E)
    (emit-and-reg 2 3 6)
    (emit-cmp-reg 2 6)
    (emit-bne (+ hivecs-pa #x280))
    (emit-mov 2 0)
    (emit-str 2 8 #x0C)                     ; waitn_waiting = 0
    (emit-mov 2 1)
    (emit-str 2 8 #x14)                     ; waitn_sgi2_sent = 1
    (emit-dmb-reg 2)
    (emit-lit 6 #x17E01000)
    (emit-lit 7 #x00010002)                 ; GIC SGI #2 -> Core 0
    (emit-str 7 11 #x88)                    ; kern-log[0x88] = #x00010002
    (emit-str 7 6 #xF00)                    ; GICD_SGIR -> wakes Core 0 WaitSynchronizationN!
    (when (> *emit-pc* (+ hivecs-pa #x280))
      (error "SVC #0x09 sgi2 path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x280))
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; release thr_lock = 0
    (emit-dmb-reg 2)
    (emit-add-imm 2 11 #x20)
    (emit-str-idx4 4 2 9)                   ; kern-log[0x20 + core*4] = #x09
    ;; Redirect return PC (saved lr at [sp, #32]) to a11-park-w in User mode #x10
    (emit-lit 2 a11-park-w)
    (emit-str 2 13 32)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x2C0))
      (error "SVC #0x09 handler overflow"))

    ;; 5d) SVC #0x0B (GetThreadPriority) at +0x2C0:
    ;;     r1 = thread handle (#x00040001..#x00040003) -> returns r0=0, r1=priority
    (setq *emit-pc* (+ hivecs-pa #x2C0))
    (emit-and-imm 6 1 #xFF)                 ; r6 = slot (1..3)
    (emit-cmp-imm 6 0)
    (emit-beq (+ hivecs-pa #x320))
    (emit-cmp-imm 6 4)
    (emit-bcs (+ hivecs-pa #x320))
    (emit-lit 7 thr-tab)
    (emit-add-lsl 7 7 6 5)
    (emit-ldr 2 7 #x00)
    (emit-cmp-reg 2 1)
    (emit-bne (+ hivecs-pa #x320))
    (emit-ldr 2 7 #x04)
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x320))
    (emit-ldr 1 7 #x14)                     ; r1 = thr.priority
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x320))
      (error "SVC #0x0B match path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x320))
    (emit-lit 0 err-inv-handle)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x340))
      (error "SVC #0x0B handler overflow"))

    ;; 5e) SVC #0x0C (SetThreadPriority) at +0x340:
    ;;     r0 = thread handle, r1 = new priority (0..#x3F; >= #x40 -> ERR_OUT_OF_RANGE #xE0E01BF5)
    (setq *emit-pc* (+ hivecs-pa #x340))
    (emit-cmp-imm 1 #x40)
    (emit-bcs (+ hivecs-pa #x3C0))          ; priority >= #x40 -> ERR_OUT_OF_RANGE
    (emit-and-imm 6 0 #xFF)
    (emit-lit 7 thr-tab)
    (emit-add-lsl 7 7 6 5)
    (emit-ldr 2 7 #x00)
    (emit-cmp-reg 2 0)
    (emit-bne (+ hivecs-pa #x3E0))
    (emit-ldr 2 7 #x04)
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x3E0))
    (emit-str 1 7 #x14)                     ; thr.priority = r1
    (emit-str 1 11 #x08)                    ; kern-log[0x08] = updated priority (#x18)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x3C0))
      (error "SVC #0x0C match path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x3C0))
    (emit-lit 0 err-out-range)              ; #xE0E01BF5
    (emit-str 0 11 #x0C)                    ; kern-log[0x0C] = #xE0E01BF5
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x3E0))
      (error "SVC #0x0C range error overflow"))
    (setq *emit-pc* (+ hivecs-pa #x3E0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x400))
      (error "SVC #0x0C handler overflow"))

    ;; 5f) SVC #0x13 (CreateMutex) at +0x400:
    ;;     r1 = initially_locked (0) -> returns r0=0, r1=mtx-handle (#x00030001)
    (setq *emit-pc* (+ hivecs-pa #x400))
    (emit-lit 8 mtx-tab)
    (emit-lit 6 mtx-handle)
    (emit-str 6 8 #x00)                     ; mtx.handle = #x00030001
    (emit-mov 2 1)
    (emit-str 2 8 #x04)                     ; mtx.valid  = 1
    (emit-str 1 8 #x0C)                     ; mtx.locked = initially_locked (0)
    (emit-mov 2 0)
    (emit-str 2 8 #x10)                     ; mtx.owner  = 0
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x13
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = #x00030001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x480))
      (error "SVC #0x13 handler overflow"))

    ;; 5g) SVC #0x14 (ReleaseMutex) at +0x480:
    ;;     r0 = mtx-handle -> unlocks mutex and wakes any waiting workers via GIC SGI #5.
    (setq *emit-pc* (+ hivecs-pa #x480))
    (emit-lit 8 mtx-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x580))
    (emit-ldr 2 8 #x00)
    (emit-cmp-reg 2 0)
    (emit-bne (+ hivecs-pa #x580))
    (emit-add-imm 7 8 #x08)                 ; &mtx.spin
    (let ((ms-acq *emit-pc*))
      (declare (type u32 ms-acq))
      (emit-ldrex 2 7)
      (emit-cmp-imm 2 0)
      (emit-bne ms-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 7)
      (emit-cmp-imm 6 0)
      (emit-bne ms-acq))
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 8 #x0C)                     ; mtx.locked = 0
    (emit-str 2 8 #x10)                     ; mtx.owner  = 0
    (emit-ldr 2 8 #x1C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x1C)                     ; mtx.rel_count++
    ;; Check wait_mask; if non-zero, clear it and send GIC SGI #5 to all waiting cores
    (emit-ldr 6 8 #x14)                     ; r6 = mtx.wait_mask
    (emit-cmp-imm 6 0)
    (emit-beq (+ hivecs-pa #x550))
    (emit-mov 2 0)
    (emit-str 2 8 #x14)                     ; mtx.wait_mask = 0
    (emit-ldr 2 8 #x24)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x24)                     ; mtx.sgi5_count++
    (emit-dmb-reg 2)
    (emit-lsl-imm 2 6 16)                   ; target_list = wait_mask << 16
    (emit-mov 3 5)
    (emit-orr 2 2 3)                        ; GICD_SGIR = (wait_mask << 16) | 5 (SGI #5)
    (emit-lit 3 #x17E01000)
    (emit-str 2 3 #xF00)                    ; wake waiting worker(s) from WFI!
    (when (> *emit-pc* (+ hivecs-pa #x550))
      (error "SVC #0x14 wake path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x550))
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 7 #x00)                     ; release mtx.spin = 0
    (emit-dmb-reg 2)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x580))
      (error "SVC #0x14 release path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x580))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x5A0))
      (error "SVC #0x14 handler overflow"))

    ;; 5h) SVC #0x24 (WaitSynchronization1 — Mutex acquire) at +0x5A0:
    ;;     r0 = mtx-handle -> acquires mutex; if contended, adds core to wait_mask and WFI
    ;;     until ReleaseMutex sends GIC SGI #5, then acks GICC_IAR/EOIR and retries.
    (setq *emit-pc* (+ hivecs-pa #x5A0))
    (emit-lit 8 mtx-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x6E0))
    (emit-ldr 2 8 #x00)
    (emit-cmp-reg 2 0)
    (emit-bne (+ hivecs-pa #x6E0))
    (emit-add-imm 7 8 #x08)                 ; &mtx.spin
    (let ((mtx-try *emit-pc*))
      (declare (type u32 mtx-try))
      ;; Acquire mtx.spin
      (let ((sp-acq *emit-pc*))
        (declare (type u32 sp-acq))
        (emit-ldrex 2 7)
        (emit-cmp-imm 2 0)
        (emit-bne sp-acq)
        (emit-mov 3 1)
        (emit-strex 6 3 7)
        (emit-cmp-imm 6 0)
        (emit-bne sp-acq))
      (emit-dmb-reg 2)
      ;; Check mtx.locked
      (emit-ldr 2 8 #x0C)
      (emit-cmp-imm 2 0)
      (emit-bne (+ hivecs-pa #x650))        ; locked -> wait in WFI for SGI #5
      ;; Unlocked! Acquire mutex for core_id (r9)
      (emit-mov 2 1)
      (emit-str 2 8 #x0C)                   ; mtx.locked = 1
      (emit-str 9 8 #x10)                   ; mtx.owner  = core_id
      (emit-ldr 2 8 #x18)
      (emit-add-imm 2 2 1)
      (emit-str 2 8 #x18)                   ; mtx.acq_count++
      (emit-dmb-reg 2)
      (emit-mov 2 0)
      (emit-str 2 7 #x00)                   ; release mtx.spin = 0
      (emit-dmb-reg 2)
      (emit-mov 0 0)
      (emit-w #xE8BD4FF0)
      (emit-w #xE1B0F00E)
      (when (> *emit-pc* (+ hivecs-pa #x650))
        (error "SVC #0x24 acquire path overflow"))
      ;; Contended path at +0x650: register in wait_mask, release spin, WFI for SGI #5
      (setq *emit-pc* (+ hivecs-pa #x650))
      (emit-mov 2 1)
      (emit-lsl-reg 2 2 9)
      (emit-ldr 3 8 #x14)
      (emit-orr 3 3 2)
      (emit-str 3 8 #x14)                   ; mtx.wait_mask |= (1 << core_id)
      (emit-ldr 2 8 #x20)
      (emit-add-imm 2 2 1)
      (emit-str 2 8 #x20)                   ; mtx.contend_count++
      (emit-dmb-reg 2)
      (emit-mov 2 0)
      (emit-str 2 7 #x00)                   ; release mtx.spin = 0
      (emit-dmb-reg 2)
      (emit-wfi)
      (emit-ldr 3 10 #x0C)                  ; GICC_IAR (SGI #5 from releasing core)
      (emit-str 3 10 #x10)                  ; GICC_EOIR
      (emit-lit 6 #x000003FF)
      (emit-and-reg 2 3 6)                  ; r2 = 5 (SGI #5)
      (emit-add-imm 6 11 #x30)
      (emit-str-idx4 2 6 9)                 ; kern-log[0x30 + core*4] = 5
      (emit-b mtx-try))
    (when (> *emit-pc* (+ hivecs-pa #x6E0))
      (error "SVC #0x24 contend path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x6E0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x700))
      (error "SVC #0x24 handler overflow"))

    ;; 5i) SVC #0x25 (WaitSynchronizationN, wait_all=1) at +0x700:
    ;;     r1 = handles_ptr, r2 = count (3), r3 = wait_all (1)
    ;;     Waits until all 3 worker threads (T1..T3) have exited via SVC #0x09 (GIC SGI #2).
    (setq *emit-pc* (+ hivecs-pa #x700))
    (emit-cmp-imm 2 3)
    (emit-bne (+ hivecs-pa #x820))
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #x820))
    ;; Validate all 3 thread handles against thr-tab[1..3]
    (emit-lit 8 thr-tab)
    (emit-ldr 2 1 #x00) (emit-ldr 6 8 #x20) (emit-cmp-reg 2 6) (emit-bne (+ hivecs-pa #x820))
    (emit-ldr 2 1 #x04) (emit-ldr 6 8 #x40) (emit-cmp-reg 2 6) (emit-bne (+ hivecs-pa #x820))
    (emit-ldr 2 1 #x08) (emit-ldr 6 8 #x60) (emit-cmp-reg 2 6) (emit-bne (+ hivecs-pa #x820))
    ;; Acquire thr_lock at [thr-tab + #x00]
    (let ((wn-acq *emit-pc*))
      (declare (type u32 wn-acq))
      (emit-ldrex 2 8)
      (emit-cmp-imm 2 0)
      (emit-bne wn-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 8)
      (emit-cmp-imm 6 0)
      (emit-bne wn-acq))
    (emit-dmb-reg 2)
    (emit-ldr 6 8 #x04)                     ; exited_mask
    (emit-mov 2 #x0E)                       ; target_mask = bits 1..3 (#x0E)
    (emit-and-reg 3 6 2)
    (emit-cmp-reg 3 2)
    (emit-beq (+ hivecs-pa #x7F0))          ; all 3 already exited
    ;; Register waiter and park in WFI for GIC SGI #2
    (emit-str 2 8 #x10)                     ; waitn_target_mask = #x0E
    (emit-mov 2 1)
    (emit-str 2 8 #x0C)                     ; waitn_waiting = 1
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; release thr_lock = 0
    (emit-dmb-reg 2)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR (SGI #2 from last exiting worker)
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-lit 6 #x000003FF)
    (emit-and-reg 2 3 6)                    ; r2 = 2 (SGI #2)
    (emit-str 4 11 #x80)                    ; kern-log[0x80] = #x25
    (emit-str 2 11 #x84)                    ; kern-log[0x84] = 2 (SGI #2)
    (emit-mov 0 0)
    (emit-mov 1 3)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x7F0))
      (error "SVC #0x25 wait path overflow"))
    ;; Already-signaled fast return at +0x7F0
    (setq *emit-pc* (+ hivecs-pa #x7F0))
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; release thr_lock = 0
    (emit-dmb-reg 2)
    (emit-str 4 11 #x80)                    ; kern-log[0x80] = #x25
    (emit-mov 0 0)
    (emit-mov 1 3)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x820))
      (error "SVC #0x25 fast path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x820))
    (emit-lit 0 err-inv-handle)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x840))
      (error "SVC #0x25 handler overflow"))

    ;; 5j) SVC #0x23 (CloseHandle) at +0x840:
    ;;     Closes mtx-handle (#x00030001) or thread handle (#x00040001..#x00040003),
    ;;     else returns ERR_INVALID_HANDLE (#xD8E007F7).
    (setq *emit-pc* (+ hivecs-pa #x840))
    (emit-lit 8 thr-tab)
    (emit-lit 6 mtx-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x8C0))          ; not mutex -> check thread handles
    ;; Mutex close path
    (emit-lit 7 mtx-tab)
    (emit-ldr 2 7 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x960))          ; already closed -> ERR_INVALID_HANDLE
    (emit-mov 2 0)
    (emit-str 2 7 #x00)                     ; mtx.handle = 0
    (emit-str 2 7 #x04)                     ; mtx.valid  = 0
    (emit-str 0 11 #x40)                    ; kern-log[0x40] = closed mtx-handle
    (emit-ldr 2 8 #x18)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x18)                     ; thr-tab[0x18] = close_count++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x8C0))
      (error "SVC #0x23 mutex path overflow"))
    ;; Thread handle close path at +0x8C0
    (setq *emit-pc* (+ hivecs-pa #x8C0))
    (emit-and-imm 6 0 #xFF)                 ; slot 1..3
    (emit-cmp-imm 6 0)
    (emit-beq (+ hivecs-pa #x960))
    (emit-cmp-imm 6 4)
    (emit-bcs (+ hivecs-pa #x960))
    (emit-add-lsl 7 8 6 5)                  ; thr-tab + slot * #x20
    (emit-ldr 2 7 #x00)
    (emit-cmp-reg 2 0)
    (emit-bne (+ hivecs-pa #x960))
    (emit-ldr 2 7 #x04)
    (emit-cmp-imm 2 0)
    (emit-beq (+ hivecs-pa #x960))
    (emit-mov 2 0)
    (emit-str 2 7 #x00)                     ; thr.handle = 0
    (emit-str 2 7 #x04)                     ; thr.state  = 0
    (emit-add-imm 2 11 #x40)
    (emit-str-idx4 0 2 6)                   ; kern-log[0x40 + slot*4] = closed thread handle
    (emit-ldr 2 8 #x18)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x18)                     ; thr-tab[0x18] = close_count++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x960))
      (error "SVC #0x23 thread path overflow"))
    ;; Invalid / double-close path at +0x960
    (setq *emit-pc* (+ hivecs-pa #x960))
    (emit-ldr 2 8 #x1C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x1C)                     ; thr-tab[0x1C] = inv_close_count++
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x9A0))
      (error "SVC #0x23 handler overflow"))

    ;; 5k) SVC #0x32 (SendSyncRequest — Core 0 -> ARM9 Process9 PXI) at +0x9A0:
    ;;     Sends 4 plaintext words from Core 0 TLS [0x80..0x8C] over PXI11->9 (IRQ9 #12, #xC3),
    ;;     waits in WFI for ARM9 reply (GIC SPI #x50, #x93), pops (result, ct0, sha_h0), and
    ;;     copies all 12 FCRAM crypto-out words (ct0..ct3, sha_h0..sha_h7) into TLS [0x90..0xBC].
    (setq *emit-pc* (+ hivecs-pa #x9A0))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xBC0))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; PXI_SEND11[0] = pt0 (shared_acc)
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; PXI_SEND11[1] = pt1 (shared_xor)
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; PXI_SEND11[2] = pt2 (#xB1230003)
    (emit-ldr 2 5 #x8C) (emit-str 2 4 #x08) ; PXI_SEND11[3] = pt3 (#x33445323)
    (emit-lit 1 #xA000C300)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xC3
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x93
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x93
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = ct0
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11[2] = sha_h0
    (emit-str 6 5 #x80)                     ; TLS[0x80] = result (0)
    (emit-str 7 5 #x84)                     ; TLS[0x84] = ct0
    (emit-str 8 5 #x88)                     ; TLS[0x88] = sha_h0
    ;; Copy all 12 words (ct0..ct3, sha_h0..sha_h7) from FCRAM crypto-out -> TLS [0x90..0xBC]
    (emit-lit 6 crypto-out)
    (dotimes (i 12)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #x90 (* i 4))))
    (emit-ldr 2 11 #x68)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x68)                    ; kern-log[0x68] = pxi_count (1)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xBC0))
      (error "SVC #0x32 PXI path overflow"))
    (setq *emit-pc* (+ hivecs-pa #xBC0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xC00))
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
    ;; Branch: Cores 1..3 -> secondary kernel idle WFI waiting for GIC SGI #4 (+0x100)
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-kern #x100))
    ;; Core 0: initialize PXI11 FIFO + PXI_SYNC11 IRQ_EN, drop to User mode #x10 -> a11-user
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)
    (emit-lit 3 user-sp0)
    (emit-add-lsl 3 3 6 8)                  ; Core 0 SP_usr = #x1FF81500
    (emit-lit 1 a11-user)
    (emit-msr-cpsr-c #xD0)                  ; User mode (#x10)
    (emit-mov-reg 13 3)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x100))
      (error "ARM11 Core 0 kernel init overflow"))

    ;; Secondary cores (1..3) kernel thread dispatcher at +0x100:
    ;; Sets sched_ready=1, waits in WFI for GIC SGI #4 from Core 0's SVC #0x08 CreateThread,
    ;; acks GICC_IAR/EOIR, loads (entry_pc, arg, stack_top), and drops to User mode #x10!
    (setq *emit-pc* (+ a11-kern #x100))
    (emit-lit 7 thr-tab)
    (emit-add-lsl 7 7 5 5)                  ; r7 = thr-tab + core_id * #x20
    (emit-mov 2 1)
    (emit-str 2 7 #x18)                     ; thr[core].sched_ready = 1
    (emit-dmb-reg 2)
    (emit-wfi)
    (emit-lit 10 #x17E00100)                ; GICC base
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR (SGI #4 from Core 0)
    (emit-str 3 10 #x10)                    ; GICC_EOIR
    (emit-lit 2 #x000003FF)
    (emit-and-reg 2 3 2)
    (emit-str 2 7 #x1C)                     ; thr[core].sgi4_iar = 4
    ;; Load thread context: r1=entry_pc, r0=arg, r3=stack_top
    (emit-ldr 1 7 #x08)
    (emit-ldr 0 7 #x0C)
    (emit-ldr 3 7 #x10)
    (emit-msr-cpsr-c #xD0)                  ; Drop to User mode (#x10)
    (emit-mov-reg 13 3)                     ; SP_usr = requested worker stack_top
    (emit-bx 1)                             ; Jump to exact requested entry_pc with r0 = arg!
    (when (> *emit-pc* (+ a11-kern #x300))
      (error "ARM11 secondary kernel init overflow"))

    ;; 7) Assemble Quad-ARM11 Userland (Core 0 Main + T1..T3 Workers) at #x1FF82000 (lit #x1FF82700)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x700))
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

    ;;     1. SVC #0x13 CreateMutex(initially_locked=0) -> r6 = mtx-handle (#x00030001)
    (emit-mov 0 0)
    (emit-mov 1 0)
    (emit-swi #x13)
    (emit-mov-reg 2 0)
    (emit-mov-reg 6 1)                      ; r6 = mtx-handle (#x00030001)
    (emit-str 2 11 #x0C)                    ; user-log[0][0x0C] = 0
    (emit-chk-reg 2 0)
    (emit-str 6 11 #x10)                    ; user-log[0][0x10] = #x00030001
    (emit-chk-reg 6 mtx-handle)

    ;;     2. SVC #0x08 CreateThread T1..T3 on Cores 1..3 (save r4=TLS across r4=proc_id)
    ;;        Store handles into Core 0 TLS [0x40..0x48] for WaitSynchronizationN!
    ;;        T1: prio=#x30, entry=t1-entry, arg=t1-arg, sp=t1-sp, proc_id=1 -> #x00040001
    (emit-mov-reg 10 4)                     ; r10 = Core 0 TLS (saved while r4 holds proc_id)
    (emit-mov 0 #x30)
    (emit-lit 1 t1-entry)
    (emit-lit 2 t1-arg)
    (emit-lit 3 t1-sp)
    (emit-mov 4 1)
    (emit-swi #x08)
    (emit-mov-reg 2 0)
    (emit-mov-reg 7 1)                      ; r7 = t1-handle (#x00040001)
    (emit-str 7 10 #x40)                    ; [TLS+0x40] = t1-handle
    (emit-chk-reg 2 0)
    (emit-chk-reg 7 t1-handle)
    ;;        T2: prio=#x28, entry=t2-entry, arg=t2-arg, sp=t2-sp, proc_id=2 -> #x00040002
    (emit-mov 0 #x28)
    (emit-lit 1 t2-entry)
    (emit-lit 2 t2-arg)
    (emit-lit 3 t2-sp)
    (emit-mov 4 2)
    (emit-swi #x08)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)                      ; r3 = t2-handle (#x00040002)
    (emit-str 3 10 #x44)                    ; [TLS+0x44] = t2-handle
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 t2-handle)
    ;;        T3: prio=#x20, entry=t3-entry, arg=t3-arg, sp=t3-sp, proc_id=3 -> #x00040003
    (emit-mov 0 #x20)
    (emit-lit 1 t3-entry)
    (emit-lit 2 t3-arg)
    (emit-lit 3 t3-sp)
    (emit-mov 4 3)
    (emit-swi #x08)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)                      ; r3 = t3-handle (#x00040003)
    (emit-str 3 10 #x48)                    ; [TLS+0x48] = t3-handle
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 t3-handle)
    (emit-mov-reg 4 10)                     ; restore r4 = Core 0 TLS

    ;;     3. Priority queries/updates on T1 (r7 = t1-handle):
    ;;        GetThreadPriority(T1) -> #x30
    (emit-mov 0 0)
    (emit-mov-reg 1 7)
    (emit-swi #x0B)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 3 11 #x14)                    ; user-log[0][0x14] = #x30
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 #x30)
    ;;        SetThreadPriority(T1, #x18) -> 0
    (emit-mov-reg 0 7)
    (emit-mov 1 #x18)
    (emit-swi #x0C)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    ;;        GetThreadPriority(T1) -> #x18
    (emit-mov 0 0)
    (emit-mov-reg 1 7)
    (emit-swi #x0B)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 3 11 #x18)                    ; user-log[0][0x18] = #x18
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 #x18)
    ;;        Negative SetThreadPriority(T1, #x40) -> ERR_OUT_OF_RANGE (#xE0E01BF5)
    (emit-mov-reg 0 7)
    (emit-mov 1 #x40)
    (emit-swi #x0C)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x1C)                    ; user-log[0][0x1C] = #xE0E01BF5
    (emit-chk-reg 2 err-out-range)

    ;;     4. SVC #0x25 WaitSynchronizationN([T1, T2, T3], count=3, wait_all=1)
    (emit-mov 0 0)
    (emit-add-imm 1 4 #x40)                 ; handles_ptr = &TLS[0x40]
    (emit-mov 2 3)                          ; handle_count = 3
    (emit-mov 3 1)                          ; wait_all = 1
    (emit-swi #x25)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 2 11 #x20)                    ; user-log[0][0x20] = waitn rc (0)
    (emit-str 3 11 #x24)                    ; user-log[0][0x24] = waitn count (3)
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 3)

    ;;     5. Read Mutex-protected worker accumulator & forward to ARM9 Process9 over PXI
    (emit-lit 9 mtx-work)
    (emit-ldr 2 9 #x00)                     ; shared_acc (#xE6660006)
    (emit-ldr 3 9 #x04)                     ; shared_xor (#xA0000000)
    (emit-ldr 10 9 #x08)                    ; shared_cnt (3)
    (emit-str 2 4 #x80)                     ; TLS[0x80] = pt0
    (emit-str 3 4 #x84)                     ; TLS[0x84] = pt1
    (emit-chk-reg 2 exp-acc)
    (emit-chk-reg 3 exp-xor)
    (emit-chk-reg 10 3)
    (emit-lit 2 pt2-const) (emit-str 2 4 #x88) ; TLS[0x88] = pt2 (#xB1230003)
    (emit-lit 2 pt3-const) (emit-str 2 4 #x8C) ; TLS[0x8C] = pt3 (#x33445323)
    ;;        SVC #0x32 SendSyncRequest(pxi-handle) -> ARM9 AES-128-CBC + SHA-256
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    ;;        Verify PXI return words (result=0, ct0, sha_h0) + all 12 copied words in TLS [0x90..0xBC]
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x28) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x88) (emit-str 2 11 #x2C) (emit-chk-reg 2 exp-sha0)
    (emit-ldr 2 4 #x90) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x94) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 4 #x98) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 4 #x9C) (emit-chk-reg 2 exp-ct3)
    (emit-ldr 2 4 #xA0) (emit-chk-reg 2 exp-sha0)
    (emit-ldr 2 4 #xA4) (emit-chk-reg 2 exp-sha1)
    (emit-ldr 2 4 #xA8) (emit-chk-reg 2 exp-sha2)
    (emit-ldr 2 4 #xAC) (emit-chk-reg 2 exp-sha3)
    (emit-ldr 2 4 #xB0) (emit-chk-reg 2 exp-sha4)
    (emit-ldr 2 4 #xB4) (emit-chk-reg 2 exp-sha5)
    (emit-ldr 2 4 #xB8) (emit-chk-reg 2 exp-sha6)
    (emit-ldr 2 4 #xBC) (emit-chk-reg 2 exp-sha7)

    ;;     6. Close all 4 handles (T1, T2, T3, Mutex) + negative double-close on Mutex
    (emit-ldr 0 4 #x40) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-ldr 0 4 #x44) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-ldr 0 4 #x48) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 6)  (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 6)  (emit-swi #x23) (emit-mov-reg 2 0)
    (emit-str 2 11 #x30)                    ; user-log[0][0x30] = #xD8E007F7 (double-close)
    (emit-chk-reg 2 err-inv-handle)

    ;;     7. Verify final User mode (#x10), log on-CPU diff, and park
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x34)                    ; user-log[0][0x34] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x38)                    ; user-log[0][0x38] = Core 0 on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* t1-entry)
      (error "Core 0 userland main overflow"))

    ;; 7b) Distinct Worker Entry Points T1 (+0x280), T2 (+0x2A0), T3 (+0x2C0):
    ;;     Capture r6=arg (r0), r7=entry_pc, r9=sp_at_entry, then branch to shared w-body.
    (setq *emit-pc* t1-entry)
    (emit-mov-reg 6 0)
    (emit-lit 7 t1-entry)
    (emit-mov-reg 9 13)
    (emit-b w-body)
    (when (> *emit-pc* t2-entry) (error "T1 entry overflow"))

    (setq *emit-pc* t2-entry)
    (emit-mov-reg 6 0)
    (emit-lit 7 t2-entry)
    (emit-mov-reg 9 13)
    (emit-b w-body)
    (when (> *emit-pc* t3-entry) (error "T2 entry overflow"))

    (setq *emit-pc* t3-entry)
    (emit-mov-reg 6 0)
    (emit-lit 7 t3-entry)
    (emit-mov-reg 9 13)
    (emit-b w-body)
    (when (> *emit-pc* w-body) (error "T3 entry overflow"))

    ;; 7c) Shared Worker Body at w-body (+0x2E0):
    (setq *emit-pc* w-body)
    (emit-mov 8 0)                          ; r8 = worker on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (1..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core_id * #x80
    ;; Log & verify core_id, User mode (#x10), TPIDRURO, entry_pc (r7), arg (r6), sp (r9)
    (emit-str 5 11 #x00)                    ; user-log[c][0x00] = core_id
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[c][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[c][0x08] = TPIDRURO
    (emit-str 7 11 #x0C)                    ; user-log[c][0x0C] = entry_pc
    (emit-str 6 11 #x10)                    ; user-log[c][0x10] = arg
    (emit-str 9 11 #x14)                    ; user-log[c][0x14] = sp_at_entry
    ;; Acquire shared kernel Mutex via SVC #0x24 WaitSynchronization1(mtx-handle)
    (emit-lit 0 mtx-handle)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x18)                    ; user-log[c][0x18] = acquire rc (0)
    (emit-chk-reg 2 0)
    ;; Critical section: non-atomic read-modify-write with deterministic delay to force contention
    (emit-lit 10 mtx-work)
    (emit-ldr 2 10 #x00)                    ; r2 = shared_acc
    (emit-ldr 3 10 #x04)                    ; r3 = shared_xor
    (emit-ldr 7 10 #x08)                    ; r7 = shared_cnt
    (emit-mov 0 40)
    (let ((cs-delay *emit-pc*))
      (declare (type u32 cs-delay))
      (emit-subs-imm 0 0 1)
      (emit-bne cs-delay))
    (emit-add-reg 2 2 6)                    ; shared_acc += arg
    (emit-eor 3 3 6)                        ; shared_xor ^= arg
    (emit-add-imm 7 7 1)                    ; shared_cnt += 1
    (emit-str 2 10 #x00)
    (emit-str 3 10 #x04)
    (emit-str 7 10 #x08)
    (emit-sub-imm 2 5 1)                    ; idx = core_id - 1 (0..2)
    (emit-add-imm 3 10 #x10)
    (emit-str-idx4 6 3 2)                   ; mtx-work[0x10 + idx*4] = arg
    (emit-add-imm 3 10 #x20)
    (emit-str-idx4 7 3 2)                   ; mtx-work[0x20 + idx*4] = order (1..3)
    ;; Release shared kernel Mutex via SVC #0x14 ReleaseMutex(mtx-handle)
    (emit-lit 0 mtx-handle)
    (emit-swi #x14)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x1C)                    ; user-log[c][0x1C] = release rc (0)
    (emit-chk-reg 2 0)
    ;; Log final User mode (#x10) & on-CPU diff, then terminate via SVC #0x09 ExitThread
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x20)                    ; user-log[c][0x20] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x24)                    ; user-log[c][0x24] = worker on-CPU diff (0)
    (emit-swi #x09)
    ;; Unreachable poison (ExitThread redirects return PC to a11-park-w)
    (emit-lit 2 #xDEAD0009)
    (emit-str 2 11 #x24)
    (when (> *emit-pc* a11-park-w)
      (error "Worker userland overflow"))
    (setq *emit-pc* a11-park-w)
    (emit-park)
    (when (> *emit-lit* (+ a11-user #xE00))
      (error "Userland literal pool overflow"))

    ;; 8) Assemble ARM946E-S Process9 Chained AES-128-CBC + SHA-256 PXI Service at #x08000000
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x400))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 5 #x10009000)                 ; r5 = AES engine base
    (emit-lit 6 #x1000A000)                 ; r6 = SHA engine base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08001000)
    ;; Woke from initial halted WFI on IRQ9 #12 (PXI_SYNC11): verify & W1C-ack
    (emit-ldr 3 10 #x04)
    (emit-str 3 10 #x04)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000 (IRQ9 #12)
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xC3
    (emit-chk-reg 2 #xC3)
    ;; Load NIST FIPS-197 AES-128 key into slot #x11 & program CBC IV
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
    ;; AES_BLKCNT = 1 block; AES_CNT = START | IRQ_EN | MODE=5 (CBC-ENC) | IN_BE | OUT_BE | FLUSH
    (emit-lit 0 #x00010000)
    (emit-str 0 5 #x04)
    (emit-lit 0 #xE8C00C00)
    (emit-str 0 5 #x00)
    ;; Stream 4 plaintext words from PXI_RECV9 into AES_WRFIFO -> triggers AES IRQ9 #15
    (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08) ; pt0
    (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08) ; pt1
    (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08) ; pt2
    (emit-ldr 2 4 #x0C) (emit-str 2 5 #x08) ; pt3
    ;; Verify & W1C-ack AES IRQ9 #15 (#x00008000)
    (emit-ldr 3 10 #x04)
    (emit-str 3 10 #x04)
    (emit-str 3 11 #x08)                    ; p9-log[0x08] = #x00008000 (IRQ9 #15)
    (emit-chk-reg 3 #x00008000)
    ;; Pop ct0..ct3 from AES_RDFIFO -> FCRAM crypto-out +0x00..+0x0C, keep ct0 in r7
    (emit-lit 12 crypto-out)
    (emit-ldr 7 5 #x0C) (emit-str 7 12 #x00) ; ct0
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x04) ; ct1
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x08) ; ct2
    (emit-ldr 2 5 #x0C) (emit-str 2 12 #x0C) ; ct3
    ;; Chain hardware SHA-256 (#x1000A000, mode 0) over the 16-byte ciphertext (BE byte order)
    (emit-mov 0 #x0D)                       ; INIT | IRQ_EN | OUT_BE | MODE=0 (SHA-256)
    (emit-str 0 6 #x00)
    (dotimes (i 4)
      (emit-ldr 2 12 (* i 4))
      (emit-lsr-imm 1 2 24) (emit-strb 1 6 #x80)
      (emit-lsr-imm 1 2 16) (emit-strb 1 6 #x80)
      (emit-lsr-imm 1 2 8)  (emit-strb 1 6 #x80)
      (emit-strb 2 6 #x80))
    (emit-mov 0 #x0E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=0 -> IRQ9 #21
    (emit-str 0 6 #x00)
    ;; Verify & W1C-ack SHA IRQ9 #21 (#x00200000)
    (emit-ldr 3 10 #x04)
    (emit-str 3 10 #x04)
    (emit-str 3 11 #x0C)                    ; p9-log[0x0C] = #x00200000 (IRQ9 #21)
    (emit-chk-reg 3 #x00200000)
    ;; Store sha_h0..sha_h7 (#x1000A040..#x1000A05C) -> FCRAM crypto-out +0x10..+0x2C, keep H0 in r9
    (dotimes (i 8)
      (emit-ldr 2 6 (+ #x40 (* i 4)))
      (when (= i 0)
        (emit-mov-reg 9 2))
      (emit-str 2 12 (+ #x10 (* i 4))))
    ;; Log ct0, sha_h0, diff and reply (result=r8, ct0=r7, sha_h0=r9) over PXI9->11 (GIC SPI #x50)
    (emit-str 7 11 #x10)                    ; p9-log[0x10] = ct0
    (emit-str 9 11 #x14)                    ; p9-log[0x14] = sha_h0
    (emit-str 8 11 #x18)                    ; p9-log[0x18] = Process9 on-CPU diff (0)
    (emit-str 8 4 #x08)
    (emit-str 7 4 #x08)
    (emit-str 9 4 #x08)
    (emit-lit 1 #xA0009300)                 ; IRQ_EN | GIC SPI #x50 | sync #x93
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x400))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #x800))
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
    (dotimes (i 6000) (lle-step))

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

    ;; 12) Verify Kernel Mutex, Thread Creation/Exit, Priority, WaitN, CloseHandle & SGI Telemetry
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000013)  ; SVC #0x13 CreateMutex
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) mtx-handle)  ; #x00030001
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) #x00000018)  ; T1 updated priority (#x18)
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) err-out-range) ; #xE0E01BF5
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x14)) t1-handle)
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x18)) t2-handle)
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x1C)) t3-handle)
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x24)) #x00000009)  ; Core 1 ExitThread
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x28)) #x00000009)  ; Core 2 ExitThread
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x2C)) #x00000009)  ; Core 3 ExitThread
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x40)) mtx-handle)  ; closed Mutex
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x44)) t1-handle)   ; closed T1
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x48)) t2-handle)   ; closed T2
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x4C)) t3-handle)   ; closed T3
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)  ; PXI_SYNC9 GIC SPI #x50
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x64)) #x00000093)  ; PXI_SYNC11 byte #x93
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x68)) 1)           ; pxi_count == 1
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x80)) #x00000025)  ; SVC #0x25 WaitSynchronizationN
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x84)) 2)           ; GIC SGI #2 acked
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x88)) #x00010002)  ; GICD_SGIR SGI #2 -> Core 0

    ;; 13) Verify Mutex & Thread Table Final States
    (check-eq 38 (lle-phys-read32 0 (+ mtx-tab #x00)) 0)            ; Mutex closed (handle=0)
    (check-eq 39 (lle-phys-read32 0 (+ mtx-tab #x04)) 0)            ; Mutex closed (valid=0)
    (check-eq 40 (lle-phys-read32 0 (+ mtx-tab #x0C)) 0)            ; Mutex unlocked
    (check-eq 41 (lle-phys-read32 0 (+ mtx-tab #x18)) 3)            ; acq_count == 3
    (check-eq 42 (lle-phys-read32 0 (+ mtx-tab #x1C)) 3)            ; rel_count == 3
    (check-eq 43 (if (>= (lle-phys-read32 0 (+ mtx-tab #x20)) 1) 1 0) 1) ; contention observed
    (check-eq 44 (if (>= (lle-phys-read32 0 (+ mtx-tab #x24)) 1) 1 0) 1) ; GIC SGI #5 wakeup fired
    (check-eq 45 (lle-phys-read32 0 (+ thr-tab #x04)) #x0000000E)   ; exited_mask == bits 1..3
    (check-eq 46 (lle-phys-read32 0 (+ thr-tab #x08)) 3)            ; exit_count == 3
    (check-eq 47 (lle-phys-read32 0 (+ thr-tab #x14)) 1)            ; waitn_sgi2_sent == 1
    (check-eq 48 (lle-phys-read32 0 (+ thr-tab #x18)) 4)            ; close_count == 4 (3 thr + 1 mtx)
    (check-eq 49 (lle-phys-read32 0 (+ thr-tab #x1C)) 1)            ; inv_close_count == 1
    ;; Per-thread slot checks: closed handle/state, updated priorities, SGI #4 dispatch ack
    (check-eq 50 (lle-phys-read32 0 (+ thr-tab #x20)) 0)            ; T1 handle closed
    (check-eq 51 (lle-phys-read32 0 (+ thr-tab #x24)) 0)            ; T1 state closed
    (check-eq 52 (lle-phys-read32 0 (+ thr-tab #x34)) #x18)         ; T1 final priority == #x18
    (check-eq 53 (lle-phys-read32 0 (+ thr-tab #x3C)) 4)            ; T1 GIC SGI #4 acked
    (check-eq 54 (lle-phys-read32 0 (+ thr-tab #x40)) 0)            ; T2 handle closed
    (check-eq 55 (lle-phys-read32 0 (+ thr-tab #x54)) #x28)         ; T2 priority == #x28
    (check-eq 56 (lle-phys-read32 0 (+ thr-tab #x5C)) 4)            ; T2 GIC SGI #4 acked
    (check-eq 57 (lle-phys-read32 0 (+ thr-tab #x60)) 0)            ; T3 handle closed
    (check-eq 58 (lle-phys-read32 0 (+ thr-tab #x74)) #x20)         ; T3 priority == #x20
    (check-eq 59 (lle-phys-read32 0 (+ thr-tab #x7C)) 4)            ; T3 GIC SGI #4 acked

    ;; 14) Verify Mutex-Protected Non-Atomic Accumulator & Per-Worker Critical Section Records
    (check-eq 60 (lle-phys-read32 0 (+ mtx-work #x00)) exp-acc)     ; #xE6660006
    (check-eq 61 (lle-phys-read32 0 (+ mtx-work #x04)) exp-xor)     ; #xA0000000
    (check-eq 62 (lle-phys-read32 0 (+ mtx-work #x08)) 3)           ; shared_cnt == 3
    (check-eq 63 (lle-phys-read32 0 (+ mtx-work #x10)) t1-arg)
    (check-eq 64 (lle-phys-read32 0 (+ mtx-work #x14)) t2-arg)
    (check-eq 65 (lle-phys-read32 0 (+ mtx-work #x18)) t3-arg)
    (check-eq 66 (+ (lle-phys-read32 0 (+ mtx-work #x20))
                    (lle-phys-read32 0 (+ mtx-work #x24))
                    (lle-phys-read32 0 (+ mtx-work #x28))) 6)       ; distinct orders {1,2,3} sum to 6

    ;; 15) Verify Core 0 Userland Telemetry
    (check-eq 67 (lle-phys-read32 0 (+ user-log #x00)) 0)           ; core 0
    (check-eq 68 (lle-phys-read32 0 (+ user-log #x04)) #x10)        ; User mode #x10
    (check-eq 69 (lle-phys-read32 0 (+ user-log #x08)) tls-base)    ; TPIDRURO
    (check-eq 70 (lle-phys-read32 0 (+ user-log #x0C)) 0)           ; CreateMutex rc
    (check-eq 71 (lle-phys-read32 0 (+ user-log #x10)) mtx-handle)
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x14)) #x30)        ; T1 initial prio
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x18)) #x18)        ; T1 updated prio
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x1C)) err-out-range) ; negative prio #x40
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x20)) 0)           ; WaitN rc
    (check-eq 76 (lle-phys-read32 0 (+ user-log #x24)) 3)           ; WaitN count
    (check-eq 77 (lle-phys-read32 0 (+ user-log #x28)) exp-ct0)     ; PXI AES-CBC ct0
    (check-eq 78 (lle-phys-read32 0 (+ user-log #x2C)) exp-sha0)    ; PXI SHA-256 H0
    (check-eq 79 (lle-phys-read32 0 (+ user-log #x30)) err-inv-handle) ; double-close Mutex
    (check-eq 80 (lle-phys-read32 0 (+ user-log #x34)) #x10)        ; final User mode #x10
    (check-eq 81 (lle-phys-read32 0 (+ user-log #x38)) 0)           ; Core 0 on-CPU diff == 0

    ;; 16) Verify Cores 1..3 Worker Userland Telemetry (exact entry PC, arg, stack, Mutex, diff)
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (epc  (case c (1 t1-entry) (2 t2-entry) (t t3-entry)))
             (earg (case c (1 t1-arg)   (2 t2-arg)   (t t3-arg)))
             (esp  (case c (1 t1-sp)    (2 t2-sp)    (t t3-sp)))
             (base (+ 82 (* i 10))))
        (declare (type u32 c ul etls epc earg esp base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1) (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2) (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3) (lle-phys-read32 0 (+ ul #x0C)) epc)
        (check-eq (+ base 4) (lle-phys-read32 0 (+ ul #x10)) earg)
        (check-eq (+ base 5) (lle-phys-read32 0 (+ ul #x14)) esp)
        (check-eq (+ base 6) (lle-phys-read32 0 (+ ul #x18)) 0)     ; Mutex acquire rc
        (check-eq (+ base 7) (lle-phys-read32 0 (+ ul #x1C)) 0)     ; Mutex release rc
        (check-eq (+ base 8) (lle-phys-read32 0 (+ ul #x20)) #x10)  ; final User mode #x10
        (check-eq (+ base 9) (lle-phys-read32 0 (+ ul #x24)) 0)))   ; worker on-CPU diff == 0

    ;; 17) Verify ARM9 Process9 Telemetry & Exact AES-128-CBC + SHA-256 Output in FCRAM
    (check-eq 112 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)   ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 113 (lle-phys-read32 1 (+ p9-log #x04)) #x000000C3)   ; PXI_SYNC9 byte #xC3
    (check-eq 114 (lle-phys-read32 1 (+ p9-log #x08)) #x00008000)   ; IRQ9 #15 (AES)
    (check-eq 115 (lle-phys-read32 1 (+ p9-log #x0C)) #x00200000)   ; IRQ9 #21 (SHA)
    (check-eq 116 (lle-phys-read32 1 (+ p9-log #x10)) exp-ct0)
    (check-eq 117 (lle-phys-read32 1 (+ p9-log #x14)) exp-sha0)
    (check-eq 118 (lle-phys-read32 1 (+ p9-log #x18)) 0)            ; Process9 on-CPU diff == 0
    (check-eq 119 (lle-phys-read32 0 (+ crypto-out #x00)) exp-ct0)
    (check-eq 120 (lle-phys-read32 0 (+ crypto-out #x04)) exp-ct1)
    (check-eq 121 (lle-phys-read32 0 (+ crypto-out #x08)) exp-ct2)
    (check-eq 122 (lle-phys-read32 0 (+ crypto-out #x0C)) exp-ct3)
    (check-eq 123 (lle-phys-read32 0 (+ crypto-out #x10)) exp-sha0)
    (check-eq 124 (lle-phys-read32 0 (+ crypto-out #x14)) exp-sha1)
    (check-eq 125 (lle-phys-read32 0 (+ crypto-out #x18)) exp-sha2)
    (check-eq 126 (lle-phys-read32 0 (+ crypto-out #x1C)) exp-sha3)
    (check-eq 127 (lle-phys-read32 0 (+ crypto-out #x20)) exp-sha4)
    (check-eq 128 (lle-phys-read32 0 (+ crypto-out #x24)) exp-sha5)
    (check-eq 129 (lle-phys-read32 0 (+ crypto-out #x28)) exp-sha6)
    (check-eq 130 (lle-phys-read32 0 (+ crypto-out #x2C)) exp-sha7)

    ;; 18) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 131 *lle-fault* 0)
    (check-eq 132 (arm-irq-line *arm11-0*) 0)
    (check-eq 133 (arm-irq-line *arm11-1*) 0)
    (check-eq 134 (arm-irq-line *arm11-2*) 0)
    (check-eq 135 (arm-irq-line *arm11-3*) 0)
    (check-eq 136 (arm-irq-line *arm9*)    0)
    (check-eq 137 (lle-phys-read32 1 #x10001004) 0)                 ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 138 c) (lle-phys-read32 0 #x17E0010C) 1023))     ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 142 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-thread-mutex-waitn-cbc-sha-batch123)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_thread_mutex_waitn_cbc_sha_batch123 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_thread_mutex_waitn_cbc_sha_batch123: PASS")
  nil)

(main)
