;;;; live_native_firm_quad_arm11_sem_timer_tick_ecb_sha1_batch124.lisp - 3DS (CTR) LLE Batch 124:
;;;;   Live NATIVE_FIRM Quad-ARM11 Kernel Semaphore (SVC #0x15 CreateSemaphore /
;;;;   SVC #0x16 ReleaseSemaphore / SVC #0x24 WaitSynchronization1) +
;;;;   Kernel Timer (SVC #0x1A CreateTimer / SVC #0x1B SetTimer / SVC #0x1C CancelTimer,
;;;;   backed by real ARM11 MPCore Private Timer #x17E00600 firing GIC PPI #x1D) +
;;;;   SVC #0x2A GetSystemTick (monotonic 64-bit counter with 32->64-bit carry) +
;;;;   SVC #0x23 CloseHandle + ARM9 Process9 Chained Hardware AES-128-ECB (#x10009000,
;;;;   mode 7, IRQ9 #15) + SHA-1 (#x1000A000, mode 2, OUT_BE, IRQ9 #21) over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC/PTimer #x17E AP=1 Kernel-only 1 MiB
;;;;        Sections; HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 #xFFF -> L2 #xF0 AP=1) +
;;;;        SCTLR M=1, V=1 (HIVECS) + per-core TPIDRURO TLS, then drop to User mode (#x10).
;;;;   2) Kernel Semaphore & SVC #0x2A GetSystemTick across Quad-ARM11:
;;;;      - Core 0 reads pre-release monotonic 64-bit tick t0 via SVC #0x2A (#x00000000:FFFFFF00)
;;;;        and creates a Kernel Semaphore via SVC #0x15 CreateSemaphore(initial=0, max=3) ->
;;;;        #x00050001.
;;;;      - Cores 1, 2, 3 block on the Semaphore via SVC #0x24 WaitSynchronization1 (sleeping in
;;;;        kernel WFI with sem.wait_mask reaching #x0E).
;;;;      - Core 0 tests negative SVC #0x16 ReleaseSemaphore(count=4 > max_count=3) ->
;;;;        ERR_OUT_OF_RANGE (#xE0E01BF5), then releases count=3 (prev_count=0), waking Cores
;;;;        1..3 via GIC SGI #4 (#x000E0004).
;;;;      - Each worker wakes from WFI, acks GIC SGI #4, atomically acquires a permit, logs its
;;;;        strictly monotonic 64-bit SVC #0x2A GetSystemTick (carrying into hi=1), updates the
;;;;        shared order-independent proof accumulator/XOR, signals completion, and parks in User
;;;;        mode (#x10).
;;;;   3) Kernel Timer (Real ARM11 PTimer #x17E00600 -> GIC PPI #x1D) & CancelTimer:
;;;;      - Core 0 reads post-semaphore tick t4 (#x00000001:00000300), creates a one-shot Kernel
;;;;        Timer via SVC #0x1A CreateTimer -> #x00060001, arms it via SVC #0x1B SetTimer
;;;;        (PTIMER_LOAD=#x20, PTIMER_CTL=5), and waits via SVC #0x24 WaitSynchronization1,
;;;;        verifying real GIC PPI #x1D fired and signaled the timer handle!
;;;;      - Core 0 reads post-timer tick t5 (#x00000001:00000400 > t4 > t0), arms a second timer
;;;;        interval (PTIMER_LOAD=#x400), immediately cancels it via SVC #0x1C CancelTimer, and
;;;;        verifies non-blocking SVC #0x24 returns ERR_TIMEOUT (#x09401BFE) with tmr.armed == 0.
;;;;   4) ARM9 Process9 Chained Hardware AES-128-ECB + SHA-1 over PXI & Handle Close:
;;;;      - Core 0 forwards the 16-byte proof block (acc, xor, #xB124001D, #x33440311) over
;;;;        PXI11->9 (IRQ9 #12, sync #xC4) to ARM9 Process9; ARM9 encrypts with hardware
;;;;        AES-128-ECB (mode 7, IRQ9 #15), hashes the 16-byte ciphertext with hardware SHA-1
;;;;        (mode 2, OUT_BE, IRQ9 #21), stores ct0..ct3 and sha1_h0..sha1_h4 to FCRAM, and
;;;;        replies with (0, ct0, sha1_h0) over PXI9->11 (GIC SPI #x50, sync #x94).
;;;;      - Core 0 verifies exact Python-verified ct0..ct3 and sha1_h0..sha1_h4 in User mode
;;;;        (#x10), closes Semaphore + Timer handles via SVC #0x23 CloseHandle, verifies
;;;;        double-close returns ERR_INVALID_HANDLE (#xD8E007F7), and parks cleanly in User #x10.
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

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-adds-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-adc-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2A00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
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

(defun emit-bcc (target)
  (declare (type u32 target))
  (emit-branch #x3A000000 target))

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

;;; ---- Main Batch 124 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-sem-timer-tick-ecb-sha1-batch124 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)
         ;; FCRAM Process9 crypto output buffer (+0x00..+0x0C ct0..ct3, +0x10..+0x20 sha1_h0..sha1_h4)
         (crypto-out      #x20008000)
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Per-core SP_usr = user-sp0 + (core+1)*#x100
         (a11-user        #x1FF82000)       ; Core 0 main + Cores 1..3 worker body
         (a11-worker      (+ a11-user #x480))
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log
         (sem-tab         #x1FF83200)       ; Kernel Semaphore object + spinlock + waitqueue
         (tmr-tab         #x1FF83300)       ; Kernel Timer object (backed by ARM11 PTimer PPI #x1D)
         (tick-tab        #x1FF83400)       ; Shared 64-bit monotonic tick table (SVC #0x2A)
         (sem-work        #x1FF83500)       ; Shared worker proof accumulator + completion mask
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000 (AP=1)
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 AES-128-ECB + SHA-1 PXI service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Handle / Error constants
         (sem-handle      #x00050001)       ; SVC #0x15 CreateSemaphore handle
         (tmr-handle      #x00060001)       ; SVC #0x1A CreateTimer handle
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (err-out-range   #xE0E01BF5)       ; ERR_OUT_OF_RANGE (release count > max_count)
         (err-timeout     #x09401BFE)       ; ERR_TIMEOUT (non-blocking Wait1 on cancelled timer)
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         ;; Worker proof constants:
         ;;   arg(c) = #xC0000000 + c * #x01110001  (c=1..3 -> #xC1110001, #xC2220002, #xC3330003)
         ;;   pt0 = (C1110001 + C2220002 + C3330003) mod 2^32 = #x46660006
         ;;   pt1 = (C1110001 ^ C2220002 ^ C3330003)          = #xC0000000
         ;;   pt2 = #xB1240000 | ptimer_iar (#x1D)            = #xB124001D
         ;;   pt3 = #x33440000 | (sem_acq<<8) | (tmr_fire<<4) | tmr_cancel = #x33440311
         (exp-acc         #x46660006)
         (exp-xor         #xC0000000)
         (exp-pt2         #xB124001D)
         (exp-pt3         #x33440311)
         ;; NIST FIPS-197 AES-128 key (slot #x11)
         (aes-k0          #x2B7E1516)
         (aes-k1          #x28AED2A6)
         (aes-k2          #xABF71588)
         (aes-k3          #x09CF4F3C)
         ;; Python-verified AES-128-ECB(key, pt0..pt3) ciphertext words (BE):
         (exp-ct0         #x206113DC)
         (exp-ct1         #xE2C96442)
         (exp-ct2         #xD4BE5378)
         (exp-ct3         #xE638E74B)
         ;; Python-verified SHA-1(ct0..ct3 bytes) digest words (BE):
         (exp-sha0        #xF3FB1924)
         (exp-sha1        #x92B341B5)
         (exp-sha2        #xB8DB15CA)
         (exp-sha3        #x73F8AB30)
         (exp-sha4        #x63E4646D)
         ;; Assembly-time park PCs
         (a11-park0       0)
         (a11-park-w      0)
         (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec crypto-out a11-kern tls-base user-sp0 a11-user a11-worker
                   kern-log sem-tab tmr-tab tick-tab sem-work user-log svc-sp0 hivecs-pa
                   p9-entry p9-log sem-handle tmr-handle pxi-handle
                   err-out-range err-timeout err-inv-handle
                   exp-acc exp-xor exp-pt2 exp-pt3
                   aes-k0 aes-k1 aes-k2 aes-k3
                   exp-ct0 exp-ct1 exp-ct2 exp-ct3
                   exp-sha0 exp-sha1 exp-sha2 exp-sha3 exp-sha4
                   a11-park0 a11-park-w a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9) + GIC PPI #x1D (MPCore Private Timer)
    ;;    - Cores 1..3: GIC SGI #4 (ReleaseSemaphore wakeup)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x1D 0)
    (gic-enable-core-id 4 1)
    (gic-enable-core-id 4 2)
    (gic-enable-core-id 4 3)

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
      (lle-phys-write32 0 (+ sem-tab  (* i 4)) 0)
      (lle-phys-write32 0 (+ tmr-tab  (* i 4)) 0)
      (lle-phys-write32 0 (+ tick-tab (* i 4)) 0)
      (lle-phys-write32 0 (+ sem-work (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))
    ;; Initialize shared 64-bit monotonic tick base to #x00000000:FFFFFE00
    ;; so the 6 SVC #0x2A calls exercise 32->64-bit carry cleanly!
    (lle-phys-write32 0 (+ tick-tab #x04) #xFFFFFE00)
    (lle-phys-write32 0 (+ tick-tab #x08) #x00000000)

    ;; 4) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC + PTimer): AP=1 Kernel-only 1 MiB Sections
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
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x15)
    (emit-beq (+ hivecs-pa #x100))          ; SVC #0x15 -> CreateSemaphore
    (emit-cmp-imm 4 #x16)
    (emit-beq (+ hivecs-pa #x180))          ; SVC #0x16 -> ReleaseSemaphore
    (emit-cmp-imm 4 #x1A)
    (emit-beq (+ hivecs-pa #x2C0))          ; SVC #0x1A -> CreateTimer
    (emit-cmp-imm 4 #x1B)
    (emit-beq (+ hivecs-pa #x340))          ; SVC #0x1B -> SetTimer
    (emit-cmp-imm 4 #x1C)
    (emit-beq (+ hivecs-pa #x420))          ; SVC #0x1C -> CancelTimer
    (emit-cmp-imm 4 #x24)
    (emit-beq (+ hivecs-pa #x4E0))          ; SVC #0x24 -> WaitSynchronization1 (Sem / Timer)
    (emit-cmp-imm 4 #x2A)
    (emit-beq (+ hivecs-pa #x740))          ; SVC #0x2A -> GetSystemTick
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x820))          ; SVC #0x23 -> CloseHandle
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x980))          ; SVC #0x32 -> SendSyncRequest (PXI)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x100))
      (error "SVC dispatcher overflow"))

    ;; 5b) SVC #0x15 (CreateSemaphore) at +0x100:
    ;;     r1 = initial_count (0), r2 = max_count (3) -> returns r0=0, r1=#x00050001
    (setq *emit-pc* (+ hivecs-pa #x100))
    (emit-lit 8 sem-tab)
    (emit-lit 6 sem-handle)
    (emit-str 6 8 #x00)                     ; sem.handle    = #x00050001
    (emit-str 1 8 #x0C)                     ; sem.count     = initial_count (0)
    (emit-str 2 8 #x10)                     ; sem.max_count = max_count (3)
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; sem.valid     = 1 (publish to Cores 1..3)
    (emit-dmb-reg 3)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x15
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = #x00050001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x180))
      (error "SVC #0x15 handler overflow"))

    ;; 5c) SVC #0x16 (ReleaseSemaphore) at +0x180:
    ;;     r0 = sem-handle, r1 = release_count -> returns r0=0, r1=prev_count,
    ;;     or ERR_OUT_OF_RANGE (#xE0E01BF5) if count + release_count > max_count.
    ;;     Wakes all blocked cores in sem.wait_mask via GIC SGI #4!
    (setq *emit-pc* (+ hivecs-pa #x180))
    (emit-lit 8 sem-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x2AC))
    (emit-ldr 2 8 #x00)
    (emit-cmp-reg 2 0)
    (emit-bne (+ hivecs-pa #x2AC))
    (emit-add-imm 7 8 #x08)                 ; &sem.spin
    (let ((ss-acq *emit-pc*))
      (declare (type u32 ss-acq))
      (emit-ldrex 2 7)
      (emit-cmp-imm 2 0)
      (emit-bne ss-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 7)
      (emit-cmp-imm 6 0)
      (emit-bne ss-acq))
    (emit-dmb-reg 2)
    ;; Check release_count >= 1 and prev_count + release_count <= max_count
    (emit-cmp-imm 1 0)
    (emit-beq (+ hivecs-pa #x270))          ; release_count == 0 -> ERR_OUT_OF_RANGE
    (emit-ldr 2 8 #x0C)                     ; r2 = prev_count
    (emit-ldr 3 8 #x10)                     ; r3 = max_count
    (emit-add-reg 6 2 1)                    ; r6 = new_count = prev_count + release_count
    (emit-cmp-reg 3 6)                      ; max_count - new_count: C=0 iff max_count < new_count
    (emit-bcc (+ hivecs-pa #x270))          ; new_count > max_count -> ERR_OUT_OF_RANGE
    ;; Valid release!
    (emit-str 6 8 #x0C)                     ; sem.count = new_count (3)
    (emit-ldr 3 8 #x1C)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x1C)                     ; sem.rel_count++
    (emit-str 4 11 #x0C)                    ; kern-log[0x0C] = #x16
    ;; Check sem.wait_mask; if non-zero, clear and broadcast GIC SGI #4
    (emit-ldr 6 8 #x14)                     ; r6 = wait_mask (#x0E)
    (emit-cmp-imm 6 0)
    (emit-beq (+ hivecs-pa #x248))
    (emit-mov 3 0)
    (emit-str 3 8 #x14)                     ; sem.wait_mask = 0
    (emit-ldr 3 8 #x24)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x24)                     ; sem.sgi4_count++
    (emit-dmb-reg 3)
    (emit-lsl-imm 3 6 16)                   ; target_list = wait_mask << 16
    (emit-mov 1 4)
    (emit-orr 3 3 1)                        ; GICD_SGIR = (wait_mask << 16) | 4 (SGI #4)
    (emit-str 3 11 #x10)                    ; kern-log[0x10] = #x000E0004
    (emit-lit 1 #x17E01000)
    (emit-str 3 1 #xF00)                    ; GICD_SGIR -> wakes Cores 1..3 from WFI!
    (when (> *emit-pc* (+ hivecs-pa #x248))
      (error "SVC #0x16 wake path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x248))
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 7 #x00)                     ; release sem.spin = 0
    (emit-dmb-reg 3)
    (emit-mov-reg 1 2)                      ; r1 = prev_count (0)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x270))
      (error "SVC #0x16 return path overflow"))
    ;; Out-of-range error path at +0x270
    (setq *emit-pc* (+ hivecs-pa #x270))
    (emit-ldr 3 8 #x28)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x28)                     ; sem.oob_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 7 #x00)                     ; release sem.spin = 0
    (emit-dmb-reg 3)
    (emit-lit 0 err-out-range)              ; #xE0E01BF5
    (emit-str 0 11 #x08)                    ; kern-log[0x08] = #xE0E01BF5
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x2AC))
      (error "SVC #0x16 oob path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x2AC))
    (emit-lit 0 err-inv-handle)
    (emit-mov 1 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x2C0))
      (error "SVC #0x16 handler overflow"))

    ;; 5d) SVC #0x1A (CreateTimer) at +0x2C0:
    ;;     r1 = reset_type (0 = one-shot) -> returns r0=0, r1=#x00060001
    (setq *emit-pc* (+ hivecs-pa #x2C0))
    (emit-lit 8 tmr-tab)
    (emit-lit 6 tmr-handle)
    (emit-str 6 8 #x00)                     ; tmr.handle     = #x00060001
    (emit-mov 2 1)
    (emit-str 2 8 #x04)                     ; tmr.valid      = 1
    (emit-str 1 8 #x08)                     ; tmr.reset_type = 0 (one-shot)
    (emit-mov 2 0)
    (emit-str 2 8 #x0C)                     ; tmr.armed      = 0
    (emit-str 2 8 #x10)                     ; tmr.signaled   = 0
    (emit-str 4 11 #x14)                    ; kern-log[0x14] = #x1A
    (emit-str 6 11 #x18)                    ; kern-log[0x18] = #x00060001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x340))
      (error "SVC #0x1A handler overflow"))

    ;; 5e) SVC #0x1B (SetTimer) at +0x340:
    ;;     r0 = tmr-handle, r1 = initial_ticks, r2 = interval
    ;;     Arms real ARM11 MPCore Private Timer (#x17E00600, one-shot IRQ -> PPI #x1D)!
    (setq *emit-pc* (+ hivecs-pa #x340))
    (emit-lit 8 tmr-tab)
    (emit-ldr 3 8 #x04)
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #x400))
    (emit-ldr 3 8 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x400))
    (emit-mov 3 1)
    (emit-str 3 8 #x0C)                     ; tmr.armed    = 1
    (emit-mov 3 0)
    (emit-str 3 8 #x10)                     ; tmr.signaled = 0
    (emit-str 1 8 #x14)                     ; tmr.load     = initial_ticks
    (emit-ldr 3 8 #x18)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x18)                     ; tmr.arm_count++
    (emit-str 4 11 #x1C)                    ; kern-log[0x1C] = #x1B
    ;; Program real ARM11 MPCore Private Timer (#x17E00600)
    (emit-lit 6 #x17E00600)
    (emit-mov 3 0)
    (emit-str 3 6 #x08)                     ; PTIMER_CTL = 0 (stop)
    (emit-mov 3 1)
    (emit-str 3 6 #x0C)                     ; PTIMER_ISR = 1 (W1C clear)
    (emit-str 1 6 #x00)                     ; PTIMER_LOAD = initial_ticks
    (emit-mov 3 5)
    (emit-str 3 6 #x08)                     ; PTIMER_CTL = 5 (enable | IRQ, one-shot -> PPI #x1D)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x400))
      (error "SVC #0x1B main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x400))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x420))
      (error "SVC #0x1B handler overflow"))

    ;; 5f) SVC #0x1C (CancelTimer) at +0x420:
    ;;     r0 = tmr-handle -> stops PTimer (#x17E00600), clears armed & signaled flags.
    (setq *emit-pc* (+ hivecs-pa #x420))
    (emit-lit 8 tmr-tab)
    (emit-ldr 3 8 #x04)
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #x4C0))
    (emit-ldr 3 8 #x00)
    (emit-cmp-reg 3 0)
    (emit-bne (+ hivecs-pa #x4C0))
    (emit-lit 6 #x17E00600)
    (emit-mov 3 0)
    (emit-str 3 6 #x08)                     ; PTIMER_CTL = 0 (disable timer)
    (emit-mov 2 1)
    (emit-str 2 6 #x0C)                     ; PTIMER_ISR = 1 (W1C clear)
    (emit-str 3 8 #x0C)                     ; tmr.armed    = 0
    (emit-str 3 8 #x10)                     ; tmr.signaled = 0
    (emit-ldr 3 8 #x20)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x20)                     ; tmr.cancel_count++
    (emit-str 4 11 #x24)                    ; kern-log[0x24] = #x1C
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x4C0))
      (error "SVC #0x1C main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x4C0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x4E0))
      (error "SVC #0x1C handler overflow"))

    ;; 5g) SVC #0x24 (WaitSynchronization1 — Semaphore or Timer) at +0x4E0:
    ;;     r0 = handle (sem-handle #x00050001 or tmr-handle #x00060001), r1 = timeout_lo
    (setq *emit-pc* (+ hivecs-pa #x4E0))
    (emit-lit 6 sem-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x600))          ; not Semaphore -> check Timer
    ;; --- Semaphore wait path ---
    (emit-lit 8 sem-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x700))
    (emit-add-imm 7 8 #x08)                 ; &sem.spin
    (let ((sem-try *emit-pc*))
      (declare (type u32 sem-try))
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
      ;; Check sem.count
      (emit-ldr 2 8 #x0C)
      (emit-cmp-imm 2 0)
      (emit-beq (+ hivecs-pa #x580))        ; count == 0 -> block in WFI for GIC SGI #4
      ;; Permit available! Decrement sem.count and increment sem.acq_count
      (emit-sub-imm 2 2 1)
      (emit-str 2 8 #x0C)                   ; sem.count--
      (emit-ldr 2 8 #x18)
      (emit-add-imm 2 2 1)
      (emit-str 2 8 #x18)                   ; sem.acq_count++
      (emit-dmb-reg 2)
      (emit-mov 2 0)
      (emit-str 2 7 #x00)                   ; release sem.spin = 0
      (emit-dmb-reg 2)
      (emit-mov 0 0)
      (emit-w #xE8BD4FF0)
      (emit-w #xE1B0F00E)
      (when (> *emit-pc* (+ hivecs-pa #x580))
        (error "SVC #0x24 sem acquire path overflow"))
      ;; Contended/zero-count path at +0x580: add core to wait_mask, release spin, WFI for SGI #4
      (setq *emit-pc* (+ hivecs-pa #x580))
      (emit-mov 2 1)
      (emit-lsl-reg 2 2 9)
      (emit-ldr 3 8 #x14)
      (emit-orr 3 3 2)
      (emit-str 3 8 #x14)                   ; sem.wait_mask |= (1 << core_id)
      (emit-ldr 2 8 #x20)
      (emit-add-imm 2 2 1)
      (emit-str 2 8 #x20)                   ; sem.block_count++
      (emit-dmb-reg 2)
      (emit-mov 2 0)
      (emit-str 2 7 #x00)                   ; release sem.spin = 0
      (emit-dmb-reg 2)
      (emit-wfi)
      (emit-ldr 3 10 #x0C)                  ; GICC_IAR (SGI #4 from Core 0 ReleaseSemaphore)
      (emit-str 3 10 #x10)                  ; GICC_EOIR
      (emit-lit 6 #x000003FF)
      (emit-and-reg 2 3 6)                  ; r2 = 4 (SGI #4)
      (emit-add-imm 6 11 #x30)
      (emit-str-idx4 2 6 9)                 ; kern-log[0x30 + core*4] = 4
      (emit-b sem-try))
    (when (> *emit-pc* (+ hivecs-pa #x600))
      (error "SVC #0x24 sem block path overflow"))

    ;; --- Timer wait path at +0x600 ---
    (setq *emit-pc* (+ hivecs-pa #x600))
    (emit-lit 6 tmr-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x700))
    (emit-lit 8 tmr-tab)
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x700))
    ;; Already signaled?
    (emit-ldr 2 8 #x10)
    (emit-cmp-imm 2 1)
    (emit-beq (+ hivecs-pa #x6C0))
    ;; Not signaled — check if armed
    (emit-ldr 2 8 #x0C)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x6D0))          ; unarmed/cancelled -> ERR_TIMEOUT
    ;; Armed! Wait in WFI for real ARM11 PTimer GIC PPI #x1D!
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR (#x1D)
    (emit-lit 6 #x17E00600)                 ; PTIMER base
    (emit-mov 2 1)
    (emit-str 2 6 #x0C)                     ; PTIMER_ISR = 1 (W1C clear)
    (emit-mov 2 0)
    (emit-str 2 6 #x08)                     ; PTIMER_CTL = 0 (stop timer)
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x1D
    (emit-lit 6 #x000003FF)
    (emit-and-reg 3 3 6)                    ; r3 = #x1D
    (emit-str 3 8 #x28)                     ; tmr.ptimer_iar = #x1D
    (emit-str 3 11 #x20)                    ; kern-log[0x20] = #x1D
    (emit-mov 2 0)
    (emit-str 2 8 #x0C)                     ; tmr.armed    = 0
    (emit-mov 2 1)
    (emit-str 2 8 #x10)                     ; tmr.signaled = 1
    (emit-ldr 2 8 #x1C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x1C)                     ; tmr.fire_count++
    (when (> *emit-pc* (+ hivecs-pa #x6C0))
      (error "SVC #0x24 timer wait path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x6C0))
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x6D0))
      (error "SVC #0x24 timer ok path overflow"))
    ;; Unarmed / cancelled timer timeout path at +0x6D0
    (setq *emit-pc* (+ hivecs-pa #x6D0))
    (emit-ldr 2 8 #x24)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x24)                     ; tmr.timeout_count++
    (emit-lit 0 err-timeout)                ; #x09401BFE
    (emit-str 0 11 #x28)                    ; kern-log[0x28] = #x09401BFE
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x700))
      (error "SVC #0x24 timer timeout path overflow"))
    ;; Invalid handle path at +0x700
    (setq *emit-pc* (+ hivecs-pa #x700))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x740))
      (error "SVC #0x24 handler overflow"))

    ;; 5h) SVC #0x2A (GetSystemTick) at +0x740:
    ;;     Atomically advances the shared 64-bit monotonic tick counter by #x100 with 64-bit
    ;;     carry (ADDS + ADC) under LDREX/STREX spinlock; returns r0 = tick_lo, r1 = tick_hi.
    (setq *emit-pc* (+ hivecs-pa #x740))
    (emit-lit 8 tick-tab)
    (let ((tk-acq *emit-pc*))
      (declare (type u32 tk-acq))
      (emit-ldrex 2 8)
      (emit-cmp-imm 2 0)
      (emit-bne tk-acq)
      (emit-mov 3 1)
      (emit-strex 6 3 8)
      (emit-cmp-imm 6 0)
      (emit-bne tk-acq))
    (emit-dmb-reg 2)
    (emit-ldr 0 8 #x04)                     ; r0 = tick_lo
    (emit-ldr 1 8 #x08)                     ; r1 = tick_hi
    (emit-mov 2 1)
    (emit-lsl-imm 2 2 8)                    ; r2 = #x100
    (emit-adds-reg 0 0 2)                   ; r0 = tick_lo + #x100 (sets C on wrap)
    (emit-adc-imm 1 1 0)                    ; r1 = tick_hi + carry
    (emit-str 0 8 #x04)                     ; tick_lo = r0
    (emit-str 1 8 #x08)                     ; tick_hi = r1
    (emit-ldr 2 8 #x0C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x0C)                     ; tick.call_count++
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; release tick.spin = 0
    (emit-dmb-reg 2)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x820))
      (error "SVC #0x2A handler overflow"))

    ;; 5i) SVC #0x23 (CloseHandle) at +0x820:
    ;;     Closes sem-handle (#x00050001) or tmr-handle (#x00060001),
    ;;     else returns ERR_INVALID_HANDLE (#xD8E007F7).
    (setq *emit-pc* (+ hivecs-pa #x820))
    (emit-lit 8 tmr-tab)
    (emit-lit 6 sem-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x8A0))          ; not Semaphore -> check Timer
    ;; Semaphore close path
    (emit-lit 7 sem-tab)
    (emit-ldr 2 7 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x920))          ; already closed -> ERR_INVALID_HANDLE
    (emit-mov 2 0)
    (emit-str 2 7 #x00)                     ; sem.handle = 0
    (emit-str 2 7 #x04)                     ; sem.valid  = 0
    (emit-str 0 11 #x40)                    ; kern-log[0x40] = #x00050001
    (emit-ldr 2 8 #x2C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x2C)                     ; tmr-tab[0x2C] = close_count++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x8A0))
      (error "SVC #0x23 sem path overflow"))
    ;; Timer close path at +0x8A0
    (setq *emit-pc* (+ hivecs-pa #x8A0))
    (emit-lit 6 tmr-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x920))
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x920))
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; tmr.handle = 0
    (emit-str 2 8 #x04)                     ; tmr.valid  = 0
    (emit-str 0 11 #x44)                    ; kern-log[0x44] = #x00060001
    (emit-ldr 2 8 #x2C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x2C)                     ; tmr-tab[0x2C] = close_count++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x920))
      (error "SVC #0x23 timer path overflow"))
    ;; Invalid / double-close path at +0x920
    (setq *emit-pc* (+ hivecs-pa #x920))
    (emit-ldr 2 8 #x30)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x30)                     ; tmr-tab[0x30] = inv_close_count++
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x980))
      (error "SVC #0x23 handler overflow"))

    ;; 5j) SVC #0x32 (SendSyncRequest — Core 0 -> ARM9 Process9 PXI) at +0x980:
    ;;     Sends 4 plaintext words from Core 0 TLS [0x80..0x8C] over PXI11->9 (IRQ9 #12, #xC4),
    ;;     waits in WFI for ARM9 reply (GIC SPI #x50, #x94), pops (result, ct0, sha1_h0), and
    ;;     copies all 9 FCRAM crypto-out words (ct0..ct3, sha1_h0..sha1_h4) into TLS [0x90..0xB0].
    (setq *emit-pc* (+ hivecs-pa #x980))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xBC0))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; PXI_SEND11[0] = pt0 (proof_acc)
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; PXI_SEND11[1] = pt1 (proof_xor)
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; PXI_SEND11[2] = pt2 (#xB124001D)
    (emit-ldr 2 5 #x8C) (emit-str 2 4 #x08) ; PXI_SEND11[3] = pt3 (#x33440311)
    (emit-lit 1 #xA000C400)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xC4
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x94
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x94
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = ct0
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11[2] = sha1_h0
    (emit-str 6 5 #x80)                     ; TLS[0x80] = result (0)
    (emit-str 7 5 #x84)                     ; TLS[0x84] = ct0
    (emit-str 8 5 #x88)                     ; TLS[0x88] = sha1_h0
    ;; Copy all 9 words (ct0..ct3, sha1_h0..sha1_h4) from FCRAM crypto-out -> TLS [0x90..0xB0]
    (emit-lit 6 crypto-out)
    (dotimes (i 9)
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

    ;; 7) Assemble Quad-ARM11 Userland (Core 0 Main + Cores 1..3 Workers) at #x1FF82000 (lit #x1FF82700)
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

    ;;     1. Pre-semaphore SVC #0x2A GetSystemTick -> t0 = (#x00000000, #xFFFFFF00)
    (emit-swi #x2A)
    (emit-mov-reg 2 0)                      ; r2 = t0_lo
    (emit-mov-reg 3 1)                      ; r3 = t0_hi
    (emit-str 2 11 #x0C)                    ; user-log[0][0x0C] = #xFFFFFF00
    (emit-str 3 11 #x10)                    ; user-log[0][0x10] = #x00000000
    (emit-chk-reg 2 #xFFFFFF00)
    (emit-chk-reg 3 0)

    ;;     2. SVC #0x15 CreateSemaphore(initial=0, max=3) -> r6 = sem-handle (#x00050001)
    (emit-mov 0 0)
    (emit-mov 1 0)                          ; initial_count = 0
    (emit-mov 2 3)                          ; max_count = 3
    (emit-swi #x15)
    (emit-mov-reg 2 0)
    (emit-mov-reg 6 1)                      ; r6 = sem-handle (#x00050001)
    (emit-str 2 11 #x14)                    ; user-log[0][0x14] = CreateSemaphore rc (0)
    (emit-str 6 11 #x18)                    ; user-log[0][0x18] = #x00050001
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 sem-handle)

    ;;     3. Wait until all 3 secondary cores (1..3) are blocked in SVC #0x24 WFI (wait_mask == #x0E)
    (emit-lit 9 sem-tab)
    (let ((wait-blk *emit-pc*))
      (declare (type u32 wait-blk))
      (emit-ldr 2 9 #x14)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-blk))

    ;;     4. Negative SVC #0x16 ReleaseSemaphore(sem-handle, count=4 > max_count=3) -> ERR_OUT_OF_RANGE
    (emit-mov-reg 0 6)
    (emit-mov 1 4)
    (emit-swi #x16)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x1C)                    ; user-log[0][0x1C] = #xE0E01BF5
    (emit-chk-reg 2 err-out-range)

    ;;     5. Valid SVC #0x16 ReleaseSemaphore(sem-handle, count=3) -> rc=0, prev_count=0, wakes Cores 1..3 via SGI #4
    (emit-mov-reg 0 6)
    (emit-mov 1 3)
    (emit-swi #x16)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 2 11 #x20)                    ; user-log[0][0x20] = ReleaseSemaphore rc (0)
    (emit-str 3 11 #x24)                    ; user-log[0][0x24] = prev_count (0)
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 0)

    ;;     6. Wait until all 3 secondary cores acquire permit, log GetSystemTick, and signal completion (done_mask == #x0E)
    (emit-lit 10 sem-work)
    (let ((wait-done *emit-pc*))
      (declare (type u32 wait-done))
      (emit-ldr 2 10 #x04)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-done))

    ;;     7. Post-semaphore SVC #0x2A GetSystemTick -> t4 = (#x00000001, #x00000300)
    (emit-swi #x2A)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 2 11 #x28)                    ; user-log[0][0x28] = #x00000300
    (emit-str 3 11 #x2C)                    ; user-log[0][0x2C] = #x00000001
    (emit-chk-reg 2 #x00000300)
    (emit-chk-reg 3 1)

    ;;     8. SVC #0x1A CreateTimer(reset_type=0) -> r7 = tmr-handle (#x00060001)
    (emit-mov 0 0)
    (emit-mov 1 0)
    (emit-swi #x1A)
    (emit-mov-reg 2 0)
    (emit-mov-reg 7 1)                      ; r7 = tmr-handle (#x00060001)
    (emit-str 7 11 #x30)                    ; user-log[0][0x30] = #x00060001
    (emit-chk-reg 2 0)
    (emit-chk-reg 7 tmr-handle)

    ;;     9. SVC #0x1B SetTimer(tmr-handle, #x20, 0) + SVC #0x24 WaitSynchronization1 (real PTimer PPI #x1D!)
    (emit-mov-reg 0 7)
    (emit-mov 1 #x20)
    (emit-mov 2 0)
    (emit-swi #x1B)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-mov-reg 0 7)
    (emit-lit 1 #xFFFFFFFF)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x34)                    ; user-log[0][0x34] = timer wait rc (0)
    (emit-chk-reg 2 0)

    ;;     10. Post-timer SVC #0x2A GetSystemTick -> t5 = (#x00000001, #x00000400)
    (emit-swi #x2A)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-chk-reg 2 #x00000400)
    (emit-chk-reg 3 1)

    ;;     11. Second SetTimer(#x400) + immediate SVC #0x1C CancelTimer + non-blocking SVC #0x24 -> ERR_TIMEOUT
    (emit-mov-reg 0 7)
    (emit-lit 1 #x00000400)
    (emit-mov 2 0)
    (emit-swi #x1B)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-mov-reg 0 7)
    (emit-swi #x1C)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-mov-reg 0 7)
    (emit-mov 1 0)                          ; non-blocking timeout = 0
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x38)                    ; user-log[0][0x38] = #x09401BFE (ERR_TIMEOUT)
    (emit-chk-reg 2 err-timeout)
    ;;         Verify tmr.armed == 0
    (emit-lit 3 tmr-tab)
    (emit-ldr 2 3 #x0C)
    (emit-chk-reg 2 0)

    ;;     12. Assemble 16-byte proof block in Core 0 TLS [0x80..0x8C] & invoke ARM9 Process9 AES-ECB + SHA-1
    ;;         pt0 = sem-work.proof_acc (#x46660006)
    ;;         pt1 = sem-work.proof_xor (#xC0000000)
    ;;         pt2 = #xB1240000 | tmr.ptimer_iar (#xB124001D)
    ;;         pt3 = #x33440000 | (sem.acq_count << 8) | (tmr.fire_count << 4) | tmr.cancel_count (#x33440311)
    (emit-ldr 2 10 #x0C)                    ; proof_acc
    (emit-str 2 4 #x80)                     ; TLS[0x80] = pt0
    (emit-chk-reg 2 exp-acc)
    (emit-ldr 2 10 #x10)                    ; proof_xor
    (emit-str 2 4 #x84)                     ; TLS[0x84] = pt1
    (emit-chk-reg 2 exp-xor)
    (emit-lit 3 tmr-tab)
    (emit-ldr 2 3 #x28)                     ; tmr.ptimer_iar (#x1D)
    (emit-lit 5 #xB1240000)
    (emit-orr 2 5 2)                        ; #xB124001D
    (emit-str 2 4 #x88)                     ; TLS[0x88] = pt2
    (emit-chk-reg 2 exp-pt2)
    (emit-ldr 2 9 #x18)                     ; sem.acq_count (3)
    (emit-lsl-imm 2 2 8)                    ; #x300
    (emit-ldr 5 3 #x1C)                     ; tmr.fire_count (1)
    (emit-lsl-imm 5 5 4)                    ; #x10
    (emit-orr 2 2 5)
    (emit-ldr 5 3 #x20)                     ; tmr.cancel_count (1)
    (emit-orr 2 2 5)
    (emit-lit 5 #x33440000)
    (emit-orr 2 5 2)                        ; #x33440311
    (emit-str 2 4 #x8C)                     ; TLS[0x8C] = pt3
    (emit-chk-reg 2 exp-pt3)
    ;;         SVC #0x32 SendSyncRequest(pxi-handle) -> ARM9 AES-128-ECB + SHA-1
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    ;;         Verify PXI return words (result=0, ct0, sha1_h0) + all 9 copied words in TLS [0x90..0xB0]
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x3C) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x88) (emit-str 2 11 #x40) (emit-chk-reg 2 exp-sha0)
    (emit-ldr 2 4 #x90) (emit-chk-reg 2 exp-ct0)
    (emit-ldr 2 4 #x94) (emit-chk-reg 2 exp-ct1)
    (emit-ldr 2 4 #x98) (emit-chk-reg 2 exp-ct2)
    (emit-ldr 2 4 #x9C) (emit-chk-reg 2 exp-ct3)
    (emit-ldr 2 4 #xA0) (emit-chk-reg 2 exp-sha0)
    (emit-ldr 2 4 #xA4) (emit-chk-reg 2 exp-sha1)
    (emit-ldr 2 4 #xA8) (emit-chk-reg 2 exp-sha2)
    (emit-ldr 2 4 #xAC) (emit-chk-reg 2 exp-sha3)
    (emit-ldr 2 4 #xB0) (emit-chk-reg 2 exp-sha4)

    ;;     13. Close Semaphore + Timer handles via SVC #0x23 + negative double-close on Semaphore
    (emit-mov-reg 0 6) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 7) (emit-swi #x23) (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-mov-reg 0 6) (emit-swi #x23) (emit-mov-reg 2 0)
    (emit-str 2 11 #x44)                    ; user-log[0][0x44] = #xD8E007F7 (double-close)
    (emit-chk-reg 2 err-inv-handle)

    ;;     14. Verify final User mode (#x10), log on-CPU diff, and park
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x48)                    ; user-log[0][0x48] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x4C)                    ; user-log[0][0x4C] = Core 0 on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* a11-worker)
      (error "Core 0 userland main overflow"))

    ;; 7b) Secondary Cores (1..3) Userland Worker Body at a11-worker (+0x480):
    (setq *emit-pc* a11-worker)
    (emit-mov 8 0)                          ; r8 = worker on-CPU mismatch accumulator
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (1..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core_id * #x80
    (emit-str 5 11 #x00)                    ; user-log[c][0x00] = core_id
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[c][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[c][0x08] = TPIDRURO
    ;; Wait until Core 0 creates the Kernel Semaphore (sem.valid == 1)
    (emit-lit 9 sem-tab)
    (let ((w-sem-rdy *emit-pc*))
      (declare (type u32 w-sem-rdy))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 1)
      (emit-bne w-sem-rdy))
    ;; Block on Semaphore via SVC #0x24 WaitSynchronization1(sem-handle) -> wakes on GIC SGI #4!
    (emit-lit 0 sem-handle)
    (emit-lit 1 #xFFFFFFFF)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x0C)                    ; user-log[c][0x0C] = sem wait rc (0)
    (emit-chk-reg 2 0)
    ;; Call SVC #0x2A GetSystemTick -> log monotonic 64-bit counter (hi == 1 > t0.hi == 0)
    (emit-swi #x2A)
    (emit-mov-reg 2 0)                      ; r2 = tick_lo
    (emit-mov-reg 3 1)                      ; r3 = tick_hi (1)
    (emit-str 2 11 #x10)                    ; user-log[c][0x10] = worker tick_lo
    (emit-str 3 11 #x14)                    ; user-log[c][0x14] = worker tick_hi (1)
    (emit-chk-reg 3 1)
    ;; Compute deterministic per-core proof arg = #xC0000000 + core_id * #x01110001
    ;; (c=1 -> #xC1110001, c=2 -> #xC2220002, c=3 -> #xC3330003)
    (emit-lit 6 #xC0000000)
    (emit-lit 7 #x01110001)
    (emit-mov-reg 2 5)
    (let ((arg-loop *emit-pc*))
      (declare (type u32 arg-loop))
      (emit-add-reg 6 6 7)
      (emit-sub-imm 2 2 1)
      (emit-cmp-imm 2 0)
      (emit-bne arg-loop))
    (emit-str 6 11 #x18)                    ; user-log[c][0x18] = core_arg
    ;; Atomically update sem-work (proof_acc, proof_xor, done_count, done_mask)
    (emit-lit 10 sem-work)
    (let ((sw-acq *emit-pc*))
      (declare (type u32 sw-acq))
      (emit-ldrex 2 10)
      (emit-cmp-imm 2 0)
      (emit-bne sw-acq)
      (emit-mov 3 1)
      (emit-strex 7 3 10)
      (emit-cmp-imm 7 0)
      (emit-bne sw-acq))
    (emit-dmb-reg 2)
    (emit-ldr 2 10 #x0C) (emit-add-reg 2 2 6) (emit-str 2 10 #x0C) ; proof_acc += core_arg
    (emit-ldr 2 10 #x10) (emit-eor 2 2 6)     (emit-str 2 10 #x10) ; proof_xor ^= core_arg
    (emit-ldr 2 10 #x08) (emit-add-imm 2 2 1) (emit-str 2 10 #x08) ; done_count++
    (emit-mov 2 1)
    (emit-lsl-reg 2 2 5)
    (emit-ldr 3 10 #x04)
    (emit-orr 3 3 2)
    (emit-str 3 10 #x04)                    ; done_mask |= (1 << core_id)
    (emit-dmb-reg 2)
    (emit-mov 2 0)
    (emit-str 2 10 #x00)                    ; release sem-work.spin = 0
    (emit-dmb-reg 2)
    ;; Verify final User mode (#x10), log on-CPU diff, and park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x1C)                    ; user-log[c][0x1C] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x20)                    ; user-log[c][0x20] = worker on-CPU diff (0)
    (setq a11-park-w *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x700))
      (error "Worker userland overflow"))
    (when (> *emit-lit* (+ a11-user #xE00))
      (error "Userland literal pool overflow"))

    ;; 8) Assemble ARM946E-S Process9 Chained AES-128-ECB + SHA-1 PXI Service at #x08000000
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
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xC4
    (emit-chk-reg 2 #xC4)
    ;; Load NIST FIPS-197 AES-128 key into slot #x11
    (emit-lit 0 #x00009111)                 ; KEYSEL=#x11 | KEYCNT=(#x80 | #x11)
    (emit-str 0 5 #x10)
    (emit-lit 0 aes-k0) (emit-str 0 5 #x100)
    (emit-lit 0 aes-k1) (emit-str 0 5 #x100)
    (emit-lit 0 aes-k2) (emit-str 0 5 #x100)
    (emit-lit 0 aes-k3) (emit-str 0 5 #x100)
    ;; AES_BLKCNT = 1 block; AES_CNT = START | IRQ_EN | MODE=7 (ECB-ENC) | IN_BE | OUT_BE | FLUSH
    (emit-lit 0 #x00010000)
    (emit-str 0 5 #x04)
    (emit-lit 0 #xF8C00C00)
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
    ;; Chain hardware SHA-1 (#x1000A000, mode 2, OUT_BE) over the 16-byte ciphertext (BE byte order)
    (emit-mov 0 #x2D)                       ; INIT | IRQ_EN | OUT_BE | MODE=2 (SHA-1)
    (emit-str 0 6 #x00)
    (dotimes (i 4)
      (emit-ldr 2 12 (* i 4))
      (emit-lsr-imm 1 2 24) (emit-strb 1 6 #x80)
      (emit-lsr-imm 1 2 16) (emit-strb 1 6 #x80)
      (emit-lsr-imm 1 2 8)  (emit-strb 1 6 #x80)
      (emit-strb 2 6 #x80))
    (emit-mov 0 #x2E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=2 -> IRQ9 #21
    (emit-str 0 6 #x00)
    ;; Verify & W1C-ack SHA IRQ9 #21 (#x00200000)
    (emit-ldr 3 10 #x04)
    (emit-str 3 10 #x04)
    (emit-str 3 11 #x0C)                    ; p9-log[0x0C] = #x00200000 (IRQ9 #21)
    (emit-chk-reg 3 #x00200000)
    ;; Store sha1_h0..sha1_h4 (#x1000A040..#x1000A050) -> FCRAM crypto-out +0x10..+0x20, keep H0 in r9
    (dotimes (i 5)
      (emit-ldr 2 6 (+ #x40 (* i 4)))
      (when (= i 0)
        (emit-mov-reg 9 2))
      (emit-str 2 12 (+ #x10 (* i 4))))
    ;; Log ct0, sha1_h0, diff and reply (result=r8, ct0=r7, sha1_h0=r9) over PXI9->11 (GIC SPI #x50)
    (emit-str 7 11 #x10)                    ; p9-log[0x10] = ct0
    (emit-str 9 11 #x14)                    ; p9-log[0x14] = sha1_h0
    (emit-str 8 11 #x18)                    ; p9-log[0x18] = Process9 on-CPU diff (0)
    (emit-str 8 4 #x08)
    (emit-str 7 4 #x08)
    (emit-str 9 4 #x08)
    (emit-lit 1 #xA0009400)                 ; IRQ_EN | GIC SPI #x50 | sync #x94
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

    ;; 12) Verify Kernel Semaphore, Timer, CancelTimer, CloseHandle, SGI #4 & PPI #x1D Telemetry
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000015)   ; SVC #0x15 CreateSemaphore
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) sem-handle)   ; #x00050001
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) err-out-range) ; #xE0E01BF5
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) #x00000016)   ; SVC #0x16 ReleaseSemaphore
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) #x000E0004)   ; GICD_SGIR SGI #4 -> Cores 1..3
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) #x0000001A)   ; SVC #0x1A CreateTimer
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) tmr-handle)   ; #x00060001
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) #x0000001B)   ; SVC #0x1B SetTimer
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) #x0000001D)   ; PTimer PPI #x1D acked
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x24)) #x0000001C)   ; SVC #0x1C CancelTimer
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x28)) err-timeout)  ; #x09401BFE (cancelled wait)
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x34)) 4)            ; Core 1 SGI #4 acked
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x38)) 4)            ; Core 2 SGI #4 acked
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x3C)) 4)            ; Core 3 SGI #4 acked
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x40)) sem-handle)   ; closed Semaphore
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x44)) tmr-handle)   ; closed Timer
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)   ; PXI_SYNC9 GIC SPI #x50
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x64)) #x00000094)   ; PXI_SYNC11 byte #x94
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x68)) 1)            ; pxi_count == 1

    ;; 13) Verify Semaphore, Timer & Monotonic 64-bit Tick Final States
    (check-eq 37 (lle-phys-read32 0 (+ sem-tab #x00)) 0)             ; Sem closed (handle=0)
    (check-eq 38 (lle-phys-read32 0 (+ sem-tab #x04)) 0)             ; Sem closed (valid=0)
    (check-eq 39 (lle-phys-read32 0 (+ sem-tab #x0C)) 0)             ; Sem count == 0 (all 3 acquired)
    (check-eq 40 (lle-phys-read32 0 (+ sem-tab #x10)) 3)             ; Sem max_count == 3
    (check-eq 41 (lle-phys-read32 0 (+ sem-tab #x14)) 0)             ; Sem wait_mask == 0
    (check-eq 42 (lle-phys-read32 0 (+ sem-tab #x18)) 3)             ; Sem acq_count == 3
    (check-eq 43 (lle-phys-read32 0 (+ sem-tab #x1C)) 1)             ; Sem rel_count == 1
    (check-eq 44 (lle-phys-read32 0 (+ sem-tab #x20)) 3)             ; Sem block_count == 3
    (check-eq 45 (lle-phys-read32 0 (+ sem-tab #x24)) 1)             ; Sem sgi4_count == 1
    (check-eq 46 (lle-phys-read32 0 (+ sem-tab #x28)) 1)             ; Sem oob_count == 1
    (check-eq 47 (lle-phys-read32 0 (+ tmr-tab #x00)) 0)             ; Timer closed (handle=0)
    (check-eq 48 (lle-phys-read32 0 (+ tmr-tab #x04)) 0)             ; Timer closed (valid=0)
    (check-eq 49 (lle-phys-read32 0 (+ tmr-tab #x0C)) 0)             ; Timer armed == 0
    (check-eq 50 (lle-phys-read32 0 (+ tmr-tab #x10)) 0)             ; Timer signaled == 0 (cancelled)
    (check-eq 51 (lle-phys-read32 0 (+ tmr-tab #x18)) 2)             ; Timer arm_count == 2
    (check-eq 52 (lle-phys-read32 0 (+ tmr-tab #x1C)) 1)             ; Timer fire_count == 1
    (check-eq 53 (lle-phys-read32 0 (+ tmr-tab #x20)) 1)             ; Timer cancel_count == 1
    (check-eq 54 (lle-phys-read32 0 (+ tmr-tab #x24)) 1)             ; Timer timeout_count == 1
    (check-eq 55 (lle-phys-read32 0 (+ tmr-tab #x28)) #x0000001D)    ; Timer ptimer_iar == #x1D
    (check-eq 56 (lle-phys-read32 0 (+ tmr-tab #x2C)) 2)             ; close_count == 2 (Sem + Timer)
    (check-eq 57 (lle-phys-read32 0 (+ tmr-tab #x30)) 1)             ; inv_close_count == 1
    (check-eq 58 (lle-phys-read32 0 (+ tick-tab #x04)) #x00000400)   ; final tick_lo
    (check-eq 59 (lle-phys-read32 0 (+ tick-tab #x08)) 1)            ; final tick_hi (64-bit carry!)
    (check-eq 60 (lle-phys-read32 0 (+ tick-tab #x0C)) 6)            ; total GetSystemTick calls == 6

    ;; 14) Verify Shared Worker Proof Accumulator & Order-Independent Tick Sum
    (check-eq 61 (lle-phys-read32 0 (+ sem-work #x04)) #x0000000E)   ; done_mask == bits 1..3
    (check-eq 62 (lle-phys-read32 0 (+ sem-work #x08)) 3)            ; done_count == 3
    (check-eq 63 (lle-phys-read32 0 (+ sem-work #x0C)) exp-acc)      ; #x46660006
    (check-eq 64 (lle-phys-read32 0 (+ sem-work #x10)) exp-xor)      ; #xC0000000
    ;; Sum of worker tick_lo values {0, #x100, #x200} == #x300 (order-independent)
    (check-eq 65 (+ (lle-phys-read32 0 (+ user-log #x090))
                    (lle-phys-read32 0 (+ user-log #x110))
                    (lle-phys-read32 0 (+ user-log #x190))) #x00000300)

    ;; 15) Verify Core 0 Userland Telemetry
    (check-eq 66 (lle-phys-read32 0 (+ user-log #x00)) 0)            ; core 0
    (check-eq 67 (lle-phys-read32 0 (+ user-log #x04)) #x10)         ; User mode #x10
    (check-eq 68 (lle-phys-read32 0 (+ user-log #x08)) tls-base)     ; TPIDRURO
    (check-eq 69 (lle-phys-read32 0 (+ user-log #x0C)) #xFFFFFF00)   ; t0_lo
    (check-eq 70 (lle-phys-read32 0 (+ user-log #x10)) 0)            ; t0_hi
    (check-eq 71 (lle-phys-read32 0 (+ user-log #x14)) 0)            ; CreateSemaphore rc
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x18)) sem-handle)   ; #x00050001
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x1C)) err-out-range) ; negative release(4>3)
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x20)) 0)            ; ReleaseSemaphore rc
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x24)) 0)            ; ReleaseSemaphore prev_count
    (check-eq 76 (lle-phys-read32 0 (+ user-log #x28)) #x00000300)   ; t4_lo
    (check-eq 77 (lle-phys-read32 0 (+ user-log #x2C)) 1)            ; t4_hi
    (check-eq 78 (lle-phys-read32 0 (+ user-log #x30)) tmr-handle)   ; #x00060001
    (check-eq 79 (lle-phys-read32 0 (+ user-log #x34)) 0)            ; Timer wait rc
    (check-eq 80 (lle-phys-read32 0 (+ user-log #x38)) err-timeout)  ; Cancelled timer wait timeout
    (check-eq 81 (lle-phys-read32 0 (+ user-log #x3C)) exp-ct0)      ; PXI AES-ECB ct0
    (check-eq 82 (lle-phys-read32 0 (+ user-log #x40)) exp-sha0)     ; PXI SHA-1 H0
    (check-eq 83 (lle-phys-read32 0 (+ user-log #x44)) err-inv-handle) ; double-close Sem
    (check-eq 84 (lle-phys-read32 0 (+ user-log #x48)) #x10)         ; final User mode #x10
    (check-eq 85 (lle-phys-read32 0 (+ user-log #x4C)) 0)            ; Core 0 on-CPU diff == 0

    ;; 16) Verify Cores 1..3 Worker Userland Telemetry
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (earg (+ #xC0000000 (* c #x01110001)))
             (base (+ 86 (* i 8))))
        (declare (type u32 c ul etls earg base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1) (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2) (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3) (lle-phys-read32 0 (+ ul #x0C)) 0)      ; Sem wait rc
        (check-eq (+ base 4) (lle-phys-read32 0 (+ ul #x14)) 1)      ; worker tick_hi == 1 (> t0)
        (check-eq (+ base 5) (lle-phys-read32 0 (+ ul #x18)) earg)   ; worker proof arg
        (check-eq (+ base 6) (lle-phys-read32 0 (+ ul #x1C)) #x10)   ; final User mode #x10
        (check-eq (+ base 7) (lle-phys-read32 0 (+ ul #x20)) 0)))    ; worker on-CPU diff == 0

    ;; 17) Verify ARM9 Process9 Telemetry & Exact AES-128-ECB + SHA-1 Output in FCRAM
    (check-eq 110 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)    ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 111 (lle-phys-read32 1 (+ p9-log #x04)) #x000000C4)    ; PXI_SYNC9 byte #xC4
    (check-eq 112 (lle-phys-read32 1 (+ p9-log #x08)) #x00008000)    ; IRQ9 #15 (AES)
    (check-eq 113 (lle-phys-read32 1 (+ p9-log #x0C)) #x00200000)    ; IRQ9 #21 (SHA)
    (check-eq 114 (lle-phys-read32 1 (+ p9-log #x10)) exp-ct0)
    (check-eq 115 (lle-phys-read32 1 (+ p9-log #x14)) exp-sha0)
    (check-eq 116 (lle-phys-read32 1 (+ p9-log #x18)) 0)             ; Process9 on-CPU diff == 0
    (check-eq 117 (lle-phys-read32 0 (+ crypto-out #x00)) exp-ct0)
    (check-eq 118 (lle-phys-read32 0 (+ crypto-out #x04)) exp-ct1)
    (check-eq 119 (lle-phys-read32 0 (+ crypto-out #x08)) exp-ct2)
    (check-eq 120 (lle-phys-read32 0 (+ crypto-out #x0C)) exp-ct3)
    (check-eq 121 (lle-phys-read32 0 (+ crypto-out #x10)) exp-sha0)
    (check-eq 122 (lle-phys-read32 0 (+ crypto-out #x14)) exp-sha1)
    (check-eq 123 (lle-phys-read32 0 (+ crypto-out #x18)) exp-sha2)
    (check-eq 124 (lle-phys-read32 0 (+ crypto-out #x1C)) exp-sha3)
    (check-eq 125 (lle-phys-read32 0 (+ crypto-out #x20)) exp-sha4)

    ;; 18) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 126 *lle-fault* 0)
    (check-eq 127 (arm-irq-line *arm11-0*) 0)
    (check-eq 128 (arm-irq-line *arm11-1*) 0)
    (check-eq 129 (arm-irq-line *arm11-2*) 0)
    (check-eq 130 (arm-irq-line *arm11-3*) 0)
    (check-eq 131 (arm-irq-line *arm9*)    0)
    (check-eq 132 (lle-phys-read32 1 #x10001004) 0)                  ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 133 c) (lle-phys-read32 0 #x17E0010C) 1023))      ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 137 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-sem-timer-tick-ecb-sha1-batch124)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_sem_timer_tick_ecb_sha1_batch124 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_sem_timer_tick_ecb_sha1_batch124: PASS")
  nil)

(main)
