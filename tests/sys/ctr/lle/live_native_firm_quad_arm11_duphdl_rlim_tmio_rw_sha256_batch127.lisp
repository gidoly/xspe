;;;; live_native_firm_quad_arm11_duphdl_rlim_tmio_rw_sha256_batch127.lisp - 3DS (CTR) LLE Batch 127:
;;;;   Live NATIVE_FIRM Quad-ARM11 Handle Duplication (SVC #0x27 DuplicateHandle) +
;;;;   Ref-Counted CloseHandle (SVC #0x23) + ResourceLimit Queries (SVC #0x38/#0x39/#0x3A) +
;;;;   Non-Fatal Break Notification (SVC #0x3C) + ARM9 Process9 Live TMIO0 SDMC Sector Write
;;;;   (#x10006000, CMD25, IRQ9 #16) -> Readback (CMD18, IRQ9 #16) + Hardware SHA-256
;;;;   (#x1000A000, mode 0, OUT_BE, IRQ9 #21) over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC #x17E AP=1 Kernel-only 1 MiB Sections;
;;;;        HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 #xFFF -> L2 #xF0 AP=1; User DMA write
;;;;        buffer VA #x00104000 -> PA #x20008000 via L1 #x001 -> L2 #x04 AP=3 XN=1) +
;;;;        SCTLR M=1, V=1 (HIVECS) + per-core TPIDRURO TLS, then drop to User mode (#x10).
;;;;   2) Handle Duplication, Ref-Counted CloseHandle, ResourceLimit & Break (Quad-ARM11):
;;;;      - Core 0 fetches current process ResourceLimit handle (SVC #0x38 -> #x00090001),
;;;;        queries max values (SVC #0x39: COMMIT=#x04000000, THREAD=32, EVENT=16, MUTEX=16)
;;;;        and initial current values (SVC #0x3A: cur[EVENT]=0).
;;;;      - Core 0 creates kernel Event (SVC #0x17 -> #x000E0001, refcount=1, cur[EVENT]=1),
;;;;        duplicates it via SVC #0x27 DuplicateHandle(#x000E0001) -> #x000E0002 (same Event
;;;;        object, refcount=2, cur[EVENT] stays 1), closes original #x000E0001 (SVC #0x23,
;;;;        refcount drops 2 -> 1, underlying Event stays alive, cur[EVENT] stays 1), and
;;;;        verifies double-close of #x000E0001 returns ERR_INVALID_HANDLE (#xD8E007F7).
;;;;      - Core 0 waits until Cores 1..3 are parked in SVC #0x24 WFI (wait_mask == #x0E),
;;;;        signals duplicate #x000E0002 via SVC #0x18 SignalEvent -> wakes Cores 1..3 via
;;;;        GIC SGI #4 (#x000E0004) -> Cores 1..3 verify Event signaled, atomically record
;;;;        completion (done_mask == #x0E, done_count == 3, sig_sum == 3), and park in User #x10.
;;;;      - Core 0 observes done_mask == #x0E, closes duplicate #x000E0002 (SVC #0x23, refcount
;;;;        drops 1 -> 0, Event destroyed, cur[EVENT] drops 1 -> 0), verifies post-close
;;;;        SVC #0x18(#x000E0002) returns ERR_INVALID_HANDLE (#xD8E007F7), verifies cur[EVENT]==0
;;;;        via SVC #0x3A, and records non-fatal SVC #0x3C Break notification (USERBREAK_LOAD_RO=3).
;;;;   3) ARM9 Process9 Live TMIO0 SDMC Write (CMD25) -> Readback (CMD18) + SHA-256 over PXI:
;;;;      - Core 0 writes a fresh 64-byte payload ("W127" + 15 deterministic words) + footer
;;;;        #xCAFE0127 into FCRAM #x20008000 (via VA #x00104000) and sends PXI11->9 (IRQ9 #12,
;;;;        sync #xC7) to ARM9 Process9.
;;;;      - ARM9 Process9 writes the 512-byte sector to SDMC LBA 6 via TMIO0 CMD25 (IRQ9 #16),
;;;;        reads LBA 6 back into a DIFFERENT FCRAM buffer (#x20009000) via TMIO0 CMD18 (IRQ9 #16),
;;;;        hashes the readback 64 bytes with hardware SHA-256 (#x1000A000, mode 0, OUT_BE,
;;;;        IRQ9 #21, BLKCNT=2), stores H0..H7 to FCRAM #x20009400, and replies with (0, H0)
;;;;        over PXI9->11 (GIC SPI #x50, sync #x97).
;;;;      - Core 0 verifies exact Python-verified SHA-256 H0..H7 in User mode (#x10) and parks.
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

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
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

(defun emit-ldr-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7900100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE1C000B0
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand (ash off -4) #xF) 8)
                  (logand off #xF)))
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

;;; ---- Main Batch 127 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-duphdl-rlim-tmio-rw-sha256-batch127 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)
         (l2-usr          #x20005000)       ; L2 table for L1 #x001 (VA #x00104000 -> PA #x20008000)
         ;; FCRAM Process9 buffers (write buffer vs DIFFERENT readback buffer + SHA-256 digest)
         (fcram-wr        #x20008000)       ; 512-byte TMIO0 SDMC LBA 6 write buffer (User RW via wr-va)
         (wr-va           #x00104000)       ; User-mapped VA for fcram-wr (L1 #x001, L2 #x04)
         (wr-pte          (logior fcram-wr #x33)) ; AP=3 User+Kernel RW + XN=1 Small Page
         (fcram-rd        #x20009000)       ; DIFFERENT 512-byte TMIO0 SDMC LBA 6 readback buffer (AP=1)
         (sha-out         #x20009400)       ; 32-byte SHA-256 digest H0..H7 (AP=1)
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Per-core SP_usr = user-sp0 + (core+1)*#x100
         (a11-user        #x1FF82000)       ; Core 0 main (#x1FF82000) + Cores 1..3 worker (#x1FF82600)
         (a11-worker      (+ a11-user #x600))
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log
         (evt-obj         #x1FF83200)       ; Kernel Event object (ref-counted, hdl0/hdl1, spinlock)
         (rlim-tab        #x1FF83280)       ; Process ResourceLimit table (max[0..4] @ +0x00, cur[0..4] @ +0x20)
         (evt-work        #x1FF83300)       ; Shared worker completion mask + count + sig_sum
         (rlim-names      #x1FF83500)       ; Userland LimitableResource ID array [1,2,3,4]
         (rlim-out        #x1FF83540)       ; Userland ResourceLimit query output buffer (4 words)
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000 (AP=1)
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 TMIO0 Write+Readback + SHA-256 PXI service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Handle / ResourceLimit / Break constants
         (evt-hdl0        #x000E0001)       ; Original Event handle (SVC #0x17 CreateEvent)
         (evt-hdl1        #x000E0002)       ; Duplicated Event handle (SVC #0x27 DuplicateHandle)
         (rlim-handle     #x00090001)       ; Current process ResourceLimit handle (SVC #0x38)
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (proc-cur        #xFFFF8001)       ; Current process pseudo-handle (SVC #0x38)
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         (rlim-max-commit #x04000000)       ; Max COMMIT = 64 MiB
         (rlim-cur-commit #x00100000)       ; Current COMMIT = 1 MiB
         (rlim-max-thread 32)               ; Max THREAD = 32
         (rlim-cur-thread 4)                ; Current THREAD = 4
         (rlim-max-event  16)               ; Max EVENT = 16
         (rlim-max-mutex  16)               ; Max MUTEX = 16
         (break-load-ro   #x00000003)       ; USERBREAK_LOAD_RO non-fatal notification
         ;; SDMC LBA 6 payload ("W127" + 15 deterministic words) & Python-verified SHA-256:
         ;;   word 0 = #x37323157 ("W127"), words 1..15 = #x12700000 + i*#x01010101
         ;;   SHA-256 = C70B1F62 BDE3811B 4D0FAC9C 4A97AF7B B74156C2 4FBA8799 D2177B50 148977E4
         (sd-lba          6)
         (sd-hdr          #x37323157)
         (sd-ftr          #xCAFE0127)
         (exp-h0          #xC70B1F62)
         (exp-h1          #xBDE3811B)
         (exp-h2          #x4D0FAC9C)
         (exp-h3          #x4A97AF7B)
         (exp-h4          #xB74156C2)
         (exp-h5          #x4FBA8799)
         (exp-h6          #xD2177B50)
         (exp-h7          #x148977E4)
         ;; Assembly-time park PCs
         (a11-park0       0)
         (a11-park-w      0)
         (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec l2-usr fcram-wr wr-va wr-pte fcram-rd sha-out
                   a11-kern tls-base user-sp0 a11-user a11-worker
                   kern-log evt-obj rlim-tab evt-work rlim-names rlim-out user-log svc-sp0 hivecs-pa
                   p9-entry p9-log
                   evt-hdl0 evt-hdl1 rlim-handle pxi-handle proc-cur err-inv-handle
                   rlim-max-commit rlim-cur-commit rlim-max-thread rlim-cur-thread
                   rlim-max-event rlim-max-mutex break-load-ro
                   sd-lba sd-hdr sd-ftr
                   exp-h0 exp-h1 exp-h2 exp-h3 exp-h4 exp-h5 exp-h6 exp-h7
                   a11-park0 a11-park-w a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9)
    ;;    - Cores 1..3: GIC SGI #4 (Event signaled wakeup)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 4 1)
    (gic-enable-core-id 4 2)
    (gic-enable-core-id 4 3)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11, #16 = TMIO0, #21 = SHA) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 16) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Prepare clean TMIO0 SDMC card (LBA 6 initially zeroed; ARM9 CMD25 will write it live)
    (tmio-sd-clear)
    (tmio-sd-set-inserted 1)

    ;; 4) Zero page tables, FCRAM write/readback/SHA buffers, TLS, kernel tables, and logs
    (lle-zero-range ttbr0 #x6000)
    (lle-zero-range fcram-wr #x1000)
    (lle-zero-range fcram-rd #x1000)
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ evt-obj  (* i 4)) 0)
      (lle-phys-write32 0 (+ evt-work (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 32)
      (lle-phys-write32 0 (+ rlim-names (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))

    ;; Seed Process ResourceLimit table (max[1..4] at +0x04..+0x10, cur[1..4] at +0x24..+0x30)
    (lle-phys-write32 0 (+ rlim-tab #x04) rlim-max-commit) ; max[1=COMMIT] = #x04000000
    (lle-phys-write32 0 (+ rlim-tab #x08) rlim-max-thread) ; max[2=THREAD] = 32
    (lle-phys-write32 0 (+ rlim-tab #x0C) rlim-max-event)  ; max[3=EVENT]  = 16
    (lle-phys-write32 0 (+ rlim-tab #x10) rlim-max-mutex)  ; max[4=MUTEX]  = 16
    (lle-phys-write32 0 (+ rlim-tab #x24) rlim-cur-commit) ; cur[1=COMMIT] = #x00100000
    (lle-phys-write32 0 (+ rlim-tab #x28) rlim-cur-thread) ; cur[2=THREAD] = 4
    (lle-phys-write32 0 (+ rlim-tab #x2C) 0)               ; cur[3=EVENT]  = 0
    (lle-phys-write32 0 (+ rlim-tab #x30) 0)               ; cur[4=MUTEX]  = 0

    ;; 5) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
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
    (lle-phys-write32 0 (+ l2-usr (ash #x04 2)) wr-pte)

    ;; 6) Assemble NATIVE_FIRM ARM11 HIVECS SVC Handlers at PA #x1FFF4000 (VA #xFFFF0000)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xC00))
    (setq *emit-pc* (+ hivecs-pa #x08))
    (emit-b (+ hivecs-pa #x040))            ; HIVECS SVC vector (+0x08) -> #xFFFF0040

    ;; 6a) SVC Dispatcher at +0x040:
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x17)
    (emit-beq (+ hivecs-pa #x100))          ; SVC #0x17 -> CreateEvent
    (emit-cmp-imm 4 #x27)
    (emit-beq (+ hivecs-pa #x1C0))          ; SVC #0x27 -> DuplicateHandle
    (emit-cmp-imm 4 #x18)
    (emit-beq (+ hivecs-pa #x280))          ; SVC #0x18 -> SignalEvent
    (emit-cmp-imm 4 #x24)
    (emit-beq (+ hivecs-pa #x3A0))          ; SVC #0x24 -> WaitSynchronization1
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x500))          ; SVC #0x23 -> CloseHandle (ref-counted)
    (emit-cmp-imm 4 #x38)
    (emit-beq (+ hivecs-pa #x680))          ; SVC #0x38 -> GetResourceLimit
    (emit-cmp-imm 4 #x39)
    (emit-beq (+ hivecs-pa #x700))          ; SVC #0x39 -> GetResourceLimitLimitValues
    (emit-cmp-imm 4 #x3A)
    (emit-beq (+ hivecs-pa #x7E0))          ; SVC #0x3A -> GetResourceLimitCurrentValues
    (emit-cmp-imm 4 #x3C)
    (emit-beq (+ hivecs-pa #x8C0))          ; SVC #0x3C -> Break (notification)
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x940))          ; SVC #0x32 -> SendSyncRequest (PXI)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x100))
      (error "SVC dispatcher overflow"))

    ;; 6b) SVC #0x17 (CreateEvent) at +0x100:
    ;;     r1 = reset_type (1=sticky) -> creates Event (#x000E0001, refcount=1),
    ;;     increments rlim.cur[EVENT] (0 -> 1), returns r0=0, r1=#x000E0001.
    (setq *emit-pc* (+ hivecs-pa #x100))
    (emit-lit 8 evt-obj)
    (emit-lit 6 evt-hdl0)
    (emit-str 6 8 #x00)                     ; evt.hdl0 = #x000E0001
    (emit-mov 2 0)
    (emit-str 2 8 #x04)                     ; evt.hdl1 = 0
    (emit-str 2 8 #x10)                     ; evt.signaled = 0
    (emit-str 1 8 #x14)                     ; evt.reset_type = r1
    (emit-mov 3 1)
    (emit-str 3 8 #x0C)                     ; evt.refcount = 1
    (emit-dmb-reg 2)
    (emit-str 3 8 #x08)                     ; evt.valid = 1
    (emit-dmb-reg 2)
    ;; Increment rlim.cur[EVENT] (rlim-tab + #x2C)
    (emit-lit 7 rlim-tab)
    (emit-ldr 2 7 #x2C)
    (emit-add-imm 2 2 1)
    (emit-str 2 7 #x2C)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x17
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = #x000E0001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1C0))
      (error "SVC #0x17 handler overflow"))

    ;; 6c) SVC #0x27 (DuplicateHandle) at +0x1C0:
    ;;     r1 = original handle (#x000E0001) -> binds #x000E0002 to same Event object,
    ;;     increments evt.refcount (1 -> 2), leaves rlim.cur[EVENT] unchanged,
    ;;     returns r0=0, r1=#x000E0002.
    (setq *emit-pc* (+ hivecs-pa #x1C0))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x08)                     ; evt.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x260))
    (emit-ldr 2 8 #x00)                     ; evt.hdl0
    (emit-cmp-imm 1 0)
    (emit-beq (+ hivecs-pa #x260))
    (emit-cmp-reg 1 2)
    (emit-bne (+ hivecs-pa #x260))
    (emit-ldr 2 8 #x04)                     ; evt.hdl1 must be empty
    (emit-cmp-imm 2 0)
    (emit-bne (+ hivecs-pa #x260))
    (emit-lit 6 evt-hdl1)
    (emit-str 6 8 #x04)                     ; evt.hdl1 = #x000E0002
    (emit-ldr 3 8 #x0C)                     ; evt.refcount
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x0C)                     ; evt.refcount = 2
    (emit-ldr 2 8 #x24)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x24)                     ; evt.dup_count++
    (emit-dmb-reg 2)
    (emit-str 4 11 #x08)                    ; kern-log[0x08] = #x27
    (emit-str 6 11 #x0C)                    ; kern-log[0x0C] = #x000E0002
    (emit-str 3 11 #x10)                    ; kern-log[0x10] = 2 (refcount)
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x260))
      (error "SVC #0x27 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x260))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x280))
      (error "SVC #0x27 handler overflow"))

    ;; 6d) SVC #0x18 (SignalEvent — validates handle, sets signaled=1, fires GIC SGI #4) at +0x280:
    ;;     r0 = handle (must match live evt.hdl0 or evt.hdl1 while evt.valid == 1).
    (setq *emit-pc* (+ hivecs-pa #x280))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x08)                     ; evt.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x360))
    (emit-cmp-imm 0 0)
    (emit-beq (+ hivecs-pa #x360))
    (emit-ldr 2 8 #x00)                     ; evt.hdl0
    (emit-cmp-reg 0 2)
    (emit-beq (+ hivecs-pa #x2C4))
    (emit-ldr 2 8 #x04)                     ; evt.hdl1
    (emit-cmp-reg 0 2)
    (emit-bne (+ hivecs-pa #x360))
    (when (> *emit-pc* (+ hivecs-pa #x2C4))
      (error "SVC #0x18 validate overflow"))
    (setq *emit-pc* (+ hivecs-pa #x2C4))
    (emit-add-imm 6 8 #x38)                 ; r6 = &evt.lock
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
    (emit-str 3 8 #x10)                     ; evt.signaled = 1
    (emit-ldr 3 8 #x30)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x30)                     ; evt.sgi4_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    ;; Fire GIC SGI #4 to Cores 1..3 (target mask #x0E << 16 | 4 = #x000E0004)
    (emit-lit 6 #x17E01F00)
    (emit-lit 7 #x000E0004)
    (emit-str 7 6 #x00)
    (emit-str 0 11 #x14)                    ; kern-log[0x14] = signaled handle (#x000E0002)
    (emit-str 7 11 #x18)                    ; kern-log[0x18] = #x000E0004
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x360))
      (error "SVC #0x18 signal path overflow"))
    ;; Invalid / post-close handle error path at +0x360
    (setq *emit-pc* (+ hivecs-pa #x360))
    (emit-ldr 2 8 #x20)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x20)                     ; evt.inv_sig_count++
    (emit-lit 0 err-inv-handle)
    (emit-str 0 11 #x2C)                    ; kern-log[0x2C] = ERR_INVALID_HANDLE
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x3A0))
      (error "SVC #0x18 handler overflow"))

    ;; 6e) SVC #0x24 (WaitSynchronization1 — Cores 1..3 wait on evt.signaled + SGI #4) at +0x3A0:
    ;;     Sets bit (1<<core) in evt.wait_mask, enters WFI, acks GIC SGI #4, clears bit,
    ;;     and returns r0=0, r1=evt.signaled (1).
    (setq *emit-pc* (+ hivecs-pa #x3A0))
    (emit-lit 8 evt-obj)
    (emit-add-imm 6 8 #x38)                 ; r6 = &evt.lock
    (emit-mov 7 1)
    (emit-lsl-reg 7 7 9)                    ; r7 = (1 << core_id)
    (let ((spin1 *emit-pc*))
      (declare (type u32 spin1))
      (emit-ldrex 2 6)
      (emit-cmp-imm 2 0)
      (emit-bne spin1)
      (emit-mov 3 1)
      (emit-strex 2 3 6)
      (emit-cmp-imm 2 0)
      (emit-bne spin1))
    (emit-dmb-reg 3)
    (emit-ldr 2 8 #x10)                     ; evt.signaled
    (emit-cmp-imm 2 1)
    (emit-beq (+ hivecs-pa #x4B0))          ; already signaled -> unlock & return r1=1
    ;; Not signaled yet: publish bit in wait_mask, unlock, WFI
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
    (emit-ldr 1 8 #x10)                     ; r1 = evt.signaled (1)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x4B0))
      (error "SVC #0x24 wait path overflow"))
    ;; Already-signaled fast path at +0x4B0:
    (setq *emit-pc* (+ hivecs-pa #x4B0))
    (emit-mov-reg 1 2)                      ; r1 = evt.signaled (1)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock evt.lock
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x500))
      (error "SVC #0x24 handler overflow"))

    ;; 6f) SVC #0x23 (Ref-Counted CloseHandle) at +0x500:
    ;;     r0 = handle (#x000E0001 or #x000E0002).
    ;;     Clears matching handle slot and decrements refcount; destroys Event and
    ;;     decrements rlim.cur[EVENT] ONLY when refcount reaches 0!
    (setq *emit-pc* (+ hivecs-pa #x500))
    (emit-lit 8 evt-obj)
    (emit-ldr 2 8 #x08)                     ; evt.valid
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x640))
    (emit-cmp-imm 0 0)
    (emit-beq (+ hivecs-pa #x640))
    (emit-ldr 2 8 #x00)                     ; evt.hdl0
    (emit-cmp-reg 0 2)
    (emit-beq (+ hivecs-pa #x550))          ; close hdl0
    (emit-ldr 2 8 #x04)                     ; evt.hdl1
    (emit-cmp-reg 0 2)
    (emit-bne (+ hivecs-pa #x640))          ; neither matched -> ERR_INVALID_HANDLE
    ;; Close hdl1:
    (emit-mov 2 0)
    (emit-str 2 8 #x04)                     ; evt.hdl1 = 0
    (emit-b (+ hivecs-pa #x560))
    (when (> *emit-pc* (+ hivecs-pa #x550))
      (error "SVC #0x23 hdl1 path overflow"))
    ;; Close hdl0 at +0x550:
    (setq *emit-pc* (+ hivecs-pa #x550))
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; evt.hdl0 = 0
    (when (> *emit-pc* (+ hivecs-pa #x560))
      (error "SVC #0x23 hdl0 path overflow"))
    ;; Common refcount decrement at +0x560:
    (setq *emit-pc* (+ hivecs-pa #x560))
    (emit-ldr 3 8 #x18)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x18)                     ; evt.close_count++
    (emit-ldr 2 8 #x0C)                     ; evt.refcount
    (emit-subs-imm 2 2 1)
    (emit-str 2 8 #x0C)                     ; evt.refcount--
    (emit-str 2 11 #x24)                    ; kern-log[0x24] = remaining refcount
    (emit-cmp-imm 2 0)
    (emit-bne (+ hivecs-pa #x610))          ; refcount > 0 -> keep Event alive!
    ;; refcount == 0 -> destroy Event & decrement rlim.cur[EVENT]
    (emit-mov 3 0)
    (emit-str 3 8 #x08)                     ; evt.valid = 0
    (emit-str 3 8 #x10)                     ; evt.signaled = 0
    (emit-lit 7 rlim-tab)
    (emit-ldr 3 7 #x2C)
    (emit-subs-imm 3 3 1)
    (emit-str 3 7 #x2C)                     ; rlim.cur[EVENT]-- (1 -> 0)
    (emit-str 0 11 #x20)                    ; kern-log[0x20] = final closed handle (#x000E0002)
    (emit-dmb-reg 3)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x610))
      (error "SVC #0x23 destroy path overflow"))
    ;; Refcount > 0 keep-alive path at +0x610:
    (setq *emit-pc* (+ hivecs-pa #x610))
    (emit-str 0 11 #x1C)                    ; kern-log[0x1C] = first closed handle (#x000E0001)
    (emit-dmb-reg 3)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x640))
      (error "SVC #0x23 keep-alive path overflow"))
    ;; Invalid close error path at +0x640:
    (setq *emit-pc* (+ hivecs-pa #x640))
    (emit-ldr 2 8 #x1C)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x1C)                     ; evt.inv_close_count++
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x680))
      (error "SVC #0x23 handler overflow"))

    ;; 6g) SVC #0x38 (GetResourceLimit) at +0x680:
    ;;     r1 = proc-cur (#xFFFF8001) -> returns r0=0, r1=#x00090001
    (setq *emit-pc* (+ hivecs-pa #x680))
    (emit-lit 6 proc-cur)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #x6E0))
    (emit-lit 1 rlim-handle)
    (emit-str 4 11 #x40)                    ; kern-log[0x40] = #x38
    (emit-str 1 11 #x44)                    ; kern-log[0x44] = #x00090001
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x6E0))
      (error "SVC #0x38 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x6E0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x700))
      (error "SVC #0x38 handler overflow"))

    ;; 6h) SVC #0x39 (GetResourceLimitLimitValues) at +0x700:
    ;;     r0 = out_buf, r1 = rlim_handle, r2 = names_buf, r3 = count
    (setq *emit-pc* (+ hivecs-pa #x700))
    (emit-lit 6 rlim-handle)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #x7C0))
    (emit-lit 8 rlim-tab)                   ; r8 = &rlim.max[0]
    (emit-mov-reg 6 0)                      ; r6 = out_buf
    (emit-mov-reg 7 2)                      ; r7 = names_buf
    (let ((lim-loop *emit-pc*))
      (declare (type u32 lim-loop))
      (emit-ldr-post 2 7 4)                 ; r2 = *names_buf++
      (emit-ldr-idx4 1 8 2)                 ; r1 = rlim.max[r2]
      (emit-str-post 1 6 4)                 ; *out_buf++ = r1
      (emit-subs-imm 3 3 1)
      (emit-bne lim-loop))
    (emit-ldr 2 11 #x48)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x48)                    ; kern-log[0x48] = rlim_limit_calls++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x7C0))
      (error "SVC #0x39 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x7C0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x7E0))
      (error "SVC #0x39 handler overflow"))

    ;; 6i) SVC #0x3A (GetResourceLimitCurrentValues) at +0x7E0:
    ;;     r0 = out_buf, r1 = rlim_handle, r2 = names_buf, r3 = count
    (setq *emit-pc* (+ hivecs-pa #x7E0))
    (emit-lit 6 rlim-handle)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #x8A0))
    (emit-lit 8 (+ rlim-tab #x20))          ; r8 = &rlim.cur[0]
    (emit-mov-reg 6 0)                      ; r6 = out_buf
    (emit-mov-reg 7 2)                      ; r7 = names_buf
    (let ((cur-loop *emit-pc*))
      (declare (type u32 cur-loop))
      (emit-ldr-post 2 7 4)                 ; r2 = *names_buf++
      (emit-ldr-idx4 1 8 2)                 ; r1 = rlim.cur[r2]
      (emit-str-post 1 6 4)                 ; *out_buf++ = r1
      (emit-subs-imm 3 3 1)
      (emit-bne cur-loop))
    (emit-ldr 2 11 #x4C)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x4C)                    ; kern-log[0x4C] = rlim_cur_calls++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x8A0))
      (error "SVC #0x3A main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x8A0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x8C0))
      (error "SVC #0x3A handler overflow"))

    ;; 6j) SVC #0x3C (Break — non-fatal notification) at +0x8C0:
    ;;     r0 = break_reason (USERBREAK_LOAD_RO = 3) -> logs notification & returns r0=0.
    (setq *emit-pc* (+ hivecs-pa #x8C0))
    (emit-str 4 11 #x50)                    ; kern-log[0x50] = #x3C
    (emit-str 0 11 #x54)                    ; kern-log[0x54] = break_reason (3)
    (emit-str 9 11 #x58)                    ; kern-log[0x58] = core_id (0)
    (emit-ldr 2 11 #x5C)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x5C)                    ; kern-log[0x5C] = break_count++
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x940))
      (error "SVC #0x3C handler overflow"))

    ;; 6k) SVC #0x32 (SendSyncRequest — Core 0 -> ARM9 Process9 TMIO0 Write+Readback + SHA-256) at +0x940:
    ;;     Forwards (cmd, lba, fcram-wr, fcram-rd, sha-out) from Core 0 TLS [0x80..0x90] over
    ;;     PXI11->9 (IRQ9 #12, sync #xC7), waits in WFI for GIC SPI #x50 (sync #x97), pops
    ;;     (result, H0), and copies H0..H7 from FCRAM sha-out (#x20009400) into TLS [0x90..0xAC].
    (setq *emit-pc* (+ hivecs-pa #x940))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xBA0))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; PXI_SEND11[0] = #x00020080
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; PXI_SEND11[1] = sd-lba (6)
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; PXI_SEND11[2] = fcram-wr (#x20008000)
    (emit-ldr 2 5 #x8C) (emit-str 2 4 #x08) ; PXI_SEND11[3] = fcram-rd (#x20009000)
    (emit-ldr 2 5 #x90) (emit-str 2 4 #x08) ; PXI_SEND11[4] = sha-out (#x20009400)
    (emit-lit 1 #xA000C700)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xC7
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x97
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x97
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11[0] = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11[1] = SHA-256 H0
    (emit-str 6 5 #x80)                     ; TLS[0x80] = result (0)
    (emit-str 7 5 #x84)                     ; TLS[0x84] = SHA-256 H0
    ;; Copy all 8 SHA-256 words H0..H7 from FCRAM sha-out -> TLS [0x90..0xAC]
    (emit-lit 6 sha-out)
    (dotimes (i 8)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 (+ #x90 (* i 4))))
    (emit-ldr 2 11 #x68)
    (emit-add-imm 2 2 1)
    (emit-str 2 11 #x68)                    ; kern-log[0x68] = pxi_count (1)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xBA0))
      (error "SVC #0x32 PXI path overflow"))
    (setq *emit-pc* (+ hivecs-pa #xBA0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xC00))
      (error "SVC #0x32 handler overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS literal pool overflow"))

    ;; 7) Assemble Shared Quad-ARM11 NATIVE_FIRM Kernel Init at #x1FF80000 (lit #x1FF80300)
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

    ;; 8) Assemble Quad-ARM11 Userland (Core 0 Main + Cores 1..3 Workers) at #x1FF82000 (lit #x1FF82800)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x800))
    ;; 8a) Core 0 Userland Main (Mode #x10):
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

    ;;     1. Populate LimitableResource ID array [1=COMMIT, 2=THREAD, 3=EVENT, 4=MUTEX]
    (emit-lit 7 rlim-names)
    (emit-mov 2 1) (emit-str 2 7 #x00)
    (emit-mov 2 2) (emit-str 2 7 #x04)
    (emit-mov 2 3) (emit-str 2 7 #x08)
    (emit-mov 2 4) (emit-str 2 7 #x0C)

    ;;     2. SVC #0x38 GetResourceLimit(proc-cur) -> r12 = #x00090001
    (emit-lit 1 proc-cur)
    (emit-swi #x38)
    (emit-mov-reg 2 0)
    (emit-mov-reg 12 1)                     ; r12 = rlim-handle (#x00090001)
    (emit-str 12 11 #x0C)                   ; user-log[0][0x0C] = #x00090001
    (emit-chk-reg 2 0)
    (emit-chk-reg 12 rlim-handle)

    ;;     3. SVC #0x39 GetResourceLimitLimitValues(out, rlim, names, 4)
    (emit-lit 0 rlim-out)
    (emit-mov-reg 1 12)
    (emit-lit 2 rlim-names)
    (emit-mov 3 4)
    (emit-swi #x39)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-lit 7 rlim-out)
    (emit-ldr 2 7 #x00) (emit-str 2 11 #x10) (emit-chk-reg 2 rlim-max-commit)
    (emit-ldr 2 7 #x04) (emit-str 2 11 #x14) (emit-chk-reg 2 rlim-max-thread)
    (emit-ldr 2 7 #x08) (emit-str 2 11 #x18) (emit-chk-reg 2 rlim-max-event)
    (emit-ldr 2 7 #x0C) (emit-str 2 11 #x1C) (emit-chk-reg 2 rlim-max-mutex)

    ;;     4. SVC #0x3A GetResourceLimitCurrentValues before Event creation -> cur[EVENT] == 0
    (emit-lit 0 rlim-out)
    (emit-mov-reg 1 12)
    (emit-lit 2 rlim-names)
    (emit-mov 3 4)
    (emit-swi #x3A)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-lit 7 rlim-out)
    (emit-ldr 2 7 #x00) (emit-chk-reg 2 rlim-cur-commit)
    (emit-ldr 2 7 #x04) (emit-chk-reg 2 rlim-cur-thread)
    (emit-ldr 2 7 #x08) (emit-str 2 11 #x20) (emit-chk-reg 2 0) ; cur[EVENT] == 0
    (emit-ldr 2 7 #x0C) (emit-chk-reg 2 0)

    ;;     5. SVC #0x17 CreateEvent(reset_type=1) -> r6 = #x000E0001 (refcount=1, cur[EVENT]=1)
    (emit-mov 1 1)
    (emit-swi #x17)
    (emit-mov-reg 2 0)
    (emit-mov-reg 6 1)                      ; r6 = evt-hdl0 (#x000E0001)
    (emit-str 6 11 #x24)                    ; user-log[0][0x24] = #x000E0001
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 evt-hdl0)

    ;;     6. Query SVC #0x3A -> cur[EVENT] == 1 while Event is alive
    (emit-lit 0 rlim-out)
    (emit-mov-reg 1 12)
    (emit-lit 2 rlim-names)
    (emit-mov 3 4)
    (emit-swi #x3A)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-lit 7 rlim-out)
    (emit-ldr 2 7 #x08) (emit-str 2 11 #x28) (emit-chk-reg 2 1) ; cur[EVENT] == 1

    ;;     7. SVC #0x27 DuplicateHandle(#x000E0001) -> r10 = #x000E0002 (refcount=2, cur[EVENT]=1)
    (emit-mov-reg 1 6)
    (emit-swi #x27)
    (emit-mov-reg 2 0)
    (emit-mov-reg 10 1)                     ; r10 = evt-hdl1 (#x000E0002)
    (emit-str 10 11 #x2C)                   ; user-log[0][0x2C] = #x000E0002
    (emit-chk-reg 2 0)
    (emit-chk-reg 10 evt-hdl1)

    ;;     8. Query SVC #0x3A after DuplicateHandle -> cur[EVENT] still 1 (same underlying object!)
    (emit-lit 0 rlim-out)
    (emit-mov-reg 1 12)
    (emit-lit 2 rlim-names)
    (emit-mov 3 4)
    (emit-swi #x3A)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-lit 7 rlim-out)
    (emit-ldr 2 7 #x08) (emit-str 2 11 #x30) (emit-chk-reg 2 1) ; cur[EVENT] == 1

    ;;     9. Close original #x000E0001 (refcount 2 -> 1, Event stays alive!) & verify double-close ERR
    (emit-mov-reg 0 6)
    (emit-swi #x23)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x34)                    ; user-log[0][0x34] = CloseHandle(#x000E0001) rc (0)
    (emit-chk-reg 2 0)
    (emit-mov-reg 0 6)
    (emit-swi #x23)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x38)                    ; user-log[0][0x38] = double-close ERR_INVALID_HANDLE
    (emit-chk-reg 2 err-inv-handle)

    ;;     10. Query SVC #0x3A after first close -> cur[EVENT] still 1 (duplicate keeps Event alive!)
    (emit-lit 0 rlim-out)
    (emit-mov-reg 1 12)
    (emit-lit 2 rlim-names)
    (emit-mov 3 4)
    (emit-swi #x3A)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-lit 7 rlim-out)
    (emit-ldr 2 7 #x08) (emit-str 2 11 #x3C) (emit-chk-reg 2 1) ; cur[EVENT] == 1

    ;;     11. Wait until Cores 1..3 are parked in SVC #0x24 WFI (evt.wait_mask == #x0E)
    (emit-lit 9 evt-obj)
    (let ((wait-w *emit-pc*))
      (declare (type u32 wait-w))
      (emit-ldr 2 9 #x2C)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-w))

    ;;     12. Signal duplicate #x000E0002 via SVC #0x18 SignalEvent -> wakes Cores 1..3 via GIC SGI #4
    (emit-mov-reg 0 10)
    (emit-swi #x18)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x40)                    ; user-log[0][0x40] = SignalEvent(#x000E0002) rc (0)
    (emit-chk-reg 2 0)

    ;;     13. Wait until Cores 1..3 finish verifying Event signaled (done_mask == #x0E)
    (emit-lit 9 evt-work)
    (let ((wait-d *emit-pc*))
      (declare (type u32 wait-d))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-d))

    ;;     14. Close duplicate #x000E0002 (refcount 1 -> 0, Event destroyed!) & verify post-close SignalEvent ERR
    (emit-mov-reg 0 10)
    (emit-swi #x23)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x44)                    ; user-log[0][0x44] = CloseHandle(#x000E0002) rc (0)
    (emit-chk-reg 2 0)
    (emit-mov-reg 0 10)
    (emit-swi #x18)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x48)                    ; user-log[0][0x48] = post-close SignalEvent ERR_INVALID_HANDLE
    (emit-chk-reg 2 err-inv-handle)

    ;;     15. Query SVC #0x3A after final close -> cur[EVENT] == 0!
    (emit-lit 0 rlim-out)
    (emit-mov-reg 1 12)
    (emit-lit 2 rlim-names)
    (emit-mov 3 4)
    (emit-swi #x3A)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-lit 7 rlim-out)
    (emit-ldr 2 7 #x08) (emit-str 2 11 #x4C) (emit-chk-reg 2 0) ; cur[EVENT] == 0

    ;;     16. Non-fatal SVC #0x3C Break notification (USERBREAK_LOAD_RO = 3)
    (emit-mov 0 break-load-ro)
    (emit-swi #x3C)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x50)                    ; user-log[0][0x50] = Break notification rc (0)
    (emit-chk-reg 2 0)

    ;;     17. Write fresh 64-byte payload ("W127" + 15 deterministic words) + footer into FCRAM via wr-va (#x00104000)
    (emit-lit 7 wr-va)
    (emit-lit 2 sd-hdr)
    (emit-str 2 7 #x00)                     ; word 0 = "W127" (#x37323157)
    (emit-add-imm 10 7 4)                   ; r10 = wr-va + 4
    (emit-lit 3 #x12700000)                 ; base
    (emit-lit 6 #x01010101)                 ; stride
    (emit-mov 9 15)                         ; 15 words
    (let ((pay-loop *emit-pc*))
      (declare (type u32 pay-loop))
      (emit-add-reg 3 3 6)
      (emit-str-post 3 10 4)
      (emit-subs-imm 9 9 1)
      (emit-bne pay-loop))
    (emit-lit 2 sd-ftr)
    (emit-str 2 7 #x1FC)                    ; footer at +0x1FC = #xCAFE0127

    ;;     18. Send PXI11->9 request to ARM9 Process9: TMIO0 CMD25 write -> CMD18 readback -> SHA-256
    (emit-lit 2 #x00020080) (emit-str 2 4 #x80)
    (emit-mov 2 sd-lba)     (emit-str 2 4 #x84)
    (emit-lit 2 fcram-wr)   (emit-str 2 4 #x88)
    (emit-lit 2 fcram-rd)   (emit-str 2 4 #x8C)
    (emit-lit 2 sha-out)    (emit-str 2 4 #x90)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    ;; Verify PXI reply (result=0, H0) and all 8 SHA-256 digest words H0..H7 in TLS [0x90..0xAC]
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x54) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #x90) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #x94) (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 4 #x98) (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 4 #x9C) (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 4 #xA0) (emit-chk-reg 2 exp-h4)
    (emit-ldr 2 4 #xA4) (emit-chk-reg 2 exp-h5)
    (emit-ldr 2 4 #xA8) (emit-chk-reg 2 exp-h6)
    (emit-ldr 2 4 #xAC) (emit-chk-reg 2 exp-h7)

    ;;     19. Verify final User mode (#x10), log Core 0 on-CPU diff (r8 == 0), and park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x58)                    ; user-log[0][0x58] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x5C)                    ; user-log[0][0x5C] = Core 0 on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* a11-worker)
      (error "ARM11 Core 0 userland overflow"))

    ;; 8b) Cores 1..3 Userland Worker Body at #x1FF82600 (Mode #x10):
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

    ;;     1. Wait on Event via SVC #0x24 (sleeps in WFI -> wakes on GIC SGI #4 from duplicate handle)
    (emit-lit 0 evt-hdl1)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-mov-reg 7 1)                      ; r7 = observed evt.signaled (1)
    (emit-str 2 11 #x0C)                    ; user-log[c][0x0C] = WaitSynchronization1 rc (0)
    (emit-str 7 11 #x10)                    ; user-log[c][0x10] = evt.signaled (1)
    (emit-chk-reg 2 0)
    (emit-chk-reg 7 1)

    ;;     2. Atomically update evt-work (done_mask, done_count, sig_sum) under spinlock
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

    ;;     3. Verify final User mode (#x10), log worker on-CPU diff (r8 == 0), and park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x14)                    ; user-log[c][0x14] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x18)                    ; user-log[c][0x18] = worker on-CPU diff (0)
    (setq a11-park-w *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x800))
      (error "ARM11 worker userland overflow"))
    (when (> *emit-lit* (+ a11-user #x1000))
      (error "ARM11 userland literal pool overflow"))

    ;; 9) Assemble ARM946E-S Process9 Live TMIO0 SDMC Write (CMD25) -> Readback (CMD18) + SHA-256 at #x08000000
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
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xC7
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xC7
    (emit-chk-reg 2 #xC7)
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x08)  (emit-chk-reg 2 #x00020080)
    (emit-ldr 9 4 #x0C)  (emit-str 9 11 #x0C)  (emit-chk-reg 9 sd-lba)    ; r9  = LBA (6)
    (emit-ldr 6 4 #x0C)  (emit-str 6 11 #x10)  (emit-chk-reg 6 fcram-wr)  ; r6  = fcram-wr
    (emit-ldr 12 4 #x0C) (emit-str 12 11 #x48) (emit-chk-reg 12 fcram-rd) ; r12 = fcram-rd
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x54)  (emit-chk-reg 2 sha-out)   ; sha-out

    ;; 9a) Live TMIO0 (#x10006000) SDMC CMD25 512-byte sector 6 WRITE (2 x 256B = 128 words)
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
    (emit-str 9 5 #x004)                    ; SD_ARG0/1 = LBA 6
    (emit-mov 1 25)
    (emit-strh 1 5 #x00)                    ; SD_CMD = CMD25 (WRITE_MULTIPLE_BLOCK) -> IRQ9 #16
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)                    ; clear CMD_RESP_END
    (emit-lit 3 #x00010000)
    (emit-str 3 10 #x04)                    ; W1C ack CMD_RESP_END IRQ9 #16
    ;; Pump 128 words (512 bytes) from fcram-wr (r2 = r6) into SD_DATA32_FIFO (+0x10C)
    (emit-mov-reg 2 6)
    (emit-mov 7 32)                         ; 32 iterations x 4 words = 128 words
    (let ((wr-loop *emit-pc*))
      (declare (type u32 wr-loop))
      (dotimes (u 4)
        (emit-ldr-post 1 2 4)
        (emit-str 1 5 #x10C))
      (emit-subs-imm 7 7 1)
      (emit-bne wr-loop))
    ;; Verify CMD25 SD_DATA32_BLKCNT == 0 and DATA_END IRQ9 #16
    (emit-ldr 2 5 #x108)
    (emit-str 2 11 #x14)                    ; p9-log[0x14] = 0 (CMD25 blkcnt)
    (emit-chk-reg 2 0)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00010000 (bit 16)
    (emit-str 3 11 #x18)                    ; p9-log[0x18] = #x00010000 (CMD25 DATA_END)
    (emit-lit 1 #x0000FFFA)
    (emit-strh 1 5 #x1C)                    ; clear SD_STAT0 bits 0 & 2
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #16
    (emit-chk-reg 3 #x00010000)

    ;; 9b) Live TMIO0 (#x10006000) SDMC CMD18 512-byte sector 6 READBACK into DIFFERENT buffer fcram-rd (r12)
    (emit-mov 1 2)
    (emit-str 1 5 #x108)                    ; SD_DATA32_BLKCNT = 2 blocks (512 bytes)
    (emit-str 9 5 #x004)                    ; SD_ARG0/1 = LBA 6
    (emit-mov 1 18)
    (emit-strh 1 5 #x00)                    ; SD_CMD = CMD18 (READ_MULTIPLE_BLOCK) -> IRQ9 #16
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)                    ; clear CMD_RESP_END
    (emit-lit 3 #x00010000)
    (emit-str 3 10 #x04)                    ; W1C ack CMD_RESP_END IRQ9 #16
    ;; Drain 128 words (512 bytes) from SD_DATA32_FIFO (+0x10C) into fcram-rd (r2 = r12)
    (emit-mov-reg 2 12)
    (emit-mov 7 32)                         ; 32 iterations x 4 words = 128 words
    (let ((rd-loop *emit-pc*))
      (declare (type u32 rd-loop))
      (dotimes (u 4)
        (emit-ldr 1 5 #x10C)
        (emit-str-post 1 2 4))
      (emit-subs-imm 7 7 1)
      (emit-bne rd-loop))
    ;; Verify CMD18 SD_DATA32_BLKCNT == 0 and DATA_END IRQ9 #16
    (emit-ldr 2 5 #x108)
    (emit-str 2 11 #x4C)                    ; p9-log[0x4C] = 0 (CMD18 blkcnt)
    (emit-chk-reg 2 0)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00010000 (bit 16)
    (emit-str 3 11 #x50)                    ; p9-log[0x50] = #x00010000 (CMD18 DATA_END)
    (emit-lit 1 #x0000FFFA)
    (emit-strh 1 5 #x1C)                    ; clear SD_STAT0 bits 0 & 2
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #16
    (emit-chk-reg 3 #x00010000)
    ;; Verify readback SD sector header ("W127") and footer (#xCAFE0127) on-CPU
    (emit-ldr 2 12 #x000) (emit-chk-reg 2 sd-hdr)
    (emit-ldr 2 12 #x1FC) (emit-chk-reg 2 sd-ftr)

    ;; 9c) Hardware SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21) over readback first 64 bytes (fcram-rd)
    (emit-lit 5 #x1000A000)                 ; r5 = ARM9 SHA base
    (emit-mov 0 #x0D)                       ; INIT | IRQ_EN | OUT_BE | MODE=0 (SHA-256)
    (emit-str 0 5 #x00)
    (emit-mov-reg 2 12)                     ; r2 = fcram-rd
    (emit-mov 7 16)                         ; 16 words = 64 bytes
    (let ((sha-loop *emit-pc*))
      (declare (type u32 sha-loop))
      (emit-ldr-post 1 2 4)
      (emit-str 1 5 #x80)
      (emit-subs-imm 7 7 1)
      (emit-bne sha-loop))
    (emit-mov 0 #x0E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=0 -> IRQ9 #21
    (emit-str 0 5 #x00)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000 (bit 21)
    (emit-str 3 11 #x1C)                    ; p9-log[0x1C] = #x00200000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-chk-reg 3 #x00200000)
    (emit-ldr 2 5 #x04)                     ; SHA_BLKCNT -> 2 (64B + 64B pad = 2 * 64B)
    (emit-str 2 11 #x20)                    ; p9-log[0x20] = 2
    (emit-chk-reg 2 2)
    ;; Store H0..H7 to FCRAM sha-out and p9-log[0x24..0x40]
    (emit-lit 6 sha-out)
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (emit-str 2 6 (* i 4))
      (emit-str 2 11 (+ #x24 (* i 4))))
    (emit-ldr 7 5 #x40)                     ; r7 = SHA-256 H0 (#xC70B1F62)
    (emit-chk-reg 7 exp-h0)
    (emit-str 8 11 #x44)                    ; p9-log[0x44] = Process9 on-CPU diff (0)

    ;; Reply (result=r8, H0=r7) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x97)
    (emit-str 8 4 #x08)
    (emit-str 7 4 #x08)
    (emit-lit 1 #xA0009700)                 ; IRQ_EN | GIC SPI #x50 | sync #x97
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x600))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #xA00))
      (error "ARM9 literal pool overflow"))

    ;; 10) Launch all 4 ARM11 cores in NATIVE_FIRM SVC (#xD3) and ARM9 Process9 halted in WFI
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) a11-kern (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) a11-kern (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) a11-kern (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; 11) Step live 5-CPU execution with generous budget until all 5 CPUs park cleanly
    (dotimes (i 8000) (lle-step))

    ;; 12) Verify all 5 CPUs executed live code and parked cleanly (4x ARM11 User #x10, ARM9 SVC #x13)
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

    ;; 13) Verify Kernel Event, DuplicateHandle, CloseHandle, ResourceLimit, Break & PXI Logs
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000017)   ; SVC #0x17 CreateEvent
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) evt-hdl0)     ; #x000E0001
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) #x00000027)   ; SVC #0x27 DuplicateHandle
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) evt-hdl1)     ; #x000E0002
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) 2)            ; refcount == 2 after dup
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) evt-hdl1)     ; signaled via duplicate #x000E0002
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) #x000E0004)   ; GICD_SGIR SGI #4 -> Cores 1..3
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) evt-hdl0)     ; first close: #x000E0001
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) evt-hdl1)     ; final close: #x000E0002
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x24)) 0)            ; final refcount == 0
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x2C)) err-inv-handle) ; post-close SignalEvent ERR
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x34)) 4)            ; Core 1 SGI #4 acked
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x38)) 4)            ; Core 2 SGI #4 acked
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x3C)) 4)            ; Core 3 SGI #4 acked
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x40)) #x00000038)   ; SVC #0x38 GetResourceLimit
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x44)) rlim-handle)  ; #x00090001
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x48)) 1)            ; GetResourceLimitLimitValues calls
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x4C)) 5)            ; GetResourceLimitCurrentValues calls
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x50)) #x0000003C)   ; SVC #0x3C Break notification
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x54)) break-load-ro) ; USERBREAK_LOAD_RO (3)
    (check-eq 38 (lle-phys-read32 0 (+ kern-log #x58)) 0)            ; Break core_id == 0
    (check-eq 39 (lle-phys-read32 0 (+ kern-log #x5C)) 1)            ; break_count == 1
    (check-eq 40 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)   ; PXI_SYNC9 GIC SPI #x50
    (check-eq 41 (lle-phys-read32 0 (+ kern-log #x64)) #x00000097)   ; PXI_SYNC11 byte #x97
    (check-eq 42 (lle-phys-read32 0 (+ kern-log #x68)) 1)            ; pxi_count == 1

    ;; 14) Verify Kernel Event Final State, ResourceLimit Final State & Worker Accumulator
    (check-eq 43 (lle-phys-read32 0 (+ evt-obj #x00)) 0)             ; evt.hdl0 == 0
    (check-eq 44 (lle-phys-read32 0 (+ evt-obj #x04)) 0)             ; evt.hdl1 == 0
    (check-eq 45 (lle-phys-read32 0 (+ evt-obj #x08)) 0)             ; evt.valid == 0 (destroyed)
    (check-eq 46 (lle-phys-read32 0 (+ evt-obj #x0C)) 0)             ; evt.refcount == 0
    (check-eq 47 (lle-phys-read32 0 (+ evt-obj #x10)) 0)             ; evt.signaled == 0
    (check-eq 48 (lle-phys-read32 0 (+ evt-obj #x14)) 1)             ; evt.reset_type == 1
    (check-eq 49 (lle-phys-read32 0 (+ evt-obj #x18)) 2)             ; evt.close_count == 2
    (check-eq 50 (lle-phys-read32 0 (+ evt-obj #x1C)) 1)             ; evt.inv_close_count == 1
    (check-eq 51 (lle-phys-read32 0 (+ evt-obj #x20)) 1)             ; evt.inv_sig_count == 1
    (check-eq 52 (lle-phys-read32 0 (+ evt-obj #x24)) 1)             ; evt.dup_count == 1
    (check-eq 53 (lle-phys-read32 0 (+ evt-obj #x2C)) 0)             ; evt.wait_mask == 0
    (check-eq 54 (lle-phys-read32 0 (+ evt-obj #x30)) 1)             ; evt.sgi4_count == 1
    (check-eq 55 (lle-phys-read32 0 (+ rlim-tab #x2C)) 0)            ; final rlim.cur[EVENT] == 0
    (check-eq 56 (lle-phys-read32 0 (+ evt-work #x04)) #x0000000E)   ; done_mask == bits 1..3
    (check-eq 57 (lle-phys-read32 0 (+ evt-work #x08)) 3)            ; done_count == 3
    (check-eq 58 (lle-phys-read32 0 (+ evt-work #x0C)) 3)            ; sig_sum == 3

    ;; 15) Verify Core 0 Userland Telemetry
    (check-eq 59 (lle-phys-read32 0 (+ user-log #x00)) 0)            ; core 0
    (check-eq 60 (lle-phys-read32 0 (+ user-log #x04)) #x10)         ; User mode #x10
    (check-eq 61 (lle-phys-read32 0 (+ user-log #x08)) tls-base)     ; TPIDRURO
    (check-eq 62 (lle-phys-read32 0 (+ user-log #x0C)) rlim-handle)  ; #x00090001
    (check-eq 63 (lle-phys-read32 0 (+ user-log #x10)) rlim-max-commit) ; COMMIT max
    (check-eq 64 (lle-phys-read32 0 (+ user-log #x14)) rlim-max-thread) ; THREAD max
    (check-eq 65 (lle-phys-read32 0 (+ user-log #x18)) rlim-max-event)  ; EVENT max
    (check-eq 66 (lle-phys-read32 0 (+ user-log #x1C)) rlim-max-mutex)  ; MUTEX max
    (check-eq 67 (lle-phys-read32 0 (+ user-log #x20)) 0)            ; cur[EVENT] before create
    (check-eq 68 (lle-phys-read32 0 (+ user-log #x24)) evt-hdl0)     ; #x000E0001
    (check-eq 69 (lle-phys-read32 0 (+ user-log #x28)) 1)            ; cur[EVENT] after create
    (check-eq 70 (lle-phys-read32 0 (+ user-log #x2C)) evt-hdl1)     ; #x000E0002
    (check-eq 71 (lle-phys-read32 0 (+ user-log #x30)) 1)            ; cur[EVENT] after dup
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x34)) 0)            ; CloseHandle(#x000E0001) rc
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x38)) err-inv-handle) ; double-close rc
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x3C)) 1)            ; cur[EVENT] after first close
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x40)) 0)            ; SignalEvent(#x000E0002) rc
    (check-eq 76 (lle-phys-read32 0 (+ user-log #x44)) 0)            ; CloseHandle(#x000E0002) rc
    (check-eq 77 (lle-phys-read32 0 (+ user-log #x48)) err-inv-handle) ; post-close SignalEvent rc
    (check-eq 78 (lle-phys-read32 0 (+ user-log #x4C)) 0)            ; cur[EVENT] after final close
    (check-eq 79 (lle-phys-read32 0 (+ user-log #x50)) 0)            ; Break notification rc
    (check-eq 80 (lle-phys-read32 0 (+ user-log #x54)) exp-h0)       ; PXI SHA-256 H0
    (check-eq 81 (lle-phys-read32 0 (+ user-log #x58)) #x10)         ; final User mode #x10
    (check-eq 82 (lle-phys-read32 0 (+ user-log #x5C)) 0)            ; Core 0 on-CPU diff == 0

    ;; 16) Verify Cores 1..3 Worker Userland Telemetry
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (base (+ 83 (* i 7))))
        (declare (type u32 c ul etls base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1) (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2) (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3) (lle-phys-read32 0 (+ ul #x0C)) 0)      ; Wait1 rc
        (check-eq (+ base 4) (lle-phys-read32 0 (+ ul #x10)) 1)      ; evt.signaled == 1
        (check-eq (+ base 5) (lle-phys-read32 0 (+ ul #x14)) #x10)   ; final User mode #x10
        (check-eq (+ base 6) (lle-phys-read32 0 (+ ul #x18)) 0)))    ; worker on-CPU diff == 0

    ;; 17) Verify ARM9 Process9 Telemetry, TMIO0 CMD25->CMD18 Readback & Exact SHA-256 H0..H7 in FCRAM
    (check-eq 104 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)    ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 105 (lle-phys-read32 1 (+ p9-log #x04)) #x000000C7)    ; PXI_SYNC9 byte #xC7
    (check-eq 106 (lle-phys-read32 1 (+ p9-log #x08)) #x00020080)    ; cmd
    (check-eq 107 (lle-phys-read32 1 (+ p9-log #x0C)) sd-lba)        ; LBA 6
    (check-eq 108 (lle-phys-read32 1 (+ p9-log #x10)) fcram-wr)      ; fcram-wr
    (check-eq 109 (lle-phys-read32 1 (+ p9-log #x48)) fcram-rd)      ; fcram-rd
    (check-eq 110 (lle-phys-read32 1 (+ p9-log #x54)) sha-out)       ; sha-out
    (check-eq 111 (lle-phys-read32 1 (+ p9-log #x14)) 0)             ; CMD25 SD_DATA32_BLKCNT == 0
    (check-eq 112 (lle-phys-read32 1 (+ p9-log #x18)) #x00010000)    ; CMD25 IRQ9 #16 (TMIO0 DATA_END)
    (check-eq 113 (lle-phys-read32 1 (+ p9-log #x4C)) 0)             ; CMD18 SD_DATA32_BLKCNT == 0
    (check-eq 114 (lle-phys-read32 1 (+ p9-log #x50)) #x00010000)    ; CMD18 IRQ9 #16 (TMIO0 DATA_END)
    (check-eq 115 (lle-phys-read32 1 (+ p9-log #x1C)) #x00200000)    ; IRQ9 #21 (SHA-256)
    (check-eq 116 (lle-phys-read32 1 (+ p9-log #x20)) 2)             ; SHA_BLKCNT == 2
    (check-eq 117 (lle-phys-read32 1 (+ p9-log #x44)) 0)             ; Process9 on-CPU diff == 0
    ;; Verify readback buffer (fcram-rd) matches written payload ("W127", word 15, footer #xCAFE0127)
    (check-eq 118 (lle-phys-read32 0 (+ fcram-rd #x000)) sd-hdr)     ; "W127" (#x37323157)
    (check-eq 119 (lle-phys-read32 0 (+ fcram-rd #x03C)) #x217F0F0F) ; word 15
    (check-eq 120 (lle-phys-read32 0 (+ fcram-rd #x1FC)) sd-ftr)     ; footer #xCAFE0127
    (check-eq 121 (lle-phys-read32 0 (+ sha-out #x00)) exp-h0)
    (check-eq 122 (lle-phys-read32 0 (+ sha-out #x04)) exp-h1)
    (check-eq 123 (lle-phys-read32 0 (+ sha-out #x08)) exp-h2)
    (check-eq 124 (lle-phys-read32 0 (+ sha-out #x0C)) exp-h3)
    (check-eq 125 (lle-phys-read32 0 (+ sha-out #x10)) exp-h4)
    (check-eq 126 (lle-phys-read32 0 (+ sha-out #x14)) exp-h5)
    (check-eq 127 (lle-phys-read32 0 (+ sha-out #x18)) exp-h6)
    (check-eq 128 (lle-phys-read32 0 (+ sha-out #x1C)) exp-h7)

    ;; 18) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 129 *lle-fault* 0)
    (check-eq 130 (arm-irq-line *arm11-0*) 0)
    (check-eq 131 (arm-irq-line *arm11-1*) 0)
    (check-eq 132 (arm-irq-line *arm11-2*) 0)
    (check-eq 133 (arm-irq-line *arm11-3*) 0)
    (check-eq 134 (arm-irq-line *arm9*)    0)
    (check-eq 135 (lle-phys-read32 1 #x10001004) 0)                  ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 136 c) (lle-phys-read32 0 #x17E0010C) 1023))      ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 140 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-duphdl-rlim-tmio-rw-sha256-batch127)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_duphdl_rlim_tmio_rw_sha256_batch127 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_duphdl_rlim_tmio_rw_sha256_batch127: PASS")
  nil)

(main)
