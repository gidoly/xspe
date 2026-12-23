;;;; live_native_firm_quad_arm11_shm_block_debug_tmio_sha256_batch126.lisp - 3DS (CTR) LLE Batch 126:
;;;;   Live NATIVE_FIRM Quad-ARM11 Shared Memory Block Lifecycle (SVC #0x1E CreateMemoryBlock /
;;;;   SVC #0x1F MapMemoryBlock / SVC #0x20 UnmapMemoryBlock) + SVC #0x35 GetProcessId /
;;;;   SVC #0x37 GetThreadId + SVC #0x3D OutputDebugString + SVC #0x23 CloseHandle +
;;;;   ARM9 Process9 Live TMIO0 SDMC Sector Read (#x10006000, CMD18, IRQ9 #16) +
;;;;   Hardware SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21) over PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC #x17E AP=1 Kernel-only 1 MiB Sections;
;;;;        HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 #xFFF -> L2 #xF0 AP=1; User Shared
;;;;        Memory L1 #x001 -> L2 l2-usr initially unmapped) + SCTLR M=1, V=1 (HIVECS) +
;;;;        per-core TPIDRURO TLS, then drop to User mode (#x10).
;;;;   2) Shared Memory Block Lifecycle & Cross-Core Verification (Quad-ARM11):
;;;;      - Core 0 queries SVC #0x35 GetProcessId (#x00000026) and SVC #0x37 GetThreadId (100),
;;;;        creates a 4 KiB Shared Memory Block via SVC #0x1E CreateMemoryBlock -> #x00070001
;;;;        (backed by PA #x20015000), maps it RW (my_perm=3) at VA #x00103000 via SVC #0x1F
;;;;        MapMemoryBlock (L2 PTE #x20015033 + TLBIALL), writes 4 shared words
;;;;        (#x3D512601..#x3D512604) to VA #x00103000..#x0010300C, waits until Cores 1..3 are
;;;;        parked in SVC #0x24 WFI (wait_mask == #x0E), and wakes Cores 1..3 via GIC SGI #4!
;;;;      - Cores 1..3 wake on GIC SGI #4, flush TLB (TLBIALL), verify all 4 shared words at
;;;;        VA #x00103000..#x0010300C, query distinct Thread IDs via SVC #0x37 GetThreadId
;;;;        (101, 102, 103) and shared Process ID via SVC #0x35 GetProcessId (#x00000026),
;;;;        atomically update shared completion mask / TID sum / XOR, and park in User #x10.
;;;;      - Core 0 observes done_mask == #x0E, unmaps VA #x00103000 via SVC #0x20
;;;;        UnmapMemoryBlock (L2 PTE cleared to 0 + TLBIALL), closes #x00070001 via SVC #0x23
;;;;        CloseHandle (and verifies double-close returns ERR_INVALID_HANDLE #xD8E007F7), and
;;;;        logs "CTR126OK" (8 bytes) via SVC #0x3D OutputDebugString into kernel debug buffer.
;;;;   3) ARM9 Process9 Live TMIO0 SDMC Sector Read + Hardware SHA-256 over PXI:
;;;;      - Core 0 sends a PXI11->9 (IRQ9 #12, sync #xC6) request asking ARM9 Process9 to read
;;;;        seeded 512-byte SDMC sector 4 via TMIO0 (#x10006000, CMD18, IRQ9 #16) into FCRAM
;;;;        #x20008000, hash the first 64 bytes with hardware SHA-256 (#x1000A000, mode 0,
;;;;        OUT_BE, IRQ9 #21, BLKCNT=2), store H0..H7 to FCRAM #x20008400, and reply with
;;;;        (0, H0) over PXI9->11 (GIC SPI #x50, sync #x96).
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

;;; ---- Main Batch 126 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-shm-block-debug-tmio-sha256-batch126 ()
  (lle-reset)
  (let* ((u0              *lle-unmapped*)
         (insns11-0       *lle-insns*)
         (insns9-0        *lle-arm9-insns*)
         ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
         (ttbr0           #x20000000)
         (l2-vec          #x20004000)
         (l2-usr          #x20005000)       ; L2 table for L1 #x001 (VA #x00103000 -> PA #x20015000)
         ;; FCRAM Process9 buffers & Shared Memory backing page
         (fcram-sd        #x20008000)       ; 512-byte TMIO0 SDMC sector 4 read buffer
         (sha-out         #x20008400)       ; 32-byte SHA-256 digest H0..H7
         (shm-pa          #x20015000)       ; 4 KiB Shared Memory Block backing PA
         (shm-va          #x00103000)       ; Shared Memory Block VA (L1 #x001, L2 #x03)
         (shm-pte         (logior shm-pa #x33)) ; AP=3 User+Kernel RW + XN=1 Small Page (#x20015033)
         ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
         (a11-kern        #x1FF80000)       ; Shared Quad-ARM11 NATIVE_FIRM kernel init
         (tls-base        #x1FF81000)       ; Per-core TPIDRURO TLS (#x100B x 4)
         (user-sp0        #x1FF81400)       ; Per-core SP_usr = user-sp0 + (core+1)*#x100
         (a11-user        #x1FF82000)       ; Core 0 main (#x1FF82000) + Cores 1..3 worker (#x1FF82400)
         (a11-worker      (+ a11-user #x400))
         (kern-log        #x1FF83000)       ; Kernel SVC telemetry log
         (shm-tab         #x1FF83200)       ; Shared Memory Block object table + spinlock + wait_mask
         (shm-work        #x1FF83300)       ; Shared worker completion mask + TID sum + XOR
         (dbg-buf         #x1FF83400)       ; Kernel SVC #0x3D OutputDebugString buffer
         (user-str        #x1FF83500)       ; Userland debug string buffer ("CTR126OK")
         (user-log        #x1FF83800)       ; Per-core userland telemetry (#x80B x 4)
         (svc-sp0         #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
         (hivecs-pa       #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000 (AP=1)
         ;; ARM946E-S Process9 layout
         (p9-entry        #x08000000)       ; Process9 TMIO0 + SHA-256 PXI service
         (p9-log          #x08001000)       ; Process9 telemetry log
         ;; Handle / ID / Message constants
         (shm-handle      #x00070001)       ; SVC #0x1E CreateMemoryBlock handle
         (pxi-handle      #x00030009)       ; Core 0 -> Process9 PXI handle
         (proc-cur        #xFFFF8001)       ; Current process pseudo-handle (SVC #0x35)
         (thrd-cur        #xFFFF8000)       ; Current thread pseudo-handle (SVC #0x37)
         (proc-id         #x00000026)       ; Shared Process ID
         (err-inv-handle  #xD8E007F7)       ; ERR_INVALID_HANDLE
         (msg-w0          #x3D512601)
         (msg-w1          #x3D512602)
         (msg-w2          #x3D512603)
         (msg-w3          #x3D512604)
         (dbg-w0          #x31525443)       ; "CTR1" (LE)
         (dbg-w1          #x4B4F3632)       ; "26OK" (LE)
         ;; SDMC sector 4 header/footer & Python-verified SHA-256 of first 64 bytes:
         ;;   word 0 = #x36323153 ("S126"), words 1..15 = #x12600000 + i*#x01010101
         ;;   SHA-256 = 574B6503 38B9ADB7 963C27A2 59195FFB 0219014F 3FABD7BD 37CDF453 E41C0F5F
         (sd-lba          4)
         (sd-hdr          #x36323153)
         (sd-ftr          #xCAFE0126)
         (exp-h0          #x574B6503)
         (exp-h1          #x38B9ADB7)
         (exp-h2          #x963C27A2)
         (exp-h3          #x59195FFB)
         (exp-h4          #x0219014F)
         (exp-h5          #x3FABD7BD)
         (exp-h6          #x37CDF453)
         (exp-h7          #xE41C0F5F)
         ;; Assembly-time park PCs
         (a11-park0       0)
         (a11-park-w      0)
         (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec l2-usr fcram-sd sha-out shm-pa shm-va shm-pte
                   a11-kern tls-base user-sp0 a11-user a11-worker
                   kern-log shm-tab shm-work dbg-buf user-str user-log svc-sp0 hivecs-pa
                   p9-entry p9-log
                   shm-handle pxi-handle proc-cur thrd-cur proc-id err-inv-handle
                   msg-w0 msg-w1 msg-w2 msg-w3 dbg-w0 dbg-w1
                   sd-lba sd-hdr sd-ftr
                   exp-h0 exp-h1 exp-h2 exp-h3 exp-h4 exp-h5 exp-h6 exp-h7
                   a11-park0 a11-park-w a9-park))

    ;; 1) Configure ARM11 MPCore GIC:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9)
    ;;    - Cores 1..3: GIC SGI #4 (Shared Memory ready wakeup)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 4 1)
    (gic-enable-core-id 4 2)
    (gic-enable-core-id 4 3)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11, #16 = TMIO0, #21 = SHA) & pre-enable PXI9
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 12) (ash 1 16) (ash 1 21)))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Seed TMIO0 SDMC sector 4 (LBA 4 -> byte offset #x800..#x9FF, 512 bytes)
    (tmio-sd-clear)
    (sd-write-word #x800 sd-hdr)
    (dotimes (i 15)
      (let* ((idx (+ i 1))
             (off (+ #x800 (* idx 4)))
             (val (logand (+ #x12600000 (* idx #x01010101)) #xFFFFFFFF)))
        (declare (type u32 idx off val))
        (sd-write-word off val)))
    (sd-write-word #x9FC sd-ftr)
    (tmio-sd-set-inserted 1)

    ;; 4) Zero page tables, FCRAM buffers, Shared Memory backing page, TLS, kernel tables, and logs
    (lle-zero-range ttbr0 #x6000)
    (lle-zero-range fcram-sd #x500)
    (lle-zero-range shm-pa #x1000)
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ shm-tab  (* i 4)) 0)
      (lle-phys-write32 0 (+ shm-work (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 16)
      (lle-phys-write32 0 (+ dbg-buf  (* i 4)) 0)
      (lle-phys-write32 0 (+ user-str (* i 4)) 0))
    (dotimes (i 128)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))

    ;; 5) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC): AP=1 Kernel-only 1 MiB Sections
    ;;    - #xFFF -> l2-vec -> #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    ;;    - #x001 -> l2-usr (all entries initially 0; SVC #0x1F maps #x03 -> shm-pa)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #x001 2)) (logior l2-usr 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))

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
    (emit-cmp-imm 4 #x1E)
    (emit-beq (+ hivecs-pa #x100))          ; SVC #0x1E -> CreateMemoryBlock
    (emit-cmp-imm 4 #x1F)
    (emit-beq (+ hivecs-pa #x180))          ; SVC #0x1F -> MapMemoryBlock
    (emit-cmp-imm 4 #x20)
    (emit-beq (+ hivecs-pa #x240))          ; SVC #0x20 -> UnmapMemoryBlock
    (emit-cmp-imm 4 #x18)
    (emit-beq (+ hivecs-pa #x300))          ; SVC #0x18 -> SignalEvent (GIC SGI #4)
    (emit-cmp-imm 4 #x24)
    (emit-beq (+ hivecs-pa #x3C0))          ; SVC #0x24 -> WaitSynchronization1 (WFI + TLBIALL)
    (emit-cmp-imm 4 #x35)
    (emit-beq (+ hivecs-pa #x500))          ; SVC #0x35 -> GetProcessId
    (emit-cmp-imm 4 #x37)
    (emit-beq (+ hivecs-pa #x580))          ; SVC #0x37 -> GetThreadId
    (emit-cmp-imm 4 #x23)
    (emit-beq (+ hivecs-pa #x600))          ; SVC #0x23 -> CloseHandle
    (emit-cmp-imm 4 #x3D)
    (emit-beq (+ hivecs-pa #x700))          ; SVC #0x3D -> OutputDebugString
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x7C0))          ; SVC #0x32 -> SendSyncRequest (PXI)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x100))
      (error "SVC dispatcher overflow"))

    ;; 6b) SVC #0x1E (CreateMemoryBlock) at +0x100:
    ;;     r2 = size (#x1000), r3 = my_perm (3) -> returns r0=0, r1=#x00070001
    (setq *emit-pc* (+ hivecs-pa #x100))
    (emit-lit 8 shm-tab)
    (emit-lit 6 shm-handle)
    (emit-lit 7 shm-pa)
    (emit-str 6 8 #x00)                     ; shm.handle = #x00070001
    (emit-str 7 8 #x08)                     ; shm.pa     = #x20015000
    (emit-str 2 8 #x0C)                     ; shm.size   = #x1000
    (emit-str 3 8 #x18)                     ; shm.perm   = 3
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x04)                     ; shm.valid  = 1
    (emit-dmb-reg 3)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x1E
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = #x00070001
    (emit-mov-reg 1 6)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x180))
      (error "SVC #0x1E handler overflow"))

    ;; 6c) SVC #0x1F (MapMemoryBlock) at +0x180:
    ;;     r0 = handle (#x00070001), r1 = addr (#x00103000), r2 = my_perm (3)
    ;;     Maps L2 PTE l2-usr[#x03] = #x20015033 (AP=3 RW + XN=1) and executes TLBIALL.
    (setq *emit-pc* (+ hivecs-pa #x180))
    (emit-lit 8 shm-tab)
    (emit-lit 6 shm-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x220))
    (emit-ldr 3 8 #x04)
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #x220))
    (emit-lit 6 shm-va)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #x220))
    (emit-cmp-imm 2 3)
    (emit-bne (+ hivecs-pa #x220))
    ;; Write L2 PTE for VA #x00103000 (l2-usr + #x03*4)
    (emit-lit 6 l2-usr)
    (emit-lit 7 shm-pte)
    (emit-str 7 6 (ash #x03 2))             ; l2-usr[#x03] = #x20015033
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-mcr-p15 3 8 7 0)                  ; TLBIALL
    (emit-dmb-reg 3)
    (emit-mov 3 1)
    (emit-str 3 8 #x10)                     ; shm.mapped = 1
    (emit-str 1 8 #x14)                     ; shm.mapped_va = #x00103000
    (emit-str 2 8 #x18)                     ; shm.my_perm = 3
    (emit-ldr 3 8 #x1C)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x1C)                     ; shm.map_count++
    (emit-str 4 11 #x08)                    ; kern-log[0x08] = #x1F
    (emit-str 1 11 #x0C)                    ; kern-log[0x0C] = #x00103000
    (emit-str 7 11 #x10)                    ; kern-log[0x10] = #x20015033
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x220))
      (error "SVC #0x1F main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x220))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x240))
      (error "SVC #0x1F handler overflow"))

    ;; 6d) SVC #0x20 (UnmapMemoryBlock) at +0x240:
    ;;     r0 = handle (#x00070001), r1 = addr (#x00103000)
    ;;     Clears L2 PTE l2-usr[#x03] to 0 and executes TLBIALL.
    (setq *emit-pc* (+ hivecs-pa #x240))
    (emit-lit 8 shm-tab)
    (emit-lit 6 shm-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x2E0))
    (emit-ldr 3 8 #x10)
    (emit-cmp-imm 3 1)
    (emit-bne (+ hivecs-pa #x2E0))
    (emit-lit 6 shm-va)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #x2E0))
    (emit-lit 6 l2-usr)
    (emit-mov 7 0)
    (emit-str 7 6 (ash #x03 2))             ; l2-usr[#x03] = 0 (unmapped)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-mcr-p15 3 8 7 0)                  ; TLBIALL
    (emit-dmb-reg 3)
    (emit-str 7 8 #x10)                     ; shm.mapped = 0
    (emit-str 7 8 #x14)                     ; shm.mapped_va = 0
    (emit-ldr 3 8 #x20)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x20)                     ; shm.unmap_count++
    (emit-str 4 11 #x18)                    ; kern-log[0x18] = #x20
    (emit-str 7 11 #x1C)                    ; kern-log[0x1C] = 0 (cleared PTE)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x2E0))
      (error "SVC #0x20 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x2E0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x300))
      (error "SVC #0x20 handler overflow"))

    ;; 6e) SVC #0x18 (SignalEvent — wake Cores 1..3 via GIC SGI #4) at +0x300:
    ;;     r0 = shm-handle -> sets shm.ready = 1 under shm.lock, fires GICD_SGIR #x000E0004.
    (setq *emit-pc* (+ hivecs-pa #x300))
    (emit-lit 8 shm-tab)
    (emit-add-imm 6 8 #x38)                 ; r6 = &shm.lock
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
    (emit-str 3 8 #x34)                     ; shm.ready = 1
    (emit-ldr 3 8 #x30)
    (emit-add-imm 3 3 1)
    (emit-str 3 8 #x30)                     ; shm.sgi4_count++
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock shm.lock
    ;; Fire GIC SGI #4 to Cores 1..3 (target mask #x0E << 16 | 4 = #x000E0004)
    (emit-lit 6 #x17E01F00)
    (emit-lit 7 #x000E0004)
    (emit-str 7 6 #x00)
    (emit-str 7 11 #x14)                    ; kern-log[0x14] = #x000E0004
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x3C0))
      (error "SVC #0x18 handler overflow"))

    ;; 6f) SVC #0x24 (WaitSynchronization1 — Cores 1..3 wait on shm.ready + SGI #4) at +0x3C0:
    ;;     Sets bit (1<<core) in shm.wait_mask, enters WFI, acks GIC SGI #4, clears bit,
    ;;     and executes TLBIALL so each secondary core sees mapped VA #x00103000.
    (setq *emit-pc* (+ hivecs-pa #x3C0))
    (emit-lit 8 shm-tab)
    (emit-add-imm 6 8 #x38)                 ; r6 = &shm.lock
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
    (emit-ldr 2 8 #x34)                     ; shm.ready
    (emit-cmp-imm 2 1)
    (emit-beq (+ hivecs-pa #x4C0))          ; already ready -> unlock + TLBIALL + return
    ;; Not ready yet: publish bit in wait_mask, unlock, WFI
    (emit-ldr 2 8 #x2C)                     ; shm.wait_mask
    (emit-orr 2 2 7)
    (emit-str 2 8 #x2C)
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock shm.lock
    (emit-wfi)                              ; sleep until Core 0 fires GIC SGI #4
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> 4
    (emit-str 3 10 #x10)                    ; GICC_EOIR = 4
    (emit-add-imm 2 11 #x30)
    (emit-str-idx4 3 2 9)                   ; kern-log[0x30 + core*4] = 4
    ;; Clear bit from wait_mask under lock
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
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock shm.lock
    ;; Flush TLB so VA #x00103000 mapping is visible on this core
    (emit-mov 3 0)
    (emit-mcr-p15 3 8 7 0)                  ; TLBIALL
    (emit-dmb-reg 3)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x4C0))
      (error "SVC #0x24 wait path overflow"))
    ;; Already-ready fast path at +0x4C0:
    (setq *emit-pc* (+ hivecs-pa #x4C0))
    (emit-dmb-reg 3)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock shm.lock
    (emit-mov 3 0)
    (emit-mcr-p15 3 8 7 0)                  ; TLBIALL
    (emit-dmb-reg 3)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x500))
      (error "SVC #0x24 handler overflow"))

    ;; 6g) SVC #0x35 (GetProcessId) at +0x500:
    ;;     r1 = proc-cur (#xFFFF8001) -> returns r0=0, r1=#x00000026
    (setq *emit-pc* (+ hivecs-pa #x500))
    (emit-lit 6 proc-cur)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #x560))
    (emit-lit 1 proc-id)
    (emit-add-imm 2 11 #x40)
    (emit-str-idx4 1 2 9)                   ; kern-log[0x40 + core*4] = #x00000026
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x560))
      (error "SVC #0x35 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x560))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x580))
      (error "SVC #0x35 handler overflow"))

    ;; 6h) SVC #0x37 (GetThreadId) at +0x580:
    ;;     r1 = thrd-cur (#xFFFF8000) -> returns r0=0, r1=(100 + core_id) (100..103)
    (setq *emit-pc* (+ hivecs-pa #x580))
    (emit-lit 6 thrd-cur)
    (emit-cmp-reg 1 6)
    (emit-bne (+ hivecs-pa #x5E0))
    (emit-add-imm 1 9 100)                  ; r1 = 100 + core_id
    (emit-add-imm 2 11 #x50)
    (emit-str-idx4 1 2 9)                   ; kern-log[0x50 + core*4] = 100 + core_id
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x5E0))
      (error "SVC #0x37 main path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x5E0))
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x600))
      (error "SVC #0x37 handler overflow"))

    ;; 6i) SVC #0x23 (CloseHandle) at +0x600:
    ;;     r0 = shm-handle (#x00070001) -> closes handle; double-close -> ERR_INVALID_HANDLE.
    (setq *emit-pc* (+ hivecs-pa #x600))
    (emit-lit 8 shm-tab)
    (emit-lit 6 shm-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #x6C0))
    (emit-ldr 2 8 #x04)
    (emit-cmp-imm 2 1)
    (emit-bne (+ hivecs-pa #x6C0))
    (emit-mov 2 0)
    (emit-str 2 8 #x00)                     ; shm.handle = 0
    (emit-str 2 8 #x04)                     ; shm.valid  = 0
    (emit-ldr 2 8 #x24)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x24)                     ; shm.close_count++
    (emit-str 0 11 #x20)                    ; kern-log[0x20] = #x00070001
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x6C0))
      (error "SVC #0x23 close path overflow"))
    (setq *emit-pc* (+ hivecs-pa #x6C0))
    (emit-ldr 2 8 #x28)
    (emit-add-imm 2 2 1)
    (emit-str 2 8 #x28)                     ; shm.inv_close_count++
    (emit-lit 0 err-inv-handle)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x700))
      (error "SVC #0x23 handler overflow"))

    ;; 6j) SVC #0x3D (OutputDebugString) at +0x700:
    ;;     r0 = user string pointer, r1 = size (8) -> copies bytes verbatim into dbg-buf.
    (setq *emit-pc* (+ hivecs-pa #x700))
    (emit-mov-reg 3 0)                      ; r3 = src
    (emit-mov-reg 2 1)                      ; r2 = remaining byte count
    (emit-lit 6 dbg-buf)                    ; r6 = dst
    (let ((dbg-loop *emit-pc*))
      (declare (type u32 dbg-loop))
      (emit-ldrb 7 3 0)
      (emit-strb 7 6 0)
      (emit-add-imm 3 3 1)
      (emit-add-imm 6 6 1)
      (emit-subs-imm 2 2 1)
      (emit-bne dbg-loop))
    (emit-str 4 11 #x24)                    ; kern-log[0x24] = #x3D
    (emit-str 1 11 #x28)                    ; kern-log[0x28] = 8 (size)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x7C0))
      (error "SVC #0x3D handler overflow"))

    ;; 6k) SVC #0x32 (SendSyncRequest — Core 0 -> ARM9 Process9 TMIO0 + SHA-256 PXI) at +0x7C0:
    ;;     Forwards (cmd, lba, fcram-sd, sha-out) from Core 0 TLS [0x80..0x8C] over PXI11->9
    ;;     (IRQ9 #12, sync #xC6), waits in WFI for GIC SPI #x50 (sync #x96), pops (result, H0),
    ;;     and copies H0..H7 from FCRAM sha-out (#x20008400) into Core 0 TLS [0x90..0xAC].
    (setq *emit-pc* (+ hivecs-pa #x7C0))
    (emit-lit 6 pxi-handle)
    (emit-cmp-reg 0 6)
    (emit-bne (+ hivecs-pa #xBC0))
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-ldr 2 5 #x80) (emit-str 2 4 #x08) ; PXI_SEND11[0] = #x00010080
    (emit-ldr 2 5 #x84) (emit-str 2 4 #x08) ; PXI_SEND11[1] = sd-lba (4)
    (emit-ldr 2 5 #x88) (emit-str 2 4 #x08) ; PXI_SEND11[2] = fcram-sd (#x20008000)
    (emit-ldr 2 5 #x8C) (emit-str 2 4 #x08) ; PXI_SEND11[3] = sha-out (#x20008400)
    (emit-lit 1 #xA000C600)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xC6
    (emit-str 1 4 #x00)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x60)                    ; kern-log[0x60] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x96
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x96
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

    ;;     1. Core 0 queries SVC #0x35 GetProcessId (#x26) & SVC #0x37 GetThreadId (100)
    (emit-lit 1 proc-cur)
    (emit-swi #x35)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 3 11 #x0C)                    ; user-log[0][0x0C] = #x00000026
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 proc-id)
    (emit-lit 1 thrd-cur)
    (emit-swi #x37)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 3 11 #x10)                    ; user-log[0][0x10] = 100
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 100)

    ;;     2. SVC #0x1E CreateMemoryBlock(size=#x1000, my_perm=3) -> r6 = #x00070001
    (emit-mov 0 0)
    (emit-mov 1 0)
    (emit-lit 2 #x00001000)
    (emit-mov 3 3)
    (emit-swi #x1E)
    (emit-mov-reg 2 0)
    (emit-mov-reg 6 1)                      ; r6 = shm-handle (#x00070001)
    (emit-str 2 11 #x14)                    ; user-log[0][0x14] = CreateMemoryBlock rc (0)
    (emit-str 6 11 #x18)                    ; user-log[0][0x18] = #x00070001
    (emit-chk-reg 2 0)
    (emit-chk-reg 6 shm-handle)

    ;;     3. SVC #0x1F MapMemoryBlock(handle=#x00070001, addr=#x00103000, my_perm=3)
    (emit-mov-reg 0 6)
    (emit-lit 1 shm-va)
    (emit-mov 2 3)
    (emit-mov 3 3)
    (emit-swi #x1F)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x1C)                    ; user-log[0][0x1C] = MapMemoryBlock rc (0)
    (emit-chk-reg 2 0)

    ;;     4. Write 4-word shared message (#x3D512601..#x3D512604) to VA #x00103000..#x0010300C
    (emit-lit 7 shm-va)
    (emit-lit 2 msg-w0) (emit-str 2 7 #x00)
    (emit-lit 2 msg-w1) (emit-str 2 7 #x04)
    (emit-lit 2 msg-w2) (emit-str 2 7 #x08)
    (emit-lit 2 msg-w3) (emit-str 2 7 #x0C)

    ;;     5. Wait until Cores 1..3 are parked in SVC #0x24 WFI (shm.wait_mask == #x0E)
    (emit-lit 9 shm-tab)
    (let ((wait-w *emit-pc*))
      (declare (type u32 wait-w))
      (emit-ldr 2 9 #x2C)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-w))

    ;;     6. Wake Cores 1..3 via SVC #0x18 SignalEvent (GIC SGI #4 -> #x000E0004)
    (emit-mov-reg 0 6)
    (emit-swi #x18)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)

    ;;     7. Wait until Cores 1..3 finish verifying VA #x00103000 & PID/TID (done_mask == #x0E)
    (emit-lit 9 shm-work)
    (let ((wait-d *emit-pc*))
      (declare (type u32 wait-d))
      (emit-ldr 2 9 #x04)
      (emit-cmp-imm 2 #x0E)
      (emit-bne wait-d))

    ;;     8. Unmap VA #x00103000 via SVC #0x20 UnmapMemoryBlock
    (emit-mov-reg 0 6)
    (emit-lit 1 shm-va)
    (emit-swi #x20)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x20)                    ; user-log[0][0x20] = UnmapMemoryBlock rc (0)
    (emit-chk-reg 2 0)

    ;;     9. Close #x00070001 via SVC #0x23 CloseHandle & verify double-close ERR_INVALID_HANDLE
    (emit-mov-reg 0 6)
    (emit-swi #x23)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x24)                    ; user-log[0][0x24] = CloseHandle rc (0)
    (emit-chk-reg 2 0)
    (emit-mov-reg 0 6)
    (emit-swi #x23)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x28)                    ; user-log[0][0x28] = double-close ERR_INVALID_HANDLE
    (emit-chk-reg 2 err-inv-handle)

    ;;     10. Log "CTR126OK" (8 bytes) via SVC #0x3D OutputDebugString
    (emit-lit 7 user-str)
    (emit-lit 2 dbg-w0) (emit-str 2 7 #x00)
    (emit-lit 2 dbg-w1) (emit-str 2 7 #x04)
    (emit-mov-reg 0 7)
    (emit-mov 1 8)
    (emit-swi #x3D)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x2C)                    ; user-log[0][0x2C] = OutputDebugString rc (0)
    (emit-chk-reg 2 0)

    ;;     11. Send PXI11->9 request to ARM9 Process9 for TMIO0 SDMC sector 4 read + SHA-256
    (emit-lit 2 #x00010080) (emit-str 2 4 #x80)
    (emit-mov 2 sd-lba)     (emit-str 2 4 #x84)
    (emit-lit 2 fcram-sd)   (emit-str 2 4 #x88)
    (emit-lit 2 sha-out)    (emit-str 2 4 #x8C)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    ;; Verify PXI reply (result=0, H0) and all 8 SHA-256 digest words H0..H7 in TLS [0x90..0xAC]
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x84) (emit-str 2 11 #x30) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #x90) (emit-chk-reg 2 exp-h0)
    (emit-ldr 2 4 #x94) (emit-chk-reg 2 exp-h1)
    (emit-ldr 2 4 #x98) (emit-chk-reg 2 exp-h2)
    (emit-ldr 2 4 #x9C) (emit-chk-reg 2 exp-h3)
    (emit-ldr 2 4 #xA0) (emit-chk-reg 2 exp-h4)
    (emit-ldr 2 4 #xA4) (emit-chk-reg 2 exp-h5)
    (emit-ldr 2 4 #xA8) (emit-chk-reg 2 exp-h6)
    (emit-ldr 2 4 #xAC) (emit-chk-reg 2 exp-h7)

    ;;     12. Verify final User mode (#x10), log Core 0 on-CPU diff (r8 == 0), and park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x34)                    ; user-log[0][0x34] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x38)                    ; user-log[0][0x38] = Core 0 on-CPU diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* a11-worker)
      (error "ARM11 Core 0 userland overflow"))

    ;; 8b) Cores 1..3 Userland Worker Body at #x1FF82400 (Mode #x10):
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

    ;;     1. Wait on Shared Memory ready via SVC #0x24 (sleeps in WFI -> wakes on GIC SGI #4)
    (emit-lit 0 shm-handle)
    (emit-swi #x24)
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x0C)                    ; user-log[c][0x0C] = WaitSynchronization1 rc (0)
    (emit-chk-reg 2 0)

    ;;     2. Read & verify all 4 shared words at VA #x00103000..#x0010300C, compute XOR in r7
    (emit-lit 6 shm-va)
    (emit-mov 7 0)
    (emit-ldr 2 6 #x00) (emit-eor 7 7 2) (emit-chk-reg 2 msg-w0)
    (emit-ldr 2 6 #x04) (emit-eor 7 7 2) (emit-chk-reg 2 msg-w1)
    (emit-ldr 2 6 #x08) (emit-eor 7 7 2) (emit-chk-reg 2 msg-w2)
    (emit-ldr 2 6 #x0C) (emit-eor 7 7 2) (emit-chk-reg 2 msg-w3)
    (emit-str 7 11 #x10)                    ; user-log[c][0x10] = msg XOR (#x00000004)

    ;;     3. Query SVC #0x35 GetProcessId (#x00000026) & SVC #0x37 GetThreadId (101..103)
    (emit-lit 1 proc-cur)
    (emit-swi #x35)
    (emit-mov-reg 2 0)
    (emit-mov-reg 3 1)
    (emit-str 3 11 #x14)                    ; user-log[c][0x14] = #x00000026
    (emit-chk-reg 2 0)
    (emit-chk-reg 3 proc-id)
    (emit-lit 1 thrd-cur)
    (emit-swi #x37)
    (emit-mov-reg 2 0)
    (emit-mov-reg 9 1)                      ; r9 = thread_id (100 + core_id)
    (emit-str 9 11 #x18)                    ; user-log[c][0x18] = 101/102/103
    (emit-chk-reg 2 0)
    (emit-add-imm 3 5 100)                  ; expected = 100 + core_id
    (emit-eor 3 9 3)
    (emit-orr 8 8 3)

    ;;     4. Atomically update shm-work (done_mask, done_count, tid_sum, msg_xor) under spinlock
    (emit-lit 6 shm-work)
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
    (emit-ldr 2 6 #x0C) (emit-add-reg 2 2 9) (emit-str 2 6 #x0C) ; tid_sum += tid
    (emit-ldr 2 6 #x10) (emit-eor 2 2 7)     (emit-str 2 6 #x10) ; msg_xor ^= r7
    (emit-mov 3 1)
    (emit-lsl-reg 3 3 5)                    ; 1 << core_id
    (emit-ldr 2 6 #x04) (emit-orr 2 2 3)     (emit-str 2 6 #x04) ; done_mask |= (1<<core)
    (emit-mov 3 0)
    (emit-str 3 6 #x00)                     ; unlock shm-work

    ;;     5. Verify final User mode (#x10), log worker on-CPU diff (r8 == 0), and park cleanly
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x1C)                    ; user-log[c][0x1C] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x20)                    ; user-log[c][0x20] = worker on-CPU diff (0)
    (setq a11-park-w *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x800))
      (error "ARM11 worker userland overflow"))
    (when (> *emit-lit* (+ a11-user #x1000))
      (error "ARM11 userland literal pool overflow"))

    ;; 9) Assemble ARM946E-S Process9 Live TMIO0 SDMC + SHA-256 PXI Service at #x08000000
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x400))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 controller
    (emit-lit 11 p9-log)                    ; r11 = p9-log
    ;; Woken from initial WFI on IRQ9 #12 (PXI_SYNC11)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xC6
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xC6
    (emit-chk-reg 2 #xC6)
    (emit-ldr 2 4 #x0C) (emit-str 2 11 #x08) (emit-chk-reg 2 #x00010080)
    (emit-ldr 9 4 #x0C) (emit-str 9 11 #x0C) (emit-chk-reg 9 sd-lba) ; r9 = LBA (4)
    (emit-ldr 6 4 #x0C) (emit-str 6 11 #x10) (emit-chk-reg 6 fcram-sd) ; r6 = fcram-sd
    (emit-ldr 12 4 #x0C) (emit-str 12 11 #x48) (emit-chk-reg 12 sha-out) ; r12 = sha-out

    ;; Live TMIO0 (#x10006000) SDMC CMD18 512-byte sector 4 read (2 x 256B = 128 words)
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
    (emit-str 9 5 #x004)                    ; SD_ARG0/1 = LBA 4
    (emit-mov 1 18)
    (emit-strh 1 5 #x00)                    ; SD_CMD = CMD18 -> IRQ9 #16
    (emit-lit 1 #x0000FFFE)
    (emit-strh 1 5 #x1C)                    ; clear CMD_RESP_END
    (emit-lit 3 #x00010000)
    (emit-str 3 10 #x04)                    ; W1C ack CMD_RESP_END IRQ9 #16
    ;; Drain 128 words (512 bytes) into fcram-sd (r2 = r6)
    (emit-mov-reg 2 6)
    (emit-mov 7 32)                         ; 32 iterations x 4 words = 128 words
    (let ((sd-loop *emit-pc*))
      (declare (type u32 sd-loop))
      (dotimes (u 4)
        (emit-ldr 1 5 #x10C)
        (emit-str-post 1 2 4))
      (emit-subs-imm 7 7 1)
      (emit-bne sd-loop))
    ;; Verify SD_DATA32_BLKCNT == 0 and DATA_END IRQ9 #16
    (emit-ldr 2 5 #x108)
    (emit-str 2 11 #x14)                    ; p9-log[0x14] = 0
    (emit-chk-reg 2 0)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00010000 (bit 16)
    (emit-str 3 11 #x18)                    ; p9-log[0x18] = #x00010000
    (emit-lit 1 #x0000FFFA)
    (emit-strh 1 5 #x1C)                    ; clear SD_STAT0 bits 0 & 2
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #16
    (emit-chk-reg 3 #x00010000)
    ;; Verify SD sector header ("S126") and footer (#xCAFE0126) on-CPU
    (emit-ldr 2 6 #x000) (emit-chk-reg 2 sd-hdr)
    (emit-ldr 2 6 #x1FC) (emit-chk-reg 2 sd-ftr)

    ;; Hardware SHA-256 (#x1000A000, mode 0, OUT_BE, IRQ9 #21) over first 64 bytes (16 words)
    (emit-lit 5 #x1000A000)                 ; r5 = ARM9 SHA base
    (emit-mov 0 #x0D)                       ; INIT | IRQ_EN | OUT_BE | MODE=0 (SHA-256)
    (emit-str 0 5 #x00)
    (emit-mov-reg 2 6)                      ; r2 = fcram-sd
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
    ;; Store H0..H7 to FCRAM sha-out (r12) and p9-log[0x24..0x40]
    (dotimes (i 8)
      (emit-ldr 2 5 (+ #x40 (* i 4)))
      (emit-str 2 12 (* i 4))
      (emit-str 2 11 (+ #x24 (* i 4))))
    (emit-ldr 7 5 #x40)                     ; r7 = SHA-256 H0 (#x574B6503)
    (emit-chk-reg 7 exp-h0)
    (emit-str 8 11 #x44)                    ; p9-log[0x44] = Process9 on-CPU diff (0)

    ;; Reply (result=r8, H0=r7) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x96)
    (emit-str 8 4 #x08)
    (emit-str 7 4 #x08)
    (emit-lit 1 #xA0009600)                 ; IRQ_EN | GIC SPI #x50 | sync #x96
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x400))
      (error "ARM9 Process9 overflow"))
    (when (> *emit-lit* (+ p9-entry #x800))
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
    (dotimes (i 6000) (lle-step))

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

    ;; 13) Verify Kernel Shared Memory, SGI #4, PID/TID, CloseHandle, OutputDebugString & PXI Logs
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x0000001E)   ; SVC #0x1E CreateMemoryBlock
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) shm-handle)   ; #x00070001
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) #x0000001F)   ; SVC #0x1F MapMemoryBlock
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) shm-va)       ; #x00103000
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) shm-pte)      ; #x20015033
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) #x000E0004)   ; GICD_SGIR SGI #4 -> Cores 1..3
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) #x00000020)   ; SVC #0x20 UnmapMemoryBlock
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) 0)            ; cleared L2 PTE == 0
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) shm-handle)   ; closed #x00070001
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x24)) #x0000003D)   ; SVC #0x3D OutputDebugString
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x28)) 8)            ; debug string length == 8
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x34)) 4)            ; Core 1 SGI #4 acked
    (check-eq 30 (lle-phys-read32 0 (+ kern-log #x38)) 4)            ; Core 2 SGI #4 acked
    (check-eq 31 (lle-phys-read32 0 (+ kern-log #x3C)) 4)            ; Core 3 SGI #4 acked
    (check-eq 32 (lle-phys-read32 0 (+ kern-log #x40)) proc-id)      ; Core 0 PID == #x26
    (check-eq 33 (lle-phys-read32 0 (+ kern-log #x44)) proc-id)      ; Core 1 PID == #x26
    (check-eq 34 (lle-phys-read32 0 (+ kern-log #x48)) proc-id)      ; Core 2 PID == #x26
    (check-eq 35 (lle-phys-read32 0 (+ kern-log #x4C)) proc-id)      ; Core 3 PID == #x26
    (check-eq 36 (lle-phys-read32 0 (+ kern-log #x50)) 100)          ; Core 0 TID == 100
    (check-eq 37 (lle-phys-read32 0 (+ kern-log #x54)) 101)          ; Core 1 TID == 101
    (check-eq 38 (lle-phys-read32 0 (+ kern-log #x58)) 102)          ; Core 2 TID == 102
    (check-eq 39 (lle-phys-read32 0 (+ kern-log #x5C)) 103)          ; Core 3 TID == 103
    (check-eq 40 (lle-phys-read32 0 (+ kern-log #x60)) #x00000050)   ; PXI_SYNC9 GIC SPI #x50
    (check-eq 41 (lle-phys-read32 0 (+ kern-log #x64)) #x00000096)   ; PXI_SYNC11 byte #x96
    (check-eq 42 (lle-phys-read32 0 (+ kern-log #x68)) 1)            ; pxi_count == 1

    ;; 14) Verify Shared Memory Object Final State, Cleared L2 PTE, Backing PA & Debug String
    (check-eq 43 (lle-phys-read32 0 (+ shm-tab #x00)) 0)             ; shm closed (handle=0)
    (check-eq 44 (lle-phys-read32 0 (+ shm-tab #x04)) 0)             ; shm closed (valid=0)
    (check-eq 45 (lle-phys-read32 0 (+ shm-tab #x08)) shm-pa)        ; backing PA == #x20015000
    (check-eq 46 (lle-phys-read32 0 (+ shm-tab #x0C)) #x00001000)    ; size == 4 KiB
    (check-eq 47 (lle-phys-read32 0 (+ shm-tab #x10)) 0)             ; mapped == 0 (unmapped)
    (check-eq 48 (lle-phys-read32 0 (+ shm-tab #x14)) 0)             ; mapped_va == 0
    (check-eq 49 (lle-phys-read32 0 (+ shm-tab #x1C)) 1)             ; map_count == 1
    (check-eq 50 (lle-phys-read32 0 (+ shm-tab #x20)) 1)             ; unmap_count == 1
    (check-eq 51 (lle-phys-read32 0 (+ shm-tab #x24)) 1)             ; close_count == 1
    (check-eq 52 (lle-phys-read32 0 (+ shm-tab #x28)) 1)             ; inv_close_count == 1
    (check-eq 53 (lle-phys-read32 0 (+ shm-tab #x2C)) 0)             ; wait_mask == 0
    (check-eq 54 (lle-phys-read32 0 (+ shm-tab #x30)) 1)             ; sgi4_count == 1
    (check-eq 55 (lle-phys-read32 0 (+ l2-usr (ash #x03 2))) 0)      ; L2 PTE for VA #x00103000 == 0
    (check-eq 56 (lle-phys-read32 0 (+ shm-pa #x00)) msg-w0)         ; backing PA[0x00] == #x3D512601
    (check-eq 57 (lle-phys-read32 0 (+ shm-pa #x04)) msg-w1)         ; backing PA[0x04] == #x3D512602
    (check-eq 58 (lle-phys-read32 0 (+ shm-pa #x08)) msg-w2)         ; backing PA[0x08] == #x3D512603
    (check-eq 59 (lle-phys-read32 0 (+ shm-pa #x0C)) msg-w3)         ; backing PA[0x0C] == #x3D512604
    ;; Verbatim "CTR126OK" in kernel debug buffer
    (check-eq 60 (lle-phys-read32 0 (+ dbg-buf #x00)) dbg-w0)        ; "CTR1" (#x31525443)
    (check-eq 61 (lle-phys-read32 0 (+ dbg-buf #x04)) dbg-w1)        ; "26OK" (#x4B4F3632)
    ;; Shared worker completion accumulator
    (check-eq 62 (lle-phys-read32 0 (+ shm-work #x04)) #x0000000E)   ; done_mask == bits 1..3
    (check-eq 63 (lle-phys-read32 0 (+ shm-work #x08)) 3)            ; done_count == 3
    (check-eq 64 (lle-phys-read32 0 (+ shm-work #x0C)) 306)          ; tid_sum == 101+102+103 = 306
    (check-eq 65 (lle-phys-read32 0 (+ shm-work #x10)) #x00000004)   ; msg_xor == #x4

    ;; 15) Verify Core 0 Userland Telemetry
    (check-eq 66 (lle-phys-read32 0 (+ user-log #x00)) 0)            ; core 0
    (check-eq 67 (lle-phys-read32 0 (+ user-log #x04)) #x10)         ; User mode #x10
    (check-eq 68 (lle-phys-read32 0 (+ user-log #x08)) tls-base)     ; TPIDRURO
    (check-eq 69 (lle-phys-read32 0 (+ user-log #x0C)) proc-id)      ; PID == #x26
    (check-eq 70 (lle-phys-read32 0 (+ user-log #x10)) 100)          ; TID == 100
    (check-eq 71 (lle-phys-read32 0 (+ user-log #x14)) 0)            ; CreateMemoryBlock rc
    (check-eq 72 (lle-phys-read32 0 (+ user-log #x18)) shm-handle)   ; #x00070001
    (check-eq 73 (lle-phys-read32 0 (+ user-log #x1C)) 0)            ; MapMemoryBlock rc
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x20)) 0)            ; UnmapMemoryBlock rc
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x24)) 0)            ; CloseHandle rc
    (check-eq 76 (lle-phys-read32 0 (+ user-log #x28)) err-inv-handle) ; double-close rc
    (check-eq 77 (lle-phys-read32 0 (+ user-log #x2C)) 0)            ; OutputDebugString rc
    (check-eq 78 (lle-phys-read32 0 (+ user-log #x30)) exp-h0)       ; PXI SHA-256 H0
    (check-eq 79 (lle-phys-read32 0 (+ user-log #x34)) #x10)         ; final User mode #x10
    (check-eq 80 (lle-phys-read32 0 (+ user-log #x38)) 0)            ; Core 0 on-CPU diff == 0

    ;; 16) Verify Cores 1..3 Worker Userland Telemetry
    (dotimes (i 3)
      (let* ((c    (+ i 1))
             (ul   (+ user-log (* c #x80)))
             (etls (+ tls-base (* c #x100)))
             (etid (+ 100 c))
             (base (+ 81 (* i 9))))
        (declare (type u32 c ul etls etid base))
        (check-eq (+ base 0) (lle-phys-read32 0 (+ ul #x00)) c)
        (check-eq (+ base 1) (lle-phys-read32 0 (+ ul #x04)) #x10)
        (check-eq (+ base 2) (lle-phys-read32 0 (+ ul #x08)) etls)
        (check-eq (+ base 3) (lle-phys-read32 0 (+ ul #x0C)) 0)      ; Wait1 rc
        (check-eq (+ base 4) (lle-phys-read32 0 (+ ul #x10)) #x00000004) ; msg XOR
        (check-eq (+ base 5) (lle-phys-read32 0 (+ ul #x14)) proc-id) ; PID == #x26
        (check-eq (+ base 6) (lle-phys-read32 0 (+ ul #x18)) etid)   ; TID == 101..103
        (check-eq (+ base 7) (lle-phys-read32 0 (+ ul #x1C)) #x10)   ; final User mode #x10
        (check-eq (+ base 8) (lle-phys-read32 0 (+ ul #x20)) 0)))    ; worker on-CPU diff == 0

    ;; 17) Verify ARM9 Process9 Telemetry, TMIO0 SDMC Sector 4 & Exact SHA-256 H0..H7 in FCRAM
    (check-eq 108 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)    ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 109 (lle-phys-read32 1 (+ p9-log #x04)) #x000000C6)    ; PXI_SYNC9 byte #xC6
    (check-eq 110 (lle-phys-read32 1 (+ p9-log #x08)) #x00010080)    ; cmd
    (check-eq 111 (lle-phys-read32 1 (+ p9-log #x0C)) sd-lba)        ; LBA 4
    (check-eq 112 (lle-phys-read32 1 (+ p9-log #x10)) fcram-sd)      ; fcram-sd
    (check-eq 113 (lle-phys-read32 1 (+ p9-log #x14)) 0)             ; SD_DATA32_BLKCNT == 0
    (check-eq 114 (lle-phys-read32 1 (+ p9-log #x18)) #x00010000)    ; IRQ9 #16 (TMIO0 DATA_END)
    (check-eq 115 (lle-phys-read32 1 (+ p9-log #x1C)) #x00200000)    ; IRQ9 #21 (SHA-256)
    (check-eq 116 (lle-phys-read32 1 (+ p9-log #x20)) 2)             ; SHA_BLKCNT == 2
    (check-eq 117 (lle-phys-read32 1 (+ p9-log #x44)) 0)             ; Process9 on-CPU diff == 0
    (check-eq 118 (lle-phys-read32 0 (+ fcram-sd #x000)) sd-hdr)     ; SDMC header "S126"
    (check-eq 119 (lle-phys-read32 0 (+ fcram-sd #x1FC)) sd-ftr)     ; SDMC footer #xCAFE0126
    (check-eq 120 (lle-phys-read32 0 (+ sha-out #x00)) exp-h0)
    (check-eq 121 (lle-phys-read32 0 (+ sha-out #x04)) exp-h1)
    (check-eq 122 (lle-phys-read32 0 (+ sha-out #x08)) exp-h2)
    (check-eq 123 (lle-phys-read32 0 (+ sha-out #x0C)) exp-h3)
    (check-eq 124 (lle-phys-read32 0 (+ sha-out #x10)) exp-h4)
    (check-eq 125 (lle-phys-read32 0 (+ sha-out #x14)) exp-h5)
    (check-eq 126 (lle-phys-read32 0 (+ sha-out #x18)) exp-h6)
    (check-eq 127 (lle-phys-read32 0 (+ sha-out #x1C)) exp-h7)

    ;; 18) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 128 *lle-fault* 0)
    (check-eq 129 (arm-irq-line *arm11-0*) 0)
    (check-eq 130 (arm-irq-line *arm11-1*) 0)
    (check-eq 131 (arm-irq-line *arm11-2*) 0)
    (check-eq 132 (arm-irq-line *arm11-3*) 0)
    (check-eq 133 (arm-irq-line *arm9*)    0)
    (check-eq 134 (lle-phys-read32 1 #x10001004) 0)                  ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 135 c) (lle-phys-read32 0 #x17E0010C) 1023))      ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 139 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-shm-block-debug-tmio-sha256-batch126)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_shm_block_debug_tmio_sha256_batch126 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_shm_block_debug_tmio_sha256_batch126: PASS")
  nil)

(main)
