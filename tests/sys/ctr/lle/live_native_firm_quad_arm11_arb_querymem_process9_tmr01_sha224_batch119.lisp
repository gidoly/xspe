;;;; live_native_firm_quad_arm11_arb_querymem_process9_tmr01_sha224_batch119.lisp - 3DS (CTR) LLE Batch 119:
;;;;   Live NATIVE_FIRM Quad-ARM11 SVC #0x21 ArbitrateAddress Contended Kernel Mutex +
;;;;   SVC #0x2B QueryMemory (VMSA L1/L2 Walk) + ARM9 Process9 TIMER0->1 Cascade &
;;;;   Hardware SHA-224 PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM #x1FF AP=3 User+Kernel
;;;;        1 MiB Section; FCRAM #x200, PXI11 #x101, GIC #x17E AP=1 Kernel-only 1 MiB Sections;
;;;;        HIVECS VA #xFFFF0000 -> PA #x1FFF4000 via L1 Coarse Page Table #xFFF -> L2 Small Page
;;;;        #xF0 AP=1 Kernel-only) + SCTLR M=1, V=1 (HIVECS).
;;;;      - Each core reads MPIDR (c0,c0,5), sets disjoint SP_svc (#x1FFF0800 + (c+1)*#x200),
;;;;        sets distinct per-core TPIDRURO (c13,c0,3 = #x1FF83000 + c*#x100), records
;;;;        core_id at [TLS+#x00], enables PXI11 on Core 0, drops to User mode (#xD0,
;;;;        CPSR[4:0]=#x10) with disjoint SP_usr (#x1FF83800 + (c+1)*#x100), and enters
;;;;        userland (#x1FF81000).
;;;;   2) Quad-ARM11 Userland Threads + HIVECS Kernel SVC (#x2B, #x21, #x32):
;;;;      - All 4 userland threads verify CPSR[4:0]==#x10 and distinct TPIDRURO TLS base.
;;;;      - SVC #0x2B (QueryMemory(va)): walks live TTBR0 VMSA L1/L2 page tables and returns
;;;;        r0=0, r1=base_va, r2=page_size (#x100000 or #x1000), r3=ap_perm:
;;;;          * #x1FF80000 -> base #x1FF00000, size #x00100000, AP=3 (User RW Section)
;;;;          * #x20000000 -> base #x20000000, size #x00100000, AP=1 (Kernel-only Section)
;;;;          * #xFFFF0000 -> base #xFFFF0000, size #x00001000, AP=1 (Kernel-only L2 Small Page)
;;;;        All 4 cores verify all three queries on-CPU (12 total kernel VMSA walks).
;;;;      - SVC #0x21 (ArbitrateAddress lock/unlock): all 4 cores run 8 contended iterations
;;;;        of a non-atomic userland critical section (crit_cnt += 1, crit_sum += core_id + 1)
;;;;        protected by a kernel-arbitrated LDREX/STREX mutex -> crit_cnt==32, crit_sum==80,
;;;;        kern_lock_cnt==32, kern_unlock_cnt==32, crit_done==4.
;;;;      - After barrier (crit_done==4), Cores 1..3 verify crit_cnt/crit_sum and park cleanly
;;;;        in User mode (#x10); Core 0 writes an IPC request with crit_cnt/crit_sum into
;;;;        [TLS+#x80] and calls SVC #0x32 (SendSyncRequest -> PXI11->9 + PXI_SYNC11 IRQ9 #12).
;;;;   3) ARM9 Process9 (TIMER0->TIMER1 Cascade IRQ9 #8/#9 + Hardware SHA-224 IRQ9 #21 + PXI9->11):
;;;;      - Wakes from WFI on PXI_SYNC11 (IRQ9 #12), pops IPC header, crit_cnt (32), crit_sum (80),
;;;;        and sha_msg (#x20008000).
;;;;      - Runs live TIMER0 -> TIMER1 cascade overflow (#x10003000/#x10003004): TIMER0 wraps 21x
;;;;        (#x0000FFFC, IRQ9 #8) -> cascades into TIMER1 wrapping 10x (#x0000FFFF, IRQ9 #9),
;;;;        W1C-acks IRQ9_IF (#x00000300 -> 0), forms tmr_summary = #xFFFFFFFC.
;;;;      - Runs live hardware SHA-224 (#x1000A000, mode 1, OUT_BE, IRQ9 #21) over 64-byte FCRAM
;;;;        message, stores all 7 digest words H0..H6 to #x20008100, verifies H0..H6 on-CPU,
;;;;        folds reply_digest = H0 ^ crit_cnt ^ crit_sum = #x9F190AD4, and replies over
;;;;        PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x99), then parks in SVC mode (#x13).
;;;;   4) Final Clean Hardware State Verification:
;;;;      - All 4 ARM11 cores parked in User mode (#x10), ARM9 parked in SVC mode (#x13),
;;;;        *lle-fault* == 0, arm-irq-line == 0 on all 5 CPUs, IRQ9_IF == 0,
;;;;        GICC_IAR == 1023 on all 4 ARM11 cores, *lle-unmapped* == u0.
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

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-add-reg-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE0800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF)))
  nil)

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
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

;;; ---- Main Batch 119 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-arb-querymem-process9-tmr01-sha224-batch119 ()
  (lle-reset)
  (let ((u0           *lle-unmapped*)
        (insns11-0    *lle-insns*)
        (insns9-0     *lle-arm9-insns*)
        ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
        (ttbr0        #x20000000)
        (l2-vec       #x20004000)
        ;; FCRAM buffers (AP=1 Kernel-only on ARM11, direct on ARM9)
        (sha-msg      #x20008000)           ; 64-byte SHA-224 message
        (sha-out      #x20008100)           ; 7-word SHA-224 digest H0..H6
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern     #x1FF80000)           ; Shared Quad-ARM11 NATIVE_FIRM kernel init
        (a11-user     #x1FF81000)           ; Shared Quad-ARM11 userland threads (#x10)
        (kern-log     #x1FF82000)           ; Kernel SVC telemetry log
        (shared       #x1FF82400)           ; Shared Kernel/Userland mutex & barrier block
        (user-log     #x1FF82800)           ; Per-core userland telemetry (#x40B x 4)
        (tls-base     #x1FF83000)           ; Per-core TPIDRURO TLS (#x100B x 4)
        (user-sp0     #x1FF83800)           ; Per-core SP_usr base (+ (core+1)*#x100)
        (svc-sp0      #x1FFF0800)           ; Per-core SP_svc base (+ (core+1)*#x200)
        (hivecs-pa    #x1FFF4000)           ; PA backing HIVECS VA #xFFFF0000 (AP=1)
        ;; ARM946E-S Process9 layout
        (p9-entry     #x08000000)           ; Process9 PXI service entry
        (p9-log       #x08002000)           ; Process9 telemetry log
        ;; Python-verified SHA-224 digest for 64-byte message:
        ;; "CTR-LLE-BATCH119-QUAD11-ARB-QUERYMEM-PROC9-TMR01-SHA224-PXI-0119"
        ;;   H0..H6 = #x9F190AA4, #x59BD60F1, #x9F1E114C, #x93AD23D6,
        ;;            #xB879DC49, #xE48656AD, #x8075CCAC
        ;;   crit_cnt = 32 (#x20), crit_sum = 80 (#x50)
        ;;   reply_digest = H0 ^ crit_cnt ^ crit_sum = #x9F190AD4
        (sha-h0       #x9F190AA4)
        (sha-h1       #x59BD60F1)
        (sha-h2       #x9F1E114C)
        (sha-h3       #x93AD23D6)
        (sha-h4       #xB879DC49)
        (sha-h5       #xE48656AD)
        (sha-h6       #x8075CCAC)
        (reply-digest #x9F190AD4)
        (tmr-summary  #xFFFFFFFC)
        (pxi-handle   #x00030009)
        ;; Assembly-time park PCs
        (a11-park     0)
        (a9-park      0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec sha-msg sha-out a11-kern a11-user
                   kern-log shared user-log tls-base user-sp0 svc-sp0 hivecs-pa
                   p9-entry p9-log sha-h0 sha-h1 sha-h2 sha-h3 sha-h4 sha-h5 sha-h6
                   reply-digest tmr-summary pxi-handle a11-park a9-park))

    ;; 1) Configure ARM11 MPCore GIC: Core 0 receives GIC SPI #x50 (PXI_SYNC9)
    (gic-enable-core-id #x50 0)

    ;; 2) Configure ARM9 IRQ9 controller: clear IF, enable #8 (TIMER0), #9 (TIMER1), #12 (PXI_SYNC11), #21 (SHA)
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 8) (ash 1 9) (ash 1 12) (ash 1 21)))
    ;; Pre-enable PXI9 FIFO + PXI_SYNC9 IRQ_EN so ARM11 PXI_SYNC11 wakes WFI-halted ARM9 Process9
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, SHA output buffer, logs, shared sync block, and per-core TLS pages
    (lle-zero-range ttbr0 #x5000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ shared   (* i 4)) 0)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 16)
      (lle-phys-write32 0 (+ sha-out (* i 4)) 0))

    ;; 4) Stage 64-byte SHA-224 message in FCRAM (#x20008000..#x2000803F):
    ;;    "CTR-LLE-BATCH119-QUAD11-ARB-QUERYMEM-PROC9-TMR01-SHA224-PXI-0119"
    (lle-phys-write32 0 (+ sha-msg #x00) #x2D525443)
    (lle-phys-write32 0 (+ sha-msg #x04) #x2D454C4C)
    (lle-phys-write32 0 (+ sha-msg #x08) #x43544142)
    (lle-phys-write32 0 (+ sha-msg #x0C) #x39313148)
    (lle-phys-write32 0 (+ sha-msg #x10) #x4155512D)
    (lle-phys-write32 0 (+ sha-msg #x14) #x2D313144)
    (lle-phys-write32 0 (+ sha-msg #x18) #x2D425241)
    (lle-phys-write32 0 (+ sha-msg #x1C) #x52455551)
    (lle-phys-write32 0 (+ sha-msg #x20) #x4D454D59)
    (lle-phys-write32 0 (+ sha-msg #x24) #x4F52502D)
    (lle-phys-write32 0 (+ sha-msg #x28) #x542D3943)
    (lle-phys-write32 0 (+ sha-msg #x2C) #x3130524D)
    (lle-phys-write32 0 (+ sha-msg #x30) #x4148532D)
    (lle-phys-write32 0 (+ sha-msg #x34) #x2D343232)
    (lle-phys-write32 0 (+ sha-msg #x38) #x2D495850)
    (lle-phys-write32 0 (+ sha-msg #x3C) #x39313130)

    ;; 5) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel 1 MiB Section (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC): AP=1 Kernel-only 1 MiB Sections
    ;;    - #xFFF -> L2 l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 4 KiB Small Page)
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
    ;; Preserves r4-r11, lr; r0-r3 pass SVC args in and return values out (3DS SVC ABI)
    (setq *emit-pc* (+ hivecs-pa #x40))
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr} (per-core SP_svc)
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number (#x2B, #x21, #x32)
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x2B)
    (emit-beq (+ hivecs-pa #x90))           ; SVC #0x2B -> QueryMemory (VMSA L1/L2 walk)
    (emit-cmp-imm 4 #x21)
    (emit-beq (+ hivecs-pa #x1A0))          ; SVC #0x21 -> ArbitrateAddress (LDREX/STREX mutex)
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x280))          ; SVC #0x32 -> SendSyncRequest (PXI -> Process9)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FF0)                     ; LDMFD sp!, {r4-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x90))
      (error "SVC dispatcher overflow"))

    ;; SVC #0x2B Handler at PA #x1FFF4090 (VA #xFFFF0090): QueryMemory(r0=va)
    ;; Walks live TTBR0 L1/L2 tables -> returns r0=0, r1=base_va, r2=page_size, r3=ap_perm
    (setq *emit-pc* (+ hivecs-pa #x90))
    (emit-mov-reg 6 0)                      ; r6 = query va
    (emit-mrc-p15 7 2 0 0)                  ; r7 = TTBR0
    (emit-lit 8 #xFFFFC000)
    (emit-and-reg 7 7 8)                    ; r7 = L1 table base (#x20000000)
    (emit-mov-lsr 8 6 20)                   ; r8 = L1 index (va >> 20)
    (emit-ldr-idx4 7 7 8)                   ; r7 = L1 descriptor
    (emit-and-imm 8 7 #x03)                 ; r8 = L1 type bits [1:0]
    (emit-cmp-imm 8 2)
    (emit-beq (+ hivecs-pa #xE0))           ; Section (1 MiB)
    (emit-cmp-imm 8 1)
    (emit-beq (+ hivecs-pa #x100))          ; Coarse Page Table -> L2 walk
    ;; Unmapped / fault descriptor
    (emit-mov 0 1)
    (emit-mov 1 0)
    (emit-mov 2 0)
    (emit-mov 3 0)
    (emit-b (+ hivecs-pa #x160))
    (when (> *emit-pc* (+ hivecs-pa #xE0))
      (error "SVC #0x2B header overflow"))

    ;; L1 Section (1 MiB) decode at +0xE0
    (setq *emit-pc* (+ hivecs-pa #xE0))
    (emit-lit 8 #xFFF00000)
    (emit-and-reg 1 6 8)                    ; r1 = base_va (va & #xFFF00000)
    (emit-lit 2 #x00100000)                 ; r2 = 1 MiB Section
    (emit-mov-lsr 3 7 10)
    (emit-and-imm 3 3 #x03)                 ; r3 = AP[1:0] = (l1_desc >> 10) & 3
    (emit-mov 0 0)                          ; r0 = 0 (OK)
    (emit-b (+ hivecs-pa #x160))
    (when (> *emit-pc* (+ hivecs-pa #x100))
      (error "SVC #0x2B section overflow"))

    ;; L1 Coarse Page Table -> L2 Small Page (4 KiB) walk at +0x100
    (setq *emit-pc* (+ hivecs-pa #x100))
    (emit-lit 8 #xFFFFFC00)
    (emit-and-reg 7 7 8)                    ; r7 = L2 table base (#x20004000)
    (emit-mov-lsr 8 6 12)
    (emit-and-imm 8 8 #xFF)                 ; r8 = L2 index ((va >> 12) & #xFF)
    (emit-ldr-idx4 7 7 8)                   ; r7 = L2 descriptor
    (emit-and-imm 8 7 #x02)                 ; bit 1 = Small Page
    (emit-cmp-imm 8 2)
    (emit-bne (+ hivecs-pa #x150))          ; not a Small Page -> fault
    (emit-lit 8 #xFFFFF000)
    (emit-and-reg 1 6 8)                    ; r1 = base_va (va & #xFFFFF000)
    (emit-lit 2 #x00001000)                 ; r2 = 4 KiB Small Page
    (emit-mov-lsr 3 7 4)
    (emit-and-imm 3 3 #x03)                 ; r3 = AP[1:0] = (l2_desc >> 4) & 3
    (emit-mov 0 0)                          ; r0 = 0 (OK)
    (emit-b (+ hivecs-pa #x160))
    (when (> *emit-pc* (+ hivecs-pa #x150))
      (error "SVC #0x2B L2 walk overflow"))

    (setq *emit-pc* (+ hivecs-pa #x150))
    (emit-mov 0 1)
    (emit-mov 1 0)
    (emit-mov 2 0)
    (emit-mov 3 0)

    ;; SVC #0x2B epilogue at +0x160: record per-core SVC #0x2B & increment shared.kern_qmem_cnt
    (setq *emit-pc* (+ hivecs-pa #x160))
    (emit-add-imm 6 11 #x30)
    (emit-str-idx4 4 6 9)                   ; kern-log[0x30 + core*4] = #x2B
    (emit-lit 6 shared)
    (emit-add-imm 6 6 #x18)                 ; &shared.kern_qmem_cnt
    (let ((q-inc *emit-pc*))
      (declare (type u32 q-inc))
      (emit-ldrex 7 6)
      (emit-add-imm 7 7 1)
      (emit-strex 8 7 6)
      (emit-cmp-imm 8 0)
      (emit-bne q-inc))
    (emit-w #xE8BD4FF0)                     ; LDMFD sp!, {r4-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (returns r0..r3 to User mode)
    (when (> *emit-pc* (+ hivecs-pa #x1A0))
      (error "SVC #0x2B epilogue overflow"))

    ;; SVC #0x21 Handler at PA #x1FFF41A0 (VA #xFFFF01A0): ArbitrateAddress(r0=addr, r1=op)
    ;; op=0: kernel LDREX/STREX spin-lock + DMB; op=1: DMB + unlock (STR 0)
    (setq *emit-pc* (+ hivecs-pa #x1A0))
    (emit-add-imm 6 11 #x40)
    (emit-str-idx4 4 6 9)                   ; kern-log[0x40 + core*4] = #x21
    (emit-cmp-imm 1 0)
    (emit-bne (+ hivecs-pa #x220))          ; op != 0 -> unlock
    ;; Lock path: acquire [r0] via LDREX/STREX
    (let ((k-lock *emit-pc*))
      (declare (type u32 k-lock))
      (emit-ldrex 6 0)
      (emit-cmp-imm 6 0)
      (emit-bne k-lock)
      (emit-mov 7 1)
      (emit-strex 8 7 0)
      (emit-cmp-imm 8 0)
      (emit-bne k-lock))
    (emit-dmb-reg 6)
    ;; Atomically increment shared.kern_lock_cnt ([shared + #x10])
    (emit-lit 6 shared)
    (emit-add-imm 6 6 #x10)
    (let ((l-inc *emit-pc*))
      (declare (type u32 l-inc))
      (emit-ldrex 7 6)
      (emit-add-imm 7 7 1)
      (emit-strex 8 7 6)
      (emit-cmp-imm 8 0)
      (emit-bne l-inc))
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)                     ; LDMFD sp!, {r4-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x220))
      (error "SVC #0x21 lock overflow"))

    ;; Unlock path at +0x220: DMB + store 0 to [r0]
    (setq *emit-pc* (+ hivecs-pa #x220))
    (emit-dmb-reg 6)
    (emit-mov 6 0)
    (emit-str 6 0 #x00)                     ; release arb_mutex = 0
    ;; Atomically increment shared.kern_unlock_cnt ([shared + #x14])
    (emit-lit 6 shared)
    (emit-add-imm 6 6 #x14)
    (let ((u-inc *emit-pc*))
      (declare (type u32 u-inc))
      (emit-ldrex 7 6)
      (emit-add-imm 7 7 1)
      (emit-strex 8 7 6)
      (emit-cmp-imm 8 0)
      (emit-bne u-inc))
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)                     ; LDMFD sp!, {r4-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x280))
      (error "SVC #0x21 unlock overflow"))

    ;; SVC #0x32 Handler at PA #x1FFF4280 (VA #xFFFF0280): SendSyncRequest (PXI -> Process9)
    (setq *emit-pc* (+ hivecs-pa #x280))
    (emit-mrs-spsr 2)
    (emit-and-imm 2 2 #x1F)                 ; r2 = SPSR_svc mode (#x10 User)
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)                 ; r3 = CPSR mode (#x13 SVC)
    (emit-str 4 11 #x00)                    ; kern-log[0x00] = #x32
    (emit-str 2 11 #x04)                    ; kern-log[0x04] = #x10
    (emit-str 3 11 #x08)                    ; kern-log[0x08] = #x13
    (emit-str 0 11 #x0C)                    ; kern-log[0x0C] = pxi-handle (#x00030009)
    ;; Read Core 0 userland IPC cmdbuf from [TPIDRURO + #x80] and forward over PXI11->9
    (emit-ldr 6 5 #x80)                     ; cmdbuf[0] = #x00090080 (IPC header)
    (emit-ldr 7 5 #x84)                     ; cmdbuf[1] = crit_cnt (32)
    (emit-ldr 8 5 #x88)                     ; cmdbuf[2] = crit_sum (80)
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-str 6 4 #x08)                     ; PXI_SEND11 word 0 = IPC header
    (emit-str 7 4 #x08)                     ; PXI_SEND11 word 1 = crit_cnt (32)
    (emit-str 8 4 #x08)                     ; PXI_SEND11 word 2 = crit_sum (80)
    (emit-lit 1 sha-msg)
    (emit-str 1 4 #x08)                     ; PXI_SEND11 word 3 = sha-msg (#x20008000)
    (emit-lit 1 #xA000B900)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xB9
    (emit-str 1 4 #x00)                     ; PXI_SYNC11 -> wakes ARM9 Process9
    ;; Wait in WFI for ARM9 Process9 reply (PXI_SYNC9 -> GIC SPI #x50)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x10)                    ; kern-log[0x10] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x99
    (emit-str 2 11 #x14)                    ; kern-log[0x14] = #x99
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11 word 0 = Process9 result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11 word 1 = reply_digest (#x9F190AD4)
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11 word 2 = tmr_summary (#xFFFFFFFC)
    (emit-str 6 11 #x18)                    ; kern-log[0x18] = result (0)
    (emit-str 7 11 #x1C)                    ; kern-log[0x1C] = reply_digest
    (emit-str 8 11 #x20)                    ; kern-log[0x20] = tmr_summary
    ;; Write reply into Core 0 userland TLS cmdbuf ([r5 + #x80])
    (emit-lit 1 #x000900C0)                 ; IPC reply header
    (emit-str 1 5 #x80)                     ; cmdbuf[0] = #x000900C0
    (emit-str 6 5 #x84)                     ; cmdbuf[1] = result (0)
    (emit-str 7 5 #x88)                     ; cmdbuf[2] = reply_digest (#x9F190AD4)
    (emit-str 8 5 #x8C)                     ; cmdbuf[3] = tmr_summary (#xFFFFFFFC)
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FF0)                     ; LDMFD sp!, {r4-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x3A0))
      (error "SVC #0x32 handler overflow"))

    ;; 7) Assemble Shared Quad-ARM11 NATIVE_FIRM Kernel Init at #x1FF80000 (lit #x1FF80300)
    (setq *emit-arm9* 0 *emit-pc* a11-kern *emit-lit* (+ a11-kern #x300))
    ;; Read MPIDR core_id (0..3) into r5
    (emit-mrc-p15 5 0 0 5)
    ;; Set per-core Kernel SVC stack: SP_svc = svc-sp0 + (core_id + 1) * #x200
    (emit-add-imm 6 5 1)
    (emit-lit 13 svc-sp0)
    (emit-add-reg-lsl 13 13 6 9)            ; #x200 = 1 << 9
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
    ;; Configure per-core TPIDRURO (c13,c0,3) = tls-base + core_id * #x100
    (emit-lit 2 tls-base)
    (emit-add-reg-lsl 2 2 5 8)              ; #x100 = 1 << 8
    (emit-mcr-p15 2 13 0 3)                 ; TPIDRURO = #x1FF83000 + core_id * #x100
    (emit-str 5 2 #x00)                     ; [TLS + #x00] = core_id (0..3)
    ;; Only Core 0 initializes PXI11 FIFO + PXI_SYNC11 IRQ_EN
    (emit-cmp-imm 5 0)
    (let ((skip-pxi (+ *emit-pc* 24)))      ; skip 6 instructions (24B)
      (declare (type u32 skip-pxi))
      (emit-bne skip-pxi)
      (emit-lit 4 #x10163000)
      (emit-lit 0 #x00008000)
      (emit-str 0 4 #x04)                   ; PXI_CNT11 FIFO enable
      (emit-lit 0 #x80000000)
      (emit-str 0 4 #x00)                   ; PXI_SYNC11 IRQ_EN
      (when (/= *emit-pc* skip-pxi)
        (error "skip-pxi offset mismatch")))
    ;; Compute per-core SP_usr = user-sp0 + (core_id + 1) * #x100 into r3
    (emit-lit 3 user-sp0)
    (emit-add-reg-lsl 3 3 6 8)              ; #x100 = 1 << 8
    (emit-lit 1 a11-user)
    ;; Drop to User Mode (USR, CPSR[4:0]=#x10, I=1, F=1 -> #xD0) and jump to userland
    (emit-msr-cpsr-c #xD0)
    (emit-mov-reg 13 3)                     ; SP_usr = per-core user stack
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x300))
      (error "ARM11 kernel init overflow"))

    ;; 8) Assemble Shared Quad-ARM11 Userland Threads at #x1FF81000 (lit #x1FF81500)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x500))
    (emit-mov 8 0)                          ; r8 = per-core userland on-CPU mismatch accum
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO (#x1FF83000 + core_id * #x100)
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (0..3) from [TLS + #x00]
    (emit-lit 11 user-log)
    (emit-add-reg-lsl 11 11 5 6)            ; r11 = user-log + core_id * #x40
    (emit-lit 9 shared)                     ; r9  = shared (#x1FF82400)
    ;; Verify initial User Mode (#x10) and distinct TPIDRURO
    (emit-str 5 11 #x00)                    ; user-log[core][0x00] = core_id
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[core][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[core][0x08] = TPIDRURO
    (emit-lit 0 tls-base)
    (emit-add-reg-lsl 0 0 5 8)              ; expected TPIDRURO = tls-base + core_id * #x100
    (emit-eor 1 4 0)
    (emit-orr 8 8 1)

    ;; Phase A: All 4 cores call SVC #0x2B (QueryMemory) on User RW, Kernel Section, & HIVECS L2 Page
    ;; Query 1: #x1FF80000 -> r0=0, r1=#x1FF00000, r2=#x00100000, r3=3 (User RW)
    (emit-lit 0 #x1FF80000)
    (emit-swi #x2B)
    (emit-mov-reg 6 0)
    (emit-mov-reg 7 1)
    (emit-mov-reg 10 2)
    (emit-mov-reg 12 3)
    (emit-chk-reg 6 0)
    (emit-chk-reg 7 #x1FF00000)
    (emit-chk-reg 10 #x00100000)
    (emit-chk-reg 12 3)
    (emit-str 12 11 #x0C)                   ; user-log[c][0x0C] = 3 (User RW AP)

    ;; Query 2: #x20000000 -> r0=0, r1=#x20000000, r2=#x00100000, r3=1 (Kernel-only)
    (emit-lit 0 #x20000000)
    (emit-swi #x2B)
    (emit-mov-reg 6 0)
    (emit-mov-reg 7 1)
    (emit-mov-reg 10 2)
    (emit-mov-reg 12 3)
    (emit-chk-reg 6 0)
    (emit-chk-reg 7 #x20000000)
    (emit-chk-reg 10 #x00100000)
    (emit-chk-reg 12 1)
    (emit-str 12 11 #x10)                   ; user-log[c][0x10] = 1 (Kernel-only AP)

    ;; Query 3: #xFFFF0000 (HIVECS L2 Small Page) -> r0=0, r1=#xFFFF0000, r2=#x00001000, r3=1
    (emit-lit 0 #xFFFF0000)
    (emit-swi #x2B)
    (emit-mov-reg 6 0)
    (emit-mov-reg 7 1)
    (emit-mov-reg 10 2)
    (emit-mov-reg 12 3)
    (emit-chk-reg 6 0)
    (emit-chk-reg 7 #xFFFF0000)
    (emit-chk-reg 10 #x00001000)
    (emit-chk-reg 12 1)
    (emit-str 10 11 #x14)                   ; user-log[c][0x14] = #x00001000 (L2 4 KiB)

    ;; Phase B: All 4 cores run 8 contended iterations protected by SVC #0x21 ArbitrateAddress
    (emit-mov 6 8)                          ; r6 = 8 iterations per core
    (emit-add-imm 7 5 1)                    ; r7 = core_id + 1 (1..4)
    (emit-mov-reg 10 9)                     ; r10 = &shared.arb_mutex (shared + #x00)
    (let ((arb-iter *emit-pc*))
      (declare (type u32 arb-iter))
      (emit-mov-reg 0 10)
      (emit-mov 1 0)                        ; op=0 (LOCK)
      (emit-swi #x21)
      (emit-mov-reg 2 0)
      (emit-chk-reg 2 0)
      ;; Non-atomic userland critical section: crit_cnt += 1, crit_sum += (core_id + 1)
      (emit-ldr 2 9 #x04)
      (emit-add-imm 2 2 1)
      (emit-str 2 9 #x04)
      (emit-ldr 2 9 #x08)
      (emit-add-reg 2 2 7)
      (emit-str 2 9 #x08)
      (emit-mov-reg 0 10)
      (emit-mov 1 1)                        ; op=1 (UNLOCK)
      (emit-swi #x21)
      (emit-mov-reg 2 0)
      (emit-chk-reg 2 0)
      (emit-sub-imm 6 6 1)
      (emit-cmp-imm 6 0)
      (emit-bne arb-iter))

    ;; Atomically increment shared.crit_done ([shared + #x0C]) and wait for all 4 cores
    (emit-add-imm 10 9 #x0C)
    (let ((done-inc *emit-pc*))
      (declare (type u32 done-inc))
      (emit-ldrex 2 10)
      (emit-add-imm 2 2 1)
      (emit-strex 3 2 10)
      (emit-cmp-imm 3 0)
      (emit-bne done-inc))
    (let ((wait-all *emit-pc*))
      (declare (type u32 wait-all))
      (emit-ldr 2 9 #x0C)
      (emit-cmp-imm 2 4)
      (emit-bne wait-all))

    ;; All 4 cores verify final crit_cnt == 32 and crit_sum == 80
    (emit-ldr 6 9 #x04)
    (emit-chk-reg 6 32)
    (emit-ldr 7 9 #x08)
    (emit-chk-reg 7 80)

    ;; Phase C: Core 0 calls SVC #0x32 -> ARM9 Process9 (TIMER0->1 + SHA-224); Cores 1..3 park
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-user #x3E0))           ; Cores 1..3 -> a11-finish

    ;; Core 0 writes IPC request into [TLS + #x80] and invokes SVC #0x32
    (emit-lit 2 #x00090080)
    (emit-str 2 4 #x80)                     ; cmdbuf[0] = #x00090080
    (emit-str 6 4 #x84)                     ; cmdbuf[1] = crit_cnt (32)
    (emit-str 7 4 #x88)                     ; cmdbuf[2] = crit_sum (80)
    (emit-lit 0 pxi-handle)                 ; r0 = pxi handle (#x00030009)
    (emit-swi #x32)                         ; SVC #0x32 (SendSyncRequest)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80)
    (emit-chk-reg 2 #x000900C0)
    (emit-ldr 2 4 #x84)
    (emit-chk-reg 2 0)
    (emit-ldr 6 4 #x88)                     ; r6 = reply_digest (#x9F190AD4)
    (emit-str 6 11 #x18)                    ; user-log[0][0x18] = reply_digest
    (emit-chk-reg 6 reply-digest)
    (emit-ldr 7 4 #x8C)                     ; r7 = tmr_summary (#xFFFFFFFC)
    (emit-str 7 11 #x1C)                    ; user-log[0][0x1C] = tmr_summary
    (emit-chk-reg 7 tmr-summary)
    (when (> *emit-pc* (+ a11-user #x3E0))
      (error "ARM11 userland body overflow"))

    ;; a11-finish at a11-user + #x3E0: verify final User mode (#x10), log r8==0, park
    (setq *emit-pc* (+ a11-user #x3E0))
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x20)                    ; user-log[c][0x20] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x24)                    ; user-log[c][0x24] = 0 (on-CPU diff)
    (setq a11-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x500))
      (error "ARM11 userland overflow"))

    ;; 9) Assemble ARM946E-S Process9 PXI Service at #x08000000 (literal pool #x08000500)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x500))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08002000)

    ;; Woken from WFI on PXI_SYNC11 (IRQ9 #12): ack IRQ9_IF, pop request words
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xB9
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xB9
    (emit-chk-reg 2 #xB9)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV9 word 0 = #x00090080
    (emit-str 2 11 #x08)                    ; p9-log[0x08] = #x00090080
    (emit-chk-reg 2 #x00090080)
    (emit-ldr 6 4 #x0C)                     ; r6 = crit_cnt (32)
    (emit-str 6 11 #x0C)                    ; p9-log[0x0C] = 32
    (emit-chk-reg 6 32)
    (emit-ldr 7 4 #x0C)                     ; r7 = crit_sum (80)
    (emit-str 7 11 #x10)                    ; p9-log[0x10] = 80
    (emit-chk-reg 7 80)
    (emit-ldr 9 4 #x0C)                     ; r9 = sha-msg (#x20008000)
    (emit-str 9 11 #x14)                    ; p9-log[0x14] = sha-msg
    (emit-chk-reg 9 sha-msg)

    ;; 9a) Hardware TIMER0 -> TIMER1 Cascade Overflow (#x10003000 / #x10003004) + IRQ9 #8/#9
    ;;     Preload stop words so TIMER0 runs for exactly 1 ARM9 tick (128 cycles)
    (emit-lit 4 #x10003000)                 ; r4 = ARM9 Timer base
    (emit-lit 1 #x00C4FFFE)                 ; TIMER1: START | IRQ_EN | Cascade (bit 2), reload #xFFFE
    (emit-str 1 4 #x04)                     ; start TIMER1
    (emit-lit 1 #x00C0FFFA)                 ; TIMER0: START | IRQ_EN | /1, reload #xFFFA
    (emit-lit 2 #x0000FFFA)                 ; TIMER0 stop word
    (emit-lit 3 #x0000FFFE)                 ; TIMER1 stop word
    (emit-str 1 4 #x00)                     ; start TIMER0 -> tick(128): T0 wraps 21x (#xFFFC) -> T1 wraps 10x (#xFFFF)
    (emit-str 2 4 #x00)                     ; stop TIMER0 immediately
    (emit-str 3 4 #x04)                     ; stop TIMER1 cleanly
    (emit-ldr 5 4 #x00)                     ; r5 = TIMER0 readback (#x0000FFFC)
    (emit-ldr 2 4 #x04)                     ; r2 = TIMER1 readback (#x0000FFFF)
    (emit-ldr 3 10 #x04)                    ; r3 = IRQ9_IF (#x00000300 = bit 8 | bit 9)
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #8 and #9
    (emit-ldr 12 10 #x04)                   ; r12 = post-W1C IRQ9_IF (0)
    (emit-str 5 11 #x18)                    ; p9-log[0x18] = #x0000FFFC
    (emit-str 2 11 #x1C)                    ; p9-log[0x1C] = #x0000FFFF
    (emit-str 3 11 #x20)                    ; p9-log[0x20] = #x00000300
    (emit-str 12 11 #x24)                   ; p9-log[0x24] = #x00000000
    (emit-chk-reg 5 #x0000FFFC)
    (emit-chk-reg 2 #x0000FFFF)
    (emit-chk-reg 3 #x00000300)
    (emit-chk-reg 12 0)
    (emit-orr-lsl 12 5 2 16)                ; r12 = (TIMER1 << 16) | TIMER0 = #xFFFFFFFC
    (emit-str 12 11 #x28)                   ; p9-log[0x28] = #xFFFFFFFC
    (emit-chk-reg 12 tmr-summary)

    ;; 9b) Hardware SHA-224 (#x1000A000, mode 1, OUT_BE, IRQ9 #21) over 64-byte FCRAM message
    (emit-lit 4 #x1000A000)                 ; r4 = ARM9 SHA base
    (emit-mov 1 #x1D)                       ; INIT | IRQ_EN | OUT_BE | MODE=1 (SHA-224)
    (emit-str 1 4 #x00)
    (emit-mov-reg 2 9)                      ; r2 = sha-msg cursor
    (emit-mov 3 16)                         ; r3 = 16 words (64 bytes)
    (let ((sha-feed *emit-pc*))
      (declare (type u32 sha-feed))
      (emit-ldr-post 1 2 4)
      (emit-str 1 4 #x80)                   ; SHA_INFIFO
      (emit-sub-imm 3 3 1)
      (emit-cmp-imm 3 0)
      (emit-bne sha-feed))
    (emit-mov 1 #x1E)                       ; FINAL | IRQ_EN | OUT_BE | MODE=1 -> IRQ9 #21
    (emit-str 1 4 #x00)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00200000 (bit 21)
    (emit-str 3 11 #x2C)                    ; p9-log[0x2C] = #x00200000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #21
    (emit-chk-reg 3 #x00200000)
    ;; Store all 7 SHA-224 digest words H0..H6 to sha-out (#x20008100), keep H0 in r5, verify on-CPU
    (emit-lit 2 sha-out)
    (emit-ldr 5 4 #x40) (emit-str 5 2 #x00) (emit-chk-reg 5 sha-h0)
    (emit-ldr 3 4 #x44) (emit-str 3 2 #x04) (emit-chk-reg 3 sha-h1)
    (emit-ldr 3 4 #x48) (emit-str 3 2 #x08) (emit-chk-reg 3 sha-h2)
    (emit-ldr 3 4 #x4C) (emit-str 3 2 #x0C) (emit-chk-reg 3 sha-h3)
    (emit-ldr 3 4 #x50) (emit-str 3 2 #x10) (emit-chk-reg 3 sha-h4)
    (emit-ldr 3 4 #x54) (emit-str 3 2 #x14) (emit-chk-reg 3 sha-h5)
    (emit-ldr 3 4 #x58) (emit-str 3 2 #x18) (emit-chk-reg 3 sha-h6)

    ;; 9c) Fold reply_digest = H0 (r5) ^ crit_cnt (r6) ^ crit_sum (r7) = #x9F190AD4
    (emit-eor 5 5 6)
    (emit-eor 5 5 7)
    (emit-str 5 11 #x30)                    ; p9-log[0x30] = reply_digest (#x9F190AD4)
    (emit-chk-reg 5 reply-digest)
    (emit-str 8 11 #x34)                    ; p9-log[0x34] = Process9 on-CPU diff (0)

    ;; 9d) Reply (result=r8, reply_digest=r5, tmr_summary=r12) over PXI9->11 + GIC SPI #x50
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 5 4 #x08)                     ; PXI_SEND9 word 1 = reply_digest (#x9F190AD4)
    (emit-str 12 4 #x08)                    ; PXI_SEND9 word 2 = tmr_summary (#xFFFFFFFC)
    (emit-lit 1 #xA0009900)                 ; IRQ_EN | trigger ARM11 SPI #x50 | sync #x99
    (emit-str 1 4 #x00)                     ; PXI_SYNC9 -> wakes ARM11 Core 0 SVC #0x32
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x500))
      (error "ARM9 Process9 overflow"))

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
    (dotimes (i 4000) (lle-step))

    ;; 12) Verify all 5 CPUs executed live code and parked cleanly (4x ARM11 User #x10, ARM9 SVC #x13)
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park)
    (check-eq 4  (arm-pc *arm11-1*) a11-park)
    (check-eq 5  (arm-pc *arm11-2*) a11-park)
    (check-eq 6  (arm-pc *arm11-3*) a11-park)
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

    ;; 13) Verify ARM11 Kernel HIVECS SVC (#x32, #x2B, #x21) Telemetry
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000032) ; SVC #0x32
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) #x00000010) ; SPSR_svc User mode
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) #x00000013) ; CPSR SVC mode
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) pxi-handle) ; pxi handle
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) #x00000050) ; PXI_SYNC9 SPI #x50
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) #x00000099) ; PXI_SYNC11 byte #x99
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) #x00000000) ; Process9 result == 0
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) reply-digest)
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) tmr-summary)
    (dotimes (c 4)
      (let ((off (* c 4)))
        (declare (type u32 off))
        (check-eq (+ 27 (* c 2)) (lle-phys-read32 0 (+ kern-log #x30 off)) #x0000002B) ; SVC #0x2B
        (check-eq (+ 28 (* c 2)) (lle-phys-read32 0 (+ kern-log #x40 off)) #x00000021))) ; SVC #0x21

    ;; 14) Verify Shared Contended Kernel-Arbitrated Mutex & QueryMemory Counters
    (check-eq 35 (lle-phys-read32 0 (+ shared #x00)) 0)            ; arb_mutex released
    (check-eq 36 (lle-phys-read32 0 (+ shared #x04)) 32)           ; crit_cnt == 4 x 8 = 32
    (check-eq 37 (lle-phys-read32 0 (+ shared #x08)) 80)           ; crit_sum == 8*(1+2+3+4) = 80
    (check-eq 38 (lle-phys-read32 0 (+ shared #x0C)) 4)            ; crit_done == 4
    (check-eq 39 (lle-phys-read32 0 (+ shared #x10)) 32)           ; kern_lock_cnt == 32
    (check-eq 40 (lle-phys-read32 0 (+ shared #x14)) 32)           ; kern_unlock_cnt == 32
    (check-eq 41 (lle-phys-read32 0 (+ shared #x18)) 12)           ; kern_qmem_cnt == 4 x 3 = 12

    ;; 15) Verify Per-Core Userland Telemetry & Distinct TPIDRURO TLS Pointers (Cores 0..3)
    (dotimes (c 4)
      (let ((base    (+ user-log (* c #x40)))
            (exp-tls (+ tls-base (* c #x100))))
        (declare (type u32 base exp-tls))
        (check-eq (+ 42 (* c 8)) (lle-phys-read32 0 (+ base #x00)) c)
        (check-eq (+ 43 (* c 8)) (lle-phys-read32 0 (+ base #x04)) #x10)
        (check-eq (+ 44 (* c 8)) (lle-phys-read32 0 (+ base #x08)) exp-tls)
        (check-eq (+ 45 (* c 8)) (lle-phys-read32 0 (+ base #x0C)) 3)
        (check-eq (+ 46 (* c 8)) (lle-phys-read32 0 (+ base #x10)) 1)
        (check-eq (+ 47 (* c 8)) (lle-phys-read32 0 (+ base #x14)) #x00001000)
        (check-eq (+ 48 (* c 8)) (lle-phys-read32 0 (+ base #x20)) #x10)
        (check-eq (+ 49 (* c 8)) (lle-phys-read32 0 (+ base #x24)) 0)))
    (check-eq 74 (lle-phys-read32 0 (+ user-log #x18)) reply-digest)
    (check-eq 75 (lle-phys-read32 0 (+ user-log #x1C)) tmr-summary)

    ;; 16) Verify ARM9 Process9 Telemetry, TIMER0->1 Cascade, & 7-Word Hardware SHA-224 Digest
    (check-eq 76 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)   ; PXI_SYNC11 IRQ9 #12
    (check-eq 77 (lle-phys-read32 1 (+ p9-log #x04)) #x000000B9)   ; PXI_SYNC9 byte #xB9
    (check-eq 78 (lle-phys-read32 1 (+ p9-log #x08)) #x00090080)   ; IPC header
    (check-eq 79 (lle-phys-read32 1 (+ p9-log #x0C)) 32)           ; crit_cnt
    (check-eq 80 (lle-phys-read32 1 (+ p9-log #x10)) 80)           ; crit_sum
    (check-eq 81 (lle-phys-read32 1 (+ p9-log #x14)) sha-msg)      ; sha-msg
    (check-eq 82 (lle-phys-read32 1 (+ p9-log #x18)) #x0000FFFC)   ; TIMER0 after 21 wraps
    (check-eq 83 (lle-phys-read32 1 (+ p9-log #x1C)) #x0000FFFF)   ; TIMER1 after 10 cascade wraps
    (check-eq 84 (lle-phys-read32 1 (+ p9-log #x20)) #x00000300)   ; IRQ9_IF = bit 8 | bit 9
    (check-eq 85 (lle-phys-read32 1 (+ p9-log #x24)) #x00000000)   ; post-W1C IRQ9_IF == 0
    (check-eq 86 (lle-phys-read32 1 (+ p9-log #x28)) tmr-summary)  ; #xFFFFFFFC
    (check-eq 87 (lle-phys-read32 1 (+ p9-log #x2C)) #x00200000)   ; SHA-224 IRQ9 #21
    (check-eq 88 (lle-phys-read32 1 (+ p9-log #x30)) reply-digest) ; H0 ^ 32 ^ 80 = #x9F190AD4
    (check-eq 89 (lle-phys-read32 1 (+ p9-log #x34)) #x00000000)   ; Process9 on-CPU diff == 0
    ;; Verify all 7 hardware SHA-224 digest words in FCRAM (#x20008100..#x20008118)
    (check-eq 90 (lle-phys-read32 0 (+ sha-out #x00)) sha-h0)
    (check-eq 91 (lle-phys-read32 0 (+ sha-out #x04)) sha-h1)
    (check-eq 92 (lle-phys-read32 0 (+ sha-out #x08)) sha-h2)
    (check-eq 93 (lle-phys-read32 0 (+ sha-out #x0C)) sha-h3)
    (check-eq 94 (lle-phys-read32 0 (+ sha-out #x10)) sha-h4)
    (check-eq 95 (lle-phys-read32 0 (+ sha-out #x14)) sha-h5)
    (check-eq 96 (lle-phys-read32 0 (+ sha-out #x18)) sha-h6)

    ;; 17) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 97  *lle-fault* 0)
    (check-eq 98  (arm-irq-line *arm11-0*) 0)
    (check-eq 99  (arm-irq-line *arm11-1*) 0)
    (check-eq 100 (arm-irq-line *arm11-2*) 0)
    (check-eq 101 (arm-irq-line *arm11-3*) 0)
    (check-eq 102 (arm-irq-line *arm9*)    0)
    (check-eq 103 (lle-phys-read32 1 #x10001004) 0)                 ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 104 c) (lle-phys-read32 0 #x17E0010C) 1023))    ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 108 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-arb-querymem-process9-tmr01-sha224-batch119)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_arb_querymem_process9_tmr01_sha224_batch119 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_arb_querymem_process9_tmr01_sha224_batch119: PASS")
  nil)

(main)
