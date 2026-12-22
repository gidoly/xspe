;;;; live_native_firm_quad_arm11_svc_sgi_process9_ndma_batch114.lisp - 3DS (CTR) LLE Batch 114:
;;;;   Live NATIVE_FIRM Quad-ARM11 Multi-Core Userland Threading (SVC Event +
;;;;   Cross-Core GIC SGI Wakeup + TPIDRURO TLS + LDREX/STREX Mutex) +
;;;;   ARM9 Process9 NDMA0/CTRCARD PXI:
;;;;   1) Quad-ARM11 (*arm11-0*..*arm11-3*) NATIVE_FIRM Kernel Init (SVC #xD3 -> User #x10):
;;;;      - All 4 cores configure shared ARMv6 VMSA L1/L2 MMU (AXI WRAM AP=3 User+Kernel;
;;;;        FCRAM, PXI11, GIC, and HIVECS VA #xFFFF0000 -> PA #x1FFF4000 all AP=1
;;;;        Kernel-only) + SCTLR M=1, V=1 (HIVECS).
;;;;      - Each core reads MPIDR (c0,c0,5), sets disjoint SP_svc (#x1FFF0800 + (c+1)*#x200),
;;;;        sets distinct per-core TPIDRURO (c13,c0,3 = #x1FF83000 + c*#x100), records
;;;;        core_id at [TLS+#x00], enables PXI11 on Core 0, drops to User mode (#xD0,
;;;;        CPSR[4:0]=#x10) with disjoint SP_usr (#x1FF83800 + (c+1)*#x100), and enters
;;;;        userland (#x1FF81000).
;;;;   2) Quad-ARM11 Userland Threads + HIVECS Kernel SVC (#x32, #x24, #x18) + GIC SGI #2:
;;;;      - All 4 userland threads verify CPSR[4:0]==#x10 and distinct TPIDRURO TLS base.
;;;;      - Cores 1..3 call SVC #0x24 (WaitSynchronization1 on shared kernel event #x000E0001):
;;;;        Kernel atomically increments waiters_ready and parks Cores 1..3 in WFI waiting
;;;;        for GIC SGI #2.
;;;;      - Core 0 writes a 3DS IPC pxi:card request into [TLS+#x80] and calls SVC #0x32:
;;;;        Kernel forwards over PXI11->9 + PXI_SYNC11 (IRQ9 #12, sync #xB4) and waits in
;;;;        WFI for ARM9 Process9 reply (GIC SPI #x50, sync #x94).
;;;;      - Core 0 userland verifies reply digest (#x5BBAFBB6), publishes it to shared
;;;;        userland memory, and calls SVC #0x18 (SignalEvent): Kernel waits for
;;;;        waiters_ready==3, sets event_signaled=1, and broadcasts GIC SGI #2
;;;;        (GICD_SGIR = #x000E0002) to Cores 1..3.
;;;;      - Cores 1..3 wake on SGI #2, ack GICC_IAR/EOIR (#x00000002), return to User mode
;;;;        (#x10), verify event_signaled==1 and shared_digest==#x5BBAFBB6, and all 4
;;;;        userland threads increment a contended LDREX/STREX userland mutex counter
;;;;        (4 cores x 8 iters -> user_cnt==32, user_sum==80, user_done==4), then park
;;;;        cleanly in User mode (#x10).
;;;;   3) ARM9 Process9 (NDMA0 Block Copy + NTRCARD/CTRCARD Chip ID + PXI9->11):
;;;;      - Wakes from WFI on PXI_SYNC11 (IRQ9 #12), runs live NDMA0 (#x10002004) 8-word
;;;;        immediate FCRAM block copy (#x20008000 -> #x20008100, IRQ9 #0), reads NTRCARD
;;;;        (#x10004000, IRQ9 #23) and CTRCARD (#x10164000) Chip ID (#xC2FA1140), computes
;;;;        XOR digest (ndma_xor ^ chip_id ^ req_token = #x5BBAFBB6), and replies over
;;;;        PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x94).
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

(defun emit-dmb ()
  (emit-mov 0 0)
  (emit-mcr-p15 0 7 10 5)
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

;;; ---- Main Batch 114 Live Execution Test ----------------------------------

(defun test-live-native-firm-quad-arm11-svc-sgi-process9-ndma-batch114 ()
  (lle-reset)
  (let ((u0          *lle-unmapped*)
        (insns11-0   *lle-insns*)
        (insns9-0    *lle-arm9-insns*)
        ;; VMSA Page Tables (FCRAM, shared by all 4 ARM11 cores)
        (ttbr0       #x20000000)
        (l2-vec      #x20004000)
        ;; FCRAM buffers (AP=1 Kernel-only on ARM11, direct on ARM9)
        (ndma-src    #x20008000)            ; 8-word NDMA0 source block
        (ndma-dst    #x20008100)            ; 8-word NDMA0 destination block
        (rom-stage   #x20010000)            ; 1024B test Gamecard ROM
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern    #x1FF80000)            ; Shared Quad-ARM11 NATIVE_FIRM kernel init
        (a11-user    #x1FF81000)            ; Shared Quad-ARM11 userland threads (#x10)
        (kern-log    #x1FF82000)            ; Kernel SVC telemetry log
        (shared      #x1FF82400)            ; Shared Kernel/Userland sync & mutex block
        (user-log    #x1FF82800)            ; Per-core userland telemetry (#x40B x 4)
        (tls-base    #x1FF83000)            ; Per-core TPIDRURO TLS (#x100B x 4)
        (user-sp0    #x1FF83800)            ; Per-core SP_usr base (+ (core+1)*#x100)
        (svc-sp0     #x1FFF0800)            ; Per-core SP_svc base (+ (core+1)*#x200)
        (hivecs-pa   #x1FFF4000)            ; PA backing HIVECS VA #xFFFF0000 (AP=1)
        ;; ARM946E-S Process9 layout
        (p9-entry    #x08000000)            ; Process9 PXI service entry
        (p9-log      #x08002000)            ; Process9 telemetry log
        ;; Python-verified NDMA0 + CTRCARD/NTRCARD digest constants:
        ;;   ndma_src[0..7] = #x1140A001, #x2241B002, #x3342C003, #x4443D004,
        ;;                    #x5544E005, #x6645F006, #x77461007, #x88472008
        ;;   ndma_xor       = #x88002008
        ;;   chip_id        = #xC2FA1140
        ;;   req_token      = #x1140CAFE
        ;;   digest         = ndma_xor ^ chip_id ^ req_token = #x5BBAFBB6
        (req-token   #x1140CAFE)
        (chip-id     #xC2FA1140)
        (ndma-xor    #x88002008)
        (card-digest #x5BBAFBB6)
        (evt-handle  #x000E0001)
        (pxi-handle  #x00030002)
        ;; Assembly-time park PCs
        (a11-park    0)
        (a9-park     0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec ndma-src ndma-dst rom-stage a11-kern a11-user
                   kern-log shared user-log tls-base user-sp0 svc-sp0 hivecs-pa
                   p9-entry p9-log req-token chip-id ndma-xor card-digest
                   evt-handle pxi-handle a11-park a9-park))

    ;; 1) Configure Quad-ARM11 MPCore GIC interrupts:
    ;;    - Core 0: GIC SPI #x50 (PXI_SYNC9 from ARM9 Process9)
    ;;    - Cores 1..3: GIC SGI #2 (SignalEvent broadcast from Core 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id 2 1)
    (gic-enable-core-id 2 2)
    (gic-enable-core-id 2 3)

    ;; 2) Configure ARM9 IRQ9 controller: clear IF, enable #0 (NDMA0), #12 (PXI_SYNC11), #23 (NTRCARD)
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (logior (ash 1 0) (ash 1 12) (ash 1 23)))
    ;; Pre-enable PXI9 FIFO + PXI_SYNC9 IRQ_EN so ARM11 PXI_SYNC11 wakes WFI-halted ARM9 Process9
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, NDMA dst, logs, shared sync block, and per-core TLS pages
    (lle-zero-range ttbr0 #x5000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ shared   (* i 4)) 0)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log   (* i 4)) 0))
    (dotimes (i 256)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))
    (dotimes (i 8)
      (lle-phys-write32 0 (+ ndma-dst (* i 4)) 0))

    ;; 4) Seed NDMA0 8-word source block in FCRAM and stage Gamecard ROM + Chip ID
    (lle-phys-write32 0 (+ ndma-src #x00) #x1140A001)
    (lle-phys-write32 0 (+ ndma-src #x04) #x2241B002)
    (lle-phys-write32 0 (+ ndma-src #x08) #x3342C003)
    (lle-phys-write32 0 (+ ndma-src #x0C) #x4443D004)
    (lle-phys-write32 0 (+ ndma-src #x10) #x5544E005)
    (lle-phys-write32 0 (+ ndma-src #x14) #x6645F006)
    (lle-phys-write32 0 (+ ndma-src #x18) #x77461007)
    (lle-phys-write32 0 (+ ndma-src #x1C) #x88472008)

    (dotimes (i 256)
      (lle-phys-write32 0 (+ rom-stage (* i 4)) 0))
    (lle-phys-write32 0 (+ rom-stage #x000) #x114CA001)
    (lle-phys-write32 0 (+ rom-stage #x004) #x114CA002)
    (card-load-rom rom-stage #x400 1)
    (card-set-chip-id chip-id)

    ;; 5) Build shared ARM11 VMSA L1 + L2 Page Tables (Domain 0 Client):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC): AP=1 Kernel-only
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
    (emit-w #xE92D4FFE)                     ; STMFD sp!, {r1-r11, lr} (per-core SP_svc)
    (emit-w #xE51E1004)                     ; LDR r1, [lr, #-4] -> SVC opcode
    (emit-and-imm 1 1 #xFF)                 ; r1 = SVC number (#x32, #x24, #x18)
    (emit-mrs-spsr 2)                       ; r2 = SPSR_svc
    (emit-mrs-cpsr 3)
    (emit-and-imm 3 3 #x1F)                 ; r3 = #x13 (SVC mode)
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)                  ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 1 #x32)
    (emit-beq (+ hivecs-pa #x90))           ; SVC #0x32 -> SendSyncRequest (pxi:card)
    (emit-cmp-imm 1 #x24)
    (emit-beq (+ hivecs-pa #x180))          ; SVC #0x24 -> WaitSynchronization1 (SGI #2)
    (emit-cmp-imm 1 #x18)
    (emit-beq (+ hivecs-pa #x240))          ; SVC #0x18 -> SignalEvent (GICD_SGIR -> Cores 1..3)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x90))
      (error "SVC dispatcher overflow"))

    ;; SVC #0x32 Handler at PA #x1FFF4090 (VA #xFFFF0090): SendSyncRequest (pxi:card -> ARM9)
    (setq *emit-pc* (+ hivecs-pa #x90))
    (emit-str 1 11 #x00)                    ; kern-log[0x00] = #x32
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; kern-log[0x04] = SPSR_svc mode (#x10 User)
    (emit-str 3 11 #x08)                    ; kern-log[0x08] = CPSR mode (#x13 SVC)
    (emit-str 0 11 #x0C)                    ; kern-log[0x0C] = pxi:card handle (#x00030002)
    ;; Read userland IPC cmdbuf from [TPIDRURO + #x80] and forward over PXI11->9
    (emit-ldr 6 5 #x80)                     ; cmdbuf[0] = #x00070080 (pxi:card header)
    (emit-ldr 7 5 #x84)                     ; cmdbuf[1] = #x1140CAFE (req_token)
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-str 6 4 #x08)                     ; PXI_SEND11 word 0 = IPC header
    (emit-str 7 4 #x08)                     ; PXI_SEND11 word 1 = req_token
    (emit-lit 1 ndma-src)
    (emit-str 1 4 #x08)                     ; PXI_SEND11 word 2 = ndma-src (#x20008000)
    (emit-lit 1 ndma-dst)
    (emit-str 1 4 #x08)                     ; PXI_SEND11 word 3 = ndma-dst (#x20008100)
    (emit-lit 1 #xA000B400)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xB4
    (emit-str 1 4 #x00)                     ; PXI_SYNC11 -> wakes ARM9 Process9
    ;; Wait in WFI for ARM9 Process9 reply (PXI_SYNC9 -> GIC SPI #x50)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x10)                    ; kern-log[0x10] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x94
    (emit-str 2 11 #x14)                    ; kern-log[0x14] = #x94
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11 word 0 = Process9 result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11 word 1 = card-ndma-digest (#x5BBAFBB6)
    (emit-str 6 11 #x18)                    ; kern-log[0x18] = result (0)
    (emit-str 7 11 #x1C)                    ; kern-log[0x1C] = card-ndma-digest
    ;; Write reply into Core 0 userland TLS cmdbuf ([r5 + #x80])
    (emit-lit 1 #x000700C0)                 ; IPC reply header
    (emit-str 1 5 #x80)                     ; cmdbuf[0] = #x000700C0
    (emit-str 6 5 #x84)                     ; cmdbuf[1] = result (0)
    (emit-str 7 5 #x88)                     ; cmdbuf[2] = card-ndma-digest (#x5BBAFBB6)
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x180))
      (error "SVC #0x32 handler overflow"))

    ;; SVC #0x24 Handler at PA #x1FFF4180 (VA #xFFFF0180): WaitSynchronization1 (Cores 1..3)
    (setq *emit-pc* (+ hivecs-pa #x180))
    ;; Log per-core SVC #0x24 entry using r9 = core_id (1..3)
    (emit-add-imm 4 11 #x30)
    (emit-str-idx4 1 4 9)                   ; kern-log[0x30 + core*4] = #x24
    (emit-and-imm 2 2 #x1F)
    (emit-add-imm 4 11 #x40)
    (emit-str-idx4 2 4 9)                   ; kern-log[0x40 + core*4] = #x10 (User SPSR)
    (emit-add-imm 4 11 #x60)
    (emit-str-idx4 0 4 9)                   ; kern-log[0x60 + core*4] = evt-handle (#x000E0001)
    ;; Atomically increment waiters_ready at [shared + #x00] via LDREX/STREX
    (emit-lit 4 shared)
    (let ((w-inc *emit-pc*))
      (declare (type u32 w-inc))
      (emit-ldrex 6 4)
      (emit-add-imm 6 6 1)
      (emit-strex 7 6 4)
      (emit-cmp-imm 7 0)
      (emit-bne w-inc))
    (emit-dmb)
    ;; Park in WFI waiting for Core 0's GIC SGI #2 broadcast
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x00000002 (SGI #2 from CPU 0)
    (emit-add-imm 4 11 #x50)
    (emit-str-idx4 3 4 9)                   ; kern-log[0x50 + core*4] = #x00000002
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x00000002
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x240))
      (error "SVC #0x24 handler overflow"))

    ;; SVC #0x18 Handler at PA #x1FFF4240 (VA #xFFFF0240): SignalEvent (Core 0 -> SGI #2)
    (setq *emit-pc* (+ hivecs-pa #x240))
    (emit-str 1 11 #x20)                    ; kern-log[0x20] = #x18
    (emit-str 0 11 #x24)                    ; kern-log[0x24] = evt-handle (#x000E0001)
    ;; Wait until all 3 worker cores (Cores 1..3) have entered SVC #0x24
    (emit-lit 4 shared)
    (let ((wait3 *emit-pc*))
      (declare (type u32 wait3))
      (emit-ldr 6 4 #x00)
      (emit-cmp-imm 6 3)
      (emit-bne wait3))
    (emit-str 6 11 #x28)                    ; kern-log[0x28] = 3 (waiters_ready)
    ;; Mark event_signaled = 1 at [shared + #x04] and broadcast GIC SGI #2 to Cores 1..3
    (emit-mov 6 1)
    (emit-str 6 4 #x04)                     ; shared.event_signaled = 1
    (emit-dmb)
    (emit-lit 4 #x17E01000)                 ; r4 = GICD base
    (emit-lit 6 #x000E0002)                 ; filter=0, target=Cores 1..3 (#x0E), SGI #2
    (emit-str 6 11 #x2C)                    ; kern-log[0x2C] = #x000E0002
    (emit-str 6 4 #xF00)                    ; GICD_SGIR -> wakes Cores 1..3 from WFI!
    (emit-mov 0 0)                          ; SVC return code r0 = 0
    (emit-w #xE8BD4FFE)                     ; LDMFD sp!, {r1-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (back to User mode #x10)
    (when (> *emit-pc* (+ hivecs-pa #x340))
      (error "SVC #0x18 handler overflow"))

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

    ;; 8) Assemble Shared Quad-ARM11 Userland Threads at #x1FF81000 (lit #x1FF81400)
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x400))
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
    ;; Dispatch Core 0 (pxi:card + SignalEvent) vs Cores 1..3 (WaitSynchronization1)
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-user #x180))           ; Cores 1..3 -> worker-wait

    ;; --- Core 0 Userland Path ---
    ;; Write 3DS IPC command for pxi:card into [TLS + #x80]
    (emit-lit 2 #x00070080)
    (emit-str 2 4 #x80)                     ; cmdbuf[0] = #x00070080
    (emit-lit 2 req-token)
    (emit-str 2 4 #x84)                     ; cmdbuf[1] = #x1140CAFE
    (emit-lit 0 pxi-handle)                 ; r0 = pxi:card session handle (#x00030002)
    (emit-swi #x32)                         ; SVC #0x32 (SendSyncRequest)
    ;; Verify return r0 == 0, User mode #x10, and Process9 card/NDMA digest
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x10)                    ; user-log[0][0x10] = 0 (SVC return)
    (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x0C)                    ; user-log[0][0x0C] = #x10
    (emit-chk-reg 2 #x10)
    (emit-ldr 2 4 #x80)
    (emit-chk-reg 2 #x000700C0)
    (emit-ldr 2 4 #x84)
    (emit-chk-reg 2 0)
    (emit-ldr 3 4 #x88)                     ; r3 = card-ndma-digest (#x5BBAFBB6)
    (emit-str 3 11 #x14)                    ; user-log[0][0x14] = card-ndma-digest
    (emit-chk-reg 3 card-digest)
    ;; Publish card/NDMA digest to shared userland memory and wake Cores 1..3 via SVC #0x18
    (emit-str 3 9 #x08)                     ; shared.shared_digest = #x5BBAFBB6
    (emit-lit 0 evt-handle)                 ; r0 = event handle (#x000E0001)
    (emit-swi #x18)                         ; SVC #0x18 (SignalEvent -> GIC SGI #2)
    (emit-mov-reg 2 0)
    (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-chk-reg 2 #x10)
    (emit-b (+ a11-user #x240))             ; -> mutex-phase
    (when (> *emit-pc* (+ a11-user #x180))
      (error "ARM11 Core 0 userland overflow"))

    ;; --- Cores 1..3 Userland Path (worker-wait at a11-user + #x180) ---
    (setq *emit-pc* (+ a11-user #x180))
    (emit-lit 0 evt-handle)                 ; r0 = event handle (#x000E0001)
    (emit-swi #x24)                         ; SVC #0x24 (WaitSynchronization1 -> WFI -> SGI #2)
    ;; Verify return r0 == 0, User mode #x10, event_signaled == 1, and shared_digest
    (emit-mov-reg 2 0)
    (emit-str 2 11 #x10)                    ; user-log[c][0x10] = 0 (SVC return)
    (emit-chk-reg 2 0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x0C)                    ; user-log[c][0x0C] = #x10
    (emit-chk-reg 2 #x10)
    (emit-ldr 2 9 #x04)                     ; shared.event_signaled == 1
    (emit-chk-reg 2 1)
    (emit-ldr 3 9 #x08)                     ; shared.shared_digest == #x5BBAFBB6
    (emit-str 3 11 #x14)                    ; user-log[c][0x14] = card-ndma-digest
    (emit-chk-reg 3 card-digest)
    (when (> *emit-pc* (+ a11-user #x240))
      (error "ARM11 worker-wait overflow"))

    ;; --- All 4 Userland Threads (mutex-phase at a11-user + #x240): Contended LDREX/STREX ---
    (setq *emit-pc* (+ a11-user #x240))
    (emit-mov 6 8)                          ; r6 = 8 iterations per core
    (emit-add-imm 7 5 1)                    ; r7 = core_id + 1 (1..4)
    (emit-add-imm 10 9 #x0C)                ; r10 = &shared.user_mutex
    (let ((iter-pc *emit-pc*))
      (declare (type u32 iter-pc))
      (let ((lock-pc *emit-pc*))
        (declare (type u32 lock-pc))
        (emit-ldrex 0 10)
        (emit-cmp-imm 0 0)
        (emit-bne lock-pc)
        (emit-mov 2 1)
        (emit-strex 3 2 10)
        (emit-cmp-imm 3 0)
        (emit-bne lock-pc))
      (emit-ldr 0 9 #x10)                   ; shared.user_cnt += 1
      (emit-add-imm 0 0 1)
      (emit-str 0 9 #x10)
      (emit-ldr 0 9 #x14)                   ; shared.user_sum += (core_id + 1)
      (emit-add-reg 0 0 7)
      (emit-str 0 9 #x14)
      (emit-mov 0 0)
      (emit-str 0 10 #x00)                  ; release user_mutex = 0
      (emit-sub-imm 6 6 1)
      (emit-cmp-imm 6 0)
      (emit-bne iter-pc))
    ;; Atomically increment shared.user_done ([shared + #x18])
    (emit-add-imm 10 9 #x18)
    (let ((done-pc *emit-pc*))
      (declare (type u32 done-pc))
      (emit-ldrex 0 10)
      (emit-add-imm 0 0 1)
      (emit-strex 3 0 10)
      (emit-cmp-imm 3 0)
      (emit-bne done-pc))
    ;; Log final User mode (#x10) & per-core on-CPU diff (0), then park cleanly in User mode
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x18)                    ; user-log[c][0x18] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x1C)                    ; user-log[c][0x1C] = 0 (on-CPU diff)
    (setq a11-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x400))
      (error "ARM11 userland overflow"))

    ;; 9) Assemble ARM946E-S Process9 PXI Service at #x08000000 (literal pool #x08000400)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x400))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08002000)
    ;; Woken from WFI on PXI_SYNC11 (IRQ9 #12): ack IRQ9_IF, pop pxi:card request
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xB4
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xB4
    (emit-chk-reg 2 #xB4)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV9 word 0 = #x00070080
    (emit-str 2 11 #x08)                    ; p9-log[0x08] = #x00070080
    (emit-chk-reg 2 #x00070080)
    (emit-ldr 9 4 #x0C)                     ; r9 = req_token (#x1140CAFE)
    (emit-str 9 11 #x0C)                    ; p9-log[0x0C] = #x1140CAFE
    (emit-chk-reg 9 req-token)
    (emit-ldr 5 4 #x0C)                     ; r5 = ndma-src (#x20008000)
    (emit-str 5 11 #x10)                    ; p9-log[0x10] = #x20008000
    (emit-chk-reg 5 ndma-src)
    (emit-ldr 6 4 #x0C)                     ; r6 = ndma-dst (#x20008100)
    (emit-chk-reg 6 ndma-dst)

    ;; 9a) Live NDMA0 (#x10002000 / #x10002004): 8-word immediate FCRAM block copy + IRQ9 #0
    (emit-lit 4 #x10002000)                 ; r4 = NDMA base
    (emit-mov 1 1)
    (emit-str 1 4 #x00)                     ; NDMA_GCNT = 1 (global enable)
    (emit-str 5 4 #x04)                     ; NDMA0_SAD = ndma-src (#x20008000)
    (emit-str 6 4 #x08)                     ; NDMA0_DAD = ndma-dst (#x20008100)
    (emit-mov 1 8)
    (emit-str 1 4 #x0C)                     ; NDMA0_TCNT = 8 words
    (emit-str 1 4 #x10)                     ; NDMA0_WCNT = 8 words
    (emit-lit 1 #xD0000000)                 ; ENABLE | IRQ_EN | IMMEDIATE
    (emit-str 1 4 #x1C)                     ; NDMA0_CNT -> copies 8 words + raises IRQ9 #0
    ;; Verify & ack NDMA0 IRQ9 #0 and verify NDMA0_CNT bit 31 cleared (#x50000000)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00000001 (bit 0)
    (emit-str 3 11 #x14)                    ; p9-log[0x14] = #x00000001
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #0
    (emit-chk-reg 3 #x00000001)
    (emit-ldr 3 4 #x1C)                     ; NDMA0_CNT -> #x50000000
    (emit-str 3 11 #x18)                    ; p9-log[0x18] = #x50000000
    (emit-chk-reg 3 #x50000000)
    ;; Compute XOR across all 8 NDMA0-copied words in FCRAM [ndma-dst..ndma-dst+0x1C] -> r5
    (emit-mov 5 0)                          ; r5 = ndma_xor
    (emit-mov 7 8)                          ; r7 = 8 words
    (let ((xor-loop *emit-pc*))
      (declare (type u32 xor-loop))
      (emit-ldr-post 2 6 4)
      (emit-eor 5 5 2)
      (emit-sub-imm 7 7 1)
      (emit-cmp-imm 7 0)
      (emit-bne xor-loop))
    (emit-str 5 11 #x1C)                    ; p9-log[0x1C] = ndma_xor (#x88002008)
    (emit-chk-reg 5 ndma-xor)

    ;; 9b) Live NTRCARD (#x10004000, IRQ9 #23) & CTRCARD (#x10164000) Chip ID (#xC2FA1140)
    (emit-lit 4 #x10004000)                 ; r4 = NTRCARD base
    (emit-lit 1 #x0000C000)
    (emit-str 1 4 #x00)                     ; AUXSPICNT = EN | IRQ9 #23 EN
    (emit-mov 1 #x90)
    (emit-str 1 4 #x08)                     ; CMD_LO = #x90 (Chip ID)
    (emit-mov 1 0)
    (emit-str 1 4 #x0C)                     ; CMD_HI = 0
    (emit-lit 1 #x80000000)
    (emit-str 1 4 #x04)                     ; ROMCTRL START
    (emit-ldr 6 4 #x10)                     ; r6 = NTRCARD Chip ID (#xC2FA1140), fires IRQ9 #23
    (emit-str 6 11 #x20)                    ; p9-log[0x20] = #xC2FA1140
    (emit-chk-reg 6 chip-id)
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00800000 (bit 23)
    (emit-str 3 11 #x24)                    ; p9-log[0x24] = #x00800000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #23
    (emit-chk-reg 3 #x00800000)

    (emit-lit 4 #x10164000)                 ; r4 = CTRCARD base
    (emit-lit 1 #x82000000)
    (emit-str 1 4 #x20)                     ; CTRCARD_CMD0 = #x82000000 (Chip ID)
    (emit-mov 1 0)
    (emit-str 1 4 #x24)                     ; CTRCARD_CMD1 = 0
    (emit-lit 1 #x80000000)
    (emit-str 1 4 #x00)                     ; CTRCARD_CNT START
    (emit-ldr 3 4 #x30)                     ; r3 = CTRCARD_FIFO (#xC2FA1140)
    (emit-str 3 11 #x28)                    ; p9-log[0x28] = #xC2FA1140
    (emit-chk-reg 3 chip-id)

    ;; 9c) Compute card-ndma-digest = ndma_xor (r5) ^ chip_id (r6) ^ req_token (r9) -> r7
    (emit-eor 7 5 6)
    (emit-eor 7 7 9)
    (emit-str 7 11 #x2C)                    ; p9-log[0x2C] = card-ndma-digest (#x5BBAFBB6)
    (emit-chk-reg 7 card-digest)
    (emit-str 8 11 #x30)                    ; p9-log[0x30] = Process9 on-CPU diff (0)

    ;; 9d) Reply (result=r8, card-ndma-digest=r7) to ARM11 Core 0 over PXI9->11 + SPI #x50
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 7 4 #x08)                     ; PXI_SEND9 word 1 = card-ndma-digest (#x5BBAFBB6)
    (emit-lit 1 #xA0009400)                 ; IRQ_EN | trigger ARM11 SPI #x50 | sync #x94
    (emit-str 1 4 #x00)                     ; PXI_SYNC9 -> wakes ARM11 Core 0 SVC #0x32
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x400))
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

    ;; 11) Step live 5-CPU execution until all 5 CPUs finish and park cleanly
    (dotimes (i 5000) (lle-step))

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

    ;; 13) Verify ARM11 Kernel HIVECS SVC (#x32, #x18, #x24) & Cross-Core GIC SGI #2 Telemetry
    (check-eq 18 (lle-phys-read32 0 (+ kern-log #x00)) #x00000032) ; SVC #0x32
    (check-eq 19 (lle-phys-read32 0 (+ kern-log #x04)) #x00000010) ; SPSR_svc User mode
    (check-eq 20 (lle-phys-read32 0 (+ kern-log #x08)) #x00000013) ; CPSR SVC mode
    (check-eq 21 (lle-phys-read32 0 (+ kern-log #x0C)) pxi-handle) ; pxi:card handle
    (check-eq 22 (lle-phys-read32 0 (+ kern-log #x10)) #x00000050) ; PXI_SYNC9 SPI #x50
    (check-eq 23 (lle-phys-read32 0 (+ kern-log #x14)) #x00000094) ; PXI_SYNC11 byte #x94
    (check-eq 24 (lle-phys-read32 0 (+ kern-log #x18)) #x00000000) ; Process9 result == 0
    (check-eq 25 (lle-phys-read32 0 (+ kern-log #x1C)) card-digest)
    (check-eq 26 (lle-phys-read32 0 (+ kern-log #x20)) #x00000018) ; SVC #0x18 SignalEvent
    (check-eq 27 (lle-phys-read32 0 (+ kern-log #x24)) evt-handle) ; event handle
    (check-eq 28 (lle-phys-read32 0 (+ kern-log #x28)) #x00000003) ; waiters_ready == 3
    (check-eq 29 (lle-phys-read32 0 (+ kern-log #x2C)) #x000E0002) ; GICD_SGIR SGI #2 -> Cores 1..3
    (dotimes (i 3)
      (let* ((c   (+ i 1))
             (off (* c 4)))
        (declare (type u32 c off))
        (check-eq (+ 30 (* i 4)) (lle-phys-read32 0 (+ kern-log #x30 off)) #x00000024) ; SVC #0x24
        (check-eq (+ 31 (* i 4)) (lle-phys-read32 0 (+ kern-log #x40 off)) #x00000010) ; User SPSR
        (check-eq (+ 32 (* i 4)) (lle-phys-read32 0 (+ kern-log #x50 off)) #x00000002) ; GICC_IAR SGI #2
        (check-eq (+ 33 (* i 4)) (lle-phys-read32 0 (+ kern-log #x60 off)) evt-handle)))

    ;; 14) Verify Shared Sync & Contended LDREX/STREX Userland Mutex Results
    (check-eq 42 (lle-phys-read32 0 (+ shared #x00)) 3)            ; waiters_ready == 3
    (check-eq 43 (lle-phys-read32 0 (+ shared #x04)) 1)            ; event_signaled == 1
    (check-eq 44 (lle-phys-read32 0 (+ shared #x08)) card-digest)  ; shared_digest
    (check-eq 45 (lle-phys-read32 0 (+ shared #x0C)) 0)            ; user_mutex released
    (check-eq 46 (lle-phys-read32 0 (+ shared #x10)) 32)           ; user_cnt == 4 x 8 = 32
    (check-eq 47 (lle-phys-read32 0 (+ shared #x14)) 80)           ; user_sum == 8*(1+2+3+4) = 80
    (check-eq 48 (lle-phys-read32 0 (+ shared #x18)) 4)            ; user_done == 4

    ;; 15) Verify Per-Core Userland Telemetry & Distinct TPIDRURO TLS Pointers (Cores 0..3)
    (dotimes (c 4)
      (let ((base (+ user-log (* c #x40)))
            (exp-tls (+ tls-base (* c #x100))))
        (declare (type u32 base exp-tls))
        (check-eq (+ 49 (* c 8)) (lle-phys-read32 0 (+ base #x00)) c)
        (check-eq (+ 50 (* c 8)) (lle-phys-read32 0 (+ base #x04)) #x10)
        (check-eq (+ 51 (* c 8)) (lle-phys-read32 0 (+ base #x08)) exp-tls)
        (check-eq (+ 52 (* c 8)) (lle-phys-read32 0 (+ base #x0C)) #x10)
        (check-eq (+ 53 (* c 8)) (lle-phys-read32 0 (+ base #x10)) 0)
        (check-eq (+ 54 (* c 8)) (lle-phys-read32 0 (+ base #x14)) card-digest)
        (check-eq (+ 55 (* c 8)) (lle-phys-read32 0 (+ base #x18)) #x10)
        (check-eq (+ 56 (* c 8)) (lle-phys-read32 0 (+ base #x1C)) 0)))

    ;; 16) Verify ARM9 Process9 Telemetry, NDMA0 Copy in FCRAM, and NTRCARD/CTRCARD Chip ID
    (check-eq 81 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)   ; PXI_SYNC11 IRQ9 #12
    (check-eq 82 (lle-phys-read32 1 (+ p9-log #x04)) #x000000B4)   ; PXI_SYNC9 byte #xB4
    (check-eq 83 (lle-phys-read32 1 (+ p9-log #x08)) #x00070080)   ; IPC header
    (check-eq 84 (lle-phys-read32 1 (+ p9-log #x0C)) req-token)    ; req_token
    (check-eq 85 (lle-phys-read32 1 (+ p9-log #x10)) ndma-src)     ; ndma-src
    (check-eq 86 (lle-phys-read32 1 (+ p9-log #x14)) #x00000001)   ; NDMA0 IRQ9 #0
    (check-eq 87 (lle-phys-read32 1 (+ p9-log #x18)) #x50000000)   ; NDMA0_CNT bit 31 cleared
    (check-eq 88 (lle-phys-read32 1 (+ p9-log #x1C)) ndma-xor)     ; ndma_xor
    (check-eq 89 (lle-phys-read32 1 (+ p9-log #x20)) chip-id)      ; NTRCARD Chip ID
    (check-eq 90 (lle-phys-read32 1 (+ p9-log #x24)) #x00800000)   ; NTRCARD IRQ9 #23
    (check-eq 91 (lle-phys-read32 1 (+ p9-log #x28)) chip-id)      ; CTRCARD Chip ID
    (check-eq 92 (lle-phys-read32 1 (+ p9-log #x2C)) card-digest)  ; card-ndma-digest
    (check-eq 93 (lle-phys-read32 1 (+ p9-log #x30)) #x00000000)   ; Process9 on-CPU diff == 0
    ;; Verify exact 8-word NDMA0 block copy in FCRAM
    (check-eq 94  (lle-phys-read32 0 (+ ndma-dst #x00)) #x1140A001)
    (check-eq 95  (lle-phys-read32 0 (+ ndma-dst #x04)) #x2241B002)
    (check-eq 96  (lle-phys-read32 0 (+ ndma-dst #x08)) #x3342C003)
    (check-eq 97  (lle-phys-read32 0 (+ ndma-dst #x0C)) #x4443D004)
    (check-eq 98  (lle-phys-read32 0 (+ ndma-dst #x10)) #x5544E005)
    (check-eq 99  (lle-phys-read32 0 (+ ndma-dst #x14)) #x6645F006)
    (check-eq 100 (lle-phys-read32 0 (+ ndma-dst #x18)) #x77461007)
    (check-eq 101 (lle-phys-read32 0 (+ ndma-dst #x1C)) #x88472008)

    ;; 17) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 102 *lle-fault* 0)
    (check-eq 103 (arm-irq-line *arm11-0*) 0)
    (check-eq 104 (arm-irq-line *arm11-1*) 0)
    (check-eq 105 (arm-irq-line *arm11-2*) 0)
    (check-eq 106 (arm-irq-line *arm11-3*) 0)
    (check-eq 107 (arm-irq-line *arm9*)    0)
    (check-eq 108 (lle-phys-read32 1 #x10001004) 0)                ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 109 c) (lle-phys-read32 0 #x17E0010C) 1023))    ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 113 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-quad-arm11-svc-sgi-process9-ndma-batch114)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_quad_arm11_svc_sgi_process9_ndma_batch114 failed"))
  (say 0 "ctr_lle_live_native_firm_quad_arm11_svc_sgi_process9_ndma_batch114: PASS")
  nil)

(main)
