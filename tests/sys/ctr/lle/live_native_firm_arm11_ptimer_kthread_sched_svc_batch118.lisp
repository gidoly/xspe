;;;; live_native_firm_arm11_ptimer_kthread_sched_svc_batch118.lisp - 3DS (CTR) LLE Batch 118:
;;;;   Live NATIVE_FIRM ARM11 Userland Two-Thread Context Switch via SVC #0x0A (SleepThread) +
;;;;   MPCore Private Timer (PPI #x1D) Quantum Wakeup + VFPv2/GPR/TLS/SP Preservation +
;;;;   SVC #0x09 (ExitThread) + ARM9 Process9 PXI Confirmation:
;;;;   1) Two Userland Threads (Thread A & Thread B) Scheduled on ARM11 Core 0:
;;;;      - Kernel initializes two Thread Control Blocks (TCB A & TCB B) in AXI WRAM with
;;;;        separate User stacks (SP_usr: #x1FF83800 vs #x1FF83A00), distinct TPIDRURO TLS
;;;;        bases (#x1FF83000 vs #x1FF83100), distinct live GPR canaries (r4..r7), distinct
;;;;        LR_usr canaries, and distinct VFPv2 s0..s1 registers (12.5f/3.75f vs 25.0f/6.25f).
;;;;      - SVC #0x0A (SleepThread(0)) in HIVECS saves outgoing thread's r0..r12, SP_usr,
;;;;        LR_usr, PC (lr_svc), SPSR_svc, TPIDRURO, and VFPv2 s0..s1 into its TCB, runs a
;;;;        live MPCore Private Timer (PPI #x1D) quantum wakeup (WFI + GIC ack/EOI), switches
;;;;        to the other thread's TCB, restores all state, and returns to User Mode (#x10)
;;;;        via MOVS pc, lr.
;;;;      - Both Thread A and Thread B perform 3 cooperative yields each (6 context switches
;;;;        and 6 Private Timer PPI #x1D wakeups total), verifying zero clobbering of r4..r7,
;;;;        SP_usr, stack canary, LR_usr, TPIDRURO, and VFPv2 s0..s1 across every switch,
;;;;        then execute live User-mode VFPv2 VADD.F32 and exit via SVC #0x09 (ExitThread).
;;;;   2) ARM9 Process9 PXI Confirmation & Clean Final Hardware State:
;;;;      - Once both threads exit (exit_mask == 3), Core 0 kernel computes the scheduler
;;;;        summary digest (#x00468806) over switch_cnt (6), ptimer_cnt (6), and both
;;;;        threads' preserved GPR+VFP checksums, sends it over PXI11->9 + PXI_SYNC11
;;;;        (IRQ9 #12, sync #xB8) to ARM9 Process9, and receives the verified reply
;;;;        (#xA5E3891E) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50, sync #x98).
;;;;      - Both CPUs parked cleanly (SVC Mode #x13), *lle-fault* == 0, arm-irq-line == 0,
;;;;        IRQ9_IF == 0, GICC_IAR == 1023, *lle-unmapped* == u0.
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

;;; ---- A32 & VFPv2 Emitters ------------------------------------------------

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

(defun emit-mov-lsl (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00000
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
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

(defun emit-eor-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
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

(defun emit-msr-spsr-cxsf (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE16FF000 (logand rm #xF)))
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

(defun emit-vmsr-fpexc (rt)
  (declare (type u32 rt))
  (emit-w (logior #xEEE80A10 (ash (logand rt #xF) 12)))
  nil)

(defun emit-vmov-s-from-r (sn rt)
  (declare (type u32 sn rt))
  (emit-w (logior #xEE000A10
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand sn 1) 7)))
  nil)

(defun emit-vmov-r-from-s (rt sn)
  (declare (type u32 rt sn))
  (emit-w (logior #xEE100A10
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand sn 1) 7)))
  nil)

(defun emit-vadd-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-w (logior #xEE300A00
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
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

;;; ---- Reusable Userland Thread Body Emitter -------------------------------

(defun emit-user-thread (entry lit-base thr-log tls-base sp-init lr-init stack-canary
                         r4-exp r5-exp r6-exp r7-exp s0-exp s1-exp s2-exp chk-exp)
  (declare (type u32 entry lit-base thr-log tls-base sp-init lr-init stack-canary
                 r4-exp r5-exp r6-exp r7-exp s0-exp s1-exp s2-exp chk-exp))
  (setq *emit-arm9* 0 *emit-pc* entry *emit-lit* lit-base)
  ;; r4..r7, SP_usr, LR_usr, TPIDRURO, s0..s1 are pre-loaded from this thread's TCB!
  (emit-mov 8 0)                            ; r8 = on-CPU mismatch accumulator (must stay 0)
  (emit-mov 9 3)                            ; r9 = 3 cooperative yields
  (emit-lit 10 thr-log)                     ; r10 = thread telemetry log base
  ;; Verify initial TCB-restored User mode, SP_usr, LR_usr, TPIDRURO, r4..r7, s0..s1
  (emit-mrs-cpsr 2)
  (emit-and-imm 2 2 #x1F)
  (emit-str 2 10 #x08)                      ; thr-log[0x08] = #x10 (User mode)
  (emit-chk-reg 2 #x10)
  (emit-chk-reg 13 sp-init)
  (emit-chk-reg 14 lr-init)
  (emit-mrc-p15 2 13 0 3)                   ; r2 = TPIDRURO
  (emit-str 2 10 #x0C)                      ; thr-log[0x0C] = tls-base
  (emit-chk-reg 2 tls-base)
  (emit-chk-reg 4 r4-exp)
  (emit-chk-reg 5 r5-exp)
  (emit-chk-reg 6 r6-exp)
  (emit-chk-reg 7 r7-exp)
  (emit-vmov-r-from-s 2 0)
  (emit-chk-reg 2 s0-exp)
  (emit-vmov-r-from-s 2 1)
  (emit-chk-reg 2 s1-exp)
  ;; Push distinct stack canary onto this thread's User stack (SP_usr -= 4)
  (emit-lit 2 stack-canary)
  (emit-w #xE92D0004)                       ; STMFD sp!, {r2}
  ;; Perform 3 cooperative yields via SVC #0x0A (SleepThread(0))
  (let ((yield-loop *emit-pc*))
    (declare (type u32 yield-loop))
    (emit-mov 0 0)
    (emit-swi #x0A)                         ; SleepThread(0) -> kernel switches to other thread!
    ;; Verify full context preservation on return from every switch
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-chk-reg 2 #x10)
    (emit-chk-reg 13 (- sp-init 4))
    (emit-ldr 2 13 0)
    (emit-chk-reg 2 stack-canary)
    (emit-chk-reg 14 lr-init)
    (emit-mrc-p15 2 13 0 3)
    (emit-chk-reg 2 tls-base)
    (emit-chk-reg 4 r4-exp)
    (emit-chk-reg 5 r5-exp)
    (emit-chk-reg 6 r6-exp)
    (emit-chk-reg 7 r7-exp)
    (emit-vmov-r-from-s 2 0)
    (emit-chk-reg 2 s0-exp)
    (emit-vmov-r-from-s 2 1)
    (emit-chk-reg 2 s1-exp)
    ;; Increment thr-log[0x00] (yield_cnt -> reaches 3)
    (emit-ldr 2 10 #x00)
    (emit-add-imm 2 2 1)
    (emit-str 2 10 #x00)
    (emit-sub-imm 9 9 1)
    (emit-cmp-imm 9 0)
    (emit-bne yield-loop))
  ;; Pop stack canary and verify SP_usr restored to sp-init
  (emit-w #xE8BD0004)                       ; LDMFD sp!, {r2}
  (emit-chk-reg 2 stack-canary)
  (emit-chk-reg 13 sp-init)
  (emit-str 13 10 #x10)                     ; thr-log[0x10] = sp-init
  ;; Live User-mode VFPv2 VADD.F32 s2, s0, s1
  (emit-vadd-f32 2 0 1)
  (emit-vmov-r-from-s 2 2)
  (emit-str 2 10 #x14)                      ; thr-log[0x14] = s2-exp
  (emit-chk-reg 2 s2-exp)
  ;; Compute preserved GPR + VFPv2 checksum: r4 ^ r5 ^ r6 ^ r7 ^ s0 ^ s1 ^ s2
  (emit-eor 3 4 5)
  (emit-eor 3 3 6)
  (emit-eor 3 3 7)
  (emit-vmov-r-from-s 2 0) (emit-eor 3 3 2)
  (emit-vmov-r-from-s 2 1) (emit-eor 3 3 2)
  (emit-vmov-r-from-s 2 2) (emit-eor 3 3 2)
  (emit-str 3 10 #x04)                      ; thr-log[0x04] = chk-exp
  (emit-chk-reg 3 chk-exp)
  (emit-str 8 10 #x18)                      ; thr-log[0x18] = on-CPU diff (0)
  ;; Exit thread cleanly via SVC #0x09 (ExitThread)
  (emit-swi #x09)
  (when (> *emit-pc* lit-base)
    (error "User thread code overflow"))
  (when (> *emit-lit* (+ lit-base #x200))
    (error "User thread literal pool overflow"))
  nil)

;;; ---- Main Batch 118 Live Execution Test ----------------------------------

(defun test-live-native-firm-arm11-ptimer-kthread-sched-svc-batch118 ()
  (lle-reset)
  (let ((u0              *lle-unmapped*)
        (insns11-0       *lle-insns*)
        (insns9-0        *lle-arm9-insns*)
        ;; VMSA L1/L2 page tables in FCRAM (16 KiB aligned TTBR0)
        (ttbr0           #x20000000)
        (l2-vec          #x20004000)
        ;; Thread A & Thread B distinct GPR, VFPv2, TLS, Stack, LR canaries
        (r4-a            #xA1101104)
        (r5-a            #xA2202205)
        (r6-a            #xA3303306)
        (r7-a            #xA4404407)
        (s0-a            #x41480000)        ; 12.5f
        (s1-a            #x40700000)        ; 3.75f
        (s2-a            #x41820000)        ; 16.25f = 12.5f + 3.75f
        (chk-a           #x44FA4400)        ; r4..r7 ^ s0..s2
        (lr-a            #xAA11000E)
        (stk-can-a       #x57AC000A)
        (r4-b            #xB1105504)
        (r5-b            #xB2206605)
        (r6-b            #xB3307706)
        (r7-b            #xB4408807)
        (s0-b            #x41C80000)        ; 25.0f
        (s1-b            #x40C80000)        ; 6.25f
        (s2-b            #x41FA0000)        ; 31.25f = 25.0f + 6.25f
        (chk-b           #x44BACC00)        ; r4..r7 ^ s0..s2
        (lr-b            #xBB22000E)
        (stk-can-b       #x57AC000B)
        ;; Python-verified scheduler summary & ARM9 Process9 reply digests:
        ;;   sched_meta   = (6 << 16) | 6 = #x00060006
        ;;   sched_digest = #x44FA4400 ^ #x44BACC00 ^ #x00060006 = #x00468806
        ;;   reply_digest = #x00468806 ^ #xA5A50118 = #xA5E3891E
        (sched-digest    #x00468806)
        (reply-digest    #xA5E3891E)
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern        #x1FF80000)        ; NATIVE_FIRM kernel init & TCB setup
        (a11-kern-fin    #x1FF80400)        ; Post-exit scheduler digest & PXI finalize
        (a11-thread-a    #x1FF81000)        ; Thread A userland (Mode #x10)
        (a11-thread-b    #x1FF81800)        ; Thread B userland (Mode #x10)
        (kern-log        #x1FF82000)        ; Kernel PXI & finalize telemetry log
        (thr-a-log       #x1FF82400)        ; Thread A telemetry log
        (thr-b-log       #x1FF82800)        ; Thread B telemetry log
        (sched-state     #x1FF82C00)        ; Scheduler metadata (cur_tid, switch_cnt, exit_mask, ptimer_cnt...)
        (tcb-a           #x1FF82E00)        ; Thread A TCB (stride #x80)
        (tcb-b           #x1FF82E80)        ; Thread B TCB
        (tls-a           #x1FF83000)        ; Thread A TPIDRURO TLS base
        (tls-b           #x1FF83100)        ; Thread B TPIDRURO TLS base
        (usr-sp-a        #x1FF83800)        ; Thread A User stack top
        (usr-sp-b        #x1FF83A00)        ; Thread B User stack top
        (svc-sp0         #x1FFF0800)        ; Core 0 SVC stack top
        (hivecs-pa       #x1FFF4000)        ; PA backing HIVECS VA #xFFFF0000 (AP=1)
        ;; ARM946E-S Process9 layout
        (p9-entry        #x08000000)
        (p9-log          #x08001000)
        ;; Assembly-time park PCs
        (a11-park0       0)
        (a9-park         0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0 l2-vec
                   r4-a r5-a r6-a r7-a s0-a s1-a s2-a chk-a lr-a stk-can-a
                   r4-b r5-b r6-b r7-b s0-b s1-b s2-b chk-b lr-b stk-can-b
                   sched-digest reply-digest
                   a11-kern a11-kern-fin a11-thread-a a11-thread-b
                   kern-log thr-a-log thr-b-log sched-state tcb-a tcb-b
                   tls-a tls-b usr-sp-a usr-sp-b svc-sp0 hivecs-pa
                   p9-entry p9-log a11-park0 a9-park))

    ;; 1) Enable GIC PPI #x1D (29, MPCore Private Timer) and SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id 29 0)
    (gic-enable-core-id #x50 0)

    ;; 2) Configure ARM9 IRQ9 controller (#12 = PXI_SYNC11) & pre-enable PXI9 FIFO/SYNC
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000 (ash 1 12))
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, logs, scheduler metadata, TCBs, and TLS areas
    (lle-zero-range ttbr0 #x5000)
    (dotimes (i 64)
      (lle-phys-write32 0 (+ kern-log    (* i 4)) 0)
      (lle-phys-write32 0 (+ thr-a-log   (* i 4)) 0)
      (lle-phys-write32 0 (+ thr-b-log   (* i 4)) 0)
      (lle-phys-write32 0 (+ sched-state (* i 4)) 0)
      (lle-phys-write32 0 (+ tcb-a       (* i 4)) 0)
      (lle-phys-write32 0 (+ tls-a       (* i 4)) 0)
      (lle-phys-write32 0 (+ tls-b       (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log      (* i 4)) 0))

    ;; 4) Build ARM11 Core 0 VMSA L1/L2 Page Tables:
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (PXI11), #x17E (GIC + PTIMER): AP=1 Kernel-only
    ;;    - #xFFF -> l2-vec -> entry #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))

    ;; 5) Assemble NATIVE_FIRM ARM11 HIVECS Scheduler (SVC #0x0A + SVC #0x09) at PA #x1FFF4000
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #x600))
    (setq *emit-pc* (+ hivecs-pa #x08)) (emit-b (+ hivecs-pa #x040)) ; SVC -> #xFFFF0040

    ;; 5a) SVC Dispatcher at PA #x1FFF4040 (VA #xFFFF0040)
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D1FFF)                     ; STMFD sp!, {r0-r12}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4] -> SVC opcode
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-cmp-imm 4 #x0A)
    (emit-beq (+ hivecs-pa #x090))          ; SVC #0x0A -> SleepThread(0)
    (emit-cmp-imm 4 #x09)
    (emit-beq (+ hivecs-pa #x1E0))          ; SVC #0x09 -> ExitThread
    (emit-w #xE8BD1FFF)                     ; LDMIA sp!, {r0-r12}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x090))
      (error "SVC dispatcher overflow"))

    ;; 5b) SVC #0x0A (SleepThread + PTimer PPI #x1D Quantum + Full Context Switch) at +0x090
    (setq *emit-pc* (+ hivecs-pa #x090))
    (emit-lit 10 sched-state)               ; r10 = sched-state (#x1FF82C00)
    ;; Increment svc0a_cnt ([r10, #0x14]) and switch_cnt ([r10, #0x04])
    (emit-ldr 0 10 #x14)
    (emit-add-imm 0 0 1)
    (emit-str 0 10 #x14)
    (emit-ldr 0 10 #x04)
    (emit-add-imm 0 0 1)
    (emit-str 0 10 #x04)
    ;; Compute outgoing TCB pointer: r11 = tcb-a + (cur_tid << 7)
    (emit-ldr 0 10 #x00)
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)
    ;; Copy saved user r0..r12 from SP_svc into [r11 + 0x00 .. 0x30]
    (emit-w #xE8BD00FF)                     ; LDMIA sp!, {r0-r7}
    (emit-w #xE88B00FF)                     ; STMIA r11, {r0-r7}
    (emit-w #xE8BD001F)                     ; LDMIA sp!, {r0-r4} (r8..r12)
    (emit-add-imm 5 11 #x20)
    (emit-w #xE885001F)                     ; STMIA r5, {r0-r4}
    ;; Save outgoing SP_usr and LR_usr into [r11 + 0x34 .. 0x38]
    (emit-add-imm 5 11 #x34)
    (emit-w #xE8C56000)                     ; STMIA r5, {sp, lr}^
    ;; Save outgoing PC (lr_svc), SPSR_svc, TPIDRURO, and VFPv2 s0..s1
    (emit-str 14 11 #x3C)                   ; TCB.pc   = lr_svc
    (emit-mrs-spsr 0)
    (emit-str 0 11 #x40)                    ; TCB.spsr = SPSR_svc
    (emit-mrc-p15 0 13 0 3)
    (emit-str 0 11 #x44)                    ; TCB.tpidruro = TPIDRURO
    (emit-vmov-r-from-s 0 0)
    (emit-str 0 11 #x48)                    ; TCB.s0 = s0
    (emit-vmov-r-from-s 0 1)
    (emit-str 0 11 #x4C)                    ; TCB.s1 = s1
    ;; Live MPCore Private Timer (PPI #x1D) quantum wakeup + GIC ack/EOI
    (emit-lit 5 #x17E00600)                 ; r5 = PTIMER base
    (emit-lit 6 #x17E00100)                 ; r6 = GICC base
    (emit-mov 0 #x10)                       ; LOAD = 16 ticks
    (emit-str 0 5 #x00)                     ; PTIMER_LOAD
    (emit-mov 0 1)
    (emit-str 0 5 #x0C)                     ; PTIMER_ISR W1C clear
    (emit-mov 0 5)                          ; CTL = 5 (enable | IRQ, one-shot)
    (emit-str 0 5 #x08)                     ; PTIMER_CTL
    (emit-wfi)                              ; halt until PPI #x1D wakes Core 0
    (emit-ldr 4 6 #x0C)                     ; r4 = GICC_IAR (#x1D)
    (emit-mov 0 1)
    (emit-str 0 5 #x0C)                     ; PTIMER_ISR W1C clear
    (emit-mov 0 0)
    (emit-str 0 5 #x08)                     ; PTIMER_CTL = 0 (disable timer)
    (emit-str 4 6 #x10)                     ; GICC_EOIR = #x1D
    (emit-str 4 10 #x10)                    ; sched-state[0x10] = last_ptimer_iar (#x1D)
    (emit-ldr 0 10 #x0C)
    (emit-add-imm 0 0 1)
    (emit-str 0 10 #x0C)                    ; sched-state[0x0C] = ptimer_cnt (reaches 6)
    ;; Pick next runnable thread (cur_tid ^ 1)
    (emit-ldr 0 10 #x00)
    (emit-eor-imm 0 0 1)                    ; next_tid = cur_tid ^ 1
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)                ; r11 = next_tcb
    (emit-ldr 1 11 #x50)                    ; next_tcb.state
    (emit-cmp-imm 1 1)
    (emit-bne (+ hivecs-pa #x1B0))          ; if other exited, stay on cur_tid
    (emit-str 0 10 #x00)                    ; cur_tid = next_tid
    (emit-b (+ hivecs-pa #x260))            ; -> sched_restore_tcb
    (when (> *emit-pc* (+ hivecs-pa #x1B0))
      (error "SVC #0x0A handler overflow"))

    (setq *emit-pc* (+ hivecs-pa #x1B0))    ; keep_cur_tcb fallback
    (emit-ldr 0 10 #x00)
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)
    (emit-b (+ hivecs-pa #x260))            ; -> sched_restore_tcb
    (when (> *emit-pc* (+ hivecs-pa #x1E0))
      (error "SVC #0x0A fallback overflow"))

    ;; 5c) SVC #0x09 (ExitThread) at PA #x1FFF41E0 (VA #xFFFF01E0)
    (setq *emit-pc* (+ hivecs-pa #x1E0))
    (emit-add-imm 13 13 #x34)               ; discard pushed r0..r12 on SP_svc
    (emit-lit 10 sched-state)
    (emit-ldr 0 10 #x18)
    (emit-add-imm 0 0 1)
    (emit-str 0 10 #x18)                    ; svc09_cnt += 1 (reaches 2)
    (emit-ldr 0 10 #x00)                    ; r0 = cur_tid (0 or 1)
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)                ; r11 = cur_tcb
    (emit-mov 1 0)
    (emit-str 1 11 #x50)                    ; cur_tcb.state = 0 (exited)
    (emit-add-imm 1 0 1)                    ; bit = 1 (tid 0) or 2 (tid 1)
    (emit-ldr 2 10 #x08)                    ; exit_mask
    (emit-orr 2 2 1)
    (emit-str 2 10 #x08)                    ; exit_mask |= bit
    (emit-cmp-imm 2 3)                      ; both threads exited?
    (emit-beq (+ hivecs-pa #x240))          ; -> both_exited
    (emit-eor-imm 0 0 1)                    ; switch to remaining runnable thread
    (emit-str 0 10 #x00)                    ; cur_tid = other_tid
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)
    (emit-b (+ hivecs-pa #x260))            ; -> sched_restore_tcb
    (when (> *emit-pc* (+ hivecs-pa #x240))
      (error "SVC #0x09 handler overflow"))

    (setq *emit-pc* (+ hivecs-pa #x240))    ; both_exited -> jump to kernel finalize
    (emit-lit 0 a11-kern-fin)
    (emit-bx 0)
    (when (> *emit-pc* (+ hivecs-pa #x260))
      (error "SVC #0x09 finalize jump overflow"))

    ;; 5d) Common TCB Restore & Return to User Mode (#x10) at PA #x1FFF4260 (VA #xFFFF0260)
    ;;     Entry: r11 = target TCB pointer
    (setq *emit-pc* (+ hivecs-pa #x260))
    (emit-ldr 0 11 #x48)
    (emit-vmov-s-from-r 0 0)                ; restore VFPv2 s0
    (emit-ldr 0 11 #x4C)
    (emit-vmov-s-from-r 1 0)                ; restore VFPv2 s1
    (emit-ldr 0 11 #x44)
    (emit-mcr-p15 0 13 0 3)                 ; restore TPIDRURO
    (emit-ldr 0 11 #x40)
    (emit-msr-spsr-cxsf 0)                  ; restore SPSR_svc (User #xD0)
    (emit-ldr 14 11 #x3C)                   ; restore resume PC into lr_svc
    (emit-add-imm 5 11 #x34)
    (emit-w #xE8D56000)                     ; LDMIA r5, {sp, lr}^ (restore SP_usr & LR_usr)
    (emit-w #xE89B1FFF)                     ; LDMIA r11, {r0-r12} (base r11 captured before load)
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr (atomic CPSR:=SPSR + branch to PC)
    (when (> *emit-pc* (+ hivecs-pa #x600))
      (error "HIVECS restore overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS literal pool overflow"))

    ;; 6) Assemble NATIVE_FIRM ARM11 Core 0 Kernel Init at #x1FF80000 (lit pool #x1FF80300)
    (setq *emit-arm9* 0 *emit-pc* a11-kern *emit-lit* (+ a11-kern #x300))
    (emit-lit 13 svc-sp0)                   ; SP_svc = #x1FFF0800
    ;; Enable VMSA (TTBR0, DACR, TLBIALL, SCTLR M=1 V=1 HIVECS)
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
    ;; Enable VFPv2 for Privileged + User modes (CPACR CP10/CP11 full access + FPEXC.EN=1)
    (emit-lit 0 #x00F00000)
    (emit-mcr-p15 0 1 0 2)                  ; CPACR
    (emit-lit 0 #x40000000)
    (emit-vmsr-fpexc 0)                     ; FPEXC.EN = 1
    ;; Enable PXI11 FIFO + PXI_SYNC11 IRQ_EN
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)
    (emit-lit 0 #x80000000) (emit-str 0 4 #x00)
    ;; Initialize TCB A (#x1FF82E00) on-CPU
    (emit-lit 11 tcb-a)
    (emit-lit 0 r4-a)       (emit-str 0 11 #x10) ; r4
    (emit-lit 0 r5-a)       (emit-str 0 11 #x14) ; r5
    (emit-lit 0 r6-a)       (emit-str 0 11 #x18) ; r6
    (emit-lit 0 r7-a)       (emit-str 0 11 #x1C) ; r7
    (emit-lit 0 usr-sp-a)   (emit-str 0 11 #x34) ; SP_usr
    (emit-lit 0 lr-a)       (emit-str 0 11 #x38) ; LR_usr
    (emit-lit 0 a11-thread-a) (emit-str 0 11 #x3C) ; PC
    (emit-mov 0 #xD0)       (emit-str 0 11 #x40) ; SPSR (User #x10, I=1, F=1)
    (emit-lit 0 tls-a)      (emit-str 0 11 #x44) ; TPIDRURO
    (emit-lit 0 s0-a)       (emit-str 0 11 #x48) ; s0 (12.5f)
    (emit-lit 0 s1-a)       (emit-str 0 11 #x4C) ; s1 (3.75f)
    (emit-mov 0 1)          (emit-str 0 11 #x50) ; state = runnable
    ;; Initialize TCB B (#x1FF82E80) on-CPU
    (emit-lit 12 tcb-b)
    (emit-lit 0 r4-b)       (emit-str 0 12 #x10) ; r4
    (emit-lit 0 r5-b)       (emit-str 0 12 #x14) ; r5
    (emit-lit 0 r6-b)       (emit-str 0 12 #x18) ; r6
    (emit-lit 0 r7-b)       (emit-str 0 12 #x1C) ; r7
    (emit-lit 0 usr-sp-b)   (emit-str 0 12 #x34) ; SP_usr
    (emit-lit 0 lr-b)       (emit-str 0 12 #x38) ; LR_usr
    (emit-lit 0 a11-thread-b) (emit-str 0 12 #x3C) ; PC
    (emit-mov 0 #xD0)       (emit-str 0 12 #x40) ; SPSR (User #x10, I=1, F=1)
    (emit-lit 0 tls-b)      (emit-str 0 12 #x44) ; TPIDRURO
    (emit-lit 0 s0-b)       (emit-str 0 12 #x48) ; s0 (25.0f)
    (emit-lit 0 s1-b)       (emit-str 0 12 #x4C) ; s1 (6.25f)
    (emit-mov 0 1)          (emit-str 0 12 #x50) ; state = runnable
    ;; Record TCB pointers in sched-state and launch Thread A via HIVECS sched_restore_tcb!
    (emit-lit 10 sched-state)
    (emit-mov 0 0)          (emit-str 0 10 #x00) ; cur_tid = 0 (Thread A)
    (emit-str 11 10 #x1C)                        ; tcb_a_ptr
    (emit-str 12 10 #x20)                        ; tcb_b_ptr
    (emit-lit 0 #xFFFF0260)                      ; VA of sched_restore_tcb (r11 = tcb-a)
    (emit-bx 0)
    (when (> *emit-pc* (+ a11-kern #x300))
      (error "ARM11 kernel init code overflow"))
    (when (> *emit-lit* (+ a11-kern #x400))
      (error "ARM11 kernel init literal pool overflow"))

    ;; 7) Assemble Kernel Finalize (Scheduler Digest -> ARM9 Process9 PXI) at #x1FF80400
    (setq *emit-arm9* 0 *emit-pc* a11-kern-fin *emit-lit* (+ a11-kern-fin #x300))
    (emit-mov 8 0)                          ; r8 = kernel finalize on-CPU diff
    (emit-lit 10 sched-state)
    (emit-lit 11 kern-log)
    ;; Verify we are in SVC Mode (#x13)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x00)                    ; kern-log[0x00] = #x13
    (emit-chk-reg 2 #x13)
    ;; Compute sched_digest = chk_a ^ chk_b ^ ((switch_cnt << 16) | ptimer_cnt) ^ diff_a ^ diff_b
    (emit-ldr 2 10 #x04)                    ; switch_cnt (6)
    (emit-ldr 3 10 #x0C)                    ; ptimer_cnt (6)
    (emit-mov-lsl 2 2 16)
    (emit-orr 2 2 3)                        ; r2 = #x00060006
    (emit-lit 5 thr-a-log)
    (emit-ldr 6 5 #x04)                     ; chk_a (#x44FA4400)
    (emit-ldr 7 5 #x18)                     ; diff_a (0)
    (emit-eor 2 2 6)
    (emit-eor 2 2 7)
    (emit-lit 5 thr-b-log)
    (emit-ldr 6 5 #x04)                     ; chk_b (#x44BACC00)
    (emit-ldr 7 5 #x18)                     ; diff_b (0)
    (emit-eor 2 2 6)
    (emit-eor 2 2 7)                        ; r2 = sched_digest (#x00468806)
    (emit-str 2 11 #x04)                    ; kern-log[0x04] = sched_digest
    (emit-chk-reg 2 sched-digest)
    ;; Send (header=#x00080080, sched_digest) over PXI11->9 + PXI_SYNC11 (IRQ9 #12, sync #xB8)
    (emit-lit 4 #x10163000)                 ; r4 = PXI11 base
    (emit-lit 3 #x00080080)
    (emit-str 3 4 #x08)                     ; PXI_SEND11 word 0
    (emit-str 2 4 #x08)                     ; PXI_SEND11 word 1 = sched_digest
    (emit-lit 1 #xA000B800)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xB8
    (emit-str 1 4 #x00)                     ; PXI_SYNC11 -> wakes ARM9 Process9
    ;; Wait in WFI for ARM9 Process9 reply (PXI_SYNC9 -> GIC SPI #x50)
    (emit-wfi)
    (emit-lit 6 #x17E00100)                 ; r6 = GICC base
    (emit-ldr 3 6 #x0C)                     ; GICC_IAR -> #x50
    (emit-str 3 11 #x08)                    ; kern-log[0x08] = #x50
    (emit-str 3 6 #x10)                     ; GICC_EOIR = #x50
    (emit-chk-reg 3 #x50)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x98
    (emit-str 2 11 #x0C)                    ; kern-log[0x0C] = #x98
    (emit-chk-reg 2 #x98)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV11 word 0 = Process9 result (0)
    (emit-str 2 11 #x10)                    ; kern-log[0x10] = 0
    (emit-chk-reg 2 0)
    (emit-ldr 3 4 #x0C)                     ; PXI_RECV11 word 1 = reply_digest (#xA5E3891E)
    (emit-str 3 11 #x14)                    ; kern-log[0x14] = reply_digest
    (emit-chk-reg 3 reply-digest)
    (emit-str 8 11 #x18)                    ; kern-log[0x18] = kernel finalize diff (0)
    (setq a11-park0 *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-kern-fin #x300))
      (error "ARM11 kernel finalize code overflow"))
    (when (> *emit-lit* (+ a11-kern-fin #x400))
      (error "ARM11 kernel finalize literal pool overflow"))

    ;; 8) Assemble Userland Thread A (#x1FF81000) & Thread B (#x1FF81800)
    (emit-user-thread a11-thread-a (+ a11-thread-a #x400) thr-a-log tls-a usr-sp-a lr-a stk-can-a
                      r4-a r5-a r6-a r7-a s0-a s1-a s2-a chk-a)
    (emit-user-thread a11-thread-b (+ a11-thread-b #x400) thr-b-log tls-b usr-sp-b lr-b stk-can-b
                      r4-b r5-b r6-b r7-b s0-b s1-b s2-b chk-b)

    ;; 9) Assemble ARM946E-S Process9 PXI Confirmation at #x08000000 (lit pool #x08000400)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x400))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08001000)
    ;; Woken from WFI on PXI_SYNC11 (IRQ9 #12): ack IRQ9_IF, read sync & verify digest
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x00)                    ; p9-log[0x00] = #x00001000
    (emit-str 3 10 #x04)                    ; W1C ack IRQ9 #12
    (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC9 byte 0 -> #xB8
    (emit-str 2 11 #x04)                    ; p9-log[0x04] = #xB8
    (emit-chk-reg 2 #xB8)
    (emit-ldr 2 4 #x0C)                     ; PXI_RECV9 word 0 = #x00080080
    (emit-str 2 11 #x08)                    ; p9-log[0x08] = #x00080080
    (emit-chk-reg 2 #x00080080)
    (emit-ldr 6 4 #x0C)                     ; r6 = sched_digest (#x00468806)
    (emit-str 6 11 #x0C)                    ; p9-log[0x0C] = #x00468806
    (emit-chk-reg 6 sched-digest)
    ;; Compute reply_digest = sched_digest ^ #xA5A50118 = #xA5E3891E
    (emit-lit 2 #xA5A50118)
    (emit-eor 7 6 2)                        ; r7 = reply_digest (#xA5E3891E)
    (emit-str 7 11 #x10)                    ; p9-log[0x10] = #xA5E3891E
    (emit-chk-reg 7 reply-digest)
    (emit-str 8 11 #x14)                    ; p9-log[0x14] = Process9 on-CPU diff (0)
    ;; Send reply (result=r8, reply_digest=r7) over PXI9->11 + PXI_SYNC9 (GIC SPI #x50)
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 7 4 #x08)                     ; PXI_SEND9 word 1 = reply_digest (#xA5E3891E)
    (emit-lit 1 #xA0009800)                 ; IRQ_EN | trigger ARM11 SPI #x50 | sync #x98
    (emit-str 1 4 #x00)                     ; PXI_SYNC9 -> wakes ARM11 Core 0 finalize
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x400))
      (error "ARM9 Process9 code overflow"))
    (when (> *emit-lit* (+ p9-entry #x600))
      (error "ARM9 Process9 literal pool overflow"))

    ;; 10) Configure ARM11 Core 0 (SVC #xD3) and ARM9 (halted in WFI)
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (setq *bus-master* 0)

    ;; 11) Step live 2-CPU execution until both CPUs finish and park cleanly
    (dotimes (i 4000) (lle-step))

    ;; 12) Verify both CPUs executed live code and parked cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) a11-park0)
    (check-eq 4  (arm-pc *arm9*)    a9-park)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm9*)    0)
    (check-eq 7  (logand (arm-cpsr *arm11-0*) #x1F) #x13) ; Core 0 parked in SVC mode #x13
    (check-eq 8  (logand (arm-cpsr *arm9*)    #x1F) #x13) ; ARM9 parked in SVC mode #x13
    (check-eq 9  (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)

    ;; 13) Verify Scheduler Metadata (6 switches, 6 PTimer PPI #x1D wakeups, 2 exits)
    (check-eq 10 (lle-phys-read32 0 (+ sched-state #x04)) 6)          ; switch_cnt == 6
    (check-eq 11 (lle-phys-read32 0 (+ sched-state #x08)) 3)          ; exit_mask == 3 (A & B)
    (check-eq 12 (lle-phys-read32 0 (+ sched-state #x0C)) 6)          ; ptimer_cnt == 6 (>= 1)
    (check-eq 13 (lle-phys-read32 0 (+ sched-state #x10)) #x0000001D) ; last_ptimer_iar == #x1D
    (check-eq 14 (lle-phys-read32 0 (+ sched-state #x14)) 6)          ; svc0a_cnt == 6
    (check-eq 15 (lle-phys-read32 0 (+ sched-state #x18)) 2)          ; svc09_cnt == 2
    (check-eq 16 (lle-phys-read32 0 (+ sched-state #x1C)) tcb-a)
    (check-eq 17 (lle-phys-read32 0 (+ sched-state #x20)) tcb-b)
    (check-eq 18 (lle-phys-read32 0 (+ tcb-a #x50)) 0)                ; TCB A exited
    (check-eq 19 (lle-phys-read32 0 (+ tcb-b #x50)) 0)                ; TCB B exited

    ;; 14) Verify Saved TCB State (GPRs, SP_usr, LR_usr, TPIDRURO, VFPv2 s0..s1)
    (check-eq 20 (lle-phys-read32 0 (+ tcb-a #x10)) r4-a)
    (check-eq 21 (lle-phys-read32 0 (+ tcb-a #x14)) r5-a)
    (check-eq 22 (lle-phys-read32 0 (+ tcb-a #x18)) r6-a)
    (check-eq 23 (lle-phys-read32 0 (+ tcb-a #x1C)) r7-a)
    (check-eq 24 (lle-phys-read32 0 (+ tcb-a #x34)) (- usr-sp-a 4))
    (check-eq 25 (lle-phys-read32 0 (+ tcb-a #x38)) lr-a)
    (check-eq 26 (lle-phys-read32 0 (+ tcb-a #x44)) tls-a)
    (check-eq 27 (lle-phys-read32 0 (+ tcb-a #x48)) s0-a)
    (check-eq 28 (lle-phys-read32 0 (+ tcb-a #x4C)) s1-a)

    (check-eq 29 (lle-phys-read32 0 (+ tcb-b #x10)) r4-b)
    (check-eq 30 (lle-phys-read32 0 (+ tcb-b #x14)) r5-b)
    (check-eq 31 (lle-phys-read32 0 (+ tcb-b #x18)) r6-b)
    (check-eq 32 (lle-phys-read32 0 (+ tcb-b #x1C)) r7-b)
    (check-eq 33 (lle-phys-read32 0 (+ tcb-b #x34)) (- usr-sp-b 4))
    (check-eq 34 (lle-phys-read32 0 (+ tcb-b #x38)) lr-b)
    (check-eq 35 (lle-phys-read32 0 (+ tcb-b #x44)) tls-b)
    (check-eq 36 (lle-phys-read32 0 (+ tcb-b #x48)) s0-b)
    (check-eq 37 (lle-phys-read32 0 (+ tcb-b #x4C)) s1-b)

    ;; 15) Verify Thread A & Thread B On-CPU Userland Telemetry Logs
    (check-eq 38 (lle-phys-read32 0 (+ thr-a-log #x00)) 3)            ; Thread A yields == 3
    (check-eq 39 (lle-phys-read32 0 (+ thr-a-log #x04)) chk-a)        ; Thread A GPR+VFP chk
    (check-eq 40 (lle-phys-read32 0 (+ thr-a-log #x08)) #x00000010)   ; Thread A User mode
    (check-eq 41 (lle-phys-read32 0 (+ thr-a-log #x0C)) tls-a)        ; Thread A TPIDRURO
    (check-eq 42 (lle-phys-read32 0 (+ thr-a-log #x10)) usr-sp-a)     ; Thread A SP_usr
    (check-eq 43 (lle-phys-read32 0 (+ thr-a-log #x14)) s2-a)         ; Thread A VADD.F32 (16.25f)
    (check-eq 44 (lle-phys-read32 0 (+ thr-a-log #x18)) 0)            ; Thread A on-CPU diff == 0

    (check-eq 45 (lle-phys-read32 0 (+ thr-b-log #x00)) 3)            ; Thread B yields == 3
    (check-eq 46 (lle-phys-read32 0 (+ thr-b-log #x04)) chk-b)        ; Thread B GPR+VFP chk
    (check-eq 47 (lle-phys-read32 0 (+ thr-b-log #x08)) #x00000010)   ; Thread B User mode
    (check-eq 48 (lle-phys-read32 0 (+ thr-b-log #x0C)) tls-b)        ; Thread B TPIDRURO
    (check-eq 49 (lle-phys-read32 0 (+ thr-b-log #x10)) usr-sp-b)     ; Thread B SP_usr
    (check-eq 50 (lle-phys-read32 0 (+ thr-b-log #x14)) s2-b)         ; Thread B VADD.F32 (31.25f)
    (check-eq 51 (lle-phys-read32 0 (+ thr-b-log #x18)) 0)            ; Thread B on-CPU diff == 0

    ;; 16) Verify Kernel Finalize & ARM9 Process9 PXI Confirmation
    (check-eq 52 (lle-phys-read32 0 (+ kern-log #x00)) #x00000013)    ; Kernel SVC mode
    (check-eq 53 (lle-phys-read32 0 (+ kern-log #x04)) sched-digest)  ; sched_digest
    (check-eq 54 (lle-phys-read32 0 (+ kern-log #x08)) #x00000050)    ; GIC SPI #x50
    (check-eq 55 (lle-phys-read32 0 (+ kern-log #x0C)) #x00000098)    ; PXI_SYNC11 byte #x98
    (check-eq 56 (lle-phys-read32 0 (+ kern-log #x10)) 0)             ; Process9 result == 0
    (check-eq 57 (lle-phys-read32 0 (+ kern-log #x14)) reply-digest)  ; reply_digest
    (check-eq 58 (lle-phys-read32 0 (+ kern-log #x18)) 0)             ; Kernel finalize diff == 0

    (check-eq 59 (lle-phys-read32 1 (+ p9-log #x00)) #x00001000)      ; IRQ9 #12 (PXI_SYNC11)
    (check-eq 60 (lle-phys-read32 1 (+ p9-log #x04)) #x000000B8)      ; PXI_SYNC9 byte #xB8
    (check-eq 61 (lle-phys-read32 1 (+ p9-log #x08)) #x00080080)      ; IPC header
    (check-eq 62 (lle-phys-read32 1 (+ p9-log #x0C)) sched-digest)    ; sched_digest on ARM9
    (check-eq 63 (lle-phys-read32 1 (+ p9-log #x10)) reply-digest)    ; reply_digest on ARM9
    (check-eq 64 (lle-phys-read32 1 (+ p9-log #x14)) 0)               ; Process9 on-CPU diff == 0

    ;; 17) Verify Clean Final Hardware State
    (check-eq 65 *lle-fault* 0)
    (check-eq 66 (arm-irq-line *arm11-0*) 0)
    (check-eq 67 (arm-irq-line *arm9*)    0)
    (check-eq 68 (lle-phys-read32 1 #x10001004) 0)                    ; IRQ9_IF == 0
    (setq *bus-master* 0)
    (check-eq 69 (lle-phys-read32 0 #x17E0010C) 1023)                 ; Core 0 GICC_IAR == 1023
    (check-eq 70 (lle-phys-read32 0 #x17E00608) 0)                    ; PTIMER_CTL == 0
    (check-eq 71 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-arm11-ptimer-kthread-sched-svc-batch118)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_arm11_ptimer_kthread_sched_svc_batch118 failed"))
  (say 0 "ctr_lle_live_native_firm_arm11_ptimer_kthread_sched_svc_batch118: PASS")
  nil)

(main)
