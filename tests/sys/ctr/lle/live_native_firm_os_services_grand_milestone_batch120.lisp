;;;; live_native_firm_os_services_grand_milestone_batch120.lisp - 3DS (CTR) LLE Batch 120:
;;;;   Grand Milestone Live 3DS NATIVE_FIRM OS Kernel & New3DS System Services
;;;;   (Unifying Batches 116-119 into a single live 5-CPU execution):
;;;;   1) Core 0 Two-Thread SVC #0x0A (SleepThread) + PTimer PPI #x1D + VFPv2/TLS Context Switch (Batch 118):
;;;;      - Core 0 initializes TCB A & TCB B, enables VMSA + HIVECS + VFPv2, and launches Thread A.
;;;;      - Thread A & Thread B perform 3 cooperative yields each (SVC #0x0A -> live MPCore PTimer
;;;;        PPI #x1D quantum wakeup -> 6 full GPR/SP_usr/LR_usr/TPIDRURO/VFPv2 s0..s1 context switches),
;;;;        execute live User-mode VADD.F32, and exit via SVC #0x09 (ExitThread).
;;;;      - Core 0 kernel finalize verifies sched_digest (#x00468806) and drops Core 0 to User mode (#x10).
;;;;   2) Multi-Process VMSA ASID=1/2 Isolation + Dynamic SVC #0x01 ControlMemory + Live User-RO DABT (Batch 117):
;;;;      - Core 0 (Process A, TTBR0-A, ASID=1) & Core 1 (Process B, TTBR0-B, ASID=2) write & read back
;;;;        distinct secrets ("PROA" vs "PROB") at the exact same private VA #x00100000 across distinct
;;;;        FCRAM physical pages (#x20010000 vs #x20011000) with zero cross-process clobbering.
;;;;      - Core 0 dynamically maps VA #x00101000 -> PA #x20012000 via SVC #0x01 (OP_MAP), writes
;;;;        #xC0170117, re-protects User-RO (OP_PROT), triggers & recovers from live HIVECS DABT
;;;;        (DFSR=#x0000080F, DFAR=#x00101000, SPSR_abt=#x000000D0), and unmaps cleanly (OP_UNMAP).
;;;;   3) Quad-ARM11 SVC #0x2B QueryMemory + Contended SVC #0x21 ArbitrateAddress + New3DS SVC #0x27 (Batches 116 & 119):
;;;;      - All 4 ARM11 cores walk live TTBR0 L1/L2 page tables via SVC #0x2B (3 queries x 4 cores = 12).
;;;;      - All 4 ARM11 cores run 8 contended iterations protected by SVC #0x21 LDREX/STREX kernel mutex
;;;;        (crit_cnt = 32, crit_sum = 80, kern_lock_cnt = 32, kern_unlock_cnt = 32).
;;;;      - Core 0 invokes SVC #0x27 exercising live New3DS L2C-310 (SPI #x76), CFG11/PDN (SPI #x59),
;;;;        PL330 CDMA0 (SPI #x40), CAM (SPI #x4E), IR loopback (SPI #x6D), and NSPI1/2 (SPI #x58).
;;;;   4) ARM946E-S Process9 Live XDMA + OTP + AES Keyslot #x2C + TIMER0->1 Cascade + SHA-224 + PXI (Batches 116 & 119):
;;;;      - Core 0 invokes SVC #0x32 folding VMSA/DABT/KThread/Arb telemetry into a11_grand_token (#xC041916D)
;;;;        and signaling ARM9 Process9 over PXI11->9 + PXI_SYNC11 (IRQ9 #12).
;;;;      - Process9 executes live PL330 XDMA (IRQ9 #28), OTP (#x10012000), AES-128-ECB Keyslot #x2C
;;;;        encrypt/decrypt round-trip (IRQ9 #15), TIMER0->1 cascade (IRQ9 #8/#9, #xFFFFFFFC), and
;;;;        hardware SHA-224 (IRQ9 #21, all 7 words H0..H6), replying with grand_digest (#xDE9159B1)
;;;;        over PXI9->11 + PXI_SYNC9 (GIC SPI #x50).
;;;;   5) Final Clean State:
;;;;      - All 4 ARM11 cores parked in User mode (#x10), ARM9 parked in SVC mode (#x13),
;;;;        *lle-fault* == 0, arm-irq-line == 0 on all 5 CPUs, IRQ9_IF == 0,
;;;;        GICC_IAR == 1023 on all 4 ARM11 cores, *lle-unmapped* == u0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit* *emit-arm9*))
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
  (let* ((word  (ash id -5))
         (bit   (logand id 31))
         (tw    (logand id #xFFFFFFFC))
         (tb    (* (logand id 3) 8))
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

;;; ---- PL330 Microcode Helpers ---------------------------------------------

(defun pl330-emit (arm9-p addr byte)
  (declare (type u8 arm9-p) (type u32 addr byte))
  (lle-phys-write8 arm9-p addr (logand byte #xFF))
  (+ addr 1))

(defun pl330-emit-mov (arm9-p addr rd imm)
  (declare (type u8 arm9-p) (type u32 addr rd imm))
  (let ((p addr))
    (declare (type u32 p))
    (setq p (pl330-emit arm9-p p #xBC))
    (setq p (pl330-emit arm9-p p (logand rd #x7)))
    (setq p (pl330-emit arm9-p p (logand imm #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -8) #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -16) #xFF)))
    (setq p (pl330-emit arm9-p p (logand (ash imm -24) #xFF)))
    p))

;;; ---- Unified ARMv6K / ARMv5TE / VFPv2 Live Code Assembler ----------------

(defun emit-w (word)
  (declare (type u32 word))
  (lle-phys-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type s32 off))
    (when (or (< off 0) (> off #xFFF))
      (error "emit-lit out of range"))
    (lle-phys-write32 *emit-arm9* *emit-lit* val)
    (emit-w (logior #xE59F0000 (ash (logand rd #xF) 12) (logand off #xFFF)))
    (setq *emit-lit* (+ *emit-lit* 4)))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash (logand rd #xF) 12) (logand imm8 #xFF))))

(defun emit-mov-reg (rd rm)
  (declare (type u32 rd rm))
  (emit-w (logior #xE1A00000 (ash (logand rd #xF) 12) (logand rm #xF))))

(defun emit-mov-lsl (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00000
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF))))

(defun emit-mov-lsr (rd rm sh)
  (declare (type u32 rd rm sh))
  (emit-w (logior #xE1A00020
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF))))

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF))))

(defun emit-add-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF))))

(defun emit-add-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE0800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF))))

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF))))

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF))))

(defun emit-and-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF))))

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF))))

(defun emit-eor-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2200000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF))))

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF))))

(defun emit-orr-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE3800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF))))

(defun emit-orr-lsl (rd rn rm sh)
  (declare (type u32 rd rn rm sh))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand sh #x1F) 7)
                  (logand rm #xF))))

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF))))

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF))))

(defun emit-ldr-post (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE4900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF))))

(defun emit-ldr-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7900100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF))))

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF))))

(defun emit-str-idx4 (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE7800100 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF))))

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF))))

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF))))

(defun emit-strh (rd rn off)
  (declare (type u32 rd rn off))
  (let ((hi (logand (ash off -4) #xF))
        (lo (logand off #xF)))
    (declare (type u32 hi lo))
    (emit-w (logior #xE1C000B0
                    (ash (logand rn #xF) 16)
                    (ash (logand rd #xF) 12)
                    (ash hi 8) lo))))

(defun emit-ldrex (rt rn)
  (declare (type u32 rt rn))
  (emit-w (logior #xE1900F9F (ash (logand rn #xF) 16) (ash (logand rt #xF) 12))))

(defun emit-strex (rd rt rn)
  (declare (type u32 rd rt rn))
  (emit-w (logior #xE1800F90 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rt #xF))))

(defun emit-branch (cond-hi target)
  (declare (type u32 cond-hi target))
  (let* ((delta (- target (+ *emit-pc* 8)))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s32 delta) (type u32 imm24))
    (when (/= (logand delta 3) 0)
      (error "unaligned branch target"))
    (emit-w (logior cond-hi imm24))))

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
  (emit-w (logior #xE12FFF10 (logand rm #xF))))

(defun emit-swi (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #xFFFFFF))))

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash (logand rd #xF) 12))))

(defun emit-mrs-spsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE14F0000 (ash (logand rd #xF) 12))))

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF))))

(defun emit-msr-cpsr-f-zero ()
  (emit-w #xE328F000))

(defun emit-msr-spsr-cxsf (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE16FF000 (logand rm #xF))))

(defun emit-mcr-p15 (rd crn crm op2)
  (declare (type u32 rd crn crm op2))
  (emit-w (logior #xEE000F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand op2 #x7) 5)
                  (logand crm #xF))))

(defun emit-mrc-p15 (rd crn crm op2)
  (declare (type u32 rd crn crm op2))
  (emit-w (logior #xEE100F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand op2 #x7) 5)
                  (logand crm #xF))))

(defun emit-dmb-reg (tmp)
  (declare (type u32 tmp))
  (emit-mov tmp 0)
  (emit-mcr-p15 tmp 7 10 5))

(defun emit-vmsr-fpexc (rt)
  (declare (type u32 rt))
  (emit-w (logior #xEEE80A10 (ash (logand rt #xF) 12))))

(defun emit-vmov-s-from-r (sn rt)
  (declare (type u32 sn rt))
  (let ((vn (ash (logand sn #x1F) -1))
        (n  (logand sn 1)))
    (declare (type u32 vn n))
    (emit-w (logior #xEE000A10 (ash vn 16) (ash (logand rt #xF) 12) (ash n 7)))))

(defun emit-vmov-r-from-s (rt sn)
  (declare (type u32 rt sn))
  (let ((vn (ash (logand sn #x1F) -1))
        (n  (logand sn 1)))
    (declare (type u32 vn n))
    (emit-w (logior #xEE100A10 (ash vn 16) (ash (logand rt #xF) 12) (ash n 7)))))

(defun emit-vadd-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (let ((vd (ash (logand sd #x1F) -1)) (d (logand sd 1))
        (vn (ash (logand sn #x1F) -1)) (n (logand sn 1))
        (vm (ash (logand sm #x1F) -1)) (m (logand sm 1)))
    (declare (type u32 vd d vn n vm m))
    (emit-w (logior #xEE300A00
                    (ash d 22) (ash vn 16) (ash vd 12)
                    (ash n 7) (ash m 5) vm))))

(defun emit-wfi ()
  (emit-w #xE320F003))

(defun emit-park ()
  (emit-w #xEAFFFFFE))

;;; Accumulate (reg ^ exp-val) into r8 (clobbers r0, r1)
(defun emit-chk-reg (reg exp-val)
  (declare (type u32 reg exp-val))
  (emit-lit 0 exp-val)
  (emit-eor 1 reg 0)
  (emit-orr 8 8 1)
  nil)

;;; ---- Reusable User-Mode KThread Emitter (Batch 118) ----------------------

(defun emit-user-thread (entry lit-base thr-log tls-base sp-init lr-init stack-canary
                         r4-exp r5-exp r6-exp r7-exp s0-exp s1-exp s2-exp chk-exp)
  (declare (type u32 entry lit-base thr-log tls-base sp-init lr-init stack-canary
                 r4-exp r5-exp r6-exp r7-exp s0-exp s1-exp s2-exp chk-exp))
  (setq *emit-arm9* 0 *emit-pc* entry *emit-lit* lit-base)
  (emit-mov 8 0)                            ; r8 = on-CPU mismatch accumulator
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
    (emit-swi #x0A)                         ; SleepThread(0) -> PTimer PPI #x1D + switch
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
    (emit-ldr 2 10 #x00)
    (emit-add-imm 2 2 1)
    (emit-str 2 10 #x00)                    ; thr-log[0x00] = yield_cnt (reaches 3)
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

;;; ---- Main Grand Milestone Batch 120 Live Execution Test ------------------

(defun test-live-native-firm-os-services-grand-milestone-batch120 ()
  (lle-reset)
  (let ((u0               *lle-unmapped*)
        (insns11-0        *lle-insns*)
        (insns9-0         *lle-arm9-insns*)
        ;; Distinct VMSA L1/L2 page tables in FCRAM (16 KiB aligned TTBR0)
        (ttbr0-a          #x20000000)       ; Core 0 / Process A (ASID=1)
        (ttbr0-b          #x20004000)       ; Cores 1..3 / Process B (ASID=2/3/4)
        (l2-vec           #x20008000)       ; Shared HIVECS L2 table (2x 4 KiB pages)
        (l2-a             #x20009000)       ; Process A L2 table for VA #x00100000..#x001FFFFF
        (l2-b             #x2000A000)       ; Process B L2 table for VA #x00100000..#x001FFFFF
        ;; FCRAM buffers (AP=1 Kernel-only on ARM11, direct on ARM9)
        (fcram-sys        #x2000B000)       ; Process9 XDMA dst + OTP + AES output struct
        (sha-msg          #x2000B200)       ; 64-byte SHA-224 message
        (sha-out          #x2000B300)       ; 7-word SHA-224 digest H0..H6
        (cdma-src         #x2000B400)       ; PL330 CDMA0 16B source
        (cdma-dst         #x2000B420)       ; PL330 CDMA0 16B destination
        (cdma-prog        #x2000B500)       ; PL330 CDMA0 microcode
        ;; Distinct physical backing pages for VMSA ASID=1/2 & ControlMemory
        (proc-a-pa        #x20010000)       ; Process A PA for VA #x00100000
        (proc-b-pa        #x20011000)       ; Process B PA for VA #x00100000
        (dyn-pa           #x20012000)       ; Process A dynamic PA for VA #x00101000
        (shared-va        #x00100000)
        (dyn-va           #x00101000)
        ;; Process ASIDs / CONTEXTIDR values
        (ctx-a            #x00010001)       ; Core 0: ASID=1
        (ctx-b            #x00020002)       ; Core 1: ASID=2
        (ctx-c            #x00030003)       ; Core 2: ASID=3
        (ctx-d            #x00040004)       ; Core 3: ASID=4
        ;; Process secrets & dynamic page payload (Batch 117)
        (secret-a         #x50524F41)       ; "PROA"
        (secret-b         #x50524F42)       ; "PROB"
        (dyn-val          #xC0170117)
        (vmsa-user-digest #xC0170114)       ; secret-a ^ secret-b ^ dyn-val
        ;; Thread A & Thread B distinct GPR, VFPv2, LR, stack canaries (Batch 118)
        (r4-a             #xA1101104)
        (r5-a             #xA2202205)
        (r6-a             #xA3303306)
        (r7-a             #xA4404407)
        (s0-a             #x41480000)       ; 12.5f
        (s1-a             #x40700000)       ; 3.75f
        (s2-a             #x41820000)       ; 16.25f = 12.5f + 3.75f
        (chk-a            #x44FA4400)
        (lr-a             #xAA11000E)
        (stk-can-a        #x57AC000A)
        (r4-b             #xB1105504)
        (r5-b             #xB2206605)
        (r6-b             #xB3307706)
        (r7-b             #xB4408807)
        (s0-b             #x41C80000)       ; 25.0f
        (s1-b             #x40C80000)       ; 6.25f
        (s2-b             #x41FA0000)       ; 31.25f = 25.0f + 6.25f
        (chk-b            #x44BACC00)
        (lr-b             #xBB22000E)
        (stk-can-b        #x57AC000B)
        (sched-digest     #x00468806)       ; chk-a ^ chk-b ^ #x00060006
        ;; OTP, SHA-224 (Batch 120 64-byte message), and Python-verified grand digests:
        ;;   msg = "CTR-LLE-BATCH120-GRAND-MILESTONE-NATIVE-FIRM-OS-SERVICES-0000120"
        ;;   a11-grand-token = vmsa-user-digest ^ DFSR (#x80F) ^ DFAR (#x101000)
        ;;                     ^ sched-digest ^ crit_cnt (32) ^ crit_sum (80) = #xC041916D
        ;;   grand-digest    = a11-grand-token ^ AES_CT[0..3] ^ OTP[0..1] ^ SHA224_H0 = #xDE9159B1
        (otp-w0           #x4F545033)
        (otp-w1           #x334453B6)
        (sha-h0           #xE17FBC15)
        (sha-h1           #xB6FB7376)
        (sha-h2           #x81466279)
        (sha-h3           #xAEAB32BF)
        (sha-h4           #x76DA1E17)
        (sha-h5           #xD6BD6E81)
        (sha-h6           #x0A3D770E)
        (a11-grand-token  #xC041916D)
        (grand-digest     #xDE9159B1)
        (tmr-summary      #xFFFFFFFC)
        (pxi-handle       #x00120001)
        (n3ds-handle      #x00070001)
        ;; ARM11 AXI WRAM layout (AP=3 User+Kernel)
        (a11-kern         #x1FF80000)       ; Shared Quad-ARM11 kernel init
        (a11-kern-fin     #x1FF80500)       ; Core 0 post-KThread finalize -> userland
        (a11-thread-a     #x1FF80800)       ; Core 0 Thread A (User mode #x10)
        (a11-thread-b     #x1FF81000)       ; Core 0 Thread B (User mode #x10)
        (a11-user         #x1FF81800)       ; Shared Quad-ARM11 Userland (Mode #x10)
        (kern-log         #x1FF82400)       ; Kernel SVC + DABT + New3DS telemetry (512B)
        (shared           #x1FF82600)       ; Shared mutex/counters (+0x00) & sync-bar (+0x40)
        (user-log         #x1FF82800)       ; Per-core userland telemetry (#x80B x 4)
        (thr-a-log        #x1FF82A00)       ; Thread A telemetry log
        (thr-b-log        #x1FF82B00)       ; Thread B telemetry log
        (sched-state      #x1FF82C00)       ; Scheduler metadata
        (tcb-a            #x1FF82E00)       ; Thread A TCB (stride #x80)
        (tcb-b            #x1FF82E80)       ; Thread B TCB
        (tls-base         #x1FF83000)       ; Per-core TPIDRURO TLS (#x100B x 4)
        (tls-thr-a        #x1FF83400)       ; Thread A TPIDRURO TLS
        (tls-thr-b        #x1FF83500)       ; Thread B TPIDRURO TLS
        (usr-sp-a         #x1FF83700)       ; Thread A User stack top
        (usr-sp-b         #x1FF83800)       ; Thread B User stack top
        (user-sp0         #x1FF83800)       ; Per-core SP_usr (+ (core+1)*#x100)
        (svc-sp0          #x1FFF0800)       ; Per-core SP_svc (+ (core+1)*#x200)
        (abt-sp0          #x1FFF1400)       ; Core 0 SP_abt
        (abt-sp1          #x1FFF1800)       ; Core 1 SP_abt
        (hivecs-pa        #x1FFF4000)       ; PA backing HIVECS VA #xFFFF0000..#xFFFF1FFF (AP=1)
        (restore-off      #x540)            ; Offset of sched_restore_tcb within HIVECS
        ;; ARM946E-S Process9 layout
        (p9-entry         #x08000000)       ; Process9 PXI service entry
        (xdma-mc          #x08001000)       ; PL330 XDMA microcode
        (xdma-src         #x08001100)       ; PL330 XDMA 16B source
        (p9-log           #x08002000)       ; Process9 telemetry log
        ;; Assembly-time trackers
        (dabt-pc          0)
        (a11-park         0)
        (a9-park          0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 ttbr0-a ttbr0-b l2-vec l2-a l2-b fcram-sys sha-msg sha-out
                   cdma-src cdma-dst cdma-prog proc-a-pa proc-b-pa dyn-pa shared-va dyn-va
                   ctx-a ctx-b ctx-c ctx-d secret-a secret-b dyn-val vmsa-user-digest
                   r4-a r5-a r6-a r7-a s0-a s1-a s2-a chk-a lr-a stk-can-a
                   r4-b r5-b r6-b r7-b s0-b s1-b s2-b chk-b lr-b stk-can-b sched-digest
                   otp-w0 otp-w1 sha-h0 sha-h1 sha-h2 sha-h3 sha-h4 sha-h5 sha-h6
                   a11-grand-token grand-digest tmr-summary pxi-handle n3ds-handle
                   a11-kern a11-kern-fin a11-thread-a a11-thread-b a11-user
                   kern-log shared user-log thr-a-log thr-b-log sched-state tcb-a tcb-b
                   tls-base tls-thr-a tls-thr-b usr-sp-a usr-sp-b user-sp0 svc-sp0
                   abt-sp0 abt-sp1 hivecs-pa restore-off
                   p9-entry xdma-mc xdma-src p9-log dabt-pc a11-park a9-park))

    ;; 1) Configure ARM11 Core 0 GIC PPI & SPIs:
    ;;    PPI #x1D (29, PTimer), SPIs #x40 (CDMA0), #x4E (CAM), #x50 (PXI_SYNC9),
    ;;    #x58 (NSPI1), #x59 (PDN_LGR_SOCMODE), #x6D (IR), #x76 (L2C-310)
    (gic-enable-core-id 29   0)
    (gic-enable-core-id #x40 0)
    (gic-enable-core-id #x4E 0)
    (gic-enable-core-id #x50 0)
    (gic-enable-core-id #x58 0)
    (gic-enable-core-id #x59 0)
    (gic-enable-core-id #x6D 0)
    (gic-enable-core-id #x76 0)

    ;; 2) Configure ARM9 IRQ9 controller:
    ;;    #8 (TIMER0), #9 (TIMER1), #12 (PXI_SYNC11), #15 (AES), #21 (SHA), #28 (XDMA)
    (lle-phys-write32 1 #x10001004 #xFFFFFFFF)
    (lle-phys-write32 1 #x10001000
                      (logior (ash 1 8) (ash 1 9) (ash 1 12) (ash 1 15) (ash 1 21) (ash 1 28)))
    ;; Pre-enable PXI9 FIFO + PXI_SYNC9 IRQ_EN so PXI_SYNC11 wakes WFI-halted ARM9 Process9
    (lle-phys-write32 1 #x10008004 #x00008000)
    (lle-phys-write32 1 #x10008000 #x80000000)

    ;; 3) Zero page tables, backing pages, FCRAM buffers, logs, scheduler state, TCBs, and TLS
    (lle-zero-range ttbr0-a #xB600)
    (lle-zero-range proc-a-pa #x3000)
    (dotimes (i 128)
      (lle-phys-write32 0 (+ kern-log (* i 4)) 0)
      (lle-phys-write32 0 (+ user-log (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ shared      (* i 4)) 0)
      (lle-phys-write32 0 (+ thr-a-log   (* i 4)) 0)
      (lle-phys-write32 0 (+ thr-b-log   (* i 4)) 0)
      (lle-phys-write32 0 (+ sched-state (* i 4)) 0)
      (lle-phys-write32 0 (+ tcb-a       (* i 4)) 0)
      (lle-phys-write32 1 (+ p9-log      (* i 4)) 0))
    (dotimes (i 384)
      (lle-phys-write32 0 (+ tls-base (* i 4)) 0))

    ;; 4) Seed OTP fuses, PL330 XDMA & CDMA0 microcode/sources, CAM FIFO pixels, and 64B SHA-224 msg
    (mem-write 32 (+ +otp+ #x00) otp-w0 :le)
    (mem-write 32 (+ +otp+ #x04) otp-w1 :le)

    ;; XDMA source (ARM9 WRAM #x08001100 -> FCRAM fcram-sys #x2000B000)
    (lle-phys-write32 1 (+ xdma-src #x00) #x104E0100)
    (lle-phys-write32 1 (+ xdma-src #x04) #x104E0104)
    (lle-phys-write32 1 (+ xdma-src #x08) #xC2FA1041)
    (lle-phys-write32 1 (+ xdma-src #x0C) #x104D0A01)
    (let ((p xdma-mc))
      (declare (type u32 p))
      (setq p (pl330-emit-mov 1 p 0 xdma-src))
      (setq p (pl330-emit-mov 1 p 2 fcram-sys))
      (setq p (pl330-emit-mov 1 p 1 #x000D4035))
      (setq p (pl330-emit 1 p #x04))            ; DMALD
      (setq p (pl330-emit 1 p #x08))            ; DMAST
      (setq p (pl330-emit 1 p #x34))            ; DMASEV 3 -> IRQ9 #28
      (setq p (pl330-emit 1 p #x18))
      (setq p (pl330-emit 1 p #x00)))           ; DMAEND

    ;; CDMA0 source & microcode (FCRAM #x2000B400 -> #x2000B420 + DMASEV 0 -> GIC SPI #x40)
    (lle-phys-write32 0 (+ cdma-src #x00) #x116C0001)
    (lle-phys-write32 0 (+ cdma-src #x04) #x116C0002)
    (lle-phys-write32 0 (+ cdma-src #x08) #x116C0003)
    (lle-phys-write32 0 (+ cdma-src #x0C) #x116C0004)
    (let ((p cdma-prog))
      (declare (type u32 p))
      (setq p (pl330-emit-mov 0 p 0 cdma-src))
      (setq p (pl330-emit-mov 0 p 2 cdma-dst))
      (setq p (pl330-emit-mov 0 p 1 #x000D4035))
      (setq p (pl330-emit 0 p #x04))            ; DMALD
      (setq p (pl330-emit 0 p #x08))            ; DMAST
      (setq p (pl330-emit 0 p #x34))            ; DMASEV 0 -> GIC SPI #x40
      (setq p (pl330-emit 0 p #x00))
      (setq p (pl330-emit 0 p #x00)))           ; DMAEND

    ;; Pre-push 4 camera pixel words into CAM FIFO
    (cam-push-word #xCA116001)
    (cam-push-word #xCA116002)
    (cam-push-word #xCA116003)
    (cam-push-word #xCA116004)

    ;; Stage 64-byte SHA-224 message in FCRAM (#x2000B200..#x2000B23F):
    ;; "CTR-LLE-BATCH120-GRAND-MILESTONE-NATIVE-FIRM-OS-SERVICES-0000120"
    (lle-phys-write32 0 (+ sha-msg #x00) #x2D525443)
    (lle-phys-write32 0 (+ sha-msg #x04) #x2D454C4C)
    (lle-phys-write32 0 (+ sha-msg #x08) #x43544142)
    (lle-phys-write32 0 (+ sha-msg #x0C) #x30323148)
    (lle-phys-write32 0 (+ sha-msg #x10) #x4152472D)
    (lle-phys-write32 0 (+ sha-msg #x14) #x4D2D444E)
    (lle-phys-write32 0 (+ sha-msg #x18) #x53454C49)
    (lle-phys-write32 0 (+ sha-msg #x1C) #x454E4F54)
    (lle-phys-write32 0 (+ sha-msg #x20) #x54414E2D)
    (lle-phys-write32 0 (+ sha-msg #x24) #x2D455649)
    (lle-phys-write32 0 (+ sha-msg #x28) #x4D524946)
    (lle-phys-write32 0 (+ sha-msg #x2C) #x2D534F2D)
    (lle-phys-write32 0 (+ sha-msg #x30) #x56524553)
    (lle-phys-write32 0 (+ sha-msg #x34) #x53454349)
    (lle-phys-write32 0 (+ sha-msg #x38) #x3030302D)
    (lle-phys-write32 0 (+ sha-msg #x3C) #x30323130)

    ;; 5) Build Distinct VMSA L1/L2 Page Tables for Process A (Core 0) & Process B (Cores 1..3):
    ;;    - #x1FF (AXI WRAM): AP=3 User+Kernel (#x1FF00C02)
    ;;    - #x200 (FCRAM), #x101 (CFG11/PDN/NSPI/IR/PXI11), #x102 (CDMA0/CAM),
    ;;      #x17E (GIC/PTIMER/L2C-310): AP=1 Kernel-only
    ;;    - #xFFF -> l2-vec -> #xF0: VA #xFFFF0000 -> PA #x1FFF4000 (AP=1 Small Page)
    ;;                      -> #xF1: VA #xFFFF1000 -> PA #x1FFF5000 (AP=1 Small Page)
    ;;    - #x001 -> l2-a (Process A): entry 0 -> proc-a-pa (#x20010000 AP=3), entry 1 -> unmapped
    ;;            -> l2-b (Process B): entry 0 -> proc-b-pa (#x20011000 AP=3)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x102 2)) #x10200402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0-a (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0-a (ash #x001 2)) (logior l2-a 1))

    (lle-phys-write32 0 (+ ttbr0-b (ash #x1FF 2)) #x1FF00C02)
    (lle-phys-write32 0 (+ ttbr0-b (ash #x200 2)) #x20000402)
    (lle-phys-write32 0 (+ ttbr0-b (ash #x101 2)) #x10100402)
    (lle-phys-write32 0 (+ ttbr0-b (ash #x102 2)) #x10200402)
    (lle-phys-write32 0 (+ ttbr0-b (ash #x17E 2)) #x17E00402)
    (lle-phys-write32 0 (+ ttbr0-b (ash #xFFF 2)) (logior l2-vec 1))
    (lle-phys-write32 0 (+ ttbr0-b (ash #x001 2)) (logior l2-b 1))

    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior hivecs-pa #x12))
    (lle-phys-write32 0 (+ l2-vec (ash #xF1 2)) (logior (+ hivecs-pa #x1000) #x12))
    (lle-phys-write32 0 (+ l2-a   (ash 0    2)) (logior proc-a-pa #x32))
    (lle-phys-write32 0 (+ l2-b   (ash 0    2)) (logior proc-b-pa #x32))

    ;; 6) Assemble Unified NATIVE_FIRM ARM11 HIVECS (Page 0: #x1FFF4000, lit #x1FFF4A80)
    (setq *emit-arm9* 0 *emit-lit* (+ hivecs-pa #xA80))
    (setq *emit-pc* (+ hivecs-pa #x08)) (emit-b (+ hivecs-pa #x0C0)) ; SVC  -> #xFFFF00C0
    (setq *emit-pc* (+ hivecs-pa #x10)) (emit-b (+ hivecs-pa #x040)) ; DABT -> #xFFFF0040

    ;; 6a) DABT Handler at +0x040: logs DFSR/DFAR/SPSR_abt/LR_abt and skips User-RO STR
    (setq *emit-pc* (+ hivecs-pa #x040))
    (emit-w #xE92D003F)                     ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 0)                  ; r0 = DFSR (#x0000080F)
    (emit-mrc-p15 1 6 0 0)                  ; r1 = DFAR (#x00101000)
    (emit-mrs-spsr 2)                       ; r2 = SPSR_abt (#x000000D0)
    (emit-lit 3 kern-log)
    (emit-ldr 4 3 #x20)
    (emit-add-imm 4 4 1)
    (emit-str 4 3 #x20)                     ; kern-log[0x20] = dabt_count (1)
    (emit-str 0 3 #x24)                     ; kern-log[0x24] = DFSR
    (emit-str 1 3 #x28)                     ; kern-log[0x28] = DFAR
    (emit-str 2 3 #x2C)                     ; kern-log[0x2C] = SPSR_abt
    (emit-str 14 3 #x30)                    ; kern-log[0x30] = LR_abt (dabt-pc + 8)
    (emit-w #xE8BD003F)                     ; LDMFD sp!, {r0-r5}
    (emit-w #xE25EF004)                     ; SUBS pc, lr, #4 (skip faulting STR -> User #x10)
    (when (> *emit-pc* (+ hivecs-pa #x0C0))
      (error "DABT handler overflow"))

    ;; 6b) Unified SVC Dispatcher at +0x0C0:
    ;;     SVC #0x0A / #0x09 keep {r0-r12} on SP_svc (Batch 118 TCB scheduler ABI).
    ;;     All other SVCs (#x01, #x2B, #x21, #x32, #x27) switch to {r4-r11, lr} 3DS SVC ABI.
    (setq *emit-pc* (+ hivecs-pa #x0C0))
    (emit-w #xE92D1FFF)                     ; STMFD sp!, {r0-r12}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4]
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-cmp-imm 4 #x0A)
    (emit-beq (+ hivecs-pa #x340))          ; SVC #0x0A -> SleepThread + PTimer PPI #x1D
    (emit-cmp-imm 4 #x09)
    (emit-beq (+ hivecs-pa #x4A0))          ; SVC #0x09 -> ExitThread
    ;; Standard 3DS SVC ABI frame ({r4-r11, lr}, preserving r0..r3 in-args & out-returns)
    (emit-w #xE8BD1FFF)                     ; LDMFD sp!, {r0-r12}
    (emit-w #xE92D4FF0)                     ; STMFD sp!, {r4-r11, lr}
    (emit-w #xE51E4004)                     ; LDR r4, [lr, #-4]
    (emit-and-imm 4 4 #xFF)                 ; r4 = SVC number
    (emit-mrc-p15 5 13 0 3)                 ; r5 = per-core TPIDRURO
    (emit-mrc-p15 9 0 0 5)
    (emit-and-imm 9 9 3)                    ; r9 = MPIDR core_id (0..3)
    (emit-lit 10 #x17E00100)                ; r10 = GICC base
    (emit-lit 11 kern-log)                  ; r11 = kern-log
    (emit-cmp-imm 4 #x01)
    (emit-beq (+ hivecs-pa #x160))          ; SVC #0x01 -> ControlMemory
    (emit-cmp-imm 4 #x2B)
    (emit-beq (+ hivecs-pa #x5A0))          ; SVC #0x2B -> QueryMemory
    (emit-cmp-imm 4 #x21)
    (emit-beq (+ hivecs-pa #x700))          ; SVC #0x21 -> ArbitrateAddress
    (emit-cmp-imm 4 #x32)
    (emit-beq (+ hivecs-pa #x860))          ; SVC #0x32 -> SendSyncRequest (PXI -> Process9)
    (emit-cmp-imm 4 #x27)
    (emit-beq (+ hivecs-pa #x1000))         ; SVC #0x27 -> New3DS System Services (Page 1!)
    (emit-mov 0 1)                          ; unknown SVC -> return 1
    (emit-w #xE8BD4FF0)                     ; LDMFD sp!, {r4-r11, lr}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x160))
      (error "SVC dispatcher overflow"))

    ;; 6c) SVC #0x01 (ControlMemory) at +0x160: r0=op (3=MAP, 4=PROT, 1=UNMAP), r1=VA, r2=PA
    (setq *emit-pc* (+ hivecs-pa #x160))
    (emit-ldr 6 11 #x00)
    (emit-add-imm 6 6 1)
    (emit-str 6 11 #x00)                    ; kern-log[0x00] = svc01_count (reaches 3)
    (emit-mrs-spsr 6)
    (emit-and-imm 6 6 #x1F)
    (emit-str 6 11 #x04)                    ; kern-log[0x04] = SPSR_svc mode (#x10)
    (emit-mrs-cpsr 6)
    (emit-and-imm 6 6 #x1F)
    (emit-str 6 11 #x08)                    ; kern-log[0x08] = CPSR mode (#x13)
    (emit-mrc-p15 6 13 0 1)
    (emit-str 6 11 #x0C)                    ; kern-log[0x0C] = CONTEXTIDR (#x00010001)
    ;; Compute &l2-a[(VA >> 12) & #xFF] into r8
    (emit-mov-lsr 6 1 12)
    (emit-and-imm 6 6 #xFF)
    (emit-lit 8 l2-a)
    (emit-add-lsl 8 8 6 2)
    (emit-cmp-imm 0 3) (emit-beq (+ hivecs-pa #x1E0)) ; OP_MAP
    (emit-cmp-imm 0 4) (emit-beq (+ hivecs-pa #x240)) ; OP_PROT
    (emit-cmp-imm 0 1) (emit-beq (+ hivecs-pa #x2B0)) ; OP_UNMAP
    (emit-mov 0 2)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1E0))
      (error "SVC #0x01 dispatch overflow"))

    ;; OP_MAP (3) at +0x1E0
    (setq *emit-pc* (+ hivecs-pa #x1E0))
    (emit-ldr 6 8 0)
    (emit-str 6 11 #x10)                    ; kern-log[0x10] = pre-map PTE (0)
    (emit-orr-imm 6 2 #x32)                 ; dyn-pa | #x32 (Small Page AP=3 RW)
    (emit-str 6 8 0)
    (emit-str 6 11 #x14)                    ; kern-log[0x14] = #x20012032
    (emit-mov 6 0)
    (emit-mcr-p15 6 8 7 0)                  ; TLBIALL
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x240))
      (error "SVC #0x01 OP_MAP overflow"))

    ;; OP_PROT (4) at +0x240
    (setq *emit-pc* (+ hivecs-pa #x240))
    (emit-ldr 6 8 0)
    (emit-lit 7 #xFFFFF000)
    (emit-and-reg 6 6 7)
    (emit-orr-imm 6 6 #x22)                 ; PA | #x22 (Small Page AP=2 User-RO)
    (emit-str 6 8 0)
    (emit-str 6 11 #x18)                    ; kern-log[0x18] = #x20012022
    (emit-mov 6 0)
    (emit-mcr-p15 6 8 7 0)                  ; TLBIALL
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x2B0))
      (error "SVC #0x01 OP_PROT overflow"))

    ;; OP_UNMAP (1) at +0x2B0
    (setq *emit-pc* (+ hivecs-pa #x2B0))
    (emit-mov 6 0)
    (emit-str 6 8 0)
    (emit-str 6 11 #x1C)                    ; kern-log[0x1C] = 0
    (emit-mcr-p15 6 8 7 0)                  ; TLBIALL
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x340))
      (error "SVC #0x01 OP_UNMAP overflow"))

    ;; 6d) SVC #0x0A (SleepThread + PTimer PPI #x1D Quantum + Full Context Switch) at +0x340
    (setq *emit-pc* (+ hivecs-pa #x340))
    (emit-lit 10 sched-state)
    (emit-ldr 0 10 #x14) (emit-add-imm 0 0 1) (emit-str 0 10 #x14) ; svc0a_cnt
    (emit-ldr 0 10 #x04) (emit-add-imm 0 0 1) (emit-str 0 10 #x04) ; switch_cnt
    (emit-ldr 0 10 #x00)
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)                ; r11 = outgoing TCB
    (emit-w #xE8BD00FF)                     ; LDMIA sp!, {r0-r7}
    (emit-w #xE88B00FF)                     ; STMIA r11, {r0-r7}
    (emit-w #xE8BD001F)                     ; LDMIA sp!, {r0-r4} (r8..r12)
    (emit-add-imm 5 11 #x20)
    (emit-w #xE885001F)                     ; STMIA r5, {r0-r4}
    (emit-add-imm 5 11 #x34)
    (emit-w #xE8C56000)                     ; STMIA r5, {sp, lr}^
    (emit-str 14 11 #x3C)                   ; TCB.pc = lr_svc
    (emit-mrs-spsr 0)        (emit-str 0 11 #x40) ; TCB.spsr
    (emit-mrc-p15 0 13 0 3)  (emit-str 0 11 #x44) ; TCB.tpidruro
    (emit-vmov-r-from-s 0 0) (emit-str 0 11 #x48) ; TCB.s0
    (emit-vmov-r-from-s 0 1) (emit-str 0 11 #x4C) ; TCB.s1
    ;; Live MPCore Private Timer (PPI #x1D) quantum wakeup + GIC ack/EOI
    (emit-lit 5 #x17E00600)                 ; PTIMER base
    (emit-lit 6 #x17E00100)                 ; GICC base
    (emit-mov 0 #x10) (emit-str 0 5 #x00)   ; PTIMER_LOAD = 16
    (emit-mov 0 1)    (emit-str 0 5 #x0C)   ; PTIMER_ISR W1C
    (emit-mov 0 5)    (emit-str 0 5 #x08)   ; PTIMER_CTL = enable | IRQ
    (emit-wfi)
    (emit-ldr 4 6 #x0C)                     ; GICC_IAR -> #x1D
    (emit-mov 0 1)    (emit-str 0 5 #x0C)   ; PTIMER_ISR W1C
    (emit-mov 0 0)    (emit-str 0 5 #x08)   ; PTIMER_CTL = 0
    (emit-str 4 6 #x10)                     ; GICC_EOIR = #x1D
    (emit-str 4 10 #x10)                    ; sched-state[0x10] = last_ptimer_iar (#x1D)
    (emit-ldr 0 10 #x0C) (emit-add-imm 0 0 1) (emit-str 0 10 #x0C) ; ptimer_cnt
    ;; Pick next runnable thread (cur_tid ^ 1)
    (emit-ldr 0 10 #x00)
    (emit-eor-imm 0 0 1)
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)
    (emit-ldr 1 11 #x50)
    (emit-cmp-imm 1 1)
    (emit-bne (+ hivecs-pa #x470))          ; if other exited, stay on cur_tid
    (emit-str 0 10 #x00)
    (emit-b (+ hivecs-pa restore-off))      ; -> sched_restore_tcb
    (when (> *emit-pc* (+ hivecs-pa #x470))
      (error "SVC #0x0A handler overflow"))

    (setq *emit-pc* (+ hivecs-pa #x470))    ; keep_cur_tcb fallback
    (emit-ldr 0 10 #x00)
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)
    (emit-b (+ hivecs-pa restore-off))
    (when (> *emit-pc* (+ hivecs-pa #x4A0))
      (error "SVC #0x0A fallback overflow"))

    ;; 6e) SVC #0x09 (ExitThread) at +0x4A0
    (setq *emit-pc* (+ hivecs-pa #x4A0))
    (emit-add-imm 13 13 #x34)               ; discard pushed {r0-r12}
    (emit-lit 10 sched-state)
    (emit-ldr 0 10 #x18) (emit-add-imm 0 0 1) (emit-str 0 10 #x18) ; svc09_cnt
    (emit-ldr 0 10 #x00)
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)
    (emit-mov 1 0) (emit-str 1 11 #x50)     ; cur_tcb.state = 0
    (emit-add-imm 1 0 1)
    (emit-ldr 2 10 #x08) (emit-orr 2 2 1) (emit-str 2 10 #x08) ; exit_mask |= bit
    (emit-cmp-imm 2 3)
    (emit-beq (+ hivecs-pa #x520))          ; both_exited -> a11-kern-fin
    (emit-eor-imm 0 0 1)
    (emit-str 0 10 #x00)
    (emit-lit 11 tcb-a)
    (emit-add-lsl 11 11 0 7)
    (emit-b (+ hivecs-pa restore-off))
    (when (> *emit-pc* (+ hivecs-pa #x520))
      (error "SVC #0x09 handler overflow"))

    (setq *emit-pc* (+ hivecs-pa #x520))    ; both_exited -> kernel finalize
    (emit-lit 0 a11-kern-fin)
    (emit-bx 0)
    (when (> *emit-pc* (+ hivecs-pa restore-off))
      (error "SVC #0x09 finalize jump overflow"))

    ;; 6f) Common TCB Restore & Return to User Mode (#x10) at +0x540 (VA #xFFFF0540)
    (setq *emit-pc* (+ hivecs-pa restore-off))
    (emit-ldr 0 11 #x48) (emit-vmov-s-from-r 0 0)
    (emit-ldr 0 11 #x4C) (emit-vmov-s-from-r 1 0)
    (emit-ldr 0 11 #x44) (emit-mcr-p15 0 13 0 3)
    (emit-ldr 0 11 #x40) (emit-msr-spsr-cxsf 0)
    (emit-ldr 14 11 #x3C)
    (emit-add-imm 5 11 #x34)
    (emit-w #xE8D56000)                     ; LDMIA r5, {sp, lr}^
    (emit-w #xE89B1FFF)                     ; LDMIA r11, {r0-r12}
    (emit-w #xE1B0F00E)                     ; MOVS pc, lr
    (when (> *emit-pc* (+ hivecs-pa #x5A0))
      (error "sched_restore_tcb overflow"))

    ;; 6g) SVC #0x2B (QueryMemory: VMSA L1/L2 page walk) at +0x5A0
    (setq *emit-pc* (+ hivecs-pa #x5A0))
    (emit-mov-reg 6 0)                      ; r6 = query va
    (emit-mrc-p15 7 2 0 0)                  ; r7 = TTBR0
    (emit-lit 8 #xFFFFC000)
    (emit-and-reg 7 7 8)
    (emit-mov-lsr 8 6 20)
    (emit-ldr-idx4 7 7 8)                   ; r7 = L1 descriptor
    (emit-and-imm 8 7 #x03)
    (emit-cmp-imm 8 2) (emit-beq (+ hivecs-pa #x600)) ; Section (1 MiB)
    (emit-cmp-imm 8 1) (emit-beq (+ hivecs-pa #x630)) ; Coarse Page Table -> L2 walk
    (emit-mov 0 1) (emit-mov 1 0) (emit-mov 2 0) (emit-mov 3 0)
    (emit-b (+ hivecs-pa #x6B0))
    (when (> *emit-pc* (+ hivecs-pa #x600))
      (error "SVC #0x2B header overflow"))

    (setq *emit-pc* (+ hivecs-pa #x600))    ; L1 Section
    (emit-lit 8 #xFFF00000) (emit-and-reg 1 6 8)
    (emit-lit 2 #x00100000)
    (emit-mov-lsr 3 7 10)   (emit-and-imm 3 3 #x03)
    (emit-mov 0 0)
    (emit-b (+ hivecs-pa #x6B0))
    (when (> *emit-pc* (+ hivecs-pa #x630))
      (error "SVC #0x2B section overflow"))

    (setq *emit-pc* (+ hivecs-pa #x630))    ; L2 Small Page walk
    (emit-lit 8 #xFFFFFC00) (emit-and-reg 7 7 8)
    (emit-mov-lsr 8 6 12)   (emit-and-imm 8 8 #xFF)
    (emit-ldr-idx4 7 7 8)
    (emit-and-imm 8 7 #x02)
    (emit-cmp-imm 8 2) (emit-bne (+ hivecs-pa #x690))
    (emit-lit 8 #xFFFFF000) (emit-and-reg 1 6 8)
    (emit-lit 2 #x00001000)
    (emit-mov-lsr 3 7 4)    (emit-and-imm 3 3 #x03)
    (emit-mov 0 0)
    (emit-b (+ hivecs-pa #x6B0))
    (when (> *emit-pc* (+ hivecs-pa #x690))
      (error "SVC #0x2B L2 walk overflow"))

    (setq *emit-pc* (+ hivecs-pa #x690))
    (emit-mov 0 1) (emit-mov 1 0) (emit-mov 2 0) (emit-mov 3 0)

    (setq *emit-pc* (+ hivecs-pa #x6B0))    ; SVC #0x2B epilogue
    (emit-add-imm 6 11 #x40)
    (emit-str-idx4 4 6 9)                   ; kern-log[0x40 + core*4] = #x2B
    (emit-lit 6 shared)
    (emit-add-imm 6 6 #x18)                 ; &shared.kern_qmem_cnt
    (let ((q-inc *emit-pc*))
      (declare (type u32 q-inc))
      (emit-ldrex 7 6)
      (emit-add-imm 7 7 1)
      (emit-strex 8 7 6)
      (emit-cmp-imm 8 0)
      (emit-bne q-inc))
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x700))
      (error "SVC #0x2B epilogue overflow"))

    ;; 6h) SVC #0x21 (ArbitrateAddress: LDREX/STREX kernel mutex) at +0x700
    (setq *emit-pc* (+ hivecs-pa #x700))
    (emit-add-imm 6 11 #x50)
    (emit-str-idx4 4 6 9)                   ; kern-log[0x50 + core*4] = #x21
    (emit-cmp-imm 1 0)
    (emit-bne (+ hivecs-pa #x7B0))          ; op != 0 -> unlock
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
    (emit-lit 6 shared)
    (emit-add-imm 6 6 #x10)                 ; &shared.kern_lock_cnt
    (let ((l-inc *emit-pc*))
      (declare (type u32 l-inc))
      (emit-ldrex 7 6)
      (emit-add-imm 7 7 1)
      (emit-strex 8 7 6)
      (emit-cmp-imm 8 0)
      (emit-bne l-inc))
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x7B0))
      (error "SVC #0x21 lock overflow"))

    (setq *emit-pc* (+ hivecs-pa #x7B0))    ; unlock path
    (emit-dmb-reg 6)
    (emit-mov 6 0)
    (emit-str 6 0 #x00)
    (emit-lit 6 shared)
    (emit-add-imm 6 6 #x14)                 ; &shared.kern_unlock_cnt
    (let ((u-inc *emit-pc*))
      (declare (type u32 u-inc))
      (emit-ldrex 7 6)
      (emit-add-imm 7 7 1)
      (emit-strex 8 7 6)
      (emit-cmp-imm 8 0)
      (emit-bne u-inc))
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x860))
      (error "SVC #0x21 unlock overflow"))

    ;; 6i) SVC #0x32 (SendSyncRequest -> ARM9 Process9) at +0x860
    (setq *emit-pc* (+ hivecs-pa #x860))
    (emit-mrs-spsr 2) (emit-and-imm 2 2 #x1F)
    (emit-mrs-cpsr 3) (emit-and-imm 3 3 #x1F)
    (emit-str 4 11 #x60)                    ; kern-log[0x60] = #x32
    (emit-str 2 11 #x64)                    ; kern-log[0x64] = #x10
    (emit-str 3 11 #x68)                    ; kern-log[0x68] = #x13
    (emit-str 0 11 #x6C)                    ; kern-log[0x6C] = pxi-handle (#x00120001)
    ;; Fold userland cmdbuf (vmsa_user_digest, crit_cnt, crit_sum) + DABT DFSR/DFAR + sched_digest
    (emit-ldr 6 5 #x80)                     ; cmdbuf[0] = #x00120080
    (emit-ldr 7 5 #x84)                     ; cmdbuf[1] = vmsa_user_digest (#xC0170114)
    (emit-ldr 8 5 #x88)                     ; cmdbuf[2] = crit_cnt (32)
    (emit-eor 7 7 8)
    (emit-ldr 8 5 #x8C)                     ; cmdbuf[3] = crit_sum (80)
    (emit-eor 7 7 8)
    (emit-ldr 8 11 #x24)                    ; DABT DFSR (#x0000080F)
    (emit-eor 7 7 8)
    (emit-ldr 8 11 #x28)                    ; DABT DFAR (#x00101000)
    (emit-eor 7 7 8)
    (emit-ldr 8 11 #x38)                    ; sched_digest (#x00468806)
    (emit-eor 7 7 8)                        ; r7 = a11_grand_token (#xC041916D)
    (emit-str 7 11 #x70)                    ; kern-log[0x70] = a11_grand_token
    ;; Forward (header, a11_grand_token, fcram-sys, sha-msg) over PXI11->9 + PXI_SYNC11 (#xC0)
    (emit-lit 4 #x10163000)
    (emit-str 6 4 #x08)                     ; PXI_SEND11 word 0 = #x00120080
    (emit-str 7 4 #x08)                     ; PXI_SEND11 word 1 = a11_grand_token
    (emit-lit 1 fcram-sys) (emit-str 1 4 #x08) ; PXI_SEND11 word 2 = fcram-sys
    (emit-lit 1 sha-msg)   (emit-str 1 4 #x08) ; PXI_SEND11 word 3 = sha-msg
    (emit-lit 1 #xA000C000)                 ; IRQ_EN | trigger ARM9 IRQ9 #12 | sync #xC0
    (emit-str 1 4 #x00)
    ;; Wait in WFI for ARM9 Process9 reply (PXI_SYNC9 -> GIC SPI #x50)
    (emit-wfi)
    (emit-ldr 3 10 #x0C)                    ; GICC_IAR -> #x50
    (emit-str 3 11 #x74)                    ; kern-log[0x74] = #x50
    (emit-str 3 10 #x10)                    ; GICC_EOIR = #x50
    (emit-ldrb 2 4 #x00)                    ; PXI_SYNC11 byte 0 -> #x9C
    (emit-str 2 11 #x78)                    ; kern-log[0x78] = #x9C
    (emit-ldr 6 4 #x0C)                     ; PXI_RECV11 word 0 = result (0)
    (emit-ldr 7 4 #x0C)                     ; PXI_RECV11 word 1 = grand_digest (#xDE9159B1)
    (emit-ldr 8 4 #x0C)                     ; PXI_RECV11 word 2 = tmr_summary (#xFFFFFFFC)
    (emit-str 6 11 #x7C)                    ; kern-log[0x7C] = result (0)
    (emit-str 7 11 #x80)                    ; kern-log[0x80] = grand_digest
    (emit-str 8 11 #x84)                    ; kern-log[0x84] = tmr_summary
    ;; Write reply into Core 0 userland TLS cmdbuf ([r5 + #x80..#x8C])
    (emit-lit 1 #x001200C0)
    (emit-str 1 5 #x80)                     ; cmdbuf[0] = #x001200C0
    (emit-str 6 5 #x84)                     ; cmdbuf[1] = result (0)
    (emit-str 7 5 #x88)                     ; cmdbuf[2] = grand_digest (#xDE9159B1)
    (emit-str 8 5 #x8C)                     ; cmdbuf[3] = tmr_summary (#xFFFFFFFC)
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #xA80))
      (error "SVC #0x32 handler overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x1000))
      (error "HIVECS Page 0 literal pool overflow"))

    ;; 6j) HIVECS Page 1 (#x1FFF5000, VA #xFFFF1000): SVC #0x27 New3DS System Services
    ;;     (Preserves r5=TPIDRURO, r10=GICC, r11=kern-log throughout!)
    (setq *emit-pc* (+ hivecs-pa #x1000) *emit-lit* (+ hivecs-pa #x1A00))
    (emit-str 4 11 #x90)                    ; kern-log[0x90] = #x27
    (emit-str 0 11 #x94)                    ; kern-log[0x94] = n3ds-handle (#x00070001)

    ;; L2C-310 (#x17E10000): ID/type/config, cache maint, EV_VAL0 -> GIC SPI #x76
    (emit-lit 4 #x17E10000)
    (emit-ldr 1 4 #x000) (emit-str 1 11 #x98) ; CACHE_ID = #x410000C8
    (emit-ldr 1 4 #x004) (emit-str 1 11 #x9C) ; CACHE_TYPE = #x1C100100
    (emit-lit 1 #x00020000) (emit-str 1 4 #x104)
    (emit-lit 1 #x00000111) (emit-str 1 4 #x108)
    (emit-lit 1 #x00000121) (emit-str 1 4 #x10C)
    (emit-lit 1 #x30000007) (emit-str 1 4 #xF60)
    (emit-mov 1 3)          (emit-str 1 4 #xF80)
    (emit-mov 1 1)          (emit-str 1 4 #x100)
    (emit-ldr 1 4 #x100) (emit-str 1 11 #xA0) ; CTRL = 1
    (emit-ldr 1 4 #x104) (emit-str 1 11 #xA4) ; AUX_CTRL = #x00020000
    (emit-lit 1 #x0000FFFF) (emit-str 1 4 #x77C)
    (emit-ldr 1 4 #x77C)
    (emit-mov 2 0)          (emit-str 2 4 #x730)
    (emit-ldr 2 4 #x730)
    (emit-orr 1 1 2)     (emit-str 1 11 #xA8) ; maint = 0
    (emit-mov 1 1)          (emit-str 1 4 #x214)
    (emit-mov 1 5)          (emit-str 1 4 #x208)
    (emit-mov 1 1)          (emit-str 1 4 #x200)
    (emit-lit 1 #xFFFFFFFF) (emit-str 1 4 #x210) ; EV_VAL0 saturate -> SPI #x76
    (emit-ldr 1 4 #x218) (emit-str 1 11 #xAC) ; INT_MASK_STAT = 1
    (emit-ldr 2 10 #x00C) (emit-str 2 11 #xB0) ; GICC_IAR = #x76
    (emit-mov 1 1)          (emit-str 1 4 #x220)
    (emit-str 2 10 #x010)                     ; GICC_EOIR = #x76
    (emit-ldr 1 4 #x21C) (emit-str 1 11 #xB4) ; INT_RAW = 0

    ;; CFG11 (#x10140FFC) & PDN (#x10141200..#x10141300) + PDN_LGR_SOCMODE GIC SPI #x59
    (emit-lit 4 #x10140FFC)
    (emit-ldr 1 4 #x000) (emit-str 1 11 #xB8) ; CFG11_SOCINFO = 7
    (emit-lit 4 #x10141200)
    (emit-mov 1 #x07) (emit-str 1 4 #x000)
    (emit-mov 1 #x03) (emit-str 1 4 #x020)
    (emit-mov 1 #x01) (emit-str 1 4 #x024)
    (emit-ldr 1 4 #x000) (emit-str 1 11 #xBC) ; PDN_GPU_CNT = 7
    (emit-ldr 1 5 #x84)                       ; userland requested PDN_LGR_SOCMODE (5)
    (emit-str 1 4 #x100)                      ; -> GIC SPI #x59
    (emit-ldr 2 10 #x00C) (emit-str 2 11 #xC0) ; GICC_IAR = #x59
    (emit-ldr 1 4 #x100)  (emit-str 1 11 #xC4) ; PDN_LGR_SOCMODE = 5
    (emit-str 2 10 #x010)                     ; GICC_EOIR = #x59

    ;; Live PL330 CDMA0 (#x10200000): 16B FCRAM #x2000B400 -> #x2000B420 -> GIC SPI #x40
    (emit-lit 4 #x10200000)
    (emit-mov 1 1)          (emit-str 1 4 #x020)
    (emit-lit 1 #x00A00000) (emit-str 1 4 #xD08)
    (emit-lit 1 cdma-prog)  (emit-str 1 4 #xD0C)
    (emit-mov 1 0)          (emit-str 1 4 #xD04) ; runs PL330 + SPI #x40
    (emit-ldr 2 10 #x00C) (emit-str 2 11 #xC8) ; GICC_IAR = #x40
    (emit-mov 1 1)          (emit-str 1 4 #x02C)
    (emit-str 2 10 #x010)
    (emit-lit 6 cdma-dst)
    (emit-ldr 1 6 #x00) (emit-str 1 11 #xCC)  ; cdma-dst[0] = #x116C0001
    (emit-ldr 1 6 #x0C) (emit-str 1 11 #xD0)  ; cdma-dst[3] = #x116C0004

    ;; CAM (#x10205000): trim + enable -> GIC SPI #x4E, drain 4 pixel words
    (emit-lit 4 #x10205000)
    (emit-lit 1 #x00100020) (emit-str 1 4 #x010)
    (emit-lit 1 #x00EF013F) (emit-str 1 4 #x014)
    (emit-lit 1 #x81000002) (emit-str 1 4 #x000) ; -> SPI #x4E
    (emit-ldr 1 4 #x000) (emit-str 1 11 #xD4) ; #x89000022
    (emit-ldr 2 10 #x00C) (emit-str 2 11 #xD8) ; GICC_IAR = #x4E
    (emit-ldr 6 4 #x004)
    (emit-ldr 7 4 #x004)
    (emit-ldr 8 4 #x004)
    (emit-ldr 9 4 #x004)
    (emit-str 2 10 #x010)
    (emit-str 6 11 #xDC)                      ; CAM pixel 0 = #xCA116001
    (emit-str 9 11 #xE0)                      ; CAM pixel 3 = #xCA116004
    (emit-ldr 1 4 #x000) (emit-str 1 11 #xE4) ; #x81000022

    ;; IR (#x1014B000): baud + loopback 4 bytes -> GIC SPI #x6D, assemble #x5B4A1116
    (emit-lit 4 #x1014B000)
    (emit-mov 1 #x73)        (emit-str 1 4 #x00C)
    (emit-lit 1 #x00000103)  (emit-str 1 4 #x000)
    (emit-mov 1 #x16) (emit-strb 1 4 #x008)
    (emit-mov 1 #x11) (emit-strb 1 4 #x008)
    (emit-mov 1 #x4A) (emit-strb 1 4 #x008)
    (emit-mov 1 #x5B) (emit-strb 1 4 #x008)
    (emit-ldr 1 4 #x004) (emit-str 1 11 #xE8) ; IR_STAT = #x80000405
    (emit-ldr 2 10 #x00C) (emit-str 2 11 #xEC) ; GICC_IAR = #x6D
    (emit-ldrb 6 4 #x008)
    (emit-ldrb 7 4 #x008) (emit-orr-lsl 6 6 7 8)
    (emit-ldrb 7 4 #x008) (emit-orr-lsl 6 6 7 16)
    (emit-ldrb 7 4 #x008) (emit-orr-lsl 6 6 7 24)
    (emit-str 2 10 #x010)
    (emit-mov 1 0) (emit-str 1 4 #x000)
    (emit-str 6 11 #xF0)                      ; IR loopback = #x5B4A1116

    ;; NSPI1 (#x10142000) NVRAM RDID + SPI #x58, CODEC reg 5, and NSPI2 (#x10143000)
    (emit-lit 4 #x10142000)
    (emit-lit 1 #x0000A040) (emit-str 1 4 #x000) ; -> SPI #x58
    (emit-ldr 2 10 #x00C) (emit-str 2 11 #xF4) ; GICC_IAR = #x58
    (emit-mov 1 1)          (emit-str 1 4 #x01C)
    (emit-str 2 10 #x010)
    (emit-mov 1 #x9F)       (emit-strb 1 4 #x00C)
    (emit-mov 1 1)          (emit-str 1 4 #x004)
    (emit-ldr 1 4 #x00C) (emit-str 1 11 #xF8) ; JEDEC = #x00124020
    (emit-mov 1 #x0F)       (emit-str 1 4 #x018)
    (emit-mov 1 2)          (emit-str 1 4 #x008)
    (emit-lit 1 #x0000A000) (emit-str 1 4 #x000)
    (emit-lit 1 #x0000B60A) (emit-strh 1 4 #x00C)
    (emit-mov 1 1)          (emit-str 1 4 #x004)
    (emit-mov 1 1)          (emit-str 1 4 #x008)
    (emit-lit 1 #x00008000) (emit-str 1 4 #x000)
    (emit-mov 1 #x0B)       (emit-strb 1 4 #x00C)
    (emit-mov 1 1)          (emit-str 1 4 #x004)
    (emit-ldr 1 4 #x00C) (emit-str 1 11 #xFC) ; CODEC reg 5 = #xB6
    (emit-mov 1 #x0F)       (emit-str 1 4 #x01C)
    (emit-lit 4 #x10143000)
    (emit-lit 1 #x1162AA55) (emit-str 1 4 #x00C)
    (emit-ldr 1 4 #x00C) (emit-str 1 11 #x100) ; NSPI2 FIFO = #x1162AA55

    ;; Write New3DS system service summary into userland TLS cmdbuf ([r5 + #x80..#x98])
    (emit-lit 1 #x000A0080) (emit-str 1 5 #x80)
    (emit-mov 1 0)          (emit-str 1 5 #x84)
    (emit-ldr 1 11 #x98)    (emit-str 1 5 #x88) ; L2C CACHE_ID
    (emit-ldr 1 11 #xD0)    (emit-str 1 5 #x8C) ; CDMA0 dst[3]
    (emit-ldr 1 11 #xE0)    (emit-str 1 5 #x90) ; CAM pixel 3
    (emit-ldr 1 11 #xF0)    (emit-str 1 5 #x94) ; IR loopback
    (emit-ldr 1 11 #xF8)    (emit-str 1 5 #x98) ; NSPI1 JEDEC
    (emit-mov 0 0)
    (emit-w #xE8BD4FF0)
    (emit-w #xE1B0F00E)
    (when (> *emit-pc* (+ hivecs-pa #x1A00))
      (error "SVC #0x27 handler overflow"))
    (when (> *emit-lit* (+ hivecs-pa #x2000))
      (error "HIVECS Page 1 literal pool overflow"))

    ;; 7) Assemble Shared Quad-ARM11 NATIVE_FIRM Kernel Init at #x1FF80000 (lit #x1FF80380)
    (setq *emit-arm9* 0 *emit-pc* a11-kern *emit-lit* (+ a11-kern #x380))
    (emit-mrc-p15 5 0 0 5)
    (emit-and-imm 5 5 3)                    ; r5 = core_id (0..3)
    (emit-add-imm 6 5 1)                    ; r6 = core_id + 1 (1..4)
    (emit-lit 13 svc-sp0)
    (emit-add-lsl 13 13 6 9)                ; SP_svc = svc-sp0 + (core+1)*#x200
    ;; Enable VFPv2 (CPACR + FPEXC.EN)
    (emit-lit 0 #x00F00000) (emit-mcr-p15 0 1 0 2)
    (emit-lit 0 #x40000000) (emit-vmsr-fpexc 0)
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-kern #x200))           ; Cores 1..3 -> secondary init

    ;; Core 0 (Process A, ASID=1): VMSA + PXI11 + TCB A/B -> launch Thread A
    (emit-mov 0 0)          (emit-mcr-p15 0 2 0 2) ; TTBCR = 0
    (emit-lit 0 ttbr0-a)    (emit-mcr-p15 0 2 0 0) ; TTBR0 = ttbr0-a
    (emit-lit 0 ctx-a)      (emit-mcr-p15 0 13 0 1) ; CONTEXTIDR = ASID=1
    (emit-mov 0 1)          (emit-mcr-p15 0 3 0 0) ; DACR = 1
    (emit-mov 0 0)          (emit-mcr-p15 0 8 7 0) ; TLBIALL
    (emit-lit 0 #x00052079) (emit-mcr-p15 0 1 0 0) ; SCTLR: M=1, V=1
    ;; Enable PXI11 FIFO + PXI_SYNC11 IRQ_EN on Core 0
    (emit-lit 4 #x10163000)
    (emit-lit 0 #x00008000) (emit-str 0 4 #x04)
    (emit-lit 0 #x80000000) (emit-str 0 4 #x00)
    ;; Initialize TCB A
    (emit-lit 11 tcb-a)
    (emit-lit 0 r4-a)         (emit-str 0 11 #x10)
    (emit-lit 0 r5-a)         (emit-str 0 11 #x14)
    (emit-lit 0 r6-a)         (emit-str 0 11 #x18)
    (emit-lit 0 r7-a)         (emit-str 0 11 #x1C)
    (emit-lit 0 usr-sp-a)     (emit-str 0 11 #x34)
    (emit-lit 0 lr-a)         (emit-str 0 11 #x38)
    (emit-lit 0 a11-thread-a) (emit-str 0 11 #x3C)
    (emit-mov 0 #xD0)         (emit-str 0 11 #x40)
    (emit-lit 0 tls-thr-a)    (emit-str 0 11 #x44)
    (emit-lit 0 s0-a)         (emit-str 0 11 #x48)
    (emit-lit 0 s1-a)         (emit-str 0 11 #x4C)
    (emit-mov 0 1)            (emit-str 0 11 #x50)
    ;; Initialize TCB B
    (emit-lit 12 tcb-b)
    (emit-lit 0 r4-b)         (emit-str 0 12 #x10)
    (emit-lit 0 r5-b)         (emit-str 0 12 #x14)
    (emit-lit 0 r6-b)         (emit-str 0 12 #x18)
    (emit-lit 0 r7-b)         (emit-str 0 12 #x1C)
    (emit-lit 0 usr-sp-b)     (emit-str 0 12 #x34)
    (emit-lit 0 lr-b)         (emit-str 0 12 #x38)
    (emit-lit 0 a11-thread-b) (emit-str 0 12 #x3C)
    (emit-mov 0 #xD0)         (emit-str 0 12 #x40)
    (emit-lit 0 tls-thr-b)    (emit-str 0 12 #x44)
    (emit-lit 0 s0-b)         (emit-str 0 12 #x48)
    (emit-lit 0 s1-b)         (emit-str 0 12 #x4C)
    (emit-mov 0 1)            (emit-str 0 12 #x50)
    ;; Record TCB pointers and launch Thread A via HIVECS sched_restore_tcb!
    (emit-lit 10 sched-state)
    (emit-mov 0 0) (emit-str 0 10 #x00)
    (emit-str 11 10 #x1C)
    (emit-str 12 10 #x20)
    (emit-lit 0 (+ #xFFFF0000 restore-off))
    (emit-bx 0)
    (when (> *emit-pc* (+ a11-kern #x200))
      (error "Core 0 kernel init overflow"))

    ;; Cores 1..3 (Process B, TTBR0-B, ASID=2/3/4) at a11-kern + #x200
    (setq *emit-pc* (+ a11-kern #x200))
    (emit-mov 0 0)          (emit-mcr-p15 0 2 0 2)
    (emit-lit 0 ttbr0-b)    (emit-mcr-p15 0 2 0 0) ; TTBR0 = ttbr0-b
    (emit-orr-lsl 0 6 6 16) (emit-mcr-p15 0 13 0 1) ; CONTEXTIDR = ((core+1)<<16)|(core+1)
    (emit-mov 0 1)          (emit-mcr-p15 0 3 0 0)
    (emit-mov 0 0)          (emit-mcr-p15 0 8 7 0)
    (emit-lit 0 #x00052079) (emit-mcr-p15 0 1 0 0)
    ;; Per-core TPIDRURO = tls-base + core_id * #x100
    (emit-lit 2 tls-base)
    (emit-add-lsl 2 2 5 8)
    (emit-mcr-p15 2 13 0 3)
    (emit-str 5 2 #x00)                     ; [TLS + #x00] = core_id (1..3)
    ;; Drop to User Mode (#xD0) -> a11-user
    (emit-lit 3 user-sp0)
    (emit-add-lsl 3 3 6 8)                  ; SP_usr = user-sp0 + (core+1)*#x100
    (emit-lit 1 a11-user)
    (emit-msr-cpsr-c #xD0)
    (emit-mov-reg 13 3)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern #x380))
      (error "Secondary core kernel init overflow"))
    (when (> *emit-lit* (+ a11-kern #x500))
      (error "Kernel init literal pool overflow"))

    ;; 8) Assemble Core 0 Post-KThread Finalize at #x1FF80500 (lit #x1FF80700):
    ;;    Verifies SVC mode #x13 + sched_digest (#x00468806), configures Core 0 TLS,
    ;;    and drops Core 0 to User mode (#x10) at a11-user!
    (setq *emit-arm9* 0 *emit-pc* a11-kern-fin *emit-lit* (+ a11-kern-fin #x200))
    (emit-mov 8 0)
    (emit-lit 10 sched-state)
    (emit-lit 11 kern-log)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x34)                    ; kern-log[0x34] = #x13 (SVC mode)
    (emit-chk-reg 2 #x13)
    (emit-ldr 2 10 #x04)                    ; switch_cnt (6)
    (emit-ldr 3 10 #x0C)                    ; ptimer_cnt (6)
    (emit-mov-lsl 2 2 16)
    (emit-orr 2 2 3)                        ; #x00060006
    (emit-lit 5 thr-a-log)
    (emit-ldr 6 5 #x04) (emit-eor 2 2 6)
    (emit-ldr 7 5 #x18) (emit-eor 2 2 7)
    (emit-lit 5 thr-b-log)
    (emit-ldr 6 5 #x04) (emit-eor 2 2 6)
    (emit-ldr 7 5 #x18) (emit-eor 2 2 7)    ; r2 = sched_digest (#x00468806)
    (emit-str 2 11 #x38)                    ; kern-log[0x38] = sched_digest
    (emit-chk-reg 2 sched-digest)
    (emit-str 8 11 #x3C)                    ; kern-log[0x3C] = kern-fin diff (0)
    ;; Set Core 0 TPIDRURO = tls-base (#x1FF83000), [TLS+0]=0, drop to User mode -> a11-user
    (emit-lit 2 tls-base)
    (emit-mcr-p15 2 13 0 3)
    (emit-mov 0 0)
    (emit-str 0 2 #x00)
    (emit-lit 3 (+ user-sp0 #x100))         ; Core 0 SP_usr = #x1FF83900
    (emit-lit 1 a11-user)
    (emit-msr-cpsr-c #xD0)
    (emit-mov-reg 13 3)
    (emit-bx 1)
    (when (> *emit-pc* (+ a11-kern-fin #x200))
      (error "a11-kern-fin code overflow"))
    (when (> *emit-lit* (+ a11-kern-fin #x300))
      (error "a11-kern-fin literal pool overflow"))

    ;; 9) Assemble Core 0 Userland Thread A (#x1FF80800) & Thread B (#x1FF81000)
    (emit-user-thread a11-thread-a (+ a11-thread-a #x400) thr-a-log tls-thr-a usr-sp-a lr-a stk-can-a
                      r4-a r5-a r6-a r7-a s0-a s1-a s2-a chk-a)
    (emit-user-thread a11-thread-b (+ a11-thread-b #x400) thr-b-log tls-thr-b usr-sp-b lr-b stk-can-b
                      r4-b r5-b r6-b r7-b s0-b s1-b s2-b chk-b)

    ;; 10) Assemble Shared Quad-ARM11 Userland at #x1FF81800 (lit #x1FF82000)
    ;;     Live across all phases: r4=TPIDRURO, r5=core_id, r8=diff(0), r9=shared, r11=user-log[c]
    (setq *emit-arm9* 0 *emit-pc* a11-user *emit-lit* (+ a11-user #x800))
    (emit-mov 8 0)
    (emit-mrc-p15 4 13 0 3)                 ; r4 = TPIDRURO
    (emit-ldr 5 4 #x00)                     ; r5 = core_id (0..3)
    (emit-lit 11 user-log)
    (emit-add-lsl 11 11 5 7)                ; r11 = user-log + core_id * #x80
    (emit-lit 9 shared)                     ; r9 = shared (#x1FF82600)
    ;; Verify initial User Mode (#x10) and distinct TPIDRURO
    (emit-str 5 11 #x00)                    ; user-log[c][0x00] = core_id
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x04)                    ; user-log[c][0x04] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 4 11 #x08)                    ; user-log[c][0x08] = TPIDRURO
    (emit-lit 0 tls-base)
    (emit-add-lsl 0 0 5 8)
    (emit-eor 1 4 0)
    (emit-orr 8 8 1)
    ;; Dispatch Phase A: Core 0 -> +0x0A0, Core 1 -> +0x2C0, Cores 2..3 -> +0x380
    (emit-cmp-imm 5 0) (emit-beq (+ a11-user #x0A0))
    (emit-cmp-imm 5 1) (emit-beq (+ a11-user #x2C0))
    (emit-b (+ a11-user #x380))
    (when (> *emit-pc* (+ a11-user #x0A0))
      (error "Userland prolog overflow"))

    ;; Phase A (Core 0, Process A, ASID=1) at +0x0A0: VMSA Isolation + SVC #0x01 + DABT
    (setq *emit-pc* (+ a11-user #x0A0))
    (emit-lit 6 shared-va)
    (emit-lit 2 secret-a)   (emit-str 2 6 0) ; [#x00100000] = "PROA" -> PA #x20010000
    (emit-lit 2 #xAA110001) (emit-str 2 6 4)
    (emit-mov 2 1)          (emit-str 2 9 #x40) ; sync_core0_wrote = 1
    (let ((wait-c1 *emit-pc*))
      (declare (type u32 wait-c1))
      (emit-ldr 2 9 #x44)
      (emit-cmp-imm 2 1)
      (emit-bne wait-c1))
    ;; Verify zero cross-process clobbering on VA #x00100000
    (emit-ldr 7 6 0) (emit-str 7 11 #x20) (emit-chk-reg 7 secret-a)
    (emit-ldr 2 6 4) (emit-str 2 11 #x24) (emit-chk-reg 2 #xAA110001)
    ;; Dynamic SVC #0x01 ControlMemory: OP_MAP -> Write -> OP_PROT -> RO DABT -> OP_UNMAP
    (emit-mov 0 3) (emit-lit 1 dyn-va) (emit-lit 2 dyn-pa) (emit-mov 3 3)
    (emit-swi #x01)
    (emit-mov-reg 2 0) (emit-str 2 11 #x28) (emit-chk-reg 2 0)
    (emit-lit 6 dyn-va)
    (emit-lit 2 dyn-val) (emit-str 2 6 0)
    (emit-ldr 7 6 0) (emit-str 7 11 #x2C) (emit-chk-reg 7 dyn-val)
    ;; Re-protect User-RO (OP_PROT=4) and trigger live HIVECS DABT
    (emit-mov 0 4) (emit-lit 1 dyn-va) (emit-mov 2 0) (emit-mov 3 1)
    (emit-swi #x01)
    (emit-mov-reg 2 0) (emit-str 2 11 #x30) (emit-chk-reg 2 0)
    (emit-lit 3 #xBAD00120)
    (emit-msr-cpsr-f-zero)                  ; deterministic SPSR_abt == #x000000D0
    (setq dabt-pc *emit-pc*)
    (emit-str 3 6 0)                        ; FAULTS! DABT logs & skips via SUBS pc,lr,#4
    ;; Verify VA #x00101000 unmodified and mode still User #x10
    (emit-ldr 7 6 0) (emit-str 7 11 #x34) (emit-chk-reg 7 dyn-val)
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F) (emit-chk-reg 2 #x10)
    ;; Unmap VA #x00101000 (OP_UNMAP=1)
    (emit-mov 0 1) (emit-lit 1 dyn-va) (emit-mov 2 0) (emit-mov 3 0)
    (emit-swi #x01)
    (emit-mov-reg 2 0) (emit-str 2 11 #x38) (emit-chk-reg 2 0)
    ;; Wait for Core 1 done and compute vmsa_user_digest = secret-a ^ secret-b ^ dyn-val
    (let ((wait-c1-done *emit-pc*))
      (declare (type u32 wait-c1-done))
      (emit-ldr 2 9 #x4C)
      (emit-cmp-imm 2 1)
      (emit-bne wait-c1-done))
    (emit-ldr 2 11 #x20)                    ; secret-a
    (emit-ldr 3 9 #x48)                     ; secret-b
    (emit-chk-reg 3 secret-b)
    (emit-eor 2 2 3)
    (emit-ldr 3 11 #x34)                    ; dyn-val
    (emit-eor 2 2 3)                        ; vmsa_user_digest (#xC0170114)
    (emit-str 2 11 #x3C)
    (emit-chk-reg 2 vmsa-user-digest)
    (emit-b (+ a11-user #x380))
    (when (> *emit-pc* (+ a11-user #x2C0))
      (error "Core 0 Phase A overflow"))

    ;; Phase A (Core 1, Process B, ASID=2) at +0x2C0: VMSA Isolation at same VA #x00100000
    (setq *emit-pc* (+ a11-user #x2C0))
    (emit-lit 6 shared-va)
    (emit-lit 2 secret-b)   (emit-str 2 6 0) ; [#x00100000] = "PROB" -> PA #x20011000
    (emit-lit 2 #xBB220002) (emit-str 2 6 4)
    (emit-mov 2 1)          (emit-str 2 9 #x44) ; sync_core1_wrote = 1
    (let ((wait-c0 *emit-pc*))
      (declare (type u32 wait-c0))
      (emit-ldr 2 9 #x40)
      (emit-cmp-imm 2 1)
      (emit-bne wait-c0))
    (emit-ldr 7 6 0) (emit-str 7 11 #x20) (emit-chk-reg 7 secret-b)
    (emit-ldr 2 6 4) (emit-str 2 11 #x24) (emit-chk-reg 2 #xBB220002)
    (emit-str 7 9 #x48)                     ; publish secret-b
    (emit-mov 2 1) (emit-str 2 9 #x4C)      ; sync_core1_done = 1
    (emit-b (+ a11-user #x380))
    (when (> *emit-pc* (+ a11-user #x380))
      (error "Core 1 Phase A overflow"))

    ;; Phase B (All 4 ARM11 Cores) at +0x380: SVC #0x2B QueryMemory + SVC #0x21 ArbitrateAddress
    (setq *emit-pc* (+ a11-user #x380))
    ;; Query 1: #x1FF80000 -> User RW Section (AP=3)
    (emit-lit 0 #x1FF80000) (emit-swi #x2B)
    (emit-mov-reg 6 0) (emit-mov-reg 7 1) (emit-mov-reg 10 2) (emit-mov-reg 12 3)
    (emit-chk-reg 6 0) (emit-chk-reg 7 #x1FF00000) (emit-chk-reg 10 #x00100000) (emit-chk-reg 12 3)
    (emit-str 12 11 #x0C)
    ;; Query 2: #x20000000 -> Kernel-only Section (AP=1)
    (emit-lit 0 #x20000000) (emit-swi #x2B)
    (emit-mov-reg 6 0) (emit-mov-reg 7 1) (emit-mov-reg 10 2) (emit-mov-reg 12 3)
    (emit-chk-reg 6 0) (emit-chk-reg 7 #x20000000) (emit-chk-reg 10 #x00100000) (emit-chk-reg 12 1)
    (emit-str 12 11 #x10)
    ;; Query 3: #xFFFF0000 -> HIVECS L2 Small Page (4 KiB, AP=1)
    (emit-lit 0 #xFFFF0000) (emit-swi #x2B)
    (emit-mov-reg 6 0) (emit-mov-reg 7 1) (emit-mov-reg 10 2) (emit-mov-reg 12 3)
    (emit-chk-reg 6 0) (emit-chk-reg 7 #xFFFF0000) (emit-chk-reg 10 #x00001000) (emit-chk-reg 12 1)
    (emit-str 10 11 #x14)
    ;; Contended SVC #0x21 ArbitrateAddress mutex: 8 iterations per core
    (emit-mov 6 8)
    (emit-add-imm 7 5 1)                    ; core_id + 1 (1..4)
    (emit-mov-reg 10 9)                     ; &shared.arb_mutex
    (let ((arb-iter *emit-pc*))
      (declare (type u32 arb-iter))
      (emit-mov-reg 0 10) (emit-mov 1 0) (emit-swi #x21)
      (emit-mov-reg 2 0) (emit-chk-reg 2 0)
      (emit-ldr 2 9 #x04) (emit-add-imm 2 2 1) (emit-str 2 9 #x04)
      (emit-ldr 2 9 #x08) (emit-add-reg 2 2 7) (emit-str 2 9 #x08)
      (emit-mov-reg 0 10) (emit-mov 1 1) (emit-swi #x21)
      (emit-mov-reg 2 0) (emit-chk-reg 2 0)
      (emit-sub-imm 6 6 1) (emit-cmp-imm 6 0) (emit-bne arb-iter))
    ;; Barrier: all 4 cores finish critical section
    (emit-add-imm 10 9 #x0C)
    (let ((done-inc *emit-pc*))
      (declare (type u32 done-inc))
      (emit-ldrex 2 10) (emit-add-imm 2 2 1) (emit-strex 3 2 10)
      (emit-cmp-imm 3 0) (emit-bne done-inc))
    (let ((wait-all *emit-pc*))
      (declare (type u32 wait-all))
      (emit-ldr 2 9 #x0C) (emit-cmp-imm 2 4) (emit-bne wait-all))
    (emit-ldr 6 9 #x04) (emit-chk-reg 6 32)
    (emit-ldr 7 9 #x08) (emit-chk-reg 7 80)
    ;; Cores 1..3 park cleanly; Core 0 continues to Phase C
    (emit-cmp-imm 5 0)
    (emit-bne (+ a11-user #x760))
    (when (> *emit-pc* (+ a11-user #x5C0))
      (error "Phase B overflow"))

    ;; Phase C (Core 0 only) at +0x5C0: New3DS SVC #0x27 + ARM9 Process9 SVC #0x32
    (setq *emit-pc* (+ a11-user #x5C0))
    ;; 10a) Invoke SVC #0x27 (New3DS System Services)
    (emit-lit 2 #x000A0040) (emit-str 2 4 #x80)
    (emit-mov 2 5)          (emit-str 2 4 #x84) ; requested PDN_LGR_SOCMODE = 5
    (emit-lit 0 n3ds-handle)
    (emit-swi #x27)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 #x000A0080)
    (emit-ldr 2 4 #x84) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x88) (emit-str 2 11 #x40) (emit-chk-reg 2 #x410000C8)
    (emit-ldr 2 4 #x8C) (emit-str 2 11 #x44) (emit-chk-reg 2 #x116C0004)
    (emit-ldr 2 4 #x90) (emit-str 2 11 #x48) (emit-chk-reg 2 #xCA116004)
    (emit-ldr 2 4 #x94) (emit-str 2 11 #x4C) (emit-chk-reg 2 #x5B4A1116)
    (emit-ldr 2 4 #x98) (emit-str 2 11 #x50) (emit-chk-reg 2 #x00124020)
    ;; 10b) Invoke SVC #0x32 (SendSyncRequest -> ARM9 Process9)
    (emit-lit 2 #x00120080) (emit-str 2 4 #x80)
    (emit-ldr 2 11 #x3C)    (emit-str 2 4 #x84) ; vmsa_user_digest (#xC0170114)
    (emit-str 6 4 #x88)                         ; crit_cnt (32)
    (emit-str 7 4 #x8C)                         ; crit_sum (80)
    (emit-lit 0 pxi-handle)
    (emit-swi #x32)
    (emit-mov-reg 2 0) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x80) (emit-chk-reg 2 #x001200C0)
    (emit-ldr 2 4 #x84) (emit-chk-reg 2 0)
    (emit-ldr 2 4 #x88) (emit-str 2 11 #x54) (emit-chk-reg 2 grand-digest)
    (emit-ldr 2 4 #x8C) (emit-str 2 11 #x58) (emit-chk-reg 2 tmr-summary)
    (when (> *emit-pc* (+ a11-user #x760))
      (error "Phase C overflow"))

    ;; a11-finish at +0x760: verify final User mode (#x10), log r8==0, park
    (setq *emit-pc* (+ a11-user #x760))
    (emit-mrs-cpsr 2) (emit-and-imm 2 2 #x1F)
    (emit-str 2 11 #x18)                    ; user-log[c][0x18] = #x10
    (emit-chk-reg 2 #x10)
    (emit-str 8 11 #x1C)                    ; user-log[c][0x1C] = 0 (on-CPU diff)
    (setq a11-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ a11-user #x800))
      (error "ARM11 userland code overflow"))
    (when (> *emit-lit* (+ a11-user #xC00))
      (error "ARM11 userland literal pool overflow"))

    ;; 11) Assemble ARM946E-S Process9 PXI Service at #x08000000 (lit #x08000800)
    (setq *emit-arm9* 1 *emit-pc* p9-entry *emit-lit* (+ p9-entry #x800))
    (emit-mov 8 0)                          ; r8 = Process9 on-CPU mismatch accumulator
    (emit-lit 4 #x10008000)                 ; r4 = PXI9 base
    (emit-lit 10 #x10001000)                ; r10 = IRQ9 base
    (emit-lit 11 p9-log)                    ; r11 = p9-log (#x08002000)

    ;; Woken from WFI on PXI_SYNC11 (IRQ9 #12): ack IRQ9_IF, pop 4 request words
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x00) (emit-str 3 10 #x04) (emit-chk-reg 3 #x00001000)
    (emit-ldrb 2 4 #x00) (emit-str 2 11 #x04) (emit-chk-reg 2 #xC0)
    (emit-ldr 2 4 #x0C)  (emit-str 2 11 #x08) (emit-chk-reg 2 #x00120080)
    (emit-ldr 7 4 #x0C)  (emit-str 7 11 #x0C) (emit-chk-reg 7 a11-grand-token) ; r7 = digest accum
    (emit-ldr 6 4 #x0C)  (emit-str 6 11 #x10) (emit-chk-reg 6 fcram-sys)
    (emit-ldr 9 4 #x0C)  (emit-str 9 11 #x14) (emit-chk-reg 9 sha-msg)

    ;; 11a) Live PL330 XDMA (#x1000C000): copy 16B ARM9 WRAM -> FCRAM fcram-sys + IRQ9 #28
    (emit-lit 5 #x1000C000)
    (emit-ldr 2 5 #xE00) (emit-str 2 11 #x18) (emit-chk-reg 2 #x00038171)
    (emit-ldr 2 5 #xE0C) (emit-str 2 11 #x1C) (emit-chk-reg 2 #x000000FF)
    (emit-mov 2 8)          (emit-str 2 5 #x020)
    (emit-lit 2 #x02A00000) (emit-str 2 5 #xD08)
    (emit-lit 2 xdma-mc)    (emit-str 2 5 #xD0C)
    (emit-mov 2 0)          (emit-str 2 5 #xD04)
    (emit-ldr 2 5 #x024) (emit-str 2 11 #x20) (emit-chk-reg 2 #x08)
    (emit-mov 2 8)          (emit-str 2 5 #x02C)
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x24) (emit-str 3 10 #x04) (emit-chk-reg 3 #x10000000)

    ;; 11b) Read OTP hardware registers (#x10012000..#x10012004)
    (emit-lit 5 #x10012000)
    (emit-ldr 2 5 #x00) (emit-str 2 6 #x10) (emit-str 2 11 #x28) (emit-eor 7 7 2) (emit-chk-reg 2 otp-w0)
    (emit-ldr 2 5 #x04) (emit-str 2 6 #x14) (emit-str 2 11 #x2C) (emit-eor 7 7 2) (emit-chk-reg 2 otp-w1)

    ;; 11c) Hardware AES Keyslot #x2C Scrambler (#x10009000) + ECB Encrypt & Decrypt + IRQ9 #15
    (emit-lit 5 #x10009000)
    (emit-lit 2 #x0000AC2C) (emit-str 2 5 #x010)
    (emit-lit 2 #x10402345) (emit-str 2 5 #x104)
    (emit-lit 2 #x6789ABCD) (emit-str 2 5 #x104)
    (emit-lit 2 #xEFFEDCBA) (emit-str 2 5 #x104)
    (emit-lit 2 #x98765432) (emit-str 2 5 #x104)
    (emit-lit 2 #x10401122) (emit-str 2 5 #x108)
    (emit-lit 2 #x33445566) (emit-str 2 5 #x108)
    (emit-lit 2 #x778899AA) (emit-str 2 5 #x108)
    (emit-lit 2 #xBBCCDDEE) (emit-str 2 5 #x108)
    ;; Encrypt
    (emit-lit 2 #x00010000) (emit-str 2 5 #x004)
    (emit-lit 2 #xF8C00C00) (emit-str 2 5 #x000)
    (dotimes (i 4)
      (emit-ldr 2 6 (* i 4))
      (emit-str 2 5 #x008))
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x30) (emit-str 3 10 #x04) (emit-chk-reg 3 #x00008000)
    (dotimes (i 4)
      (emit-ldr 2 5 #x00C)
      (emit-str 2 6 (+ #x20 (* i 4)))
      (emit-eor 7 7 2))
    ;; Decrypt & verify round-trip
    (emit-lit 2 #x00010000) (emit-str 2 5 #x004)
    (emit-lit 2 #xF0C00C00) (emit-str 2 5 #x000)
    (dotimes (i 4)
      (emit-ldr 2 6 (+ #x20 (* i 4)))
      (emit-str 2 5 #x008))
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x34) (emit-str 3 10 #x04) (emit-chk-reg 3 #x00008000)
    (dotimes (i 4)
      (emit-ldr 2 5 #x00C)
      (emit-str 2 6 (+ #x30 (* i 4)))
      (emit-ldr 3 6 (* i 4))
      (emit-eor 1 2 3)
      (emit-orr 8 8 1))

    ;; 11d) Hardware TIMER0 -> TIMER1 Cascade Overflow (#x10003000/#x10003004) + IRQ9 #8/#9
    (emit-lit 4 #x10003000)
    (emit-lit 1 #x00C4FFFE) (emit-str 1 4 #x04)
    (emit-lit 1 #x00C0FFFA)
    (emit-lit 2 #x0000FFFA)
    (emit-lit 3 #x0000FFFE)
    (emit-str 1 4 #x00)
    (emit-str 2 4 #x00)
    (emit-str 3 4 #x04)
    (emit-ldr 5 4 #x00)                     ; TIMER0 = #x0000FFFC
    (emit-ldr 2 4 #x04)                     ; TIMER1 = #x0000FFFF
    (emit-ldr 3 10 #x04)                    ; IRQ9_IF = #x00000300
    (emit-str 3 10 #x04)
    (emit-ldr 12 10 #x04)                   ; post-W1C IRQ9_IF = 0
    (emit-str 5 11 #x38)  (emit-chk-reg 5 #x0000FFFC)
    (emit-str 2 11 #x3C)  (emit-chk-reg 2 #x0000FFFF)
    (emit-str 3 11 #x40)  (emit-chk-reg 3 #x00000300)
    (emit-str 12 11 #x44) (emit-chk-reg 12 0)
    (emit-orr-lsl 12 5 2 16)                ; #xFFFFFFFC
    (emit-str 12 11 #x48) (emit-chk-reg 12 tmr-summary)

    ;; 11e) Hardware SHA-224 (#x1000A000, mode 1, OUT_BE, IRQ9 #21) over 64B FCRAM message
    (emit-lit 4 #x1000A000)
    (emit-mov 1 #x1D) (emit-str 1 4 #x00)
    (emit-mov-reg 2 9)
    (emit-mov 3 16)
    (let ((sha-feed *emit-pc*))
      (declare (type u32 sha-feed))
      (emit-ldr-post 1 2 4)
      (emit-str 1 4 #x80)
      (emit-sub-imm 3 3 1) (emit-cmp-imm 3 0) (emit-bne sha-feed))
    (emit-mov 1 #x1E) (emit-str 1 4 #x00)
    (emit-ldr 3 10 #x04) (emit-str 3 11 #x4C) (emit-str 3 10 #x04) (emit-chk-reg 3 #x00200000)
    (emit-lit 2 sha-out)
    (emit-ldr 5 4 #x40) (emit-str 5 2 #x00) (emit-chk-reg 5 sha-h0)
    (emit-ldr 3 4 #x44) (emit-str 3 2 #x04) (emit-chk-reg 3 sha-h1)
    (emit-ldr 3 4 #x48) (emit-str 3 2 #x08) (emit-chk-reg 3 sha-h2)
    (emit-ldr 3 4 #x4C) (emit-str 3 2 #x0C) (emit-chk-reg 3 sha-h3)
    (emit-ldr 3 4 #x50) (emit-str 3 2 #x10) (emit-chk-reg 3 sha-h4)
    (emit-ldr 3 4 #x54) (emit-str 3 2 #x14) (emit-chk-reg 3 sha-h5)
    (emit-ldr 3 4 #x58) (emit-str 3 2 #x18) (emit-chk-reg 3 sha-h6)
    ;; Fold SHA-224 H0 into grand_digest (#xDE9159B1) and reply over PXI9->11 + SPI #x50
    (emit-eor 7 7 5)
    (emit-str 7 11 #x50) (emit-chk-reg 7 grand-digest)
    (emit-str 8 11 #x54)
    (emit-lit 4 #x10008000)
    (emit-ldr 12 11 #x48)                   ; reload tmr_summary (#xFFFFFFFC)
    (emit-str 8 4 #x08)                     ; PXI_SEND9 word 0 = result (0)
    (emit-str 7 4 #x08)                     ; PXI_SEND9 word 1 = grand_digest (#xDE9159B1)
    (emit-str 12 4 #x08)                    ; PXI_SEND9 word 2 = tmr_summary (#xFFFFFFFC)
    (emit-lit 1 #xA0009C00)                 ; IRQ_EN | trigger ARM11 SPI #x50 | sync #x9C
    (emit-str 1 4 #x00)
    (setq a9-park *emit-pc*)
    (emit-park)
    (when (> *emit-pc* (+ p9-entry #x800))
      (error "ARM9 Process9 code overflow"))
    (when (> *emit-lit* (+ p9-entry #xC00))
      (error "ARM9 Process9 literal pool overflow"))

    ;; 12) Launch all 4 ARM11 cores in SVC (#xD3) + banked SP_abt, and ARM9 halted in WFI
    (setf (arm-pc *arm11-0*) a11-kern (arm-cpsr *arm11-0*) #xD3 (arm-halted *arm11-0*) 0
          (arm-pc *arm11-1*) a11-kern (arm-cpsr *arm11-1*) #xD3 (arm-halted *arm11-1*) 0
          (arm-pc *arm11-2*) a11-kern (arm-cpsr *arm11-2*) #xD3 (arm-halted *arm11-2*) 0
          (arm-pc *arm11-3*) a11-kern (arm-cpsr *arm11-3*) #xD3 (arm-halted *arm11-3*) 0
          (arm-pc *arm9*)    p9-entry (arm-cpsr *arm9*)    #xD3 (arm-halted *arm9*)    1)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ abt-sp0)
    (arm-set-mode-r13 *arm11-1* +mode-abt+ abt-sp1)
    (setq *bus-master* 0
          *arm11-1-awake* 1
          *arm11-2-awake* 1
          *arm11-3-awake* 1)

    ;; 13) Step live 5-CPU execution with generous budget (8000 steps)
    (dotimes (i 8000) (lle-step))

    ;; 14) Verify all 5 CPUs executed live code and parked cleanly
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

    ;; 15) Verify Per-Core VMSA TTBR0 & CONTEXTIDR (ASID=1..4)
    (check-eq 18 (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+)     ttbr0-a)
    (check-eq 19 (aref (arm-cp15 *arm11-1*) +cp15-ttbr0+)     ttbr0-b)
    (check-eq 20 (aref (arm-cp15 *arm11-0*) +cp15-contextid+) ctx-a)
    (check-eq 21 (aref (arm-cp15 *arm11-1*) +cp15-contextid+) ctx-b)
    (check-eq 22 (aref (arm-cp15 *arm11-2*) +cp15-contextid+) ctx-c)
    (check-eq 23 (aref (arm-cp15 *arm11-3*) +cp15-contextid+) ctx-d)

    ;; 16) Verify Core 0 Two-Thread PTimer PPI #x1D Scheduler (Batch 118)
    (check-eq 24 (lle-phys-read32 0 (+ sched-state #x04)) 6)          ; switch_cnt == 6
    (check-eq 25 (lle-phys-read32 0 (+ sched-state #x08)) 3)          ; exit_mask == 3
    (check-eq 26 (lle-phys-read32 0 (+ sched-state #x0C)) 6)          ; ptimer_cnt == 6
    (check-eq 27 (lle-phys-read32 0 (+ sched-state #x10)) #x0000001D) ; PPI #x1D
    (check-eq 28 (lle-phys-read32 0 (+ sched-state #x14)) 6)          ; svc0a_cnt == 6
    (check-eq 29 (lle-phys-read32 0 (+ sched-state #x18)) 2)          ; svc09_cnt == 2
    (check-eq 30 (lle-phys-read32 0 (+ thr-a-log   #x00)) 3)
    (check-eq 31 (lle-phys-read32 0 (+ thr-a-log   #x04)) chk-a)
    (check-eq 32 (lle-phys-read32 0 (+ thr-a-log   #x14)) s2-a)
    (check-eq 33 (lle-phys-read32 0 (+ thr-a-log   #x18)) 0)
    (check-eq 34 (lle-phys-read32 0 (+ thr-b-log   #x00)) 3)
    (check-eq 35 (lle-phys-read32 0 (+ thr-b-log   #x04)) chk-b)
    (check-eq 36 (lle-phys-read32 0 (+ thr-b-log   #x14)) s2-b)
    (check-eq 37 (lle-phys-read32 0 (+ thr-b-log   #x18)) 0)
    (check-eq 38 (lle-phys-read32 0 (+ kern-log    #x34)) #x13)
    (check-eq 39 (lle-phys-read32 0 (+ kern-log    #x38)) sched-digest)
    (check-eq 40 (lle-phys-read32 0 (+ kern-log    #x3C)) 0)

    ;; 17) Verify Multi-Process VMSA ASID=1/2 Isolation, SVC #0x01 & Live DABT (Batch 117)
    (check-eq 41 (lle-phys-read32 0 (+ proc-a-pa #x00)) secret-a)
    (check-eq 42 (lle-phys-read32 0 (+ proc-b-pa #x00)) secret-b)
    (check-eq 43 (lle-phys-read32 0 (+ dyn-pa    #x00)) dyn-val)
    (check-eq 44 (lle-phys-read32 0 (+ kern-log  #x00)) 3)            ; svc01_count == 3
    (check-eq 45 (lle-phys-read32 0 (+ kern-log  #x0C)) ctx-a)
    (check-eq 46 (lle-phys-read32 0 (+ kern-log  #x10)) 0)            ; pre-map PTE == 0
    (check-eq 47 (lle-phys-read32 0 (+ kern-log  #x14)) (logior dyn-pa #x32))
    (check-eq 48 (lle-phys-read32 0 (+ kern-log  #x18)) (logior dyn-pa #x22))
    (check-eq 49 (lle-phys-read32 0 (+ kern-log  #x1C)) 0)            ; unmapped PTE == 0
    (check-eq 50 (lle-phys-read32 0 (+ l2-a      #x04)) 0)            ; live L2 PTE cleared
    (check-eq 51 (lle-phys-read32 0 (+ kern-log  #x20)) 1)            ; dabt_count == 1
    (check-eq 52 (lle-phys-read32 0 (+ kern-log  #x24)) #x0000080F)   ; DFSR
    (check-eq 53 (lle-phys-read32 0 (+ kern-log  #x28)) dyn-va)       ; DFAR
    (check-eq 54 (lle-phys-read32 0 (+ kern-log  #x2C)) #x000000D0)   ; SPSR_abt
    (check-eq 55 (lle-phys-read32 0 (+ kern-log  #x30)) (+ dabt-pc 8))

    ;; 18) Verify Quad-ARM11 QueryMemory & Contended ArbitrateAddress (Batch 119)
    (check-eq 56 (lle-phys-read32 0 (+ shared #x00)) 0)               ; arb_mutex released
    (check-eq 57 (lle-phys-read32 0 (+ shared #x04)) 32)              ; crit_cnt == 32
    (check-eq 58 (lle-phys-read32 0 (+ shared #x08)) 80)              ; crit_sum == 80
    (check-eq 59 (lle-phys-read32 0 (+ shared #x0C)) 4)               ; crit_done == 4
    (check-eq 60 (lle-phys-read32 0 (+ shared #x10)) 32)              ; kern_lock_cnt == 32
    (check-eq 61 (lle-phys-read32 0 (+ shared #x14)) 32)              ; kern_unlock_cnt == 32
    (check-eq 62 (lle-phys-read32 0 (+ shared #x18)) 12)              ; kern_qmem_cnt == 12
    (dotimes (c 4)
      (let ((off  (* c 4))
            (base (+ user-log (* c #x80)))
            (etls (+ tls-base (* c #x100))))
        (declare (type u32 off base etls))
        (check-eq (+ 63 (* c 6)) (lle-phys-read32 0 (+ kern-log #x40 off)) #x2B)
        (check-eq (+ 64 (* c 6)) (lle-phys-read32 0 (+ kern-log #x50 off)) #x21)
        (check-eq (+ 65 (* c 6)) (lle-phys-read32 0 (+ base #x08)) etls)
        (check-eq (+ 66 (* c 6)) (lle-phys-read32 0 (+ base #x14)) #x00001000)
        (check-eq (+ 67 (* c 6)) (lle-phys-read32 0 (+ base #x18)) #x10)
        (check-eq (+ 68 (* c 6)) (lle-phys-read32 0 (+ base #x1C)) 0)))

    ;; 19) Verify New3DS SVC #0x27 System Services (Batch 116)
    (check-eq 87  (lle-phys-read32 0 (+ kern-log #x90)) #x27)
    (check-eq 88  (lle-phys-read32 0 (+ kern-log #x98)) #x410000C8)   ; L2C CACHE_ID
    (check-eq 89  (lle-phys-read32 0 (+ kern-log #xB0)) #x76)         ; L2C SPI #x76
    (check-eq 90  (lle-phys-read32 0 (+ kern-log #xB8)) #x07)         ; CFG11_SOCINFO
    (check-eq 91  (lle-phys-read32 0 (+ kern-log #xC0)) #x59)         ; PDN_LGR_SOCMODE SPI #x59
    (check-eq 92  (lle-phys-read32 0 (+ kern-log #xC4)) #x05)         ; PDN_LGR_SOCMODE == 5
    (check-eq 93  (lle-phys-read32 0 (+ kern-log #xC8)) #x40)         ; CDMA0 SPI #x40
    (check-eq 94  (lle-phys-read32 0 (+ kern-log #xD0)) #x116C0004)   ; CDMA0 dst[3]
    (check-eq 95  (lle-phys-read32 0 (+ kern-log #xD8)) #x4E)         ; CAM SPI #x4E
    (check-eq 96  (lle-phys-read32 0 (+ kern-log #xE0)) #xCA116004)   ; CAM pixel 3
    (check-eq 97  (lle-phys-read32 0 (+ kern-log #xEC)) #x6D)         ; IR SPI #x6D
    (check-eq 98  (lle-phys-read32 0 (+ kern-log #xF0)) #x5B4A1116)   ; IR loopback
    (check-eq 99  (lle-phys-read32 0 (+ kern-log #xF4)) #x58)         ; NSPI1 SPI #x58
    (check-eq 100 (lle-phys-read32 0 (+ kern-log #xF8)) #x00124020)   ; NSPI1 JEDEC
    (check-eq 101 (lle-phys-read32 0 (+ kern-log #xFC)) #x000000B6)   ; NSPI1 CODEC reg 5
    (check-eq 102 (lle-phys-read32 0 (+ kern-log #x100)) #x1162AA55)  ; NSPI2 FIFO

    ;; 20) Verify ARM9 Process9 XDMA + OTP + AES #x2C + TIMER0->1 + SHA-224 + PXI Reply
    (check-eq 103 (lle-phys-read32 0 (+ kern-log #x70)) a11-grand-token)
    (check-eq 104 (lle-phys-read32 0 (+ kern-log #x74)) #x50)         ; PXI_SYNC9 SPI #x50
    (check-eq 105 (lle-phys-read32 0 (+ kern-log #x78)) #x9C)         ; sync byte #x9C
    (check-eq 106 (lle-phys-read32 0 (+ kern-log #x7C)) 0)
    (check-eq 107 (lle-phys-read32 0 (+ kern-log #x80)) grand-digest)
    (check-eq 108 (lle-phys-read32 0 (+ kern-log #x84)) tmr-summary)
    (check-eq 109 (lle-phys-read32 0 (+ user-log #x54)) grand-digest)
    (check-eq 110 (lle-phys-read32 0 (+ user-log #x58)) tmr-summary)
    (check-eq 111 (lle-phys-read32 1 (+ p9-log   #x00)) #x00001000)   ; PXI_SYNC11 IRQ9 #12
    (check-eq 112 (lle-phys-read32 1 (+ p9-log   #x24)) #x10000000)   ; XDMA IRQ9 #28
    (check-eq 113 (lle-phys-read32 1 (+ p9-log   #x30)) #x00008000)   ; AES enc IRQ9 #15
    (check-eq 114 (lle-phys-read32 1 (+ p9-log   #x34)) #x00008000)   ; AES dec IRQ9 #15
    (check-eq 115 (lle-phys-read32 1 (+ p9-log   #x40)) #x00000300)   ; TIMER0->1 IRQ9 #8/#9
    (check-eq 116 (lle-phys-read32 1 (+ p9-log   #x48)) tmr-summary)  ; #xFFFFFFFC
    (check-eq 117 (lle-phys-read32 1 (+ p9-log   #x4C)) #x00200000)   ; SHA-224 IRQ9 #21
    (check-eq 118 (lle-phys-read32 1 (+ p9-log   #x50)) grand-digest)
    (check-eq 119 (lle-phys-read32 1 (+ p9-log   #x54)) 0)            ; Process9 diff == 0
    (check-eq 120 (lle-phys-read32 0 (+ fcram-sys #x20)) #x2463D295)  ; AES CT[0]
    (check-eq 121 (lle-phys-read32 0 (+ fcram-sys #x2C)) #x08DD782B)  ; AES CT[3]
    (check-eq 122 (lle-phys-read32 0 (+ fcram-sys #x30)) #x104E0100)  ; AES decrypted PT[0]
    (check-eq 123 (lle-phys-read32 0 (+ sha-out   #x00)) sha-h0)
    (check-eq 124 (lle-phys-read32 0 (+ sha-out   #x04)) sha-h1)
    (check-eq 125 (lle-phys-read32 0 (+ sha-out   #x08)) sha-h2)
    (check-eq 126 (lle-phys-read32 0 (+ sha-out   #x0C)) sha-h3)
    (check-eq 127 (lle-phys-read32 0 (+ sha-out   #x10)) sha-h4)
    (check-eq 128 (lle-phys-read32 0 (+ sha-out   #x14)) sha-h5)
    (check-eq 129 (lle-phys-read32 0 (+ sha-out   #x18)) sha-h6)

    ;; 21) Verify Clean Final Hardware State across all 5 CPUs
    (check-eq 130 *lle-fault* 0)
    (check-eq 131 (arm-irq-line *arm11-0*) 0)
    (check-eq 132 (arm-irq-line *arm11-1*) 0)
    (check-eq 133 (arm-irq-line *arm11-2*) 0)
    (check-eq 134 (arm-irq-line *arm11-3*) 0)
    (check-eq 135 (arm-irq-line *arm9*)    0)
    (check-eq 136 (lle-phys-read32 1 #x10001004) 0)                   ; IRQ9_IF == 0
    (dotimes (c 4)
      (setq *bus-master* (arm11-core-master c))
      (check-eq (+ 137 c) (lle-phys-read32 0 #x17E0010C) 1023))       ; GICC_IAR == 1023
    (setq *bus-master* 0)
    (check-eq 141 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-native-firm-os-services-grand-milestone-batch120)
  (when (/= *fail* 0)
    (error "ctr_lle_live_native_firm_os_services_grand_milestone_batch120 failed"))
  (say 0 "ctr_lle_live_native_firm_os_services_grand_milestone_batch120: PASS")
  nil)

(main)
