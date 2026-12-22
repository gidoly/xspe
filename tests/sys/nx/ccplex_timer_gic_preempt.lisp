;;;; ccplex_timer_gic_preempt.lisp - tests of T210 CCPLEX A57 ARMv8 generic timers (CNTP PPI 30,
;;;; CNTV PPI 27) routed through GIC-400 Distributor/CPU interface into EL1 IRQ vectors
;;;; (VBAR_EL1 + 0x480 for EL0t preemption context switch, VBAR_EL1 + 0x280 for EL1h IRQ),
;;;; acknowledging via GICC_IAR, switching two EL0 threads, and completing with GICC_EOIR + ERET.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +car+ #x60006000)
(defconstant +flow+ #x60007000)
(defconstant +sb+ #x6000C000)
(defconstant +pmc+ #x7000E400)
(defconstant +gicd+ #x50041000)
(defconstant +gicc+ #x50042000)
(defconstant +sysctr+ #x700F0000)
(defconstant +tzram+ #x7C010000)
(defconstant +vbar+ #x7C010800)
(defconstant +tcb-a+ #x80002000)
(defconstant +tcb-b+ #x80002100)
(defconstant +active+ #x80002200)
(defconstant +last-iar+ #x80002204)
(defconstant +sp-el1+ #x80008000)
(defconstant +sp-a+ #x80004000)
(defconstant +sp-b+ #x80005000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))
(defun r64 (pa)
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun load-words (pa words)
  (loop for w in words
        for i from 0
        do (w32 (+ pa (* i 4)) w)))

(defun setup-gic-and-sysctr ()
  (w32 +sysctr+ 1)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x000) 1)
  (w32 (+ +gicc+ #x004) #xF0)
  (w32 (+ +gicd+ #x100) (logior (ash 1 30) (ash 1 27))))

(defun release-core0 ()
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun test-timer-gic-el0-preempt ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (setup-gic-and-sysctr)
  ;; Initialize TCB B (x0=0, x1=0xBBBB0002, elr=0x7C010140, sp_el0=0x80005000, spsr=0x340)
  (w64 (+ +tcb-b+ #x00) 0)
  (w64 (+ +tcb-b+ #x08) #xBBBB0002)
  (w64 (+ +tcb-b+ #x10) #x7C010140)
  (w64 (+ +tcb-b+ #x18) +sp-b+)
  (w64 (+ +tcb-b+ #x20) #x340)
  (w32 +active+ 0)
  (w32 +last-iar+ 0)
  (let ((el3 '(#xD2808000                     ; movz x0, #0x400 (SCR_EL3.RW=1, NS=0)
               #xD51E1100                     ; msr scr_el3, x0
               #xD28078A0                     ; movz x0, #0x3C5 (SPSR_EL3: EL1h, DAIF masked)
               #xD51E4000                     ; msr spsr_el3, x0
               #xD2800480                     ; movz x0, #0x0024
               #xF2AF8020                     ; movk x0, #0x7C01, lsl #16
               #xD51E4020                     ; msr elr_el3, x0
               #xD5033FDF                     ; isb
               #xD69F03E0))                   ; eret
        (el1 '(#xD2810000                     ; movz x0, #0x0800
               #xF2AF8020                     ; movk x0, #0x7C01, lsl #16 (VBAR_EL1)
               #xD518C000                     ; msr vbar_el1, x0
               #xD2900000                     ; movz x0, #0x8000
               #xF2B00000                     ; movk x0, #0x8000, lsl #16 (SP_EL1)
               #x9100001F                     ; mov sp, x0
               #xD2800C80                     ; movz x0, #100 (CNTP_TVAL)
               #xD51BE200                     ; msr cntp_tval_el0, x0
               #xD2800020                     ; movz x0, #1 (ENABLE=1, IMASK=0)
               #xD51BE220                     ; msr cntp_ctl_el0, x0
               #xD2880000                     ; movz x0, #0x4000
               #xF2B00000                     ; movk x0, #0x8000, lsl #16 (SP_EL0 for A)
               #xD5184100                     ; msr sp_el0, x0
               #xD2806800                     ; movz x0, #0x340 (EL0t, IRQ unmasked)
               #xD5184000                     ; msr spsr_el1, x0
               #xD2802000                     ; movz x0, #0x0100 (Thread A)
               #xF2AF8020                     ; movk x0, #0x7C01, lsl #16
               #xD5184020                     ; msr elr_el1, x0
               #xD2800000                     ; movz x0, #0
               #xD2800021                     ; movz x1, #0x0001
               #xF2B55541                     ; movk x1, #0xAAAA, lsl #16
               #xD5033FDF                     ; isb
               #xD69F03E0))                   ; eret
        (thr '(#x91000400                     ; add x0, x0, #1
               #x17FFFFFF))                   ; b .-4
        ;; Lower-EL AArch64 IRQ vector at VBAR_EL1 + 0x480 (0x7C010C80, 66 insns)
        (irq-vec '(#xD10083FF                 ; sub sp, sp, #32 (SP_EL1)
                   #xF90003E2                 ; str x2, [sp]
                   #xF90007E3                 ; str x3, [sp, #8]
                   #xF9000BE4                 ; str x4, [sp, #16]
                   #xD2840003                 ; movz x3, #0x2000
                   #xF2AA0083                 ; movk x3, #0x5004, lsl #16 (GICC)
                   #xB9400C62                 ; ldr w2, [x3, #0x0C] (GICC_IAR)
                   #xD2840004                 ; movz x4, #0x2000
                   #xF2B00004                 ; movk x4, #0x8000, lsl #16 (TCB A)
                   #xB9020482                 ; str w2, [x4, #0x204] (last IAR)
                   #xB9420083                 ; ldr w3, [x4, #0x200] (active)
                   #xF100007F                 ; cmp x3, #0
                   #x54000341                 ; b.ne b_to_a
                   #xF9000080                 ; str x0, [x4, #0x00] (A.x0)
                   #xF9000481                 ; str x1, [x4, #0x08] (A.x1)
                   #xD5384023                 ; mrs x3, elr_el1
                   #xF9000883                 ; str x3, [x4, #0x10] (A.elr)
                   #xD5384103                 ; mrs x3, sp_el0
                   #xF9000C83                 ; str x3, [x4, #0x18] (A.sp_el0)
                   #xD5384003                 ; mrs x3, spsr_el1
                   #xF9001083                 ; str x3, [x4, #0x20] (A.spsr)
                   #xD2800023                 ; movz x3, #1
                   #xB9020083                 ; str w3, [x4, #0x200] (active=1)
                   #xF9408080                 ; ldr x0, [x4, #0x100] (B.x0)
                   #xF9408481                 ; ldr x1, [x4, #0x108] (B.x1)
                   #xF9408883                 ; ldr x3, [x4, #0x110] (B.elr)
                   #xD5184023                 ; msr elr_el1, x3
                   #xF9408C83                 ; ldr x3, [x4, #0x118] (B.sp_el0)
                   #xD5184103                 ; msr sp_el0, x3
                   #xF9409083                 ; ldr x3, [x4, #0x120] (B.spsr)
                   #xD5184003                 ; msr spsr_el1, x3
                   #xD2800063                 ; movz x3, #3 (mask CNTP)
                   #xD51BE223                 ; msr cntp_ctl_el0, x3
                   #xD2800C83                 ; movz x3, #100 (CNTV_TVAL)
                   #xD51BE303                 ; msr cntv_tval_el0, x3
                   #xD2800023                 ; movz x3, #1 (enable CNTV)
                   #xD51BE323                 ; msr cntv_ctl_el0, x3
                   #x14000015                 ; b eoi
                   #xF9008080                 ; b_to_a: str x0, [x4, #0x100] (B.x0)
                   #xF9008481                 ; str x1, [x4, #0x108] (B.x1)
                   #xD5384023                 ; mrs x3, elr_el1
                   #xF9008883                 ; str x3, [x4, #0x110] (B.elr)
                   #xD5384103                 ; mrs x3, sp_el0
                   #xF9008C83                 ; str x3, [x4, #0x118] (B.sp_el0)
                   #xD5384003                 ; mrs x3, spsr_el1
                   #xF9009083                 ; str x3, [x4, #0x120] (B.spsr)
                   #xD2800003                 ; movz x3, #0
                   #xB9020083                 ; str w3, [x4, #0x200] (active=0)
                   #xF9400080                 ; ldr x0, [x4, #0x00] (A.x0)
                   #xF9400481                 ; ldr x1, [x4, #0x08] (A.x1)
                   #xF9400883                 ; ldr x3, [x4, #0x10] (A.elr)
                   #xD5184023                 ; msr elr_el1, x3
                   #xF9400C83                 ; ldr x3, [x4, #0x18] (A.sp_el0)
                   #xD5184103                 ; msr sp_el0, x3
                   #xF9401083                 ; ldr x3, [x4, #0x20] (A.spsr)
                   #xD5184003                 ; msr spsr_el1, x3
                   #xD2800003                 ; movz x3, #0 (disable CNTV)
                   #xD51BE323                 ; msr cntv_ctl_el0, x3
                   #xD2840003                 ; eoi: movz x3, #0x2000
                   #xF2AA0083                 ; movk x3, #0x5004, lsl #16 (GICC)
                   #xB9001062                 ; str w2, [x3, #0x10] (GICC_EOIR)
                   #xF94003E2                 ; ldr x2, [sp]
                   #xF94007E3                 ; ldr x3, [sp, #8]
                   #xF9400BE4                 ; ldr x4, [sp, #16]
                   #x910083FF                 ; add sp, sp, #32 (SP_EL1)
                   #xD69F03E0)))              ; eret
    (load-words +tzram+ el3)
    (load-words (+ +tzram+ #x24) el1)
    (load-words (+ +tzram+ #x100) thr)
    (load-words (+ +tzram+ #x140) thr)
    (load-words (+ +vbar+ #x480) irq-vec))
  (release-core0)
  (let ((c (aref *ccplex* 0)))
    ;; EL3 (9) -> EL1 (23) -> Thread A at EL0t (3)
    (dotimes (i 9) (ccplex-step))
    (dotimes (i 23) (ccplex-step))
    (dotimes (i 3) (ccplex-step))
    (check "Thread A executing at EL0t before CNTP expires"
           (list (a64-el c) (a64-pc c) (aref (a64-x c) 0) (aref (a64-x c) 1)
                 (isa.a64::a64-sp-of c 0) (a64-exc c))
           '(0 #x7C010104 2 #xAAAA0001 #x80004000 0))
    ;; Expire CNTP (10 us -> 192 ticks >= 100) -> PPI 30 -> VBAR_EL1+0x480
    (soc-advance 10)
    (ccplex-step)
    (check "CNTP PPI 30 preempted Thread A to VBAR_EL1+0x480"
           (list (a64-el c) (a64-pc c) (aref (a64-sr c) +sr-elr-el1+) (gic-irq *gic* 0))
           '(1 #x7C010C80 #x7C010104 1))
    ;; Run A -> B context switch handler (46 insns including ERET)
    (dotimes (i 46) (ccplex-step))
    (check "switched to Thread B at EL0t after CNTP IAR 30 and EOIR"
           (list (a64-el c) (a64-pc c) (aref (a64-x c) 0) (aref (a64-x c) 1)
                 (isa.a64::a64-sp-of c 0) (r32 +active+) (r32 +last-iar+)
                 (r64 (+ +tcb-a+ #x08)) (r64 (+ +tcb-a+ #x10)) (gic-irq *gic* 0))
           '(0 #x7C010140 0 #xBBBB0002 #x80005000 1 30 #xAAAA0001 #x7C010104 0))
    ;; Run Thread B for 3 steps
    (dotimes (i 3) (ccplex-step))
    (check "Thread B advanced before CNTV expires"
           (list (a64-el c) (a64-pc c) (aref (a64-x c) 0))
           '(0 #x7C010144 2))
    ;; Expire CNTV (10 us more -> 384 ticks >= 292) -> PPI 27 -> VBAR_EL1+0x480
    (soc-advance 10)
    (ccplex-step)
    (check "CNTV PPI 27 preempted Thread B to VBAR_EL1+0x480"
           (list (a64-el c) (a64-pc c) (aref (a64-sr c) +sr-elr-el1+) (gic-irq *gic* 0))
           '(1 #x7C010C80 #x7C010144 1))
    ;; Run B -> A context switch handler (41 insns including ERET)
    (dotimes (i 41) (ccplex-step))
    (check "restored Thread A at EL0t after CNTV IAR 27 and EOIR"
           (list (a64-el c) (a64-pc c) (aref (a64-x c) 0) (aref (a64-x c) 1)
                 (isa.a64::a64-sp-of c 0) (r32 +active+) (r32 +last-iar+)
                 (r64 (+ +tcb-b+ #x08)) (r64 (+ +tcb-b+ #x10)) (gic-irq *gic* 0))
           '(0 #x7C010104 2 #xAAAA0001 #x80004000 0 27 #xBBBB0002 #x7C010144 0))))

(defun test-timer-gic-el1h-irq ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (setup-gic-and-sysctr)
  (let ((el3 '(#xD2808000                     ; movz x0, #0x400 (SCR_EL3.RW=1, NS=0)
               #xD51E1100                     ; msr scr_el3, x0
               #xD28068A0                     ; movz x0, #0x345 (SPSR_EL3: EL1h, IRQ unmasked)
               #xD51E4000                     ; msr spsr_el3, x0
               #xD2800480                     ; movz x0, #0x0024
               #xF2AF8020                     ; movk x0, #0x7C01, lsl #16
               #xD51E4020                     ; msr elr_el3, x0
               #xD5033FDF                     ; isb
               #xD69F03E0))                   ; eret
        (el1 '(#xD2810000                     ; movz x0, #0x0800
               #xF2AF8020                     ; movk x0, #0x7C01, lsl #16 (VBAR_EL1)
               #xD518C000                     ; msr vbar_el1, x0
               #xD2800C80                     ; movz x0, #100 (CNTP_TVAL)
               #xD51BE200                     ; msr cntp_tval_el0, x0
               #xD2800020                     ; movz x0, #1 (ENABLE=1, IMASK=0)
               #xD51BE220                     ; msr cntp_ctl_el0, x0
               #xD2800000                     ; movz x0, #0
               #xD2800001                     ; movz x1, #0
               #xD2800002                     ; movz x2, #0
               #x91000400                     ; loop: add x0, x0, #1
               #x17FFFFFF))                   ; b loop
        ;; Current-EL SP_ELx IRQ vector at VBAR_EL1 + 0x280 (0x7C010A80, 8 insns)
        (irq-vec '(#xD2840003                 ; movz x3, #0x2000
                   #xF2AA0083                 ; movk x3, #0x5004, lsl #16 (GICC)
                   #xB9400C61                 ; ldr w1, [x3, #0x0C] (GICC_IAR)
                   #xD2800064                 ; movz x4, #3 (mask CNTP)
                   #xD51BE224                 ; msr cntp_ctl_el0, x4
                   #xB9001061                 ; str w1, [x3, #0x10] (GICC_EOIR)
                   #xD2800022                 ; movz x2, #1 (handled flag)
                   #xD69F03E0)))              ; eret
    (load-words +tzram+ el3)
    (load-words (+ +tzram+ #x24) el1)
    (load-words (+ +vbar+ #x280) irq-vec))
  (release-core0)
  (let ((c (aref *ccplex* 0)))
    (dotimes (i 9) (ccplex-step))
    (dotimes (i 13) (ccplex-step))
    (check "EL1h loop running with IRQ unmasked"
           (list (a64-el c) (a64-pc c) (aref (a64-x c) 0) (aref (a64-x c) 2))
           '(1 #x7C010050 2 0))
    (soc-advance 10)
    (ccplex-step)
    (check "CNTP PPI 30 trapped EL1h to VBAR_EL1+0x280"
           (list (a64-el c) (a64-pc c) (aref (a64-sr c) +sr-elr-el1+) (gic-irq *gic* 0))
           '(1 #x7C010A80 #x7C010050 1))
    (dotimes (i 8) (ccplex-step))
    (check "EL1h IRQ handler acked PPI 30, issued EOIR, and returned via ERET"
           (list (a64-el c) (a64-pc c) (aref (a64-x c) 1) (aref (a64-x c) 2)
                 (gic-irq *gic* 0) (a64-exc c))
           '(1 #x7C010050 30 1 0 0))))

(test-timer-gic-el0-preempt)
(test-timer-gic-el1h-irq)
(check "no unmapped SoC accesses" *soc-unmapped* 0)
(format t "nx_ccplex_timer_gic_preempt: all passed~%")
