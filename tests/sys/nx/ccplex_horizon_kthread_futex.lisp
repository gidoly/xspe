;;;; ccplex_horizon_kthread_futex.lisp - 2-core T210 CCPLEX A57 Horizon-style EL1/EL0
;;;; futex/mutex test: Core 0 EL0 acquires a shared user mutex word via LDAXR/STLXR,
;;;; Core 1 EL0 contends on it and traps SVC #0x1A (WaitForAddress / ArbitrateLock)
;;;; into EL1, Core 0 updates shared DRAM payload, releases the mutex, and traps
;;;; SVC #0x1B (SignalToAddress / ArbitrateUnlock) sending a GIC-400 SGI wakeup to Core 1;
;;;; Core 1 wakes up via VBAR_EL1+0x280, acknowledges GICC_IAR/EOIR, acquires the mutex,
;;;; verifies the shared DRAM payload, and exits cleanly.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-horizon-kthread-futex
  (:use :cl :core :lib :dev :dev.irq.gic :dev.soc.tegra :isa.a64 :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-kthread-futex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+       #xFFFFFFFF)
(defconstant +car+       #x60006000)
(defconstant +flow+      #x60007000)
(defconstant +sb+        #x6000C000)
(defconstant +pmc+       #x7000E400)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +tzram+     #x7C010000)
(defconstant +c0-el1+    #x7C010040)
(defconstant +c0-el0+    #x7C010100)
(defconstant +c1-el3+    #x7C010200)
(defconstant +c1-el1+    #x7C010240)
(defconstant +c1-el0+    #x7C010300)
(defconstant +vbar+      #x7C010800)
(defconstant +shared+    #x80200000)
(defconstant +sp-el0-c0+ #x80204000)
(defconstant +sp-el0-c1+ #x80205000)
(defconstant +sp-el1-c0+ #x80208000)
(defconstant +sp-el1-c1+ #x80209000)
(defconstant +sgi-wake+  5)
(defconstant +payload+   #x484F5A4E) ; 'HOZN'

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

;; Minimal AArch64 instruction encoders.
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)
  (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldaxr (rt rn)
  (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr (rs rt rn)
  (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-cmp-imm (rn imm12)
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-cbnz (rt off-insns)
  (logior #x35000000 (ash (logand off-insns #x7FFFF) 5) rt))
(defun a64-bcond (cond off-insns)
  (logior #x54000000 (ash (logand off-insns #x7FFFF) 5) (logand cond #xF)))
(defun a64-b (off-insns)
  (logior #x14000000 (logand off-insns #x3FFFFFF)))
(defun a64-svc (imm16)
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))

(defvar *emit-pc* 0)

(defun emit-at (addr)
  (setq *emit-pc* addr))

(defun emit (insn)
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32-reg (base-reg off val tmp-reg)
  (emit-imm32 tmp-reg val)
  (emit (a64-strw tmp-reg base-reg off)))

(defun emit-el3-to-el1 (entry-pc el1-pc)
  (emit-at entry-pc)
  (emit #xD2808000)                ; movz x0, #0x400 (SCR_EL3: RW=1, NS=0)
  (emit #xD51E1100)                ; msr scr_el3, x0
  (emit #xD28078A0)                ; movz x0, #0x3C5 (SPSR_EL3: EL1h, DAIF masked)
  (emit #xD51E4000)                ; msr spsr_el3, x0
  (emit-imm32 0 el1-pc)
  (emit #xD51E4020)                ; msr elr_el3, x0
  (emit #xD5033FDF)                ; isb
  (emit #xD69F03E0))               ; eret

(defun emit-irq-handler ()
  ;; Current-EL SPx IRQ vector at VBAR_EL1 + 0x280 (handles SGI 5 wakeup on Core 1)
  (emit-at (+ +vbar+ #x280))
  (emit #xD10083FF)                ; sub sp, sp, #32
  (emit (a64-strx 0 31 0))
  (emit (a64-strx 1 31 8))
  (emit (a64-strx 2 31 16))
  (emit-imm32 0 +gicc+)
  (emit (a64-ldrw 1 0 #x00C))      ; w1 = GICC_IAR
  (emit-imm32 2 +shared+)
  (emit (a64-strw 1 2 #x14))       ; shared[0x14] = c1-iar
  (emit (a64-strw 1 0 #x010))      ; GICC_EOIR = w1
  (emit-w32-reg 2 #x10 1 1)        ; shared[0x10] = c1-woke = 1
  (emit (a64-ldrx 0 31 0))
  (emit (a64-ldrx 1 31 8))
  (emit (a64-ldrx 2 31 16))
  (emit #x910083FF)                ; add sp, sp, #32
  (emit #xD69F03E0))               ; eret

(defun emit-svc-handler ()
  ;; Lower-EL AArch64 sync vector at VBAR_EL1 + 0x400 (SVC #0x1A / #0x1B)
  (emit-at (+ +vbar+ #x400))
  (emit #xD100C3FF)                ; sub sp, sp, #48
  (emit (a64-strx 10 31 0))
  (emit (a64-strx 11 31 8))
  (emit (a64-strx 12 31 16))
  ;; Preserve ELR_EL1/SPSR_EL1 across nested EL1h IRQ during WaitForAddress
  (emit #xD538402A)                ; mrs x10, elr_el1
  (emit (a64-strx 10 31 24))
  (emit #xD538400A)                ; mrs x10, spsr_el1
  (emit (a64-strx 10 31 32))
  (emit #xD538520A)                ; mrs x10, esr_el1
  (emit #xD3403D4A)                ; ubfx x10, x10, #0, #16 (ISS)
  (emit-imm32 11 +shared+)
  ;; If ISS == #x1A -> WaitForAddress (Core 1)
  (emit (a64-cmp-imm 10 #x1A))
  (let ((beq-wait-pc *emit-pc*))
    (emit 0)
    ;; If ISS == #x1B -> SignalToAddress (Core 0)
    (emit (a64-cmp-imm 10 #x1B))
    (let ((beq-sig-pc *emit-pc*))
      (emit 0)
      (let ((b-done-pc *emit-pc*))
        (emit 0)
        ;; WaitForAddress (#x1A): mark waiting, unmask IRQ, spin until woke, remask IRQ
        (let ((wait-pc *emit-pc*))
          (w32 beq-wait-pc (a64-bcond 0 (ash (- wait-pc beq-wait-pc) -2)))
          (emit-w32-reg 11 #x0C 1 12)   ; shared[0x0C] = c1-waiting = 1
          (emit #xD50342FF)              ; msr daifclr, #2 (unmask IRQ)
          (emit (a64-ldrw 12 11 #x10))   ; wait for shared[0x10] (c1-woke) != 0
          (emit (a64-cmp-imm 12 0))
          (emit (a64-bcond 0 -2))
          (emit #xD50342DF)              ; msr daifset, #2 (remask IRQ)
          (emit (a64-movz 0 0 0))        ; x0 = 0 (ResultSuccess)
          (let ((b-wait-done-pc *emit-pc*))
            (emit 0)
            ;; SignalToAddress (#x1B): wait for Core 1 waiting, send SGI 5 to Core 1
            (let ((sig-pc *emit-pc*))
              (w32 beq-sig-pc (a64-bcond 0 (ash (- sig-pc beq-sig-pc) -2)))
              (emit (a64-ldrw 12 11 #x0C)) ; wait for c1-waiting != 0
              (emit (a64-cmp-imm 12 0))
              (emit (a64-bcond 0 -2))
              (emit-imm32 10 +gicd+)
              (emit-w32-reg 10 #xF00 (logior (ash #x2 16) +sgi-wake+) 12) ; SGI 5 -> Core 1
              (emit (a64-movz 0 0 0))      ; x0 = 0 (ResultSuccess)
              (let ((done-pc *emit-pc*))
                (w32 b-done-pc (a64-b (ash (- done-pc b-done-pc) -2)))
                (w32 b-wait-done-pc (a64-b (ash (- done-pc b-wait-done-pc) -2)))
                (emit (a64-ldrx 10 31 24))
                (emit #xD518402A)          ; msr elr_el1, x10
                (emit (a64-ldrx 10 31 32))
                (emit #xD518400A)          ; msr spsr_el1, x10
                (emit (a64-ldrx 10 31 0))
                (emit (a64-ldrx 11 31 8))
                (emit (a64-ldrx 12 31 16))
                (emit #x9100C3FF)          ; add sp, sp, #48
                (emit #xD69F03E0)))))))))  ; eret

(defun emit-core0-el1 ()
  (emit-at +c0-el1+)
  (emit-imm32 0 +vbar+)
  (emit #xD518C000)                ; msr vbar_el1, x0
  (emit-imm32 0 +sp-el1-c0+)
  (emit #x9100001F)                ; mov sp, x0
  (emit-imm32 0 +sp-el0-c0+)
  (emit #xD5184100)                ; msr sp_el0, x0
  ;; Enable GIC distributor, Core 0 CPU interface, and SGI 5
  (emit-imm32 10 +gicd+)
  (emit-imm32 8 +gicc+)
  (emit-w32-reg 10 #x000 1 9)
  (emit-w32-reg 8 #x004 #xF0 9)
  (emit-w32-reg 8 #x000 1 9)
  (emit-w32-reg 10 #x100 (ash 1 +sgi-wake+) 9)
  ;; Stage Core 1 entry vector and power on CE1 (9), then release Core 1
  (emit-imm32 11 +sb+)
  (emit-w32-reg 11 #x230 +c1-el3+ 9)
  (emit-w32-reg 11 #x234 0 9)
  (emit-imm32 12 +pmc+)
  (emit-w32-reg 12 #x030 (logior #x100 9) 9)
  (emit-imm32 13 +car+)
  (emit-w32-reg 13 #x454 (logior #x2 (ash #x2 16)) 9)
  ;; Drop to EL0t
  (emit #xD2807800)                ; movz x0, #0x3C0 (EL0t, DAIF masked)
  (emit #xD5184000)                ; msr spsr_el1, x0
  (emit-imm32 0 +c0-el0+)
  (emit #xD5184020)                ; msr elr_el1, x0
  (emit #xD5033FDF)                ; isb
  (emit #xD69F03E0))               ; eret

(defun emit-core0-el0 ()
  (emit-at +c0-el0+)
  (emit-imm32 3 +shared+)
  ;; Acquire mutex word at shared[0x00] via LDAXR/STLXR (0 -> 1)
  (emit (a64-ldaxr 1 3))
  (emit (a64-cmp-imm 1 0))
  (emit (a64-bcond 1 -2))          ; b.ne -2
  (emit-imm32 2 1)
  (emit (a64-stlxr 4 2 3))
  (emit (a64-cbnz 4 -5))           ; retry if store-exclusive failed
  ;; Publish c0-locked = 1 and shared DRAM payload
  (emit-w32-reg 3 #x08 1 2)
  (emit-w32-reg 3 #x04 +payload+ 2)
  ;; Wait until Core 1 has contended and entered SVC #0x1A
  (emit (a64-ldrw 1 3 #x0C))
  (emit (a64-cmp-imm 1 0))
  (emit (a64-bcond 0 -2))          ; b.eq -2
  ;; Release mutex word via LDAXR/STLXR (-> 0)
  (emit (a64-ldaxr 1 3))
  (emit-imm32 2 0)
  (emit (a64-stlxr 4 2 3))
  (emit (a64-cbnz 4 -3))
  ;; Trap SVC #0x1B (SignalToAddress / ArbitrateUnlock) -> sends SGI 5 to Core 1
  (emit (a64-svc #x1B))
  ;; Record Core 0 completion marker and park
  (emit-w32-reg 3 #x20 #xCAFE0000 2)
  (emit #x14000000))               ; b .

(defun emit-core1-el1 ()
  (emit-at +c1-el1+)
  (emit-imm32 0 +vbar+)
  (emit #xD518C000)                ; msr vbar_el1, x0
  (emit-imm32 0 +sp-el1-c1+)
  (emit #x9100001F)                ; mov sp, x0
  (emit-imm32 0 +sp-el0-c1+)
  (emit #xD5184100)                ; msr sp_el0, x0
  ;; Configure banked Core 1 GIC CPU interface and enable SGI 5
  (emit-imm32 8 +gicc+)
  (emit-w32-reg 8 #x004 #xF0 9)
  (emit-w32-reg 8 #x000 1 9)
  (emit-imm32 10 +gicd+)
  (emit-w32-reg 10 #x100 (ash 1 +sgi-wake+) 9)
  ;; Drop to EL0t
  (emit #xD2807800)                ; movz x0, #0x3C0 (EL0t, DAIF masked)
  (emit #xD5184000)                ; msr spsr_el1, x0
  (emit-imm32 0 +c1-el0+)
  (emit #xD5184020)                ; msr elr_el1, x0
  (emit #xD5033FDF)                ; isb
  (emit #xD69F03E0))               ; eret

(defun emit-core1-el0 ()
  (emit-at +c1-el0+)
  (emit-imm32 3 +shared+)
  ;; Wait until Core 0 holds the mutex
  (emit (a64-ldrw 1 3 #x08))
  (emit (a64-cmp-imm 1 0))
  (emit (a64-bcond 0 -2))          ; b.eq -2
  ;; Contend on mutex word via LDAXR: while held (!= 0), trap SVC #0x1A
  (let ((try-pc *emit-pc*))
    (emit (a64-ldaxr 1 3))
    (emit (a64-cmp-imm 1 0))
    (let ((beq-acq-pc *emit-pc*))
      (emit 0)
      (emit (a64-svc #x1A))        ; WaitForAddress / ArbitrateLock
      (emit (a64-b (ash (- try-pc *emit-pc*) -2)))
      ;; Acquire mutex (0 -> 2) via STLXR
      (let ((acq-pc *emit-pc*))
        (w32 beq-acq-pc (a64-bcond 0 (ash (- acq-pc beq-acq-pc) -2)))
        (emit-imm32 2 2)
        (emit (a64-stlxr 4 2 3))
        (emit (a64-cbnz 4 (ash (- try-pc *emit-pc*) -2))))))
  ;; Read shared DRAM payload after acquiring mutex and publish c1-done
  (emit (a64-ldrw 5 3 #x04))
  (emit (a64-strw 5 3 #x18))       ; shared[0x18] = c1-got-payload
  (emit-w32-reg 3 #x1C #xCAFE0040 2)
  (emit #x14000000))               ; b .

(defun test-ccplex-horizon-kthread-futex ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (dotimes (i 16) (w32 (+ +shared+ (* i 4)) 0))
  (emit-el3-to-el1 +tzram+ +c0-el1+)
  (emit-el3-to-el1 +c1-el3+ +c1-el1+)
  (emit-irq-handler)
  (emit-svc-handler)
  (emit-core0-el1)
  (emit-core0-el0)
  (emit-core1-el1)
  (emit-core1-el0)
  ;; Power Core 0 partitions (CRAIL=0, C0NC=15, CE0=14) and release Core 0
  (dolist (p '(0 15 14)) (w32 (+ +pmc+ #x30) (logior #x100 p)))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Run both cores concurrently with generous step budget
  (dotimes (i 600) (ccplex-step))
  (let ((c0 (aref *ccplex* 0))
        (c1 (aref *ccplex* 1)))
    (check "both cores settled in EL0t with zero exceptions"
           (list (a64-el c0) (a64-exc c0) (a64-el c1) (a64-exc c1))
           '(0 0 0 0))
    (check "SVC #0x1A and #0x1B each trapped once from EL0"
           (list (aref sys.nx.ccplex::*ccplex-svcs* #x1A)
                 (aref sys.nx.ccplex::*ccplex-svcs* #x1B))
           '(1 1))
    (check "Core 1 received GIC-400 SGI 5 wakeup and deasserted IRQ line"
           (list (r32 (+ +shared+ #x0C))
                 (r32 (+ +shared+ #x10))
                 (r32 (+ +shared+ #x14))
                 (gic-irq *gic* 1))
           (list 1 1 +sgi-wake+ 0))
    (check "Core 1 acquired mutex (2), verified shared payload, and both cores completed"
           (list (r32 (+ +shared+ #x00))
                 (r32 (+ +shared+ #x18))
                 (r32 (+ +shared+ #x1C))
                 (r32 (+ +shared+ #x20)))
           (list 2 +payload+ #xCAFE0040 #xCAFE0000))
    (check "no unmapped SoC accesses" *soc-unmapped* 0)
    (format t "nx_ccplex_horizon_kthread_futex: all passed~%")))

(test-ccplex-horizon-kthread-futex)
