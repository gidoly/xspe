;;;; ccplex_exc_fpu_ctxswitch.lisp - Slice 104 AArch64 EL0t/EL1h synchronous
;;;; exceptions (CPACR_EL1.FPEN FP/NEON trap, UDF, BRK, SP alignment fault,
;;;; SVC) and 2-process user-space GPR + NEON + SP_EL0 + TPIDR_EL0 + ASID
;;;; context-switch save/restore on T210 CCPLEX Cortex-A57:
;;;;   1. Core 0 boots Secure EL3 (TZRAM, HCR_EL2.RW=1, SCR_EL3.RW|NS,
;;;;      CPTR_EL3=0) -> NS EL1h high-VA kernel (TTBR1_EL1 global DRAM block,
;;;;      TTBR0_EL1 4 KiB L3 pages for ASID 1 = Process A and ASID 2 = Process B).
;;;;      SCTLR_EL1 enables M, C, I, SA (EL1 SP align), SA0 (EL0 SP align).
;;;;      CPACR_EL1.FPEN starts at 0 so FP/NEON traps to EL1h (EC=0x07).
;;;;   2. Process A (ASID 1, EL0t):
;;;;      - Executes LDR Q0, [X1] with FPEN=0 -> traps EC=0x07 to VBAR_EL1+0x400;
;;;;        handler sets CPACR_EL1.FPEN=3, ISB, ERET retries LDR Q0, [X1].
;;;;      - Computes 128-bit NEON ADD V2.2D, V0.2D, V1.2D, sets X20 & TPIDR_EL0.
;;;;      - Executes UDF #0 -> traps EC=0x00; handler advances ELR_EL1 += 4.
;;;;      - Executes BRK #0x42 -> traps EC=0x3C ISS=0x42; handler advances ELR_EL1 += 4.
;;;;      - Misaligns SP_EL0 by -8 and executes LDR X9, [SP] -> traps EC=0x26;
;;;;        handler aligns SP_EL0 back down to 16-byte boundary, ERET retries.
;;;;      - Calls SVC #0x10 to yield to Process B (kernel saves A's X20, Q0..Q2,
;;;;        SP_EL0, TPIDR_EL0, ELR_EL1, SPSR_EL1; switches TTBR0_EL1 to ASID 2).
;;;;   3. Process B (ASID 2, EL0t):
;;;;      - Loads its own Q0/Q1, computes Q2 = Q0 + Q1, sets X20 & TPIDR_EL0,
;;;;        writes results to its own +va-udata+ (PA #x80211000).
;;;;      - Calls SVC #0x11 to yield back to Process A (kernel saves B and
;;;;        restores A's X20, Q0..Q2, SP_EL0, TPIDR_EL0, ELR_EL1, SPSR_EL1, ASID 1).
;;;;   4. Process A resumes (ASID 1, EL0t):
;;;;      - Writes restored Q2, X20, TPIDR_EL0, and SP_EL0 to +va-udata+
;;;;        (PA #x80210000), calls SVC #0x7F to enter EL1h completion.
;;;;   5. EL1h executes BRK #0x99 -> traps EC=0x3C ISS=0x99 via VBAR_EL1+0x200
;;;;      (same-EL SPx vector), advances ELR_EL1 += 4, writes completion sentinel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-exc-fpu-ctxswitch
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-exc-fpu-ctxswitch)

(defconstant +all+ #xFFFFFFFF)

;; SoC MMIO physical bases
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +pmc+     #x7000E400)
(defconstant +tzram+   #x7C010000)

;; High-VA kernel offset (TTBR1_EL1 maps PA + 0xFFFFFF8000000000)
(defconstant +kva-off+ #xFFFFFF8000000000)

;; Kernel DRAM layout (PA)
(defconstant +el1-entry-pa+  #x80010000)
(defconstant +el1-done-pa+   #x80010400)
(defconstant +vbar-pa+       #x80012000)
(defconstant +sp-el1-pa+     #x80018000)
(defconstant +shared-pa+     #x80020000)
(defconstant +ctx-a-pa+      #x80021000)
(defconstant +ctx-b-pa+      #x80021100)

;; Kernel high VAs
(defconstant +el1-entry-va+  (+ +kva-off+ +el1-entry-pa+))
(defconstant +el1-done-va+   (+ +kva-off+ +el1-done-pa+))
(defconstant +vbar-va+       (+ +kva-off+ +vbar-pa+))
(defconstant +sp-el1-va+     (+ +kva-off+ +sp-el1-pa+))
(defconstant +shared-va+     (+ +kva-off+ +shared-pa+))
(defconstant +ctx-a-va+      (+ +kva-off+ +ctx-a-pa+))
(defconstant +ctx-b-va+      (+ +kva-off+ +ctx-b-pa+))

;; Stage-1 page tables (4 KiB aligned in DRAM)
(defconstant +pt-k-l1+       #x80040000) ; TTBR1_EL1 L1 (global kernel)
(defconstant +pt-a-l1+       #x80041000) ; Process A L1 (ASID 1)
(defconstant +pt-a-l2+       #x80042000) ; Process A L2
(defconstant +pt-a-l3c+      #x80043000) ; Process A L3 code
(defconstant +pt-a-l3d+      #x80044000) ; Process A L3 data/stack
(defconstant +pt-b-l1+       #x80045000) ; Process B L1 (ASID 2)
(defconstant +pt-b-l2+       #x80046000) ; Process B L2
(defconstant +pt-b-l3c+      #x80047000) ; Process B L3 code
(defconstant +pt-b-l3d+      #x80048000) ; Process B L3 data/stack

;; User VAs (identical across Process A & Process B, isolated by ASID/TTBR0)
(defconstant +va-ucode+      #x00100000)
(defconstant +va-udata+      #x00200000)
(defconstant +va-ustack+     #x00204000)
(defconstant +va-ustack-top+ #x00205000)

;; Physical backing pages
(defconstant +pa-a-ucode+    #x80200000)
(defconstant +pa-b-ucode+    #x80201000)
(defconstant +pa-a-udata+    #x80210000)
(defconstant +pa-b-udata+    #x80211000)
(defconstant +pa-a-ustack+   #x80240000)
(defconstant +pa-b-ustack+   #x80241000)

;; User data page input/output layout (offsets within +va-udata+)
(defconstant +ud-q0+         #x00) ; 16 bytes
(defconstant +ud-q1+         #x10) ; 16 bytes
(defconstant +ud-q2-out+     #x20) ; 16 bytes (Q0 + Q1, 2x64b lanes)
(defconstant +ud-x20-out+    #x30) ; 8 bytes
(defconstant +ud-tpidr-out+  #x38) ; 8 bytes
(defconstant +ud-sp-out+     #x40) ; 8 bytes
(defconstant +ud-stk-val+    #x48) ; 8 bytes (value read after SP align fix)

;; Context save frame layout (offsets within +ctx-a+ / +ctx-b+)
(defconstant +ctx-x20+       #x00)
(defconstant +ctx-sp-el0+    #x08)
(defconstant +ctx-tpidr+     #x10)
(defconstant +ctx-elr+       #x18)
(defconstant +ctx-spsr+      #x20)
(defconstant +ctx-q0+        #x30)
(defconstant +ctx-q1+        #x40)
(defconstant +ctx-q2+        #x50)

;; Test vectors & sentinels
(defconstant +a-q0-lo+       #x1111222233334444)
(defconstant +a-q0-hi+       #x5555666677778888)
(defconstant +a-q1-lo+       #x0101010102020202)
(defconstant +a-q1-hi+       #x0303030304040404)
(defconstant +a-q2-lo+       (+ +a-q0-lo+ +a-q1-lo+))
(defconstant +a-q2-hi+       (+ +a-q0-hi+ +a-q1-hi+))
(defconstant +a-x20+         #xAAAA0001BBBB0002)
(defconstant +a-tpidr+       #x00000000A0001000)
(defconstant +a-stk-word+    #x5A5A112233445566)

(defconstant +b-q0-lo+       #xF00DF00D12345678)
(defconstant +b-q0-hi+       #x9ABCDEF000112233)
(defconstant +b-q1-lo+       #x0000000100000002)
(defconstant +b-q1-hi+       #x0000000300000004)
(defconstant +b-q2-lo+       (+ +b-q0-lo+ +b-q1-lo+))
(defconstant +b-q2-hi+       (+ +b-q0-hi+ +b-q1-hi+))
(defconstant +b-x20+         #xBBBB0003CCCC0004)
(defconstant +b-tpidr+       #x00000000B0002000)

(defconstant +done-sentinel+ #xD0AE0104)

;; Shared mailbox offsets
(defconstant +mb-fpu-cnt+    #x00)
(defconstant +mb-udf-cnt+    #x04)
(defconstant +mb-brk0-cnt+   #x08)
(defconstant +mb-spa-cnt+    #x0C)
(defconstant +mb-brk1-cnt+   #x10)
(defconstant +mb-svc-cnt+    #x14)
(defconstant +mb-done+       #x18)
(defconstant +mb-fpu-esr+    #x20)
(defconstant +mb-udf-esr+    #x24)
(defconstant +mb-brk0-esr+   #x28)
(defconstant +mb-spa-esr+    #x2C)
(defconstant +mb-brk1-esr+   #x30)

;; TTBR0_EL1 values (ASID in bits [63:48])
(defconstant +ttbr0-a+       (logior (ash 1 48) +pt-a-l1+))
(defconstant +ttbr0-b+       (logior (ash 2 48) +pt-b-l1+))

;; TCR_EL1: T0SZ=25, T1SZ=25, TG0=4K(0), TG1=4K(2), A1=0(TTBR0), IPS=48b(5), AS=16b(1)
(defconstant +tcr-el1-val+
  (logior #x19 (ash #x19 16) (ash 2 30) (ash 5 32) (ash 1 36)))
;; MAIR_EL1: attr0 = Normal WB RA WA (#xFF), attr1 = Device-nGnRnE (#x04)
(defconstant +mair-el1-val+ #x04FF)
;; SCTLR_EL1: M(0) | C(2) | SA(3) | SA0(4) | I(12)
(defconstant +sctlr-el1-val+ (logior 1 (ash 1 2) (ash 1 3) (ash 1 4) (ash 1 12)))

;; ARMv8-A 4 KiB descriptor bits
(defconstant +desc-block+    #x1)
(defconstant +desc-table+    #x3)
(defconstant +desc-page+     #x3)
(defconstant +desc-af+       (ash 1 10))
(defconstant +desc-ng+       (ash 1 11))
(defconstant +desc-sh-ish+   (ash 3 8))
(defconstant +desc-ap-rw-u+  (ash 1 6)) ; AP=01: EL1/EL0 RW
(defconstant +desc-ap-ro-u+  (ash 3 6)) ; AP=11: EL1/EL0 RO
(defconstant +desc-pxn+      (ash 1 53))
(defconstant +desc-uxn+      (ash 1 54))

;; Instructions
(defconstant +insn-isb+      #xD5033FDF)
(defconstant +insn-dsb-ish+  #xD5033B9F)
(defconstant +insn-eret+     #xD69F03E0)
(defconstant +insn-wfe+      #xD503205F)
(defconstant +insn-udf0+     #x00000000)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun w64-dram (pa v)
  (dev-dma-write32 pa (logand v +all+))
  (dev-dma-write32 (+ pa 4) (logand (ash v -32) +all+)))
(defun r64-dram (pa)
  (logior (dev-dma-read32 pa)
          (ash (dev-dma-read32 (+ pa 4)) 32)))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)
  (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrq (qt rn off)
  (logior #x3DC00000 (ash (ash off -4) 10) (ash rn 5) qt))
(defun a64-strq (qt rn off)
  (logior #x3D800000 (ash (ash off -4) 10) (ash rn 5) qt))
(defun a64-add-v2d (vd vn vm)
  (logior #x4EE08400 (ash vm 16) (ash vn 5) vd))
(defun a64-mrs-esr-el1 (rt)   (logior #xD5385200 rt))
(defun a64-mrs-elr-el1 (rt)   (logior #xD5384020 rt))
(defun a64-msr-elr-el1 (rt)   (logior #xD5184020 rt))
(defun a64-mrs-spsr-el1 (rt)  (logior #xD5384000 rt))
(defun a64-msr-spsr-el1 (rt)  (logior #xD5184000 rt))
(defun a64-mrs-sp-el0 (rt)    (logior #xD5384100 rt))
(defun a64-msr-sp-el0 (rt)    (logior #xD5184100 rt))
(defun a64-mrs-tpidr-el0 (rt) (logior #xD53BD040 rt))
(defun a64-msr-tpidr-el0 (rt) (logior #xD51BD040 rt))
(defun a64-msr-cpacr-el1 (rt) (logior #xD5181040 rt))
(defun a64-msr-cptr-el3 (rt)  (logior #xD51E1140 rt))
(defun a64-msr-hcr-el2 (rt)   (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)   (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)   (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt)  (logior #xD518C000 rt))
(defun a64-msr-ttbr0-el1 (rt) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)   (logior #xD5182040 rt))
(defun a64-msr-mair-el1 (rt)  (logior #xD518A200 rt))
(defun a64-msr-sctlr-el1 (rt) (logior #xD5181000 rt))
(defun a64-mov-sp (rt)        (logior #x9100001F (ash rt 5)))
(defun a64-mov-from-sp (rd)   (logior #x910003E0 rd))
(defun a64-sub-sp-imm (i)     (logior #xD10003FF (ash (logand i #xFFF) 10)))
(defun a64-br (rn)            (logior #xD61F0000 (ash rn 5)))
(defun a64-svc (imm16)        (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-brk (imm16)        (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-add-imm (rd rn i)  (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-addx-imm (rd rn i) (logior #x91000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-lsr26 (rd rn)      (logior #xD35AFC00 (ash rn 5) rd))
(defun a64-cmp-imm (rn i)     (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-and-imm16 (rd rn)  (logior #x92403C00 (ash rn 5) rd)) ; AND Xd, Xn, #0xFFFF
(defun a64-bic-reg (rd rn rm) (logior #x8A200000 (ash rm 16) (ash rn 5) rd))
(defun a64-bcond (cond off)   (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))
(defun a64-b (off)            (logior #x14000000 (logand off #x3FFFFFF)))

(defvar *pc* 0)
(defvar *labels* nil)
(defvar *fixups* nil)

(defun asm-begin (pa)
  (setq *pc* pa *labels* nil *fixups* nil))
(defun emit (insn)
  (dev-dma-write32 *pc* insn)
  (setq *pc* (+ *pc* 4)))
(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))
(defun emit-imm64 (rd val)
  (let ((h0 (logand val #xFFFF))
        (h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd h0 0))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))
(defun label (name)
  (push (cons name *pc*) *labels*))
(defun emit-bcond (cond name)
  (push (list :bcond *pc* cond name) *fixups*)
  (emit 0))
(defun emit-b (name)
  (push (list :b *pc* name) *fixups*)
  (emit 0))
(defun asm-finish ()
  (dolist (f *fixups*)
    (let* ((kind (first f))
           (at (second f))
           (name (if (eq kind :bcond) (fourth f) (third f)))
           (target (cdr (assoc name *labels*))))
      (unless target (error "unresolved label ~S" name))
      (let ((off (ash (- target at) -2)))
        (dev-dma-write32 at
          (if (eq kind :bcond)
              (a64-bcond (third f) off)
              (a64-b off)))))))

(defun clear-page (pa)
  (dotimes (i 1024)
    (dev-dma-write32 (+ pa (* i 4)) 0)))

(defun build-user-pt (l1 l2 l3c l3d pa-code pa-data pa-stack)
  (dolist (p (list l1 l2 l3c l3d)) (clear-page p))
  (w64-dram (+ l1 (* 0 8)) (logior l2 +desc-table+))
  ;; EL1-only identity DRAM block for MMU-on trampoline (AP=00, UXN=1)
  (w64-dram (+ l1 (* 2 8)) (logior #x80000000 +desc-block+ +desc-sh-ish+ +desc-af+ +desc-uxn+))
  (w64-dram (+ l2 (* 0 8)) (logior l3c +desc-table+))
  (w64-dram (+ l2 (* 1 8)) (logior l3d +desc-table+))
  ;; Code page: RO+UX (AP=11, PXN=1, UXN=0, AF=1, nG=1, ISH)
  (w64-dram (+ l3c (* 256 8))
            (logior pa-code +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+
                    +desc-ap-ro-u+ +desc-pxn+))
  ;; Data page: RW+XN (AP=01, PXN=1, UXN=1, AF=1, nG=1, ISH)
  (w64-dram (+ l3d (* 0 8))
            (logior pa-data +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+
                    +desc-ap-rw-u+ +desc-pxn+ +desc-uxn+))
  ;; Stack page: RW+XN
  (w64-dram (+ l3d (* 4 8))
            (logior pa-stack +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+
                    +desc-ap-rw-u+ +desc-pxn+ +desc-uxn+)))

(defun build-page-tables ()
  (clear-page +pt-k-l1+)
  ;; TTBR1_EL1 L1[2] maps 1 GiB DRAM at 0xFFFFFF8080000000 (PA #x80000000)
  (w64-dram (+ +pt-k-l1+ (* 2 8))
            (logior #x80000000 +desc-block+ +desc-sh-ish+ +desc-af+ +desc-uxn+))
  (build-user-pt +pt-a-l1+ +pt-a-l2+ +pt-a-l3c+ +pt-a-l3d+
                 +pa-a-ucode+ +pa-a-udata+ +pa-a-ustack+)
  (build-user-pt +pt-b-l1+ +pt-b-l2+ +pt-b-l3c+ +pt-b-l3d+
                 +pa-b-ucode+ +pa-b-udata+ +pa-b-ustack+))

(defun seed-user-data ()
  (clear-page +pa-a-udata+)
  (clear-page +pa-b-udata+)
  (clear-page +pa-a-ustack+)
  (clear-page +pa-b-ustack+)
  (w64-dram (+ +pa-a-udata+ +ud-q0+) +a-q0-lo+)
  (w64-dram (+ +pa-a-udata+ +ud-q0+ 8) +a-q0-hi+)
  (w64-dram (+ +pa-a-udata+ +ud-q1+) +a-q1-lo+)
  (w64-dram (+ +pa-a-udata+ +ud-q1+ 8) +a-q1-hi+)
  (w64-dram (+ +pa-a-ustack+ #xFF0) +a-stk-word+)
  (w64-dram (+ +pa-b-udata+ +ud-q0+) +b-q0-lo+)
  (w64-dram (+ +pa-b-udata+ +ud-q0+ 8) +b-q0-hi+)
  (w64-dram (+ +pa-b-udata+ +ud-q1+) +b-q1-lo+)
  (w64-dram (+ +pa-b-udata+ +ud-q1+ 8) +b-q1-hi+))

(defun emit-core0-el3 ()
  (asm-begin +tzram+)
  ;; HCR_EL2.RW = 1 (#x80000000) before ERET to AArch64 NS EL1h
  (emit-imm64 0 #x80000000)
  (emit (a64-msr-hcr-el2 0))
  ;; CPTR_EL3 = 0 (allow FP/NEON in lower ELs; EL1 CPACR_EL1 controls trap)
  (emit-imm64 0 0)
  (emit (a64-msr-cptr-el3 0))
  ;; SCR_EL3 = NS(0) | RW(10)
  (emit-imm64 0 #x401)
  (emit (a64-msr-scr-el3 0))
  ;; SPSR_EL3 = EL1h, DAIF masked (#x3C5)
  (emit-imm64 0 #x3C5)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm64 0 +el1-entry-pa+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+)
  (asm-finish))

(defun emit-el1-entry ()
  (asm-begin +el1-entry-pa+)
  (emit-imm64 0 +mair-el1-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-el1-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +pt-k-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit-imm64 0 +ttbr0-a+)
  (emit (a64-msr-ttbr0-el1 0))
  ;; CPACR_EL1.FPEN = 0 initially so Process A's first FP/NEON instruction traps
  (emit-imm64 0 0)
  (emit (a64-msr-cpacr-el1 0))
  (emit-imm64 0 +vbar-va+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 +sp-el1-va+)
  (emit (a64-mov-sp 0))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  ;; Enable MMU + caches + SA (EL1) + SA0 (EL0)
  (emit-imm64 0 +sctlr-el1-val+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  ;; Prepare Process A EL0t entry
  (emit-imm64 0 +va-ustack-top+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm64 0 +va-ucode+)
  (emit (a64-msr-elr-el1 0))
  (emit-imm64 0 0) ; EL0t
  (emit (a64-msr-spsr-el1 0))
  (emit +insn-eret+)
  (asm-finish))

(defun emit-el1-done ()
  (asm-begin +el1-done-pa+)
  ;; Test same-EL EL1h BRK #0x99 via VBAR_EL1+0x200
  (emit (a64-brk #x99))
  (emit-imm64 10 +shared-va+)
  (emit-imm32 11 +done-sentinel+)
  (emit (a64-strw 11 10 +mb-done+))
  (label :halt)
  (emit +insn-wfe+)
  (emit-b :halt)
  (asm-finish))

(defun emit-proc-a-code ()
  (asm-begin +pa-a-ucode+)
  (emit-imm64 1 +va-udata+)
  ;; 1. First FP/NEON op traps EC=0x07 (CPACR_EL1.FPEN=0); retried after enable
  (emit (a64-ldrq 0 1 +ud-q0+))
  (emit (a64-ldrq 1 1 +ud-q1+))
  (emit (a64-add-v2d 2 0 1))
  (emit-imm64 20 +a-x20+)
  (emit-imm64 2 +a-tpidr+)
  (emit (a64-msr-tpidr-el0 2))
  ;; 2. UDF #0 -> EC=0x00
  (emit +insn-udf0+)
  ;; 3. BRK #0x42 -> EC=0x3C ISS=0x42
  (emit (a64-brk #x42))
  ;; 4. SP alignment fault: SP = 0x204FF8 -> EC=0x26; handler aligns to 0x204FF0
  (emit (a64-sub-sp-imm 8))
  (emit (a64-ldrx 9 31 0))
  (emit (a64-strx 9 1 +ud-stk-val+))
  ;; Restore SP to stack top before yielding
  (emit-imm64 2 +va-ustack-top+)
  (emit (a64-mov-sp 2))
  ;; 5. Yield to Process B (SVC #0x10)
  (emit (a64-svc #x10))
  ;; 6. Resumed from Process B: store restored Q2, X20, TPIDR_EL0, SP_EL0
  (emit-imm64 1 +va-udata+)
  (emit (a64-strq 2 1 +ud-q2-out+))
  (emit (a64-strx 20 1 +ud-x20-out+))
  (emit (a64-mrs-tpidr-el0 3))
  (emit (a64-strx 3 1 +ud-tpidr-out+))
  (emit (a64-mov-from-sp 4))
  (emit (a64-strx 4 1 +ud-sp-out+))
  ;; 7. Done (SVC #0x7F -> EL1h)
  (emit (a64-svc #x7F))
  (emit-b :spin)
  (label :spin)
  (emit-b :spin)
  (asm-finish))

(defun emit-proc-b-code ()
  (asm-begin +pa-b-ucode+)
  ;; Overwrite Q0..Q2, X20, TPIDR_EL0 with Process B values
  (emit-imm64 1 +va-udata+)
  (emit (a64-ldrq 0 1 +ud-q0+))
  (emit (a64-ldrq 1 1 +ud-q1+))
  (emit (a64-add-v2d 2 0 1))
  (emit-imm64 20 +b-x20+)
  (emit-imm64 2 +b-tpidr+)
  (emit (a64-msr-tpidr-el0 2))
  ;; Write Process B results to Process B's isolated +va-udata+ (PA #x80211000)
  (emit (a64-strq 2 1 +ud-q2-out+))
  (emit (a64-strx 20 1 +ud-x20-out+))
  (emit (a64-mrs-tpidr-el0 3))
  (emit (a64-strx 3 1 +ud-tpidr-out+))
  ;; Yield back to Process A (SVC #0x11)
  (emit (a64-svc #x11))
  (label :b-spin)
  (emit-b :b-spin)
  (asm-finish))

(defun emit-save-ctx (base-reg)
  ;; Uses X11 as scratch; preserves X20, SP_EL0, TPIDR_EL0, ELR_EL1, SPSR_EL1, Q0..Q2
  (emit (a64-strx 20 base-reg +ctx-x20+))
  (emit (a64-mrs-sp-el0 11))
  (emit (a64-strx 11 base-reg +ctx-sp-el0+))
  (emit (a64-mrs-tpidr-el0 11))
  (emit (a64-strx 11 base-reg +ctx-tpidr+))
  (emit (a64-mrs-elr-el1 11))
  (emit (a64-strx 11 base-reg +ctx-elr+))
  (emit (a64-mrs-spsr-el1 11))
  (emit (a64-strx 11 base-reg +ctx-spsr+))
  (emit (a64-strq 0 base-reg +ctx-q0+))
  (emit (a64-strq 1 base-reg +ctx-q1+))
  (emit (a64-strq 2 base-reg +ctx-q2+)))

(defun emit-restore-ctx (base-reg)
  (emit (a64-ldrx 20 base-reg +ctx-x20+))
  (emit (a64-ldrx 11 base-reg +ctx-sp-el0+))
  (emit (a64-msr-sp-el0 11))
  (emit (a64-ldrx 11 base-reg +ctx-tpidr+))
  (emit (a64-msr-tpidr-el0 11))
  (emit (a64-ldrx 11 base-reg +ctx-elr+))
  (emit (a64-msr-elr-el1 11))
  (emit (a64-ldrx 11 base-reg +ctx-spsr+))
  (emit (a64-msr-spsr-el1 11))
  (emit (a64-ldrq 0 base-reg +ctx-q0+))
  (emit (a64-ldrq 1 base-reg +ctx-q1+))
  (emit (a64-ldrq 2 base-reg +ctx-q2+)))

(defun emit-vbar ()
  (dotimes (i 512)
    (dev-dma-write32 (+ +vbar-pa+ (* i 4)) #x14000000))

  ;; +0x200: Current EL with SPx (EL1h BRK #0x99)
  (asm-begin (+ +vbar-pa+ #x200))
  (emit (a64-mrs-esr-el1 12))
  (emit-imm64 13 +shared-va+)
  (emit (a64-strw 12 13 +mb-brk1-esr+))
  (emit (a64-ldrw 14 13 +mb-brk1-cnt+))
  (emit (a64-add-imm 14 14 1))
  (emit (a64-strw 14 13 +mb-brk1-cnt+))
  (emit (a64-mrs-elr-el1 14))
  (emit (a64-addx-imm 14 14 4))
  (emit (a64-msr-elr-el1 14))
  (emit +insn-eret+)
  (asm-finish)

  ;; +0x400: Lower EL AArch64 synchronous (EL0t FP trap, UDF, BRK, SP align, SVC)
  (asm-begin (+ +vbar-pa+ #x400))
  (emit (a64-mrs-esr-el1 12))
  (emit (a64-lsr26 15 12)) ; EC
  (emit-imm64 13 +shared-va+)

  (emit (a64-cmp-imm 15 #x07)) ; FP/NEON trap
  (emit-bcond 0 :h-fp)
  (emit (a64-cmp-imm 15 #x00)) ; UDF / unknown
  (emit-bcond 0 :h-udf)
  (emit (a64-cmp-imm 15 #x3C)) ; BRK
  (emit-bcond 0 :h-brk)
  (emit (a64-cmp-imm 15 #x26)) ; SP alignment fault
  (emit-bcond 0 :h-spa)
  (emit (a64-cmp-imm 15 #x15)) ; SVC
  (emit-bcond 0 :h-svc)
  (label :vbar-hang)
  (emit-b :vbar-hang)

  (label :h-fp)
  (emit (a64-strw 12 13 +mb-fpu-esr+))
  (emit (a64-ldrw 14 13 +mb-fpu-cnt+))
  (emit (a64-add-imm 14 14 1))
  (emit (a64-strw 14 13 +mb-fpu-cnt+))
  ;; Enable FP/NEON at EL0 and EL1 (CPACR_EL1.FPEN = 3)
  (emit-imm64 14 #x300000)
  (emit (a64-msr-cpacr-el1 14))
  (emit +insn-isb+)
  (emit +insn-eret+)

  (label :h-udf)
  (emit (a64-strw 12 13 +mb-udf-esr+))
  (emit (a64-ldrw 14 13 +mb-udf-cnt+))
  (emit (a64-add-imm 14 14 1))
  (emit (a64-strw 14 13 +mb-udf-cnt+))
  (emit (a64-mrs-elr-el1 14))
  (emit (a64-addx-imm 14 14 4))
  (emit (a64-msr-elr-el1 14))
  (emit +insn-eret+)

  (label :h-brk)
  (emit (a64-strw 12 13 +mb-brk0-esr+))
  (emit (a64-ldrw 14 13 +mb-brk0-cnt+))
  (emit (a64-add-imm 14 14 1))
  (emit (a64-strw 14 13 +mb-brk0-cnt+))
  (emit (a64-mrs-elr-el1 14))
  (emit (a64-addx-imm 14 14 4))
  (emit (a64-msr-elr-el1 14))
  (emit +insn-eret+)

  (label :h-spa)
  (emit (a64-strw 12 13 +mb-spa-esr+))
  (emit (a64-ldrw 14 13 +mb-spa-cnt+))
  (emit (a64-add-imm 14 14 1))
  (emit (a64-strw 14 13 +mb-spa-cnt+))
  ;; Align SP_EL0 down to 16-byte boundary and retry LDR X9, [SP]
  (emit (a64-mrs-sp-el0 14))
  (emit-imm64 16 15)
  (emit (a64-bic-reg 14 14 16))
  (emit (a64-msr-sp-el0 14))
  (emit +insn-eret+)

  (label :h-svc)
  (emit (a64-ldrw 14 13 +mb-svc-cnt+))
  (emit (a64-add-imm 14 14 1))
  (emit (a64-strw 14 13 +mb-svc-cnt+))
  (emit (a64-and-imm16 16 12)) ; ISS imm16
  (emit (a64-cmp-imm 16 #x10))
  (emit-bcond 0 :svc-switch-to-b)
  (emit (a64-cmp-imm 16 #x11))
  (emit-bcond 0 :svc-switch-to-a)
  (emit (a64-cmp-imm 16 #x7F))
  (emit-bcond 0 :svc-done)
  (emit-b :vbar-hang)

  (label :svc-switch-to-b)
  (emit-imm64 10 +ctx-a-va+)
  (emit-save-ctx 10)
  (emit-imm64 14 +ttbr0-b+)
  (emit (a64-msr-ttbr0-el1 14))
  (emit +insn-isb+)
  (emit-imm64 14 +va-ustack-top+)
  (emit (a64-msr-sp-el0 14))
  (emit-imm64 14 +va-ucode+)
  (emit (a64-msr-elr-el1 14))
  (emit-imm64 14 0)
  (emit (a64-msr-spsr-el1 14))
  (emit +insn-eret+)

  (label :svc-switch-to-a)
  (emit-imm64 10 +ctx-b-va+)
  (emit-save-ctx 10)
  (emit-imm64 14 +ttbr0-a+)
  (emit (a64-msr-ttbr0-el1 14))
  (emit +insn-isb+)
  (emit-imm64 10 +ctx-a-va+)
  (emit-restore-ctx 10)
  (emit +insn-eret+)

  (label :svc-done)
  (emit-imm64 17 +el1-done-va+)
  (emit (a64-br 17))
  (asm-finish))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared-pa+ (* i 4)) 0))
  (clear-page +ctx-a-pa+)
  (build-page-tables)
  (seed-user-data)
  (emit-proc-a-code)
  (emit-proc-b-code)
  (emit-core0-el3)
  (emit-el1-entry)
  (emit-el1-done)
  (emit-vbar)

  ;; Power Core 0 partitions (CRAIL=0, C0NC=15, CE0=14) and release Core 0 at EL3
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)     ; FLOW_CTLR_RAM_REPAIR
  (w32-mmio (+ +sb+ #x230) +tzram+) ; SB_AA64_RESET_LOW
  (w32-mmio (+ +sb+ #x234) 0)       ; SB_AA64_RESET_HIGH
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (loop while (and (< steps 3000)
                     (/= (dev-dma-read32 (+ +shared-pa+ +mb-done+)) +done-sentinel+))
          do (ccplex-step)
             (incf steps)))

  (check "EL0 FP/NEON disabled trap (EC=0x07) recovered via CPACR_EL1.FPEN=3"
         (list (ash (dev-dma-read32 (+ +shared-pa+ +mb-fpu-esr+)) -26)
               (dev-dma-read32 (+ +shared-pa+ +mb-fpu-cnt+)))
         (list #x07 1))
  (check "EL0 UDF undefined instruction trap (EC=0x00) recovered"
         (list (ash (dev-dma-read32 (+ +shared-pa+ +mb-udf-esr+)) -26)
               (dev-dma-read32 (+ +shared-pa+ +mb-udf-cnt+)))
         (list #x00 1))
  (check "EL0 BRK #0x42 breakpoint trap (EC=0x3C ISS=0x42) recovered"
         (let ((esr (dev-dma-read32 (+ +shared-pa+ +mb-brk0-esr+))))
           (list (ash esr -26) (logand esr #xFFFF)
                 (dev-dma-read32 (+ +shared-pa+ +mb-brk0-cnt+))))
         (list #x3C #x42 1))
  (check "EL0 SP alignment fault (EC=0x26) aligned and retried cleanly"
         (list (ash (dev-dma-read32 (+ +shared-pa+ +mb-spa-esr+)) -26)
               (dev-dma-read32 (+ +shared-pa+ +mb-spa-cnt+))
               (r64-dram (+ +pa-a-udata+ +ud-stk-val+)))
         (list #x26 1 +a-stk-word+))
  (check "Process B (ASID 2) computed isolated NEON Q2, X20, TPIDR_EL0"
         (list (r64-dram (+ +pa-b-udata+ +ud-q2-out+))
               (r64-dram (+ +pa-b-udata+ +ud-q2-out+ 8))
               (r64-dram (+ +pa-b-udata+ +ud-x20-out+))
               (r64-dram (+ +pa-b-udata+ +ud-tpidr-out+)))
         (list +b-q2-lo+ +b-q2-hi+ +b-x20+ +b-tpidr+))
  (check "Process A (ASID 1) resumed with intact NEON Q2, X20, TPIDR_EL0, SP_EL0"
         (list (r64-dram (+ +pa-a-udata+ +ud-q2-out+))
               (r64-dram (+ +pa-a-udata+ +ud-q2-out+ 8))
               (r64-dram (+ +pa-a-udata+ +ud-x20-out+))
               (r64-dram (+ +pa-a-udata+ +ud-tpidr-out+))
               (r64-dram (+ +pa-a-udata+ +ud-sp-out+)))
         (list +a-q2-lo+ +a-q2-hi+ +a-x20+ +a-tpidr+ +va-ustack-top+))
  (check "EL1h BRK #0x99 trap (EC=0x3C ISS=0x99) via VBAR_EL1+0x200 recovered"
         (let ((esr (dev-dma-read32 (+ +shared-pa+ +mb-brk1-esr+))))
           (list (ash esr -26) (logand esr #xFFFF)
                 (dev-dma-read32 (+ +shared-pa+ +mb-brk1-cnt+))))
         (list #x3C #x99 1))
  (check "SVC count and completion sentinel match"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-svc-cnt+))
               (dev-dma-read32 (+ +shared-pa+ +mb-done+)))
         (list 3 +done-sentinel+))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_exc_fpu_ctxswitch: all passed~%"))

(run-test)
