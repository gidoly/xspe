;;;; ccplex_horizon_full_boot_chain.lisp - end-to-end synthetic T210 Horizon LLE boot chain:
;;;; EL3 SecMon reset -> EL1h kernel drop -> split TTBR0/TTBR1 MMU enable -> VBAR_EL1 setup ->
;;;; SMC SecMon version/random queries -> EL0 Process 0 (System Service) + EL0 Process 1 (App) ->
;;;; cross-process SVC IPC -> ARMv8 Generic Timer PPI 30 tick via GIC-400 -> clean ExitProcess.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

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
(defconstant +el1-mmu-pa+ #x7C010040)
(defconstant +el1-high-pa+ #x7C010100)
(defconstant +el1-high-va+ #xFFFFFF807C010100)
(defconstant +proc0-pa+ #x7C010300)
(defconstant +proc0-rx-pa+ #x7C010320)
(defconstant +proc1-pa+ #x7C010400)
(defconstant +proc1-wait-pa+ #x7C010420)
(defconstant +vbar-el3-pa+ #x7C011000)
(defconstant +vbar-el1-pa+ #x7C012000)
(defconstant +vbar-el1-va+ #xFFFFFF807C012000)

(defconstant +ttbr0-pa+ #x80000000)
(defconstant +ttbr1-pa+ #x80001000)
(defconstant +kstate-pa+ #x80003000)
(defconstant +sp-proc0+ #x80004000)
(defconstant +sp-proc1+ #x80005000)
(defconstant +sp-el1-va+ #xFFFFFF8080008000)

(defconstant +k-smc-ver+ #x00)
(defconstant +k-smc-rnd+ #x04)
(defconstant +k-ipc-msg+ #x10)
(defconstant +k-ipc-cnt+ #x14)
(defconstant +k-ipc-reply+ #x18)
(defconstant +k-last-iar+ #x20)
(defconstant +k-irq-cnt+ #x24)
(defconstant +k-exit-code+ #x28)

(defconstant +smc-fn-ver+ #xC3000001)
(defconstant +smc-fn-rnd+ #xC3000002)
(defconstant +smc-ver-val+ #x00010500)
(defconstant +smc-rnd-val+ #x5EC0A11D)
(defconstant +ipc-req-val+ #x48495043)
(defconstant +ipc-rep-val+ #x4F4B4950)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

;; Minimal AArch64 assembler with label fixups
(defvar *pc* 0)
(defvar *labels* nil)
(defvar *fixups* nil)

(defun asm-begin (pa)
  (setq *pc* pa *labels* nil *fixups* nil))

(defun emit (insn)
  (w32 *pc* insn)
  (setq *pc* (+ *pc* 4)))

(defun label (name)
  (push (cons name *pc*) *labels*))

(defun emit-b (name)
  (push (list *pc* :b name) *fixups*)
  (emit #x14000000))

(defun emit-beq (name)
  (push (list *pc* :beq name) *fixups*)
  (emit #x54000000))

(defun asm-finish ()
  (dolist (fx *fixups*)
    (let* ((at (first fx))
           (kind (second fx))
           (pair (assoc (third fx) *labels*))
           (target (if pair (cdr pair) (error "missing label ~S" (third fx))))
           (off (ash (- target at) -2)))
      (cond ((eq kind :b)
             (w32 at (logior #x14000000 (logand off #x3FFFFFF))))
            ((eq kind :beq)
             (w32 at (logior #x54000000 (ash (logand off #x7FFFF) 5)))))))
  (setq *labels* nil *fixups* nil))

(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movn (rd imm16 hw)
  (logior #x92800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-add-imm (rd rn imm12)
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-imm (rd rn imm12)
  (logior #xD1000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn imm12)
  (logior #xF100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-cmp-reg (rn rm)
  (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-orr-reg (rd rn rm)
  (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-ubfx (rd rn lsb width)
  (logior #xD3400000 (ash lsb 16) (ash (+ lsb width -1) 10) (ash rn 5) rd))
(defun a64-svc (imm16)
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)
  (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-br (rn)
  (logior #xD61F0000 (ash rn 5)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-kva (rd val32)
  (emit (a64-movn rd #x7F 2))
  (emit (a64-movk rd (logand val32 #xFFFF) 0))
  (emit (a64-movk rd (logand (ash val32 -16) #xFFFF) 1)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun step-until (pred limit label-name)
  (dotimes (i limit (error "TIMEOUT ~A after ~D steps (pc=~X el=~D exc=~D)"
                           label-name limit
                           (a64-pc (aref *ccplex* 0))
                           (a64-el (aref *ccplex* 0))
                           (a64-exc (aref *ccplex* 0))))
    (when (funcall pred) (return i))
    (ccplex-step)))

(defun build-boot-image ()
  ;; Split TTBR0/TTBR1 L1 tables (T0SZ=T1SZ=25, 4 KiB granule, 1 GiB blocks)
  (w64 (+ +ttbr0-pa+ (* 1 8)) #x400004C5) ; RO 0x40000000..0x7FFFFFFF (code/tzram)
  (w64 (+ +ttbr0-pa+ (* 2 8)) #x80000445) ; RW EL1+EL0 0x80000000..0xBFFFFFFF
  (w64 (+ +ttbr1-pa+ (* 1 8)) #x40000405) ; RW EL1-only 0x40000000..0x7FFFFFFF (GIC/tzram)
  (w64 (+ +ttbr1-pa+ (* 2 8)) #x80000405) ; RW EL1-only 0x80000000..0xBFFFFFFF (DRAM)
  ;; Clear kernel state page slots
  (dotimes (i 16) (w32 (+ +kstate-pa+ (* i 4)) 0))

  ;; Stage 1: EL3 SecMon reset at +tzram+
  (asm-begin +tzram+)
  (emit (a64-movz 0 #x400 0))       ; SCR_EL3: RW=1, SMD=0, NS=0
  (emit #xD51E1100)                ; msr scr_el3, x0
  (emit-imm32 0 +vbar-el3-pa+)
  (emit #xD51EC000)                ; msr vbar_el3, x0
  (emit (a64-movz 0 #x3C5 0))       ; SPSR_EL3: EL1h, DAIF masked
  (emit #xD51E4000)                ; msr spsr_el3, x0
  (emit-imm32 0 +el1-mmu-pa+)
  (emit #xD51E4020)                ; msr elr_el3, x0
  (emit #xD5033FDF)                ; isb
  (emit #xD69F03E0)                ; eret
  (asm-finish)

  ;; EL3 SMC handler at +vbar-el3-pa+ + 0x400
  (asm-begin (+ +vbar-el3-pa+ #x400))
  (emit-imm32 10 +smc-fn-ver+)
  (emit (a64-cmp-reg 0 10))
  (emit-beq 'smc-ver)
  (emit-imm32 10 +smc-fn-rnd+)
  (emit (a64-cmp-reg 0 10))
  (emit-beq 'smc-rnd)
  (emit (a64-movz 0 1 0))          ; unknown SMC -> error 1
  (emit #xD69F03E0)
  (label 'smc-ver)
  (emit (a64-movz 0 0 0))
  (emit-imm32 1 +smc-ver-val+)
  (emit #xD69F03E0)
  (label 'smc-rnd)
  (emit (a64-movz 0 0 0))
  (emit-imm32 1 +smc-rnd-val+)
  (emit #xD69F03E0)
  (asm-finish)

  ;; Stage 2: EL1h split TTBR0/TTBR1 MMU enable at +el1-mmu-pa+
  (asm-begin +el1-mmu-pa+)
  (emit #xD29FE001)                ; movz x1, #0xFF00 (MAIR_EL1)
  (emit #xD518A201)                ; msr mair_el1, x1
  (emit #xD2800322)                ; movz x2, #0x0019 (T0SZ=25, TG0=4KB)
  (emit #xF2B00322)                ; movk x2, #0x8019, lsl #16 (T1SZ=25, TG1=4KB)
  (emit #xD5182042)                ; msr tcr_el1, x2
  (emit-imm32 3 +ttbr0-pa+)
  (emit #xD5182003)                ; msr ttbr0_el1, x3
  (emit-imm32 3 +ttbr1-pa+)
  (emit #xD5182023)                ; msr ttbr1_el1, x3
  (emit-kva 5 +el1-high-pa+)
  (emit #xD5381004)                ; mrs x4, sctlr_el1
  (emit (a64-movz 6 1 0))
  (emit (a64-orr-reg 4 4 6))       ; M=1
  (emit #xD5181004)                ; msr sctlr_el1, x4
  (emit #xD5033FDF)                ; isb
  (emit (a64-br 5))
  (asm-finish)

  ;; Stage 3: EL1h high VA setup + SecMon SMC queries + Generic Timer arm + drop to EL0 Proc 0
  (asm-begin +el1-high-pa+)
  (emit-kva 0 +vbar-el1-pa+)
  (emit #xD518C000)                ; msr vbar_el1, x0
  (emit-kva 0 #x80008000)
  (emit #x9100001F)                ; mov sp, x0 (SP_EL1)
  (emit-kva 11 +kstate-pa+)
  ;; SMC SecMon version query
  (emit-imm32 0 +smc-fn-ver+)
  (emit (a64-smc 0))
  (emit (a64-strw 1 11 +k-smc-ver+))
  ;; SMC SecMon random query
  (emit-imm32 0 +smc-fn-rnd+)
  (emit (a64-smc 0))
  (emit (a64-strw 1 11 +k-smc-rnd+))
  ;; Arm ARMv8 Generic Timer (CNTP PPI 30)
  (emit (a64-movz 0 100 0))
  (emit #xD51BE200)                ; msr cntp_tval_el0, x0
  (emit (a64-movz 0 1 0))
  (emit #xD51BE220)                ; msr cntp_ctl_el0, x0
  ;; Clear timer-done flag in x19 and drop to EL0 Process 0 (IRQ unmasked)
  (emit (a64-movz 19 0 0))
  (emit-imm32 0 +sp-proc0+)
  (emit #xD5184100)                ; msr sp_el0, x0
  (emit (a64-movz 0 #x340 0))      ; SPSR_EL1: EL0t, IRQ unmasked
  (emit #xD5184000)                ; msr spsr_el1, x0
  (emit-imm32 0 +proc0-pa+)
  (emit #xD5184020)                ; msr elr_el1, x0
  (emit #xD5033FDF)                ; isb
  (emit #xD69F03E0)                ; eret
  (asm-finish)

  ;; EL0 Process 0 (System Service): yield to Process 1, then receive IPC and reply
  (asm-begin +proc0-pa+)
  (emit (a64-svc #x10))            ; yield/launch Process 1
  (emit #x14000000)                ; b .
  (asm-finish)

  (asm-begin +proc0-rx-pa+)
  (emit-imm32 1 +ipc-req-val+)
  (emit (a64-cmp-reg 0 1))         ; verify received payload
  (emit-beq 'proc0-reply)
  (emit (a64-movz 0 0 0))          ; mismatch -> reply 0
  (emit (a64-svc #x22))
  (label 'proc0-reply)
  (emit-imm32 0 +ipc-rep-val+)
  (emit (a64-svc #x22))            ; reply to Process 1
  (emit #x14000000)                ; b .
  (asm-finish)

  ;; EL0 Process 1 (App): send IPC request to Process 0, wait for timer PPI, then ExitProcess
  (asm-begin +proc1-pa+)
  (emit-imm32 0 +ipc-req-val+)
  (emit (a64-svc #x21))            ; SendSyncRequest
  (emit #x14000000)                ; b .
  (asm-finish)

  (asm-begin +proc1-wait-pa+)
  (label 'p1-wait)
  (emit (a64-cmp-imm 19 0))
  (emit-beq 'p1-wait)
  (emit (a64-movz 0 0 0))
  (emit (a64-svc #x07))            ; ExitProcess
  (emit #x14000000)                ; b .
  (asm-finish)

  ;; EL1h vector slots (128 bytes each): trampoline into spacious dispatchers at +0x800 / +0x900
  (w32 (+ +vbar-el1-pa+ #x400) (logior #x14000000 (ash #x400 -2))) ; b VBAR_EL1+0x800
  (w32 (+ +vbar-el1-pa+ #x480) (logior #x14000000 (ash #x480 -2))) ; b VBAR_EL1+0x900

  ;; EL1h SVC dispatcher at +vbar-el1-pa+ + 0x800
  (asm-begin (+ +vbar-el1-pa+ #x800))
  (emit #xD538520A)                ; mrs x10, esr_el1
  (emit (a64-ubfx 10 10 0 16))
  (emit (a64-cmp-imm 10 #x10))
  (emit-beq 'svc-yield)
  (emit (a64-cmp-imm 10 #x21))
  (emit-beq 'svc-send)
  (emit (a64-cmp-imm 10 #x22))
  (emit-beq 'svc-reply)
  (emit (a64-cmp-imm 10 #x07))
  (emit-beq 'svc-exit)
  (emit #xD69F03E0)
  (label 'svc-yield)
  (emit-imm32 10 +sp-proc1+)
  (emit #xD518410A)                ; msr sp_el0, x10
  (emit-imm32 10 +proc1-pa+)
  (emit #xD518402A)                ; msr elr_el1, x10
  (emit (a64-movz 0 0 0))
  (emit #xD69F03E0)
  (label 'svc-send)
  (emit-kva 11 +kstate-pa+)
  (emit (a64-strw 0 11 +k-ipc-msg+))
  (emit (a64-ldrw 10 11 +k-ipc-cnt+))
  (emit (a64-add-imm 10 10 1))
  (emit (a64-strw 10 11 +k-ipc-cnt+))
  (emit-imm32 10 +sp-proc0+)
  (emit #xD518410A)                ; msr sp_el0, x10
  (emit-imm32 10 +proc0-rx-pa+)
  (emit #xD518402A)                ; msr elr_el1, x10
  (emit #xD69F03E0)
  (label 'svc-reply)
  (emit-kva 11 +kstate-pa+)
  (emit (a64-strw 0 11 +k-ipc-reply+))
  (emit-imm32 10 +sp-proc1+)
  (emit #xD518410A)                ; msr sp_el0, x10
  (emit-imm32 10 +proc1-wait-pa+)
  (emit #xD518402A)                ; msr elr_el1, x10
  (emit #xD69F03E0)
  (label 'svc-exit)
  (emit-kva 11 +kstate-pa+)
  (emit-imm32 10 #xCAFEBABE)
  (emit (a64-strw 10 11 +k-exit-code+))
  (emit-imm32 20 #xDEAD0007)
  (emit #xD69F03E0)
  (asm-finish)

  ;; EL1h IRQ handler at +vbar-el1-pa+ + 0x900 (ARMv8 Generic Timer PPI 30)
  (asm-begin (+ +vbar-el1-pa+ #x900))
  (emit (a64-sub-imm 31 31 16))
  (emit #xF90003EA)                ; str x10, [sp]
  (emit #xF90007EB)                ; str x11, [sp, #8]
  (emit-kva 11 +gicc+)
  (emit (a64-ldrw 10 11 #x0C))     ; GICC_IAR
  (emit-kva 11 +kstate-pa+)
  (emit (a64-strw 10 11 +k-last-iar+))
  (emit (a64-ldrw 12 11 +k-irq-cnt+))
  (emit (a64-add-imm 12 12 1))
  (emit (a64-strw 12 11 +k-irq-cnt+))
  (emit (a64-movz 12 3 0))         ; mask CNTP_CTL_EL0
  (emit #xD51BE22C)                ; msr cntp_ctl_el0, x12
  (emit-kva 11 +gicc+)
  (emit (a64-strw 10 11 #x10))     ; GICC_EOIR
  (emit (a64-movz 19 1 0))         ; signal Process 1 wait loop
  (emit #xF94003EA)                ; ldr x10, [sp]
  (emit #xF94007EB)                ; ldr x11, [sp, #8]
  (emit (a64-add-imm 31 31 16))
  (emit #xD69F03E0)                ; eret
  (asm-finish))

(defun test-horizon-full-boot-chain ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  ;; Enable SysCtr0 and GIC-400 PPI 30 (CNTP)
  (w32 +sysctr+ 1)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x000) 1)
  (w32 (+ +gicc+ #x004) #xF0)
  (w32 (+ +gicd+ #x100) (ash 1 30))
  (build-boot-image)
  ;; Power CRAIL/C0NC/CE0 and release core 0
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0)))
    ;; 1. EL3 -> EL1h
    (step-until (lambda () (and (= (a64-el c) 1) (= (a64-pc c) +el1-mmu-pa+))) 300 "EL3->EL1h")
    (check "EL3 SecMon dropped to EL1h" (list (a64-el c) (a64-exc c)) '(1 0))
    ;; 2. Split TTBR0/TTBR1 MMU enabled -> high VA
    (step-until (lambda () (= (a64-pc c) +el1-high-va+)) 300 "EL1h MMU")
    (check "EL1h enabled split TTBR0/TTBR1 MMU"
           (list (aref (a64-sr c) +sr-ttbr0-el1+)
                 (aref (a64-sr c) isa.a64::+sr-ttbr1-el1+)
                 (a64-exc c))
           (list +ttbr0-pa+ +ttbr1-pa+ 0))
    ;; 3. VBAR_EL1 + SMC queries + drop to EL0 Process 0
    (step-until (lambda () (and (= (a64-el c) 0) (= (a64-pc c) +proc0-pa+))) 400 "EL1h->Proc0")
    (check "EL1h ran SecMon SMC version/random queries and dropped to EL0 Proc 0"
           (list (aref (a64-sr c) +sr-vbar-el1+)
                 (r32 (+ +kstate-pa+ +k-smc-ver+))
                 (r32 (+ +kstate-pa+ +k-smc-rnd+))
                 (a64-exc c))
           (list +vbar-el1-va+ +smc-ver-val+ +smc-rnd-val+ 0))
    ;; 4. Cross-process SVC IPC: Proc 0 -> Proc 1 -> Proc 0 -> Proc 1 wait loop
    (step-until (lambda () (and (= (a64-el c) 0) (= (a64-pc c) +proc1-wait-pa+))) 400 "SVC IPC")
    (check "cross-process SVC IPC exchanged request and reply"
           (list (r32 (+ +kstate-pa+ +k-ipc-msg+))
                 (r32 (+ +kstate-pa+ +k-ipc-cnt+))
                 (r32 (+ +kstate-pa+ +k-ipc-reply+))
                 (aref *ccplex-svcs* #x10)
                 (aref *ccplex-svcs* #x21)
                 (aref *ccplex-svcs* #x22))
           (list +ipc-req-val+ 1 +ipc-rep-val+ 1 1 1))
    ;; 5. ARMv8 Generic Timer PPI 30 tick via GIC-400 -> ExitProcess
    (soc-advance 10)
    (step-until (lambda () (and (= (a64-el c) 0)
                                (= (r32 (+ +kstate-pa+ +k-exit-code+)) #xCAFEBABE)))
                500 "PPI30+ExitProcess")
    (check "Generic Timer PPI 30 ticked and acked through GIC-400"
           (list (r32 (+ +kstate-pa+ +k-last-iar+))
                 (r32 (+ +kstate-pa+ +k-irq-cnt+))
                 (gic-irq *gic* 0))
           '(30 1 0))
    (check "ExitProcess completed cleanly from EL0 Proc 1"
           (list (r32 (+ +kstate-pa+ +k-exit-code+))
                 (aref (a64-x c) 20)
                 (aref *ccplex-svcs* #x07)
                 (a64-exc c))
           '(#xCAFEBABE #xDEAD0007 1 0)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_horizon_full_boot_chain: all passed~%"))

(test-horizon-full-boot-chain)
