;;;; ccplex_horizon_mmu_el0_svc.lisp - T210 CCPLEX A57 Stage-1 4 KiB 3-level MMU,
;;;; EL3 -> NS EL1h (SCR_EL3.RW=1|NS=1, HCR_EL2.RW=1), remapped EL0 user code/data/stack
;;;; pages (RO+X vs RW+NX), SVC dispatch with TTBR1 kernel response, and EL0 permission
;;;; fault (EC=0x24, DFSC=0x0F, FAR_EL1) recovery via VBAR_EL1 + 0x400.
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

;; Physical addresses
(defconstant +tzram+ #x7C010000)
(defconstant +ttbr0-l1+ #x80000000)
(defconstant +ttbr0-l2-user+ #x80001000)
(defconstant +ttbr0-l3-user+ #x80002000)
(defconstant +ttbr1-l1+ #x80003000)

(defconstant +el1-boot-pa+ #x80008000)
(defconstant +el1-high-pa+ #x80009000)
(defconstant +vbar-pa+ #x8000A000)
(defconstant +user-code-pa+ #x80010000)
(defconstant +user-data-pa+ #x80014000)
(defconstant +user-stack-pa+ #x80015000)
(defconstant +kern-data-pa+ #x80020000)
(defconstant +sp-el1-pa+ #x80018000)

;; Virtual addresses (distinct from physical addresses)
(defconstant +el1-high-va+ #xFFFFFF8080009000)
(defconstant +vbar-va+ #xFFFFFF808000A000)
(defconstant +sp-el1-va+ #xFFFFFF8080018000)
(defconstant +kern-data-va+ #xFFFFFF8080020000)
(defconstant +user-data-kva+ #xFFFFFF8080014000)

(defconstant +user-code-va+ #x00010000)
(defconstant +user-data-va+ #x00011000)
(defconstant +user-stack-va+ #x00012000)
(defconstant +user-sp-top-va+ #x00012F00)
(defconstant +kern-priv-va+ #x00013000)

;; Kernel data page offsets (at +kern-data-pa+ / +kern-data-va+)
(defconstant +k-svc-esr+ #x00)
(defconstant +k-svc-cnt+ #x04)
(defconstant +k-req-echo+ #x08)
(defconstant +k-exit-code+ #x0C)
(defconstant +k-exit-arg+ #x10)
(defconstant +k-fault-cnt+ #x14)
(defconstant +k-fault-rd-esr+ #x18)
(defconstant +k-fault-rd-far+ #x20)
(defconstant +k-fault-wr-esr+ #x28)
(defconstant +k-fault-wr-far+ #x30)

(defconstant +req-magic+ #x11223344)
(defconstant +rsp-magic+ #x55AA66BB)
(defconstant +done-magic+ #xCAFE0050)
(defconstant +el0-done-marker+ #xDEAD0050)

;; Page-table attributes (4 KiB granule, AttrIndx 0=Device, 1=Normal WB)
(defconstant +pt-table+ #x3)
;; L1 block: Normal, AF=1, AP=00 (EL1 RW), UXN=1, PXN=0
(defconstant +pt-blk-kern-norm+ #x0040000000000405)
;; L1 block: Device, AF=1, AP=00 (EL1 RW), UXN=1, PXN=1
(defconstant +pt-blk-kern-dev+ #x0060000000000401)
;; L3 page: Normal, AF=1, AP=11 (RO EL1+EL0), UXN=0, PXN=1
(defconstant +pt-pg-user-rx+ #x00200000000004C7)
;; L3 page: Normal, AF=1, AP=01 (RW EL1+EL0), UXN=1, PXN=1
(defconstant +pt-pg-user-rw+ #x0060000000000447)
;; L3 page: Normal, AF=1, AP=00 (EL1-only RW), UXN=1, PXN=1
(defconstant +pt-pg-kern-rw+ #x0060000000000407)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun w64 (pa v)
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))
(defun r64 (pa)
  (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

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
(defun a64-mov-imm64 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (dolist (hw '(1 2 3))
    (let ((chunk (logand (ash val (* hw -16)) #xFFFF)))
      (unless (= chunk 0)
        (emit (a64-movk rd chunk hw))))))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)
  (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-add-imm (rd rn imm12)
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-imm (rd rn imm12)
  (logior #xD1000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn imm12)
  (logior #xF100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-orr-reg (rd rn rm)
  (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-imm (rd rn shift)
  (logior #xD340FC00 (ash shift 16) (ash rn 5) rd))
(defun a64-ubfx (rd rn lsb width)
  (logior #xD3400000 (ash lsb 16) (ash (+ lsb width -1) 10) (ash rn 5) rd))
(defun a64-svc (imm16)
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))

(defun setup-page-tables ()
  ;; TTBR0 L1 (T0SZ=25, 39-bit IA, 4 KiB granule):
  ;;   Entry 0 (0x0000_0000..0x3FFF_FFFF) -> table +ttbr0-l2-user+
  ;;   Entry 2 (0x8000_0000..0xBFFF_FFFF) -> 1 GiB identity block (EL1-only RW, for boot jump)
  (w64 (+ +ttbr0-l1+ (* 0 8)) (logior +ttbr0-l2-user+ +pt-table+))
  (w64 (+ +ttbr0-l1+ (* 2 8)) (logior #x80000000 +pt-blk-kern-norm+))
  ;; TTBR0 L2:
  ;;   Entry 0 (0x0000_0000..0x001F_FFFF) -> table +ttbr0-l3-user+
  (w64 (+ +ttbr0-l2-user+ (* 0 8)) (logior +ttbr0-l3-user+ +pt-table+))
  ;; TTBR0 L3 (4 KiB pages with VA != PA remapping):
  ;;   Entry 0x10 (VA 0x0001_0000) -> PA +user-code-pa+  (0x8001_0000, RO+X, UXN=0)
  ;;   Entry 0x11 (VA 0x0001_1000) -> PA +user-data-pa+  (0x8001_4000, RW+NX, UXN=1)
  ;;   Entry 0x12 (VA 0x0001_2000) -> PA +user-stack-pa+ (0x8001_5000, RW+NX, UXN=1)
  ;;   Entry 0x13 (VA 0x0001_3000) -> PA +kern-data-pa+  (0x8002_0000, EL1-only AP=00)
  (w64 (+ +ttbr0-l3-user+ (* #x10 8)) (logior +user-code-pa+ +pt-pg-user-rx+))
  (w64 (+ +ttbr0-l3-user+ (* #x11 8)) (logior +user-data-pa+ +pt-pg-user-rw+))
  (w64 (+ +ttbr0-l3-user+ (* #x12 8)) (logior +user-stack-pa+ +pt-pg-user-rw+))
  (w64 (+ +ttbr0-l3-user+ (* #x13 8)) (logior +kern-data-pa+ +pt-pg-kern-rw+))
  ;; TTBR1 L1 (T1SZ=25, 39-bit IA, 4 KiB granule):
  ;;   Entry 1 (0xFFFFFF80_40000000..7FFF_FFFF) -> PA 0x4000_0000 (Device, EL1-only RW)
  ;;   Entry 2 (0xFFFFFF80_80000000..BFFF_FFFF) -> PA 0x8000_0000 (Normal, EL1-only RW)
  (w64 (+ +ttbr1-l1+ (* 1 8)) (logior #x40000000 +pt-blk-kern-dev+))
  (w64 (+ +ttbr1-l1+ (* 2 8)) (logior #x80000000 +pt-blk-kern-norm+)))

(defun assemble-all ()
  ;; 1. EL3 reset stub at TZRAM (+tzram+ = 0x7C010000):
  ;;    Set HCR_EL2.RW=1 (0x80000000) and SCR_EL3.RW=1|NS=1 (0x401), then ERET to NS EL1h.
  (asm-begin +tzram+)
  (a64-mov-imm64 0 #x80000000)
  (emit #xD51C1100)                         ; msr hcr_el2, x0
  (a64-mov-imm64 0 #x0401)
  (emit #xD51E1100)                         ; msr scr_el3, x0
  (a64-mov-imm64 0 #x03C5)
  (emit #xD51E4000)                         ; msr spsr_el3, x0 (EL1h, DAIF masked)
  (a64-mov-imm64 0 +el1-boot-pa+)
  (emit #xD51E4020)                         ; msr elr_el3, x0
  (emit #xD5033FDF)                         ; isb
  (emit #xD69F03E0)                         ; eret
  (asm-finish)

  ;; 2. NS EL1h MMU bootstrap at +el1-boot-pa+ (0x80008000)
  (asm-begin +el1-boot-pa+)
  (a64-mov-imm64 1 #xFF00)
  (emit #xD518A201)                         ; msr mair_el1, x1 (idx0=Dev, idx1=Normal WB)
  (a64-mov-imm64 2 #x80190019)
  (emit #xD5182042)                         ; msr tcr_el1, x2 (T0SZ=25, TG0=4K, T1SZ=25, TG1=4K)
  (a64-mov-imm64 3 +ttbr0-l1+)
  (emit #xD5182003)                         ; msr ttbr0_el1, x3
  (a64-mov-imm64 3 +ttbr1-l1+)
  (emit #xD5182023)                         ; msr ttbr1_el1, x3
  (a64-mov-imm64 5 +el1-high-va+)
  (emit #xD5381004)                         ; mrs x4, sctlr_el1
  (emit (a64-movz 6 1 0))
  (emit (a64-orr-reg 4 4 6))                ; M=1
  (emit #xD5181004)                         ; msr sctlr_el1, x4
  (emit #xD5033FDF)                         ; isb
  (emit #xD61F00A0)                         ; br x5 (+el1-high-va+)
  (asm-finish)

  ;; 3. NS EL1h high kernel VA setup at +el1-high-pa+ (VA 0xFFFFFF80_80009000)
  (asm-begin +el1-high-pa+)
  (a64-mov-imm64 0 +vbar-va+)
  (emit #xD518C000)                         ; msr vbar_el1, x0
  (a64-mov-imm64 0 +sp-el1-va+)
  (emit (a64-add-imm 31 0 0))               ; mov sp, x0 (SP_EL1)
  (a64-mov-imm64 0 +user-sp-top-va+)
  (emit #xD5184100)                         ; msr sp_el0, x0
  (emit (a64-movz 0 0 0))
  (emit #xD5184000)                         ; msr spsr_el1, x0 (EL0t, DAIF=0)
  (a64-mov-imm64 0 +user-code-va+)
  (emit #xD5184020)                         ; msr elr_el1, x0
  (emit #xD5033FDF)                         ; isb
  (emit #xD69F03E0)                         ; eret -> EL0t at VA 0x00010000
  (asm-finish)

  ;; 4. EL1 lower-EL AArch64 sync vector at VBAR_EL1 + 0x400 (+vbar-pa+ + 0x400)
  (asm-begin (+ +vbar-pa+ #x400))
  (emit (a64-sub-imm 31 31 32))             ; sub sp, sp, #32 (SP_EL1)
  (emit (a64-strx 10 31 0))
  (emit (a64-strx 11 31 8))
  (emit (a64-strx 12 31 16))
  (emit (a64-strx 13 31 24))
  (a64-mov-imm64 11 +kern-data-va+)
  (emit #xD538520A)                         ; mrs x10, esr_el1
  (emit (a64-lsr-imm 12 10 26))             ; x12 = EC
  (emit (a64-cmp-imm 12 #x15))              ; SVC from AArch64?
  (emit-beq 'handle-svc)
  (emit (a64-cmp-imm 12 #x24))              ; Data Abort from lower EL?
  (emit-beq 'handle-dabort)
  (emit-b 'vec-done)

  (label 'handle-svc)
  (emit (a64-ubfx 12 10 0 16))              ; x12 = ISS (svc_imm)
  (emit (a64-cmp-imm 12 #x12))              ; Kernel service SVC #0x12
  (emit-beq 'svc-echo)
  (emit (a64-cmp-imm 12 #x07))              ; Exit/complete SVC #0x07
  (emit-beq 'svc-exit)
  (emit-b 'vec-done)

  (label 'svc-echo)
  (emit (a64-strw 10 11 +k-svc-esr+))       ; save ESR_EL1
  (emit (a64-ldrw 13 11 +k-svc-cnt+))
  (emit (a64-add-imm 13 13 1))
  (emit (a64-strw 13 11 +k-svc-cnt+))
  ;; Read user request from kernel TTBR1 alias of +user-data-pa+ and write response
  (a64-mov-imm64 12 +user-data-kva+)
  (emit (a64-ldrw 13 12 0))                 ; read request magic
  (emit (a64-strw 13 11 +k-req-echo+))      ; record in kernel-only data page
  (a64-mov-imm64 13 +rsp-magic+)
  (emit (a64-strw 13 12 4))                 ; write response magic to user buffer
  (emit #xD53BE02D)                         ; mrs x13, cntpct_el0
  (emit (a64-strw 13 12 8))                 ; write timer low word to user buffer
  (emit (a64-movz 0 0 0))                   ; x0 = status OK (0)
  (emit-b 'vec-done)

  (label 'svc-exit)
  (a64-mov-imm64 12 +done-magic+)
  (emit (a64-strw 12 11 +k-exit-code+))
  (emit (a64-strw 0 11 +k-exit-arg+))
  (a64-mov-imm64 20 +el0-done-marker+)
  (emit-b 'vec-done)

  (label 'handle-dabort)
  (emit #xD538600D)                         ; mrs x13, far_el1
  (emit (a64-ldrw 12 11 +k-fault-cnt+))
  (emit (a64-cmp-imm 12 0))
  (emit-beq 'dabort-first)
  ;; Second fault (expected EL0 write to privileged page)
  (emit (a64-strx 10 11 +k-fault-wr-esr+))
  (emit (a64-strx 13 11 +k-fault-wr-far+))
  (emit-b 'dabort-advance)
  (label 'dabort-first)
  ;; First fault (expected EL0 read of privileged page)
  (emit (a64-strx 10 11 +k-fault-rd-esr+))
  (emit (a64-strx 13 11 +k-fault-rd-far+))
  (label 'dabort-advance)
  (emit (a64-add-imm 12 12 1))
  (emit (a64-strw 12 11 +k-fault-cnt+))
  ;; Skip the faulting EL0 instruction: ELR_EL1 += 4
  (emit #xD538402C)                         ; mrs x12, elr_el1
  (emit (a64-add-imm 12 12 4))
  (emit #xD518402C)                         ; msr elr_el1, x12

  (label 'vec-done)
  (emit (a64-ldrx 10 31 0))
  (emit (a64-ldrx 11 31 8))
  (emit (a64-ldrx 12 31 16))
  (emit (a64-ldrx 13 31 24))
  (emit (a64-add-imm 31 31 32))             ; add sp, sp, #32 (SP_EL1)
  (emit #xD69F03E0)                         ; eret
  (asm-finish)

  ;; 5. EL0 usermode code at +user-code-pa+ (mapped to VA 0x00010000, RO+X)
  (asm-begin +user-code-pa+)
  ;; Write request magic to remapped data page VA 0x00011000 and read it back
  (a64-mov-imm64 8 +user-data-va+)
  (a64-mov-imm64 9 +req-magic+)
  (emit (a64-strw 9 8 0))
  (emit (a64-ldrw 10 8 0))                  ; verify RW through remapped VA
  (emit (a64-strw 10 31 0))                 ; exercise remapped EL0 stack VA (0x00012F00)
  (emit (a64-ldrw 10 31 0))
  ;; Invoke kernel service SVC #0x12
  (a64-mov-imm64 0 +user-data-va+)
  (emit (a64-svc #x12))
  ;; Save SVC return status and kernel-written response magic
  (emit (a64-strw 0 8 12))                  ; [user-data-va+12] = svc status (0)
  (emit (a64-ldrw 11 8 4))                  ; w11 = response magic from kernel
  (emit (a64-strw 11 8 16))                 ; [user-data-va+16] = echoed response
  ;; Trigger EL0 permission faults against privileged-only L3 page (VA 0x00013000)
  (a64-mov-imm64 12 +kern-priv-va+)
  (emit (a64-ldrw 13 12 0))                 ; FAULT 1: EL0 read of AP=00 page (skipped by EL1)
  (emit (a64-strw 9 12 0))                  ; FAULT 2: EL0 write of AP=00 page (skipped by EL1)
  ;; Signal completion via SVC #0x07 with x0 = response magic
  (emit (a64-orr-reg 0 11 31))              ; mov x0, x11 (x31 is XZR in ORR)
  (emit (a64-svc #x07))
  (label 'el0-halt)
  (emit #xD503201F)                         ; nop
  (emit-b 'el0-halt)
  (asm-finish))

(defun test-horizon-mmu-el0-svc ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (setup-page-tables)
  (w32 +kern-data-pa+ 0)
  (w32 (+ +kern-data-pa+ +k-svc-cnt+) 0)
  (w32 (+ +kern-data-pa+ +k-fault-cnt+) 0)
  (w32 (+ +kern-data-pa+ +k-exit-code+) 0)
  (assemble-all)
  ;; Power CRAIL (0), C0NC (15), CE0 (14) and release core 0
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((c (aref *ccplex* 0))
        (saw-el1 nil)
        (saw-el0 nil))
    (dotimes (i 260)
      (ccplex-step)
      (when (and (not saw-el1) (= (a64-el c) 1))
        (setq saw-el1 t))
      (when (and (not saw-el0) (= (a64-el c) 0))
        (setq saw-el0 t))
      (when (and (= (aref (a64-x c) 20) +el0-done-marker+)
                 (= (a64-el c) 0))
        (return)))
    (check "EL3 set HCR_EL2.RW=1 and SCR_EL3.RW=1|NS=1 and dropped to NS EL1h"
           (list saw-el1
                 (aref (a64-sr c) isa.a64::+sr-hcr-el2+)
                 (aref (a64-sr c) isa.a64::+sr-scr-el3+))
           '(t #x80000000 #x401))
    (check "EL1h enabled 3-level 4 KiB MMU and dropped to EL0t"
           (list saw-el0
                 (logand (aref (a64-sr c) isa.a64::+sr-sctlr-el1+) 1)
                 (aref (a64-sr c) +sr-ttbr0-el1+)
                 (aref (a64-sr c) isa.a64::+sr-ttbr1-el1+)
                 (aref (a64-sr c) +sr-vbar-el1+))
           (list t 1 +ttbr0-l1+ +ttbr1-l1+ +vbar-va+))
    (check "EL0 remapped VA read/write and SVC #0x12 kernel service succeeded"
           (list (r32 +user-data-pa+)
                 (r32 (+ +user-data-pa+ 4))
                 (r32 (+ +user-data-pa+ 12))
                 (r32 (+ +user-data-pa+ 16))
                 (r32 (+ +kern-data-pa+ +k-req-echo+))
                 (r32 (+ +kern-data-pa+ +k-svc-cnt+))
                 (ash (r32 (+ +kern-data-pa+ +k-svc-esr+)) -26)
                 (logand (r32 (+ +kern-data-pa+ +k-svc-esr+)) #xFFFF))
           (list +req-magic+ +rsp-magic+ 0 +rsp-magic+ +req-magic+ 1 #x15 #x12))
    (let ((rd-esr (r64 (+ +kern-data-pa+ +k-fault-rd-esr+)))
          (rd-far (r64 (+ +kern-data-pa+ +k-fault-rd-far+)))
          (wr-esr (r64 (+ +kern-data-pa+ +k-fault-wr-esr+)))
          (wr-far (r64 (+ +kern-data-pa+ +k-fault-wr-far+))))
      (check "EL0 read/write permission faults trapped with EC=0x24 DFSC=0x0F FAR=0x13000"
             (list (r32 (+ +kern-data-pa+ +k-fault-cnt+))
                   (ash rd-esr -26) (logand rd-esr #x3F) (logand (ash rd-esr -6) 1) rd-far
                   (ash wr-esr -26) (logand wr-esr #x3F) (logand (ash wr-esr -6) 1) wr-far)
             (list 2
                   #x24 #x0F 0 +kern-priv-va+
                   #x24 #x0F 1 +kern-priv-va+)))
    (check "EL0 SVC #0x07 completed cleanly with zero pending exceptions"
           (list (a64-el c)
                 (r32 (+ +kern-data-pa+ +k-exit-code+))
                 (r32 (+ +kern-data-pa+ +k-exit-arg+))
                 (aref *ccplex-svcs* #x12)
                 (aref *ccplex-svcs* #x07)
                 (a64-exc c))
           (list 0 +done-magic+ +rsp-magic+ 1 1 0)))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_horizon_mmu_el0_svc: all passed~%"))

(test-horizon-mmu-el0-svc)
