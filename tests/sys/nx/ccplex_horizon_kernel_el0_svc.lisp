;;;; ccplex_horizon_kernel_el0_svc.lisp - Slice 131: CCPLEX Live Horizon
;;;;   Package1/Package2 Bootrom -> SecMon (EL3) -> Kernel (NS EL1h, TTBR0/TTBR1
;;;;   4 KiB-granule MMU) -> User Process (EL0t) SVC -> SMC -> ERET Round-Trip.
;;;;   - Core 0 boots in Secure EL3 (SecMon) at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Sets CNTFRQ_EL0=19200000, HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501,
;;;;        installs VBAR_EL3 with an SMC #0 handler returning #x5EC00001, and
;;;;        ERETs to NS EL1h at +el1-entry+ (#x80010000).
;;;;   - NS EL1h (Horizon Kernel):
;;;;     1. Builds 4 KiB-granule translation tables (T0SZ=25, T1SZ=25, MAIR_EL1):
;;;;        TTBR0_EL1 maps EL0 user VA #x0000000000400000 (code RO, TLS RW, stack RW)
;;;;        plus a temporary boot identity page for #x80010000;
;;;;        TTBR1_EL1 maps kernel high-half VA #xFFFFFFFF80000000 (L1[#x1FE]) for
;;;;        code/VBAR_EL1 (RO AP=10) and SP_EL1/shared RAM (RW AP=00).
;;;;     2. Enables SCTLR_EL1.M=1 (with C=1, I=1), branches to high-half kernel
;;;;        VA #xFFFFFFFF80010400, verifies high-half PC via ADR, installs
;;;;        high-half VBAR_EL1, sets TPIDRRO_EL0=#x00401000, CPACR_EL1.FPEN=3,
;;;;        and ERETs to EL0t at VA #x0000000000400000.
;;;;   - EL0t (Horizon User Process):
;;;;     1. Reads TPIDRRO_EL0, writes IPC request header (#x00010004) and cmd ID
;;;;        to TLS buffer, invokes SVC #0x21 (svcSendSyncRequest).
;;;;     2. EL1h handler validates TLS buffer, issues SMC #0 to SecMon EL3 to
;;;;        fetch #x5EC00001, writes response into user TLS buffer, ERETs to EL0t.
;;;;     3. EL0t verifies response #x5EC00001 and invokes SVC #0x07 (svcExitProcess);
;;;;        EL1h records completion marker #xCAFE1310 and halts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+         #xFFFFFFFF)
(defconstant +car+         #x60006000)
(defconstant +flow+        #x60007000)
(defconstant +sb+          #x6000C000)
(defconstant +pmc+         #x7000E400)
(defconstant +tzram+       #x7C010000)
(defconstant +vbar-el3+    #x7C011000)
(defconstant +sp-el3+      #x7C013000)

;; Physical DRAM layout
(defconstant +el1-entry+    #x80010000)
(defconstant +el1-high-pa+  #x80010400)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp-el1-pa+    #x80018000)
(defconstant +shared-pa+    #x80020000)
(defconstant +user-code-pa+ #x80030000)
(defconstant +user-tls-pa+  #x80031000)
(defconstant +user-stk-pa+  #x80032000)

;; 4 KiB-granule Stage-1 page tables
(defconstant +pt0-l1+       #x80040000)
(defconstant +pt0-l2-lo+    #x80041000)
(defconstant +pt0-l3-lo+    #x80042000)
(defconstant +pt0-l2-id+    #x80043000)
(defconstant +pt0-l3-id+    #x80044000)
(defconstant +pt1-l1+       #x80048000)
(defconstant +pt1-l2+       #x80049000)
(defconstant +pt1-l3+       #x8004A000)

;; Virtual addresses
(defconstant +va-el1-high+  #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+  #xFFFFFFFF80014000)
(defconstant +va-sp-el1+    #xFFFFFFFF80018000)
(defconstant +va-shared+    #xFFFFFFFF80020000)
(defconstant +va-user-code+ #x0000000000400000)
(defconstant +va-user-tls+  #x0000000000401000)
(defconstant +va-user-sp+   #x0000000000403000)

;; Page-table descriptor attributes (4 KiB granule, AttrIndx=0 Normal WB, SH=3 IS, AF=1)
(defconstant +pte-table+    #x003)
(defconstant +pte-el1-rw+   #x703) ; AP=00 (EL1 RW, EL0 none)
(defconstant +pte-el0-rw+   #x743) ; AP=01 (EL1 RW, EL0 RW)
(defconstant +pte-el1-ro+   #x783) ; AP=10 (EL1 RO, EL0 none)
(defconstant +pte-el0-ro+   #x7C3) ; AP=11 (EL1 RO, EL0 RO)

;; System register constants
(defconstant +cntfrq-19m2+  19200000)
(defconstant +tcr-val+      #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K
(defconstant +mair-val+     #x00000000000000FF) ; AttrIndx0 = Normal WB RA/WA
(defconstant +sctlr-on+     #x00001005)         ; M=1, C=1, I=1
(defconstant +cpacr-fpen+   #x00300000)         ; FPEN=3
(defconstant +scr-el3-ns+   #x00000501)         ; NS=1, HCE=1, RW=1
(defconstant +hcr-el2-rw+   #x80000000)         ; RW=1

;; Expected protocol markers
(defconstant +ipc-hdr+      #x00010004)
(defconstant +ipc-cmd-id+   #x534D4331)
(defconstant +secmon-info+  #x5EC00001)
(defconstant +done-mark+    #xCAFE1310)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun w64 (pa v)
  (declare (type u64 pa v))
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))
(defun a64-mov-x (rd rm)
  (declare (type u32 rd rm))
  (logior #xAA0003E0 (ash rm 16) rd))
(defun a64-adr (rd imm21)
  (declare (type u32 rd) (type integer imm21))
  (let* ((u (logand imm21 #x1FFFFF))
         (immlo (logand u 3))
         (immhi (ash u -2)))
    (logior #x10000000 (ash immlo 29) (ash immhi 5) rd)))
(defun a64-lsr-x (rd rn shift)
  (declare (type u32 rd rn shift))
  (logior #xD340FC00 (ash (logand shift #x3F) 16) (ash rn 5) rd))
(defun a64-and-x-imm16 (rd rn)
  (declare (type u32 rd rn))
  (logior #xD3403C00 (ash rn 5) rd)) ; UBFX Xd, Xn, #0, #16
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)
  (declare (type integer off-words))
  (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-msr-cntfrq-el0 (rt) (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-msr-cpacr-el1 (rt)  (declare (type u32 rt)) (logior #xD5181040 rt))
(defun a64-msr-vbar-el3 (rt)   (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)   (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)    (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)   (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-mrs-esr-el3 (rt)    (declare (type u32 rt)) (logior #xD53E5200 rt))
(defun a64-msr-spsr-el1 (rt)   (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-esr-el1 (rt)    (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-sp-el0 (rt)     (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-msr-mair-el1 (rt)   (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)  (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)  (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)    (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)  (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-isb+  #xD5033FDF)
(defconstant +insn-eret+ #xD69F03E0)
(defconstant +insn-wfi+  #xD503207F)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

;; Build real 4 KiB-granule AArch64 translation tables
(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; TTBR0_EL1: low-half user process VA 0x00000000_00400000..00402FFF
  (w64 (+ +pt0-l1+    (* 0 8)) (logior +pt0-l2-lo+ +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8)) (logior +pt0-l3-lo+ +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 0 8)) (logior +user-code-pa+ +pte-el0-ro+))
  (w64 (+ +pt0-l3-lo+ (* 1 8)) (logior +user-tls-pa+  +pte-el0-rw+))
  (w64 (+ +pt0-l3-lo+ (* 2 8)) (logior +user-stk-pa+  +pte-el0-rw+))
  ;; TTBR0_EL1: temporary boot identity page at 0x80010000 (EL1 RO)
  (w64 (+ +pt0-l1+    (* 2 8))     (logior +pt0-l2-id+ +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))     (logior +pt0-l3-id+ +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8))  (logior +el1-entry+ +pte-el1-ro+))
  ;; TTBR1_EL1 (T1SZ=25): VA 0xFFFFFFFF_80000000 is L1[#x1FE] (510)
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+ +pte-table+))
  ;; Kernel code & VBAR_EL1 RO (AP=10); SP_EL1 & shared RAM RW (AP=00)
  (w64 (+ +pt1-l3+ (* #x10 8)) (logior +el1-entry+   +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8)) (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x17 8)) (logior #x80017000    +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8)) (logior +shared-pa+   +pte-el1-rw+)))

;; Secure EL3 (SecMon) entry at +tzram+
(defun emit-el3-secmon ()
  (emit-at +tzram+)
  (emit-imm32 0 +sp-el3+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 +vbar-el3+)
  (emit (a64-msr-vbar-el3 0))
  (emit-imm32 0 #x3C5)                ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-entry+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL3 + 0x400: Lower-EL AArch64 sync (SMC #0 from NS EL1h)
  (emit-at (+ +vbar-el3+ #x400))
  (emit-imm32 11 +shared-pa+)
  (emit (a64-ldrw 10 11 #x2C))        ; [shared+2C] = EL3 SMC count
  (emit (a64-addw-imm 10 10 1))
  (emit (a64-strw 10 11 #x2C))
  (emit-imm32 0 +secmon-info+)        ; return sealed info #x5EC00001
  (emit +insn-eret+))

;; NS EL1h boot stub (identity PA/VA): enable split MMU, jump to high-half VA
(defun emit-el1-boot ()
  (emit-at +el1-entry+)
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +pt0-l1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5)))

;; NS EL1h high-half Horizon kernel setup at VA +va-el1-high+
(defun emit-el1-high ()
  (emit-at +el1-high-pa+)
  (emit-imm64 20 +va-shared+)
  ;; Record actual executing PC (high-half VA!) via ADR x1, .
  (emit (a64-adr 1 0))
  (emit (a64-strw 1 20 #x0C))         ; low 32 bits of high-half PC
  (emit (a64-lsr-x 2 1 32))
  (emit (a64-strw 2 20 #x24))         ; high 32 bits (#xFFFFFFFF)
  ;; Install high-half VBAR_EL1 and SP_EL1
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  ;; Configure Horizon user TLS pointer (TPIDRRO_EL0) & FP/SIMD access
  (emit-imm64 0 +va-user-tls+)
  (emit (a64-msr-tpidrro-el0 0))
  (emit-imm32 0 +cpacr-fpen+)
  (emit (a64-msr-cpacr-el1 0))
  ;; Drop to EL0t user process at VA #x0000000000400000
  (emit-imm64 0 +va-user-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 #x3C0)                ; SPSR_EL1: EL0t, DAIF masked
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 +va-user-code+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

;; NS EL1h vector table at VA +va-vbar-el1+ (PA +vbar-el1-pa+)
(defun emit-el1-vectors ()
  ;; +0x200: Current EL SPx sync (unexpected fault)
  (emit-at (+ +vbar-el1-pa+ #x200))
  (emit-imm64 20 +va-shared+)
  (emit (a64-ldrw 21 20 #x04))
  (emit (a64-addw-imm 21 21 1))
  (emit (a64-strw 21 20 #x04))
  (emit (a64-mrs-esr-el1 21))
  (emit (a64-strw 21 20 #x08))
  (emit +insn-wfi+)

  ;; +0x400: Lower-EL AArch64 sync (SVC #0x21 and SVC #0x07 from EL0t)
  (emit-at (+ +vbar-el1-pa+ #x400))
  (emit-imm64 20 +va-shared+)
  (emit (a64-mrs-esr-el1 10))
  (emit (a64-and-x-imm16 10 10))      ; ISS = ESR_EL1[15:0]
  ;; if (ISS == 0x21) goto svc_send_sync (5 insns ahead)
  (emit (a64-cmp-w-imm 10 #x21))
  (emit (a64-b-eq 5))
  ;; if (ISS == 0x07) goto svc_exit (18 insns ahead)
  (emit (a64-cmp-w-imm 10 #x07))
  (emit (a64-b-eq 18))
  ;; unexpected SVC -> fault count + halt
  (emit (a64-strw 10 20 #x08))
  (emit +insn-wfi+)

  ;; svc_send_sync (SVC #0x21): read TLS, call SecMon SMC #0, write response
  (emit (a64-ldrw 11 20 #x30))        ; [shared+30]++
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 20 #x30))
  (emit (a64-mrs-tpidrro-el0 1))      ; x1 = user TLS VA
  (emit (a64-strw 1 20 #x10))         ; [shared+10] = TLS VA low32
  (emit (a64-lsr-x 2 1 32))
  (emit (a64-strw 2 20 #x28))         ; [shared+28] = TLS VA high32
  (emit (a64-ldrw 11 1 #x00))         ; read IPC header from user TLS
  (emit (a64-strw 11 20 #x14))        ; [shared+14] = IPC header
  (emit (a64-smc 0))                  ; call SecMon EL3 -> returns x0=#x5EC00001
  (emit (a64-strw 0 20 #x18))         ; [shared+18] = SecMon sealed info
  (emit (a64-strw 31 1 #x08))         ; [tls+08] = ResultSuccess (0)
  (emit (a64-strw 0 1 #x0C))          ; [tls+0C] = #x5EC00001
  (emit (a64-movz 0 0 0))             ; x0 = ResultSuccess (0)
  (emit +insn-eret+)

  ;; svc_exit (SVC #0x07): record EL0-verified response, completion marker, halt
  (emit (a64-ldrw 11 20 #x34))        ; [shared+34]++
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 20 #x34))
  (emit (a64-strw 0 20 #x1C))         ; [shared+1C] = EL0-verified info
  (emit-imm32 11 7)
  (emit (a64-strw 11 20 #x20))        ; [shared+20] = 7
  (emit-imm32 11 +done-mark+)
  (emit (a64-strw 11 20 #x00))        ; [shared+00] = +done-mark+
  (emit +insn-wfi+))

;; EL0t Horizon user process at VA #x0000000000400000 (PA +user-code-pa+)
(defun emit-el0-user ()
  (emit-at +user-code-pa+)
  (emit (a64-mrs-tpidrro-el0 1))      ; x1 = TPIDRRO_EL0 (TLS VA)
  (emit-imm32 2 +ipc-hdr+)
  (emit (a64-strw 2 1 #x00))          ; [tls+00] = IPC header
  (emit-imm32 2 +ipc-cmd-id+)
  (emit (a64-strw 2 1 #x04))          ; [tls+04] = IPC cmd ID
  (emit (a64-mov-x 0 1))              ; x0 = TLS VA
  (emit (a64-svc #x21))               ; svcSendSyncRequest
  (emit (a64-ldrw 0 1 #x0C))          ; x0 = response sealed info from kernel
  (emit (a64-svc #x07))               ; svcExitProcess(x0)
  (emit (a64-b 0)))                   ; unreachable halt loop

(defun test-horizon-kernel-el0-svc ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  (build-page-tables)
  (emit-el3-secmon)
  (emit-el1-boot)
  (emit-el1-high)
  (emit-el1-vectors)
  (emit-el0-user)

  ;; Power on Core 0 at +tzram+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (/= (r32 +shared-pa+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared-pa+) (r32 (+ +shared-pa+ #x04)) (r32 (+ +shared-pa+ #x08)))
         (list +done-mark+ 0 0))

  (check "kernel executed at high-half TTBR1 VA"
         (list (r32 (+ +shared-pa+ #x24)) (r32 (+ +shared-pa+ #x0C)))
         (list #xFFFFFFFF #x80010410))

  (check "user executed at low-half TTBR0 VA with TPIDRRO_EL0 TLS buffer"
         (list (r32 (+ +shared-pa+ #x28))
               (r32 (+ +shared-pa+ #x10))
               (r32 (+ +shared-pa+ #x14)))
         (list 0 #x00401000 +ipc-hdr+))

  (check "SVC #0x21 -> SMC #0 -> ERET -> SVC #0x07 round-trip returned #x5EC00001"
         (list (r32 (+ +shared-pa+ #x18))
               (r32 (+ +shared-pa+ #x1C))
               (r32 (+ +shared-pa+ #x20))
               (r32 (+ +shared-pa+ #x2C))
               (r32 (+ +shared-pa+ #x30))
               (r32 (+ +shared-pa+ #x34)))
         (list +secmon-info+ +secmon-info+ 7 1 1 1))

  (check "user TLS IPC response written cleanly"
         (list (r32 (+ +user-tls-pa+ #x08)) (r32 (+ +user-tls-pa+ #x0C)))
         (list 0 +secmon-info+))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-kernel-el0-svc)
(format t "nx_ccplex_horizon_kernel_el0_svc: all passed~%")
