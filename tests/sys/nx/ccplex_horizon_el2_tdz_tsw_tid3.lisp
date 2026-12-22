;;;; ccplex_horizon_el2_tdz_tsw_tid3.lisp - Slice 188: Horizon Kernel
;;;;   HCR_EL2.TDZ / TSW / TID3 Hypervisor Traps to EL2.
;;;;   - Core 0 boots Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL2h.
;;;;   - NS EL2h:
;;;;     - Installs VBAR_EL2 vector table (slot 8, +0x400 -> +el2-sync-pa+).
;;;;     - Sets HCR_EL2 = #x90440000 (RW=1 | TDZ=1 | TSW=1 | TID3=1).
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1).
;;;;     - Installs VBAR_EL1 (every slot increments +off-el1-cnt+ and parks).
;;;;     - Executes MRS x10, ID_AA64PFR0_EL1 (#xD538040A) -> traps to EL2 (TID3,
;;;;       EC=#x18, ESR=#x62300149). EL2 clears TID3 and retries cleanly.
;;;;     - Executes DC CISW, x12 (#xD5087E4C, x12=0) -> traps to EL2 (TSW,
;;;;       EC=#x18, ESR=#x62141D9C). EL2 clears TSW and retries cleanly.
;;;;     - Executes DC ZVA, x11 (#xD50B742B, x11=+va-shared+ + #x80) -> traps to
;;;;       EL2 (TDZ, EC=#x18, ESR=#x6212DD68). EL2 clears TDZ and retries cleanly,
;;;;       zeroing the 64-byte cache line pre-filled with non-zero sentinels.
;;;;     - Writes +done-mark+ and parks.
;;;;   - EL2 sync handler uses scratch registers x16..x21 so EL1's x9..x12
;;;;     are never clobbered.
;;;;   - Verifies tid3=1, tsw=1, tdz=1, exact ESR_EL2/ELR_EL2 values, 64-byte
;;;;     cache line zeroed by DC ZVA, zero unexpected EL1/EL2 faults, and
;;;;     sys.nx.soc::*soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+                  #xFFFFFFFF)
(defconstant +car+                  #x60006000)
(defconstant +flow+                 #x60007000)
(defconstant +sb+                   #x6000C000)
(defconstant +pmc-base+             #x7000E400)

;; TZRAM layout (Secure EL3)
(defconstant +tzram-c0+             #x7C010000)
(defconstant +sp-el3-c0+            #x7C013000)

;; Physical DRAM layout (NS EL2h, MMU off)
(defconstant +el2-boot-pa+          #x80008000)
(defconstant +el2-sync-pa+          #x80008800)
(defconstant +vbar-el2-pa+          #x8000C000)
(defconstant +sp-el2-pa+            #x8000E800)

;; Physical DRAM layout (EL1 code shares 4 KiB page #x80010000)
(defconstant +el1-boot-pa+          #x80010000)
(defconstant +el1-high-pa+          #x80010400)
(defconstant +vbar-el1-pa+          #x80014000)
(defconstant +sp-el1-pa+            #x80016800)
(defconstant +shared-pa+            #x80020000)

;; Split Stage-1 MMU page tables (4 KiB granule, T0SZ=25, T1SZ=25, AS=0)
(defconstant +pt0-l1+               #x80040000)
(defconstant +pt0-l2-lo+            #x80041000)
(defconstant +pt0-l3-lo+            #x80042000)
(defconstant +pt0-l2-id+            #x80043000)
(defconstant +pt0-l3-id+            #x80044000)
(defconstant +pt1-l1+               #x80060000)
(defconstant +pt1-l2+               #x80061000)
(defconstant +pt1-l3+               #x80062000)
(defconstant +ttbr0-asid1+          #x0001000080040000)

;; Virtual addresses
(defconstant +va-el1-high+          #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+          #xFFFFFFFF80014000)
(defconstant +va-sp-el1+            #xFFFFFFFF80016800)
(defconstant +va-shared+            #xFFFFFFFF80020000)
(defconstant +zva-off+              #x80)
(defconstant +va-zva-line+          (+ +va-shared+ +zva-off+))

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+            #x003)
(defconstant +pte-el1-rw+           #x703)
(defconstant +pte-el1-ro+           #x783)

;; System register constants
(defconstant +cntfrq-19m2+          19200000)
(defconstant +tcr-val+              #x0000000080190019)
(defconstant +mair-val+             #x00000000000000FF)
(defconstant +sctlr-on+             #x00001005) ; M=1 | C=1 | I=1
(defconstant +scr-el3-ns+           #x00000501) ; RW=1 | HCE=1 | NS=1
(defconstant +hcr-el2-rw+           #x80000000) ; RW=1
(defconstant +hcr-el2-rw-tdz+       #x90000000) ; RW=1 | TDZ=1 (bit 28)
(defconstant +hcr-el2-rw-tdz-tsw+   #x90400000) ; RW=1 | TDZ=1 | TSW=1 (bit 22)
(defconstant +hcr-el2-all-traps+    #x90440000) ; RW=1 | TDZ=1 | TSW=1 | TID3=1 (bit 18)
(defconstant +spsr-el2h+            #x000003C9)
(defconstant +spsr-el1h+            #x000003C5)

;; Expected ESR_EL2 values (EC=#x18, IL=1 -> #x62000000 | ISS)
;;   MRS x10, ID_AA64PFR0_EL1 (op0=3,op2=0,op1=0,crn=0,rt=10,crm=4,dir=1): #x62300149
;;   DC CISW, x12             (op0=1,op2=2,op1=0,crn=7,rt=12,crm=14,dir=0): #x62141D9C
;;   DC ZVA, x11              (op0=1,op2=1,op1=3,crn=7,rt=11,crm=4,dir=0): #x6212DD68
(defconstant +want-tid3-esr+        #x62300149)
(defconstant +want-tsw-esr+         #x62141D9C)
(defconstant +want-tdz-esr+         #x6212DD68)

;; Sentinels
(defconstant +done-mark+            #xD1880000)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+
(defconstant +off-el3-cur+          #x00)
(defconstant +off-el2-cur+          #x04)
(defconstant +off-el1-cur+          #x08)
(defconstant +off-hcr-read+         #x0C)
(defconstant +off-tid3-cnt+         #x10)
(defconstant +off-tid3-esr+         #x14)
(defconstant +off-tid3-elr+         #x18)
(defconstant +off-tsw-cnt+          #x1C)
(defconstant +off-tsw-esr+          #x20)
(defconstant +off-tsw-elr+          #x24)
(defconstant +off-tdz-cnt+          #x28)
(defconstant +off-tdz-esr+          #x2C)
(defconstant +off-tdz-elr+          #x30)
(defconstant +off-ops-done+         #x34)
(defconstant +off-el1-cnt+          #x38)
(defconstant +off-el1-esr+          #x3C)
(defconstant +off-fault-cnt+        #x40)
(defconstant +off-fault-esr+        #x44)
(defconstant +off-done+             #x48)

(defparameter *tid3-elr-want* 0)
(defparameter *tsw-elr-want*  0)
(defparameter *tdz-elr-want*  0)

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
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-w-reg (rn rm)
  (declare (type u32 rn rm))
  (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))

(defun a64-msr-cntfrq-el0 (rt)     (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-mrs-currentel (rt)      (declare (type u32 rt)) (logior #xD5384240 rt))
(defun a64-mrs-id-aa64pfr0-el1 (rt)(declare (type u32 rt)) (logior #xD5380400 rt))

(defun a64-msr-scr-el3 (rt)        (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)       (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)        (declare (type u32 rt)) (logior #xD51E4020 rt))

(defun a64-msr-hcr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-mrs-hcr-el2 (rt)        (declare (type u32 rt)) (logior #xD53C1100 rt))
(defun a64-msr-vbar-el2 (rt)       (declare (type u32 rt)) (logior #xD51CC000 rt))
(defun a64-msr-spsr-el2 (rt)       (declare (type u32 rt)) (logior #xD51C4000 rt))
(defun a64-msr-elr-el2 (rt)        (declare (type u32 rt)) (logior #xD51C4020 rt))
(defun a64-mrs-elr-el2 (rt)        (declare (type u32 rt)) (logior #xD53C4020 rt))
(defun a64-mrs-esr-el2 (rt)        (declare (type u32 rt)) (logior #xD53C5200 rt))

(defun a64-msr-vbar-el1 (rt)       (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-mrs-esr-el1 (rt)        (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-mair-el1 (rt)       (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)      (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt)      (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)        (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)      (declare (type u32 rt)) (logior #xD5181000 rt))

(defun a64-dc-cisw (rt)            (declare (type u32 rt)) (logior #xD5087E40 rt))
(defun a64-dc-zva (rt)             (declare (type u32 rt)) (logior #xD50B7420 rt))
(defconstant +insn-dsb-ish+        #xD5033B9F)
(defconstant +insn-isb+            #xD5033FDF)
(defconstant +insn-eret+           #xD69F03E0)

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
  (when (/= (logand (ash val -16) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -16) #xFFFF) 1))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (when (/= (logand (ash val -16) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -16) #xFFFF) 1)))
  (when (/= (logand (ash val -32) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -32) #xFFFF) 2)))
  (when (/= (logand (ash val -48) #xFFFF) 0)
    (emit (a64-movk rd (logand (ash val -48) #xFFFF) 3))))

(defun emit-park-count (base-va off-cnt off-esr mrs-esr-insn)
  (emit-imm64 9 base-va)
  (emit (a64-ldrw 10 9 off-cnt))
  (emit (a64-addw-imm 10 10 1))
  (emit (a64-strw 10 9 off-cnt))
  (emit mrs-esr-insn)
  (emit (a64-strw 11 9 off-esr))
  (emit (a64-b 0)))

(defun zero-page (pa)
  (declare (type u64 pa))
  (dotimes (i 1024)
    (declare (type u32 i))
    (w32 (+ pa (* i 4)) 0)))

(defun build-page-tables ()
  (zero-page +pt0-l1+) (zero-page +pt0-l2-lo+) (zero-page +pt0-l3-lo+)
  (zero-page +pt0-l2-id+) (zero-page +pt0-l3-id+)
  (zero-page +pt1-l1+) (zero-page +pt1-l2+) (zero-page +pt1-l3+)

  ;; TTBR0 identity map for EL1 boot trampoline page #x80010000
  (w64 (+ +pt0-l1+ (* 2 8)) (logior +pt0-l2-id+ +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8)) (logior +pt0-l3-id+ +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))

  ;; TTBR1 high-half map for EL1 code/vectors/stack/shared mailbox
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8)) (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8)) (logior +el1-boot-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8)) (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8)) (logior #x80016000 +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8)) (logior +shared-pa+ +pte-el1-rw+)))

(defun emit-el3 ()
  (emit-at +tzram-c0+)
  (emit-imm64 0 +sp-el3-c0+)
  (emit (a64-mov-sp 0))
  (emit-imm64 9 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 9 +off-el3-cur+))
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 +spsr-el2h+)
  (emit (a64-msr-spsr-el3 0))
  (emit-imm64 0 +el2-boot-pa+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el2-trap-branch (off-cnt off-esr off-elr next-hcr)
  (emit (a64-ldrw 19 16 off-cnt))
  (emit (a64-addw-imm 19 19 1))
  (emit (a64-strw 19 16 off-cnt))
  (emit (a64-strw 17 16 off-esr))
  (emit (a64-mrs-elr-el2 20))
  (emit (a64-strw 20 16 off-elr))
  ;; Clear only the trapped control bit and ERET without advancing ELR_EL2 so the instruction retries cleanly
  (emit-imm32 21 next-hcr)
  (emit (a64-msr-hcr-el2 21))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-el2 ()
  ;; NS EL2h entry: record CurrentEL, set VBAR_EL2, HCR_EL2 = RW|TDZ|TSW|TID3
  (emit-at +el2-boot-pa+)
  (emit-imm64 0 +sp-el2-pa+)
  (emit (a64-mov-sp 0))
  (emit-imm64 9 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 9 +off-el2-cur+))

  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 0))

  (emit-imm32 0 +hcr-el2-all-traps+)
  (emit (a64-msr-hcr-el2 0))
  (emit +insn-isb+)
  (emit (a64-mrs-hcr-el2 10))
  (emit (a64-strw 10 9 +off-hcr-read+))

  ;; Drop to NS EL1h
  (emit-imm32 0 +spsr-el1h+)
  (emit (a64-msr-spsr-el2 0))
  (emit-imm64 0 +el1-boot-pa+)
  (emit (a64-msr-elr-el2 0))
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; VBAR_EL2 vector table: default slots record fault; slot 8 (Lower EL AArch64 sync) jumps to +el2-sync-pa+
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el2-pa+ (* slot #x80)))
    (if (= slot 8)
        (progn
          (emit-imm64 15 +el2-sync-pa+)
          (emit (a64-br 15)))
        (emit-park-count +shared-pa+ +off-fault-cnt+ +off-fault-esr+ (a64-mrs-esr-el2 11))))

  ;; EL2 sync handler: dispatches TID3 (#x62300149), TSW (#x62141D9C), TDZ (#x6212DD68).
  ;; Keep scratch registers in x16..x21 so EL1's live registers (x9..x12) are never clobbered.
  (emit-at +el2-sync-pa+)
  (emit-imm64 16 +shared-pa+)
  (emit (a64-mrs-esr-el2 17))
  (let ((b-tid3 0) (b-tsw 0) (b-tdz 0))
    (emit-imm32 18 +want-tid3-esr+)
    (emit (a64-cmp-w-reg 17 18))
    (setq b-tid3 *emit-pc*) (emit (a64-b-eq 0))

    (emit-imm32 18 +want-tsw-esr+)
    (emit (a64-cmp-w-reg 17 18))
    (setq b-tsw *emit-pc*) (emit (a64-b-eq 0))

    (emit-imm32 18 +want-tdz-esr+)
    (emit (a64-cmp-w-reg 17 18))
    (setq b-tdz *emit-pc*) (emit (a64-b-eq 0))

    ;; Unexpected fault handler
    (emit (a64-ldrw 19 16 +off-fault-cnt+))
    (emit (a64-addw-imm 19 19 1))
    (emit (a64-strw 19 16 +off-fault-cnt+))
    (emit (a64-strw 17 16 +off-fault-esr+))
    (emit (a64-b 0))

    ;; TID3 handler: clear TID3 (leave RW|TDZ|TSW)
    (w32 b-tid3 (a64-b-eq (ash (- *emit-pc* b-tid3) -2)))
    (emit-el2-trap-branch +off-tid3-cnt+ +off-tid3-esr+ +off-tid3-elr+ +hcr-el2-rw-tdz-tsw+)

    ;; TSW handler: clear TSW (leave RW|TDZ)
    (w32 b-tsw (a64-b-eq (ash (- *emit-pc* b-tsw) -2)))
    (emit-el2-trap-branch +off-tsw-cnt+ +off-tsw-esr+ +off-tsw-elr+ +hcr-el2-rw-tdz+)

    ;; TDZ handler: clear TDZ (leave RW)
    (w32 b-tdz (a64-b-eq (ash (- *emit-pc* b-tdz) -2)))
    (emit-el2-trap-branch +off-tdz-cnt+ +off-tdz-esr+ +off-tdz-elr+ +hcr-el2-rw+)))

(defun emit-el1 ()
  ;; Low-PA trampoline: enable split 4 KiB MMU and jump to high VA
  (emit-at +el1-boot-pa+)
  (emit-imm64 9 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 9 +off-el1-cur+))
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +ttbr0-asid1+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 0 +va-el1-high+)
  (emit (a64-br 0))

  ;; High-VA EL1: set SP_EL1, VBAR_EL1, trigger TID3, TSW, TDZ traps in sequence
  (emit-at +el1-high-pa+)
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  (emit-imm64 9 +va-shared+)
  (emit-imm64 11 +va-zva-line+)
  (emit-imm32 12 0)

  ;; 1. MRS x10, ID_AA64PFR0_EL1 -> TID3 trap, then retry cleanly
  (setq *tid3-elr-want* (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+))
  (emit (a64-mrs-id-aa64pfr0-el1 10))

  ;; 2. DC CISW, x12 -> TSW trap, then retry cleanly
  (setq *tsw-elr-want* (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+))
  (emit (a64-dc-cisw 12))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)

  ;; 3. DC ZVA, x11 -> TDZ trap, then retry cleanly and zero 64-byte line at +va-zva-line+
  (setq *tdz-elr-want* (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+))
  (emit (a64-dc-zva 11))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)

  (emit-imm32 10 1)
  (emit (a64-strw 10 9 +off-ops-done+))
  (emit-imm32 10 +done-mark+)
  (emit (a64-strw 10 9 +off-done+))
  (emit (a64-b 0))

  ;; VBAR_EL1 vector table: every slot must remain untouched (el1_cnt == 0)
  (dotimes (slot 16)
    (declare (type u32 slot))
    (emit-at (+ +vbar-el1-pa+ (* slot #x80)))
    (emit-park-count +va-shared+ +off-el1-cnt+ +off-el1-esr+ (a64-mrs-esr-el1 11))))

(defun test-horizon-el2-tdz-tsw-tid3 ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  ;; Pre-fill the 64-byte target cache line for DC ZVA with non-zero sentinels
  (dotimes (i 16)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ +zva-off+ (* i 4)) (logior #xCAFE0000 i)))
  (build-page-tables)
  (emit-el3)
  (emit-el2)
  (emit-el1)

  ;; Power on Core 0 at +tzram-c0+ (Secure EL3: CRAIL=0, C0NC=15, CE0=14)
  (w32 (+ +pmc-base+ #x30) (logior #x100 0))
  (w32 (+ +pmc-base+ #x30) (logior #x100 15))
  (w32 (+ +pmc-base+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram-c0+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 12000)
                     (= (r32 (+ +shared-pa+ +off-done+)) 0))
          do (ccplex-step)
             (setq steps (+ steps 1)))
    (when (/= (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
      (format t "DIAG steps=~D el3=~D el2=~D el1=~D hcr=~X tid3=~D,~X,~X tsw=~D,~X,~X tdz=~D,~X,~X ops=~D el1f=~D,~X flt=~D,~X~%"
              steps
              (r32 (+ +shared-pa+ +off-el3-cur+))
              (r32 (+ +shared-pa+ +off-el2-cur+))
              (r32 (+ +shared-pa+ +off-el1-cur+))
              (r32 (+ +shared-pa+ +off-hcr-read+))
              (r32 (+ +shared-pa+ +off-tid3-cnt+))
              (r32 (+ +shared-pa+ +off-tid3-esr+))
              (r32 (+ +shared-pa+ +off-tid3-elr+))
              (r32 (+ +shared-pa+ +off-tsw-cnt+))
              (r32 (+ +shared-pa+ +off-tsw-esr+))
              (r32 (+ +shared-pa+ +off-tsw-elr+))
              (r32 (+ +shared-pa+ +off-tdz-cnt+))
              (r32 (+ +shared-pa+ +off-tdz-esr+))
              (r32 (+ +shared-pa+ +off-tdz-elr+))
              (r32 (+ +shared-pa+ +off-ops-done+))
              (r32 (+ +shared-pa+ +off-el1-cnt+))
              (r32 (+ +shared-pa+ +off-el1-esr+))
              (r32 (+ +shared-pa+ +off-fault-cnt+))
              (r32 (+ +shared-pa+ +off-fault-esr+)))))

  (check "completion marker (+done-mark+)"
         (r32 (+ +shared-pa+ +off-done+)) +done-mark+)
  (check "privilege levels visited (EL3=12, EL2=8, EL1=4)"
         (list (r32 (+ +shared-pa+ +off-el3-cur+))
               (r32 (+ +shared-pa+ +off-el2-cur+))
               (r32 (+ +shared-pa+ +off-el1-cur+)))
         '(12 8 4))
  (check "HCR_EL2.RW|TDZ|TSW|TID3 armed (#x90440000)"
         (r32 (+ +shared-pa+ +off-hcr-read+))
         +hcr-el2-all-traps+)
  (check "NS EL1->EL2 TID3 trap on MRS ID_AA64PFR0_EL1 (EC=#x18, ESR=#x62300149)"
         (list (r32 (+ +shared-pa+ +off-tid3-cnt+))
               (r32 (+ +shared-pa+ +off-tid3-esr+))
               (r32 (+ +shared-pa+ +off-tid3-elr+)))
         (list 1 +want-tid3-esr+ *tid3-elr-want*))
  (check "NS EL1->EL2 TSW trap on DC CISW (EC=#x18, ESR=#x62141D9C)"
         (list (r32 (+ +shared-pa+ +off-tsw-cnt+))
               (r32 (+ +shared-pa+ +off-tsw-esr+))
               (r32 (+ +shared-pa+ +off-tsw-elr+)))
         (list 1 +want-tsw-esr+ *tsw-elr-want*))
  (check "NS EL1->EL2 TDZ trap on DC ZVA (EC=#x18, ESR=#x6212DD68)"
         (list (r32 (+ +shared-pa+ +off-tdz-cnt+))
               (r32 (+ +shared-pa+ +off-tdz-esr+))
               (r32 (+ +shared-pa+ +off-tdz-elr+)))
         (list 1 +want-tdz-esr+ *tdz-elr-want*))
  (let ((nonzero 0))
    (declare (type u32 nonzero))
    (dotimes (i 16)
      (declare (type u32 i))
      (when (/= (r32 (+ +shared-pa+ +zva-off+ (* i 4))) 0)
        (setq nonzero (+ nonzero 1))))
    (check "DC ZVA zeroed 64-byte cache line after EL2 cleared TDZ"
           nonzero 0))
  (check "retried ID_AA64PFR0_EL1/DC CISW/DC ZVA completed cleanly"
         (r32 (+ +shared-pa+ +off-ops-done+)) 1)
  (check "EL1 received ZERO unexpected traps (el1_cnt=0, el1_esr=0)"
         (list (r32 (+ +shared-pa+ +off-el1-cnt+))
               (r32 (+ +shared-pa+ +off-el1-esr+)))
         '(0 0))
  (check "zero unexpected EL2 faults"
         (list (r32 (+ +shared-pa+ +off-fault-cnt+))
               (r32 (+ +shared-pa+ +off-fault-esr+)))
         '(0 0))
  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-el2-tdz-tsw-tid3)
(format t "nx_ccplex_horizon_el2_tdz_tsw_tid3: all passed~%")
