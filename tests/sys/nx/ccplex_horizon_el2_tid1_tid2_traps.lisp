;;;; ccplex_horizon_el2_tid1_tid2_traps.lisp - Slice 189: Horizon Kernel
;;;;   HCR_EL2.TID1 / TID2 Hypervisor Traps to EL2 (EC=#x18).
;;;;   - Core 0 boots Secure EL3 (TZRAM +tzram-c0+ = #x7C010000):
;;;;     - Configures CNTFRQ_EL0=19200000, HCR_EL2.RW=1, SCR_EL3=#x501.
;;;;     - ERETs to NS EL2h.
;;;;   - NS EL2h:
;;;;     - Installs VBAR_EL2 vector table (slot 8, +0x400 -> +el2-sync-pa+).
;;;;     - Sets HCR_EL2 = #x80030000 (RW=1 | TID2=1 | TID1=1).
;;;;     - ERETs to NS EL1h.
;;;;   - NS EL1h:
;;;;     - Enables 4 KiB-granule split MMU (TTBR0 ASID=1 + TTBR1).
;;;;     - Installs VBAR_EL1 (every slot increments +off-el1-cnt+ and parks).
;;;;     - 1. Pre-loads x10=#xDEADBEEF, executes MRS x10, AIDR_EL1 (#xD53900EA)
;;;;          -> traps to EL2 (TID1, EC=#x18, ESR=#x623E4141). EL2 clears TID1
;;;;          (leaves RW|TID2) and retries cleanly; x10 becomes 0.
;;;;     - 2. Executes MRS x11, CLIDR_EL1 (#xD539002B) -> traps to EL2 (TID2,
;;;;          EC=#x18, ESR=#x62324161). EL2 clears TID2 (leaves RW) and retries
;;;;          cleanly; x11 becomes #x0A200023.
;;;;     - 3. Executes HVC #0 (#xD4000002, ESR=#x5A000000) so EL2 re-arms TID2.
;;;;     - 4. Sets x12=1, executes MSR CSSELR_EL1, x12 (#xD51A000C) -> traps to
;;;;          EL2 (TID2, EC=#x18, ESR=#x62308180). EL2 clears TID2 (leaves RW)
;;;;          and retries cleanly.
;;;;     - 5. Reads back CSSELR_EL1 (=1), CCSIDR_EL1 (=#x201FE012, L1I), and
;;;;          CTR_EL0 (=#x8444C004) with zero further traps.
;;;;     - Writes +done-mark+ and parks.
;;;;   - EL2 sync handler uses scratch registers x16..x21 so EL1's live registers
;;;;     (x9..x12) are never clobbered.
;;;;   - Verifies tid1=1, tid2_clidr=1, tid2_csselr=1, exact ESR_EL2/ELR_EL2,
;;;;     retried cache/ID register values, zero unexpected EL1/EL2 faults, and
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
(defconstant +hcr-el2-rw-tid2+      #x80020000) ; RW=1 | TID2=1 (bit 17)
(defconstant +hcr-el2-rw-tid1-tid2+ #x80030000) ; RW=1 | TID2=1 | TID1=1 (bit 16)
(defconstant +spsr-el2h+            #x000003C9)
(defconstant +spsr-el1h+            #x000003C5)

;; Expected ESR_EL2 values (EC=#x18, IL=1 -> #x62000000 | ISS)
;;   MRS x10, AIDR_EL1   (op0=3,op2=7,op1=1,crn=0,rt=10,crm=0,dir=1): #x623E4141
;;   MRS x11, CLIDR_EL1  (op0=3,op2=1,op1=1,crn=0,rt=11,crm=0,dir=1): #x62324161
;;   MSR CSSELR_EL1, x12 (op0=3,op2=0,op1=2,crn=0,rt=12,crm=0,dir=0): #x62308180
;;   HVC #0              (EC=#x16, IL=1, ISS=0):                      #x5A000000
(defconstant +want-tid1-esr+        #x623E4141)
(defconstant +want-tid2-clidr-esr+  #x62324161)
(defconstant +want-tid2-csselr-esr+ #x62308180)
(defconstant +want-hvc-esr+         #x5A000000)

;; Expected Cortex-A57 cache/ID values (src/isa/arm/a64/model/a57.lisp)
(defconstant +want-aidr+            #x00000000)
(defconstant +want-clidr+           #x0A200023)
(defconstant +want-csselr+          #x00000001)
(defconstant +want-ccsidr-l1i+      #x201FE012)
(defconstant +want-ctr+             #x8444C004)

;; Sentinels
(defconstant +done-mark+            #xD1890000)
(defconstant +poison-val+           #xDEADBEEF)

;; Shared RAM mailbox offsets at +shared-pa+ / +va-shared+
(defconstant +off-el3-cur+          #x00)
(defconstant +off-el2-cur+          #x04)
(defconstant +off-el1-cur+          #x08)
(defconstant +off-hcr-read+         #x0C)
(defconstant +off-tid1-cnt+         #x10)
(defconstant +off-tid1-esr+         #x14)
(defconstant +off-tid1-elr+         #x18)
(defconstant +off-tid2-clidr-cnt+   #x1C)
(defconstant +off-tid2-clidr-esr+   #x20)
(defconstant +off-tid2-clidr-elr+   #x24)
(defconstant +off-tid2-csselr-cnt+  #x28)
(defconstant +off-tid2-csselr-esr+  #x2C)
(defconstant +off-tid2-csselr-elr+  #x30)
(defconstant +off-aidr-val+         #x34)
(defconstant +off-clidr-val+        #x38)
(defconstant +off-csselr-val+       #x3C)
(defconstant +off-ccsidr-val+       #x40)
(defconstant +off-ctr-val+          #x44)
(defconstant +off-ops-done+         #x48)
(defconstant +off-el1-cnt+          #x4C)
(defconstant +off-el1-esr+          #x50)
(defconstant +off-fault-cnt+        #x54)
(defconstant +off-fault-esr+        #x58)
(defconstant +off-done+             #x5C)

(defparameter *tid1-elr-want*        0)
(defparameter *tid2-clidr-elr-want*  0)
(defparameter *tid2-csselr-elr-want* 0)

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
(defun a64-addx-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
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
(defun a64-mrs-aidr-el1 (rt)       (declare (type u32 rt)) (logior #xD53900E0 rt))
(defun a64-mrs-clidr-el1 (rt)      (declare (type u32 rt)) (logior #xD5390020 rt))
(defun a64-mrs-ccsidr-el1 (rt)     (declare (type u32 rt)) (logior #xD5390000 rt))
(defun a64-msr-csselr-el1 (rt)     (declare (type u32 rt)) (logior #xD51A0000 rt))
(defun a64-mrs-csselr-el1 (rt)     (declare (type u32 rt)) (logior #xD53A0000 rt))
(defun a64-mrs-ctr-el0 (rt)        (declare (type u32 rt)) (logior #xD53B0020 rt))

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

(defconstant +insn-hvc-0+          #xD4000002)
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
  ;; NS EL2h entry: record CurrentEL, set VBAR_EL2, HCR_EL2 = RW|TID2|TID1
  (emit-at +el2-boot-pa+)
  (emit-imm64 0 +sp-el2-pa+)
  (emit (a64-mov-sp 0))
  (emit-imm64 9 +shared-pa+)
  (emit (a64-mrs-currentel 10))
  (emit (a64-strw 10 9 +off-el2-cur+))

  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr-vbar-el2 0))

  (emit-imm32 0 +hcr-el2-rw-tid1-tid2+)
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

  ;; EL2 sync handler: dispatches TID1 (AIDR_EL1), TID2 (CLIDR_EL1), HVC #0 (re-arm TID2), TID2 (CSSELR_EL1).
  ;; Keep scratch registers in x16..x21 so EL1's live registers (x9..x12) are never clobbered.
  (emit-at +el2-sync-pa+)
  (emit-imm64 16 +shared-pa+)
  (emit (a64-mrs-esr-el2 17))
  (let ((b-tid1 0) (b-clidr 0) (b-hvc 0) (b-csselr 0))
    (emit-imm32 18 +want-tid1-esr+)
    (emit (a64-cmp-w-reg 17 18))
    (setq b-tid1 *emit-pc*) (emit (a64-b-eq 0))

    (emit-imm32 18 +want-tid2-clidr-esr+)
    (emit (a64-cmp-w-reg 17 18))
    (setq b-clidr *emit-pc*) (emit (a64-b-eq 0))

    (emit-imm32 18 +want-hvc-esr+)
    (emit (a64-cmp-w-reg 17 18))
    (setq b-hvc *emit-pc*) (emit (a64-b-eq 0))

    (emit-imm32 18 +want-tid2-csselr-esr+)
    (emit (a64-cmp-w-reg 17 18))
    (setq b-csselr *emit-pc*) (emit (a64-b-eq 0))

    ;; Unexpected fault handler
    (emit (a64-ldrw 19 16 +off-fault-cnt+))
    (emit (a64-addw-imm 19 19 1))
    (emit (a64-strw 19 16 +off-fault-cnt+))
    (emit (a64-strw 17 16 +off-fault-esr+))
    (emit (a64-b 0))

    ;; TID1 handler: clear TID1 (leave RW|TID2) and retry MRS AIDR_EL1
    (w32 b-tid1 (a64-b-eq (ash (- *emit-pc* b-tid1) -2)))
    (emit-el2-trap-branch +off-tid1-cnt+ +off-tid1-esr+ +off-tid1-elr+ +hcr-el2-rw-tid2+)

    ;; TID2 (CLIDR_EL1) handler: clear TID2 (leave RW) and retry MRS CLIDR_EL1
    (w32 b-clidr (a64-b-eq (ash (- *emit-pc* b-clidr) -2)))
    (emit-el2-trap-branch +off-tid2-clidr-cnt+ +off-tid2-clidr-esr+ +off-tid2-clidr-elr+ +hcr-el2-rw+)

    ;; HVC #0 handler: re-arm TID2 (RW|TID2); ELR_EL2 already points to PC+4
    (w32 b-hvc (a64-b-eq (ash (- *emit-pc* b-hvc) -2)))
    (emit-imm32 21 +hcr-el2-rw-tid2+)
    (emit (a64-msr-hcr-el2 21))
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; TID2 (CSSELR_EL1) handler: clear TID2 (leave RW) and retry MSR CSSELR_EL1
    (w32 b-csselr (a64-b-eq (ash (- *emit-pc* b-csselr) -2)))
    (emit-el2-trap-branch +off-tid2-csselr-cnt+ +off-tid2-csselr-esr+ +off-tid2-csselr-elr+ +hcr-el2-rw+)))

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

  ;; High-VA EL1: set SP_EL1, VBAR_EL1, trigger TID1 and TID2 traps in sequence
  (emit-at +el1-high-pa+)
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)

  (emit-imm64 9 +va-shared+)
  (emit-imm32 10 +poison-val+)
  (emit-imm32 11 0)
  (emit-imm32 12 1)

  ;; 1. MRS x10, AIDR_EL1 -> TID1 trap, then retry cleanly (x10 overwritten with 0)
  (setq *tid1-elr-want* (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+))
  (emit (a64-mrs-aidr-el1 10))
  (emit (a64-strw 10 9 +off-aidr-val+))

  ;; 2. MRS x11, CLIDR_EL1 -> TID2 trap, then retry cleanly (x11 = #x0A200023)
  (setq *tid2-clidr-elr-want* (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+))
  (emit (a64-mrs-clidr-el1 11))
  (emit (a64-strw 11 9 +off-clidr-val+))

  ;; 3. Re-arm TID2 via HVC #0
  (emit +insn-hvc-0+)

  ;; 4. MSR CSSELR_EL1, x12 (x12=1, L1I) -> TID2 trap, then retry cleanly
  (setq *tid2-csselr-elr-want* (logand (+ +va-el1-high+ (- *emit-pc* +el1-high-pa+)) +all+))
  (emit (a64-msr-csselr-el1 12))
  (emit +insn-isb+)

  ;; 5. Read back CSSELR_EL1, CCSIDR_EL1 (L1I), and CTR_EL0 with TID2 cleared
  (emit (a64-mrs-csselr-el1 13))
  (emit (a64-strw 13 9 +off-csselr-val+))
  (emit (a64-mrs-ccsidr-el1 14))
  (emit (a64-strw 14 9 +off-ccsidr-val+))
  (emit (a64-mrs-ctr-el0 15))
  (emit (a64-strw 15 9 +off-ctr-val+))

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

(defun test-horizon-el2-tid1-tid2-traps ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (declare (type u32 i))
    (w32 (+ +shared-pa+ (* i 4)) 0))
  ;; Pre-seed AIDR mailbox word with poison so 0 proves the retried MRS wrote it
  (w32 (+ +shared-pa+ +off-aidr-val+) +poison-val+)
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
      (format t "DIAG steps=~D el3=~D el2=~D el1=~D hcr=~X tid1=~D,~X,~X clidr=~D,~X,~X csselr=~D,~X,~X ops=~D el1f=~D,~X flt=~D,~X~%"
              steps
              (r32 (+ +shared-pa+ +off-el3-cur+))
              (r32 (+ +shared-pa+ +off-el2-cur+))
              (r32 (+ +shared-pa+ +off-el1-cur+))
              (r32 (+ +shared-pa+ +off-hcr-read+))
              (r32 (+ +shared-pa+ +off-tid1-cnt+))
              (r32 (+ +shared-pa+ +off-tid1-esr+))
              (r32 (+ +shared-pa+ +off-tid1-elr+))
              (r32 (+ +shared-pa+ +off-tid2-clidr-cnt+))
              (r32 (+ +shared-pa+ +off-tid2-clidr-esr+))
              (r32 (+ +shared-pa+ +off-tid2-clidr-elr+))
              (r32 (+ +shared-pa+ +off-tid2-csselr-cnt+))
              (r32 (+ +shared-pa+ +off-tid2-csselr-esr+))
              (r32 (+ +shared-pa+ +off-tid2-csselr-elr+))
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
  (check "HCR_EL2.RW|TID2|TID1 armed (#x80030000)"
         (r32 (+ +shared-pa+ +off-hcr-read+))
         +hcr-el2-rw-tid1-tid2+)
  (check "NS EL1->EL2 TID1 trap on MRS AIDR_EL1 (EC=#x18, ESR=#x623E4141)"
         (list (r32 (+ +shared-pa+ +off-tid1-cnt+))
               (r32 (+ +shared-pa+ +off-tid1-esr+))
               (r32 (+ +shared-pa+ +off-tid1-elr+)))
         (list 1 +want-tid1-esr+ *tid1-elr-want*))
  (check "NS EL1->EL2 TID2 trap on MRS CLIDR_EL1 (EC=#x18, ESR=#x62324161)"
         (list (r32 (+ +shared-pa+ +off-tid2-clidr-cnt+))
               (r32 (+ +shared-pa+ +off-tid2-clidr-esr+))
               (r32 (+ +shared-pa+ +off-tid2-clidr-elr+)))
         (list 1 +want-tid2-clidr-esr+ *tid2-clidr-elr-want*))
  (check "NS EL1->EL2 TID2 trap on MSR CSSELR_EL1 (EC=#x18, ESR=#x62308180)"
         (list (r32 (+ +shared-pa+ +off-tid2-csselr-cnt+))
               (r32 (+ +shared-pa+ +off-tid2-csselr-esr+))
               (r32 (+ +shared-pa+ +off-tid2-csselr-elr+)))
         (list 1 +want-tid2-csselr-esr+ *tid2-csselr-elr-want*))
  (check "retried AIDR_EL1/CLIDR_EL1/CSSELR_EL1/CCSIDR_EL1/CTR_EL0 returned real values"
         (list (r32 (+ +shared-pa+ +off-aidr-val+))
               (r32 (+ +shared-pa+ +off-clidr-val+))
               (r32 (+ +shared-pa+ +off-csselr-val+))
               (r32 (+ +shared-pa+ +off-ccsidr-val+))
               (r32 (+ +shared-pa+ +off-ctr-val+)))
         (list +want-aidr+ +want-clidr+ +want-csselr+ +want-ccsidr-l1i+ +want-ctr+))
  (check "retried operations completed cleanly"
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

(test-horizon-el2-tid1-tid2-traps)
(format t "nx_ccplex_horizon_el2_tid1_tid2_traps: all passed~%")
