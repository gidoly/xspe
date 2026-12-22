;;;; ccplex_mmu_perm_faults.lisp - Slice 103 AArch64 EL0t/EL1h Stage-1 MMU
;;;; permission, access-flag, UXN/PXN, and L3 demand-paging fault handling
;;;; on T210 CCPLEX Cortex-A57:
;;;;   1. Core 0 boots Secure EL3 (TZRAM, HCR_EL2.RW=1, SCR_EL3.RW|NS) -> NS EL1h
;;;;      high-VA kernel (TTBR1_EL1 global, TTBR0_EL1 ASID=1, 4 KiB granule).
;;;;   2. EL0t Data Abort on RO write (AP=11, EC=0x24, WnR=1, DFSC=0x0F):
;;;;      VBAR_EL1+0x400 upgrades L3 PTE to AP=01, TLBI ASIDE1 + DSB ISH + ISB,
;;;;      ERET retries STR cleanly.
;;;;   3. EL0t Data Abort on EL1-only page (AP=00, EC=0x24, WnR=0, DFSC=0x0F):
;;;;      VBAR_EL1+0x400 grants EL0 RO (AP=11), TLBI ASIDE1 + DSB ISH + ISB,
;;;;      ERET retries LDR cleanly.
;;;;   4. EL0t Access Flag fault (AF=0, EC=0x24, WnR=0, DFSC=0x0B):
;;;;      VBAR_EL1+0x400 sets AF=1, DSB ISH + ISB (no TLBI needed), ERET retries.
;;;;   5. EL0t Instruction Abort on UXN page (UXN=1, EC=0x20, IFSC=0x0F):
;;;;      VBAR_EL1+0x400 clears UXN, TLBI ASIDE1 + DSB ISH + ISB, ERET retries.
;;;;   6. EL0t SVC #0x77 transitions back to EL1h for same-EL fault checks.
;;;;   7. EL1h Instruction Abort on PXN page (PXN=1, EC=0x21, IFSC=0x0F):
;;;;      VBAR_EL1+0x200 clears PXN, TLBI VMALLE1 + DSB ISH + ISB, ERET retries.
;;;;   8. EL1h L3 unmapped demand-paging Data Abort (EC=0x25, DFSC=0x07):
;;;;      VBAR_EL1+0x200 maps L3 PTE with AF=1, DSB ISH + ISB, ERET retries.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-mmu-perm-faults
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-mmu-perm-faults)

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
(defconstant +el1-phase2-pa+ #x80010400)
(defconstant +vbar-pa+       #x80012000)
(defconstant +sp-el1-pa+     #x80018000)
(defconstant +shared-pa+     #x80020000)

;; Kernel high VAs
(defconstant +el1-entry-va+  (+ +kva-off+ +el1-entry-pa+))
(defconstant +el1-phase2-va+ (+ +kva-off+ +el1-phase2-pa+))
(defconstant +vbar-va+       (+ +kva-off+ +vbar-pa+))
(defconstant +sp-el1-va+     (+ +kva-off+ +sp-el1-pa+))
(defconstant +shared-va+     (+ +kva-off+ +shared-pa+))

;; Stage-1 page tables (4 KiB aligned in DRAM)
(defconstant +pt-k-l1+       #x80040000) ; TTBR1_EL1 L1 (global kernel)
(defconstant +pt-u-l1+       #x80041000) ; TTBR0_EL1 L1 (ASID 1)
(defconstant +pt-u-l2+       #x80042000) ; TTBR0_EL1 L2 (for L1[0])
(defconstant +pt-u-l3c+      #x80043000) ; L3 code pages (L2[0], 0x0010_0000+)
(defconstant +pt-u-l3d+      #x80044000) ; L3 data pages (L2[1], 0x0020_0000+)

(defconstant +pt-u-l3c-va+   (+ +kva-off+ +pt-u-l3c+))
(defconstant +pt-u-l3d-va+   (+ +kva-off+ +pt-u-l3d+))

;; User VAs
(defconstant +va-ucode+      #x00100000) ; L3C[256]
(defconstant +va-uxn+        #x00101000) ; L3C[257]
(defconstant +va-pxn+        #x00102000) ; L3C[258]
(defconstant +va-ro+         #x00200000) ; L3D[0]
(defconstant +va-konly+      #x00201000) ; L3D[1]
(defconstant +va-af0+        #x00202000) ; L3D[2]
(defconstant +va-demand+     #x00203000) ; L3D[3]
(defconstant +va-ustack+     #x00204000) ; L3D[4]
(defconstant +va-ustack-top+ #x00205000)

;; Physical backing pages
(defconstant +pa-ucode+      #x80200000)
(defconstant +pa-uxn+        #x80201000)
(defconstant +pa-pxn+        #x80202000)
(defconstant +pa-ro+         #x80210000)
(defconstant +pa-konly+      #x80211000)
(defconstant +pa-af0+        #x80212000)
(defconstant +pa-demand+     #x80213000)
(defconstant +pa-ustack+     #x80240000)

;; Test sentinels
(defconstant +cow-val+       #xC0FE0001)
(defconstant +kern-secret+   #x5EC20002)
(defconstant +af-val+        #xAF000003)
(defconstant +uxn-ret+       #x4444)
(defconstant +pxn-ret+       #x5555)
(defconstant +demand-val+    #xDEAF0006)
(defconstant +done-sentinel+ #xD0AE0103)

;; Shared mailbox offsets
(defconstant +mb-el0-cnt+    #x00)
(defconstant +mb-el1-cnt+    #x04)
(defconstant +mb-done+       #x08)
(defconstant +mb-u-ro-val+   #x10)
(defconstant +mb-u-ko-val+   #x14)
(defconstant +mb-u-af-val+   #x18)
(defconstant +mb-u-uxn-val+  #x1C)
(defconstant +mb-k-pxn-val+  #x20)
(defconstant +mb-k-dem-val+  #x24)
(defconstant +mb-svc-seen+   #x28)
;; Fault capture slots: 6 faults * 16 bytes (esr, far_lo, far_hi, elr_lo)
(defconstant +mb-faults+     #x40)
;; 0: EL0 RO write (#x40)
;; 1: EL0 EL1-only read (#x50)
;; 2: EL0 AF=0 read (#x60)
;; 3: EL0 UXN fetch (#x70)
;; 4: EL1 PXN fetch (#x80)
;; 5: EL1 demand L3 read (#x90)

;; TCR_EL1: T0SZ=25, T1SZ=25, TG0=4K(0), TG1=4K(2), A1=0(TTBR0), IPS=48b(5), AS=16b(1)
(defconstant +tcr-el1-val+
  (logior #x19 (ash #x19 16) (ash 2 30) (ash 5 32) (ash 1 36)))
;; MAIR_EL1: attr0 = Normal WB RA WA (#xFF), attr1 = Device-nGnRnE (#x04)
(defconstant +mair-el1-val+ #x04FF)

;; ARMv8-A 4 KiB descriptor bits
(defconstant +desc-block+    #x1)
(defconstant +desc-table+    #x3)
(defconstant +desc-page+     #x3)
(defconstant +desc-af+       (ash 1 10))
(defconstant +desc-ng+       (ash 1 11))
(defconstant +desc-sh-ish+   (ash 3 8))
(defconstant +desc-attr-dev+ (ash 1 2))
(defconstant +desc-ap-rw-u+  (ash 1 6)) ; AP=01: EL1/EL0 RW
(defconstant +desc-ap-ro-u+  (ash 3 6)) ; AP=11: EL1/EL0 RO
(defconstant +desc-pxn+      (ash 1 53))
(defconstant +desc-uxn+      (ash 1 54))

;; Instructions
(defconstant +insn-isb+        #xD5033FDF)
(defconstant +insn-dsb-ish+    #xD5033B9F)
(defconstant +insn-tlbi-vmalle1+ #xD508871F)
(defconstant +insn-eret+       #xD69F03E0)
(defconstant +insn-ret+        #xD65F03C0)
(defconstant +insn-b-self+     #x14000000)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun w64-dram (pa v)
  (dev-dma-write32 pa (logand v +all+))
  (dev-dma-write32 (+ pa 4) (logand (ash v -32) +all+)))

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
(defun a64-mrs-esr-el1 (rt)   (logior #xD5385200 rt))
(defun a64-mrs-far-el1 (rt)   (logior #xD5386000 rt))
(defun a64-mrs-elr-el1 (rt)   (logior #xD5384020 rt))
(defun a64-msr-hcr-el2 (rt)   (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)   (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)   (logior #xD51E4020 rt))
(defun a64-msr-spsr-el1 (rt)  (logior #xD5184000 rt))
(defun a64-msr-elr-el1 (rt)   (logior #xD5184020 rt))
(defun a64-msr-sp-el0 (rt)    (logior #xD5184100 rt))
(defun a64-msr-vbar-el1 (rt)  (logior #xD518C000 rt))
(defun a64-msr-ttbr0-el1 (rt) (logior #xD5182000 rt))
(defun a64-msr-ttbr1-el1 (rt) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)   (logior #xD5182040 rt))
(defun a64-msr-mair-el1 (rt)  (logior #xD518A200 rt))
(defun a64-mrs-sctlr-el1 (rt) (logior #xD5381000 rt))
(defun a64-msr-sctlr-el1 (rt) (logior #xD5181000 rt))
(defun a64-tlbi-aside1 (rt)   (logior #xD5088740 rt))
(defun a64-mov-sp (rt)        (logior #x9100001F (ash rt 5)))
(defun a64-br (rn)            (logior #xD61F0000 (ash rn 5)))
(defun a64-blr (rn)           (logior #xD63F0000 (ash rn 5)))
(defun a64-svc (imm16)        (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-add-imm (rd rn i)  (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-add-reg (rd rn rm) (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsl4 (rd rn)       (logior #xD37CEC00 (ash rn 5) rd))
(defun a64-lsr26 (rd rn)      (logior #xD35AFC00 (ash rn 5) rd))
(defun a64-cmp-imm (rn i)     (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-lsr32 (rd rn)      (logior #xD360FC00 (ash rn 5) rd))
(defun a64-bcond (cond off)   (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))
(defun a64-b (off)            (logior #x14000000 (logand off #x3FFFFFF)))
(defun a64-bic-reg (rd rn rm) (logior #x8A200000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-reg (rd rn rm) (logior #xAA000000 (ash rm 16) (ash rn 5) rd))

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

(defun build-page-tables ()
  (dotimes (i (* 5 1024))
    (dev-dma-write32 (+ +pt-k-l1+ (* i 4)) 0))
  ;; Kernel TTBR1_EL1 L1 (global nG=0)
  (w64-dram (+ +pt-k-l1+ (* 1 8))
            (logior #x40000000 +desc-block+ +desc-attr-dev+ +desc-af+ +desc-uxn+ +desc-pxn+))
  (w64-dram (+ +pt-k-l1+ (* 2 8))
            (logior #x80000000 +desc-block+ +desc-sh-ish+ +desc-af+ +desc-uxn+))
  ;; User TTBR0_EL1 L1: L1[0] -> L2, L1[2] -> temp identity DRAM for EL1 trampoline
  (w64-dram (+ +pt-u-l1+ (* 0 8)) (logior +pt-u-l2+ +desc-table+))
  (w64-dram (+ +pt-u-l1+ (* 2 8))
            (logior #x80000000 +desc-block+ +desc-sh-ish+ +desc-af+ +desc-uxn+))
  ;; User L2: L2[0] -> L3C, L2[1] -> L3D
  (w64-dram (+ +pt-u-l2+ (* 0 8)) (logior +pt-u-l3c+ +desc-table+))
  (w64-dram (+ +pt-u-l2+ (* 1 8)) (logior +pt-u-l3d+ +desc-table+))
  ;; L3C code pages (nG=1)
  (w64-dram (+ +pt-u-l3c+ (* 256 8)) ; 0x0010_0000: EL0 executable code (RO)
            (logior +pa-ucode+ +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-ro-u+ +desc-pxn+))
  (w64-dram (+ +pt-u-l3c+ (* 257 8)) ; 0x0010_1000: UXN=1 initially (EL0 Instruction Abort)
            (logior +pa-uxn+ +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-ro-u+ +desc-pxn+ +desc-uxn+))
  (w64-dram (+ +pt-u-l3c+ (* 258 8)) ; 0x0010_2000: PXN=1 initially (EL1 Instruction Abort)
            (logior +pa-pxn+ +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-pxn+ +desc-uxn+))
  ;; L3D data pages (nG=1)
  (w64-dram (+ +pt-u-l3d+ (* 0 8))   ; 0x0020_0000: AP=11 RO initially (EL0 write fault)
            (logior +pa-ro+ +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-ro-u+ +desc-pxn+ +desc-uxn+))
  (w64-dram (+ +pt-u-l3d+ (* 1 8))   ; 0x0020_1000: AP=00 EL1-only initially (EL0 read fault)
            (logior +pa-konly+ +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-pxn+ +desc-uxn+))
  (w64-dram (+ +pt-u-l3d+ (* 2 8))   ; 0x0020_2000: AF=0 initially (EL0 Access Flag fault)
            (logior +pa-af0+ +desc-page+ +desc-sh-ish+ +desc-ng+ +desc-ap-ro-u+ +desc-pxn+ +desc-uxn+))
  (w64-dram (+ +pt-u-l3d+ (* 3 8)) 0) ; 0x0020_3000: unmapped initially (EL1 L3 Translation fault)
  (w64-dram (+ +pt-u-l3d+ (* 4 8))   ; 0x0020_4000: EL0 stack (RW+NX)
            (logior +pa-ustack+ +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-rw-u+ +desc-pxn+ +desc-uxn+)))

(defun seed-backing-pages ()
  (dev-dma-write32 +pa-ro+ 0)
  (dev-dma-write32 +pa-konly+ +kern-secret+)
  (dev-dma-write32 +pa-af0+ +af-val+)
  (dev-dma-write32 +pa-demand+ +demand-val+)
  ;; EL0 UXN target function: movz w4, #0x4444; ret
  (dev-dma-write32 +pa-uxn+ (a64-movz 4 +uxn-ret+ 0))
  (dev-dma-write32 (+ +pa-uxn+ 4) +insn-ret+)
  ;; EL1 PXN target function: movz w5, #0x5555; ret
  (dev-dma-write32 +pa-pxn+ (a64-movz 5 +pxn-ret+ 0))
  (dev-dma-write32 (+ +pa-pxn+ 4) +insn-ret+))

(defun emit-core0-el3 ()
  ;; Secure EL3 entry in TZRAM (written via soc-write32)
  (let ((insns (list
                ;; HCR_EL2.RW = 1 (0x80000000) before ERET to AArch64 NS EL1h
                (a64-movz 0 #x8000 1)
                (a64-msr-hcr-el2 0)
                ;; SCR_EL3: RW=1 (bit 10) | NS=1 (bit 0) = 0x401
                (a64-movz 0 #x0401 0)
                (a64-msr-scr-el3 0)
                ;; SPSR_EL3: EL1h (0x5) | DAIF masked (0x3C0) = 0x3C5
                (a64-movz 0 #x03C5 0)
                (a64-msr-spsr-el3 0)
                ;; ELR_EL3 = +el1-entry-pa+ (0x80010000)
                (a64-movz 0 #x8001 1)
                (a64-msr-elr-el3 0)
                +insn-isb+
                +insn-eret+)))
    (loop for i in insns for off from 0 by 4 do
      (w32-mmio (+ +tzram+ off) i))))

(defun emit-user-code ()
  (asm-begin +pa-ucode+)
  ;; 1) Write +cow-val+ to RO page 0x0020_0000 -> EL0 Data Abort (WnR=1, DFSC=0x0F)
  (emit-imm32 0 +va-ro+)
  (emit-imm32 1 +cow-val+)
  (emit (a64-strw 1 0 0))
  ;; 2) Read EL1-only page 0x0020_1000 -> EL0 Data Abort (WnR=0, DFSC=0x0F)
  (emit-imm32 0 +va-konly+)
  (emit (a64-ldrw 2 0 0))
  ;; 3) Read AF=0 page 0x0020_2000 -> EL0 Access Flag fault (DFSC=0x0B)
  (emit-imm32 0 +va-af0+)
  (emit (a64-ldrw 3 0 0))
  ;; 4) Call UXN page 0x0010_1000 -> EL0 Instruction Abort (EC=0x20, IFSC=0x0F)
  (emit-imm32 0 +va-uxn+)
  (emit (a64-blr 0))
  ;; 5) Hand control back to EL1h with SVC #0x77 (w2=konly, w3=af0, w4=uxn ret)
  (emit (a64-svc #x77))
  (emit +insn-b-self+)
  (asm-finish))

(defun emit-el1-entry ()
  (asm-begin +el1-entry-pa+)
  ;; Configure split Stage-1 MMU and jump to high-VA kernel
  (emit-imm64 0 +mair-el1-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-el1-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 (logior (ash 1 48) +pt-u-l1+)) ; ASID = 1
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt-k-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit (a64-mrs-sctlr-el1 0))
  (emit-imm32 1 1) ; SCTLR_EL1.M = 1
  (emit (a64-orr-reg 0 0 1))
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  ;; Set SP_EL1 and VBAR_EL1 in high VA
  (emit-imm64 0 +sp-el1-va+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +vbar-va+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  ;; Drop to EL0t at +va-ucode+ with SP_EL0 = +va-ustack-top+
  (emit-imm64 0 +va-ustack-top+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 0) ; SPSR_EL1 = EL0t
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 +va-ucode+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-isb+)
  (emit +insn-eret+)
  (asm-finish))

(defun emit-el1-phase2 ()
  ;; Reached from VBAR_EL1+0x400 after SVC #0x77 from EL0t
  (asm-begin +el1-phase2-pa+)
  ;; Save EL0 results (w2=konly, w3=af0, w4=uxn_ret) into mailbox
  (emit-imm64 19 +shared-va+)
  (emit (a64-strw 2 19 +mb-u-ko-val+))
  (emit (a64-strw 3 19 +mb-u-af-val+))
  (emit (a64-strw 4 19 +mb-u-uxn-val+))
  (emit-imm32 10 1)
  (emit (a64-strw 10 19 +mb-svc-seen+))
  ;; 6) EL1h call PXN page 0x0010_2000 -> EL1 Instruction Abort (EC=0x21, IFSC=0x0F)
  (emit-imm32 0 +va-pxn+)
  (emit (a64-blr 0))
  (emit (a64-strw 5 19 +mb-k-pxn-val+))
  ;; 7) EL1h read unmapped L3 demand page 0x0020_3000 -> EC=0x25, DFSC=0x07
  (emit-imm32 0 +va-demand+)
  (emit (a64-ldrw 6 0 0))
  (emit (a64-strw 6 19 +mb-k-dem-val+))
  ;; Completion sentinel written last
  (emit-imm32 10 +done-sentinel+)
  (emit (a64-strw 10 19 +mb-done+))
  (emit +insn-b-self+)
  (asm-finish))

(defun emit-vbar ()
  ;; Clear vector table page
  (dotimes (i 1024)
    (dev-dma-write32 (+ +vbar-pa+ (* i 4)) 0))

  ;; Current EL with SPx Synchronous vector: VBAR_EL1 + 0x200
  (asm-begin (+ +vbar-pa+ #x200))
  (emit (a64-mrs-esr-el1 10))
  (emit (a64-mrs-far-el1 11))
  (emit (a64-mrs-elr-el1 12))
  (emit-imm64 13 +shared-va+)
  (emit (a64-ldrw 14 13 +mb-el1-cnt+))
  ;; Record fault at +mb-faults+ + ((4 + idx) << 4)
  (emit (a64-add-imm 15 14 4))
  (emit (a64-lsl4 15 15))
  (emit (a64-add-imm 15 15 +mb-faults+))
  (emit (a64-add-reg 15 13 15))
  (emit (a64-strw 10 15 0))
  (emit (a64-strw 11 15 4))
  (emit (a64-lsr32 16 11))
  (emit (a64-strw 16 15 8))
  (emit (a64-strw 12 15 12))
  ;; Increment EL1 fault count
  (emit (a64-add-imm 16 14 1))
  (emit (a64-strw 16 13 +mb-el1-cnt+))
  ;; idx == 0: PXN fault on L3C[258] -> clear PXN (bit 53), TLBI VMALLE1
  (emit (a64-cmp-imm 14 0))
  (emit-bcond 1 :el1-demand) ; B.NE
  (emit-imm64 17 (+ +pt-u-l3c-va+ (* 258 8)))
  (emit (a64-ldrx 18 17 0))
  (emit-imm64 16 +desc-pxn+)
  (emit (a64-bic-reg 18 18 16))
  (emit (a64-strx 18 17 0))
  (emit +insn-dsb-ish+)
  (emit +insn-tlbi-vmalle1+)
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+)
  ;; idx == 1: L3 unmapped demand page on L3D[3] -> map PA +pa-demand+, AF=1, AP=01
  (label :el1-demand)
  (emit-imm64 17 (+ +pt-u-l3d-va+ (* 3 8)))
  (emit-imm64 18 (logior +pa-demand+ +desc-page+ +desc-sh-ish+ +desc-af+ +desc-ng+ +desc-ap-rw-u+ +desc-pxn+ +desc-uxn+))
  (emit (a64-strx 18 17 0))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+)
  (asm-finish)

  ;; Lower EL (AArch64 EL0t) Synchronous vector: VBAR_EL1 + 0x400
  (asm-begin (+ +vbar-pa+ #x400))
  (emit (a64-mrs-esr-el1 10))
  ;; Check SVC64 (EC == 0x15)
  (emit (a64-lsr26 16 10))
  (emit (a64-cmp-imm 16 #x15))
  (emit-bcond 0 :el0-svc) ; B.EQ
  ;; Otherwise MMU fault from EL0t
  (emit (a64-mrs-far-el1 11))
  (emit (a64-mrs-elr-el1 12))
  (emit-imm64 13 +shared-va+)
  (emit (a64-ldrw 14 13 +mb-el0-cnt+))
  ;; Record fault at +mb-faults+ + (idx << 4)
  (emit (a64-lsl4 15 14))
  (emit (a64-add-imm 15 15 +mb-faults+))
  (emit (a64-add-reg 15 13 15))
  (emit (a64-strw 10 15 0))
  (emit (a64-strw 11 15 4))
  (emit (a64-lsr32 16 11))
  (emit (a64-strw 16 15 8))
  (emit (a64-strw 12 15 12))
  ;; Increment EL0 fault count
  (emit (a64-add-imm 16 14 1))
  (emit (a64-strw 16 13 +mb-el0-cnt+))
  ;; Dispatch by idx
  (emit (a64-cmp-imm 14 0))
  (emit-bcond 0 :el0-ro)
  (emit (a64-cmp-imm 14 1))
  (emit-bcond 0 :el0-konly)
  (emit (a64-cmp-imm 14 2))
  (emit-bcond 0 :el0-af0)
  (emit-b :el0-uxn)

  ;; idx == 0: RO write -> upgrade L3D[0] AP=11 -> AP=01 (clear AP[2] bit 7), TLBI ASIDE1
  (label :el0-ro)
  (emit-imm64 17 (+ +pt-u-l3d-va+ (* 0 8)))
  (emit (a64-ldrx 18 17 0))
  (emit-imm64 16 (ash 1 7))
  (emit (a64-bic-reg 18 18 16))
  (emit (a64-strx 18 17 0))
  (emit +insn-dsb-ish+)
  (emit-imm64 16 (ash 1 48)) ; ASID = 1
  (emit (a64-tlbi-aside1 16))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; idx == 1: EL1-only read -> grant EL0 RO (AP=11) on L3D[1], TLBI ASIDE1
  (label :el0-konly)
  (emit-imm64 17 (+ +pt-u-l3d-va+ (* 1 8)))
  (emit (a64-ldrx 18 17 0))
  (emit-imm64 16 +desc-ap-ro-u+)
  (emit (a64-orr-reg 18 18 16))
  (emit (a64-strx 18 17 0))
  (emit +insn-dsb-ish+)
  (emit-imm64 16 (ash 1 48))
  (emit (a64-tlbi-aside1 16))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; idx == 2: AF=0 -> set AF=1 (bit 10) on L3D[2], DSB ISH + ISB (no TLBI needed)
  (label :el0-af0)
  (emit-imm64 17 (+ +pt-u-l3d-va+ (* 2 8)))
  (emit (a64-ldrx 18 17 0))
  (emit-imm64 16 +desc-af+)
  (emit (a64-orr-reg 18 18 16))
  (emit (a64-strx 18 17 0))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; idx == 3: UXN -> clear UXN (bit 54) on L3C[257], TLBI ASIDE1
  (label :el0-uxn)
  (emit-imm64 17 (+ +pt-u-l3c-va+ (* 257 8)))
  (emit (a64-ldrx 18 17 0))
  (emit-imm64 16 +desc-uxn+)
  (emit (a64-bic-reg 18 18 16))
  (emit (a64-strx 18 17 0))
  (emit +insn-dsb-ish+)
  (emit-imm64 16 (ash 1 48))
  (emit (a64-tlbi-aside1 16))
  (emit +insn-dsb-ish+)
  (emit +insn-isb+)
  (emit +insn-eret+)

  ;; SVC #0x77 from EL0t -> branch to high-VA EL1 phase 2
  (label :el0-svc)
  (emit-imm64 17 +el1-phase2-va+)
  (emit (a64-br 17))
  (asm-finish))

(defun fault-esr (idx) (dev-dma-read32 (+ +shared-pa+ +mb-faults+ (* idx 16))))
(defun fault-far (idx) (dev-dma-read32 (+ +shared-pa+ +mb-faults+ (* idx 16) 4)))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared-pa+ (* i 4)) 0))
  (build-page-tables)
  (seed-backing-pages)
  (emit-user-code)
  (emit-core0-el3)
  (emit-el1-entry)
  (emit-el1-phase2)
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

  (check "EL0 RO write fault (EC=0x24 WnR=1 DFSC=0x0F) recovered via TLBI ASIDE1"
         (let ((esr (fault-esr 0)))
           (list (ash esr -26) (logand (ash esr -6) 1) (logand esr #x3F)
                 (fault-far 0) (dev-dma-read32 +pa-ro+)))
         (list #x24 1 #x0F +va-ro+ +cow-val+))
  (check "EL0 EL1-only read fault (EC=0x24 WnR=0 DFSC=0x0F) recovered"
         (let ((esr (fault-esr 1)))
           (list (ash esr -26) (logand (ash esr -6) 1) (logand esr #x3F)
                 (fault-far 1) (dev-dma-read32 (+ +shared-pa+ +mb-u-ko-val+))))
         (list #x24 0 #x0F +va-konly+ +kern-secret+))
  (check "EL0 Access Flag fault (EC=0x24 DFSC=0x0B) recovered with AF=1"
         (let ((esr (fault-esr 2)))
           (list (ash esr -26) (logand (ash esr -6) 1) (logand esr #x3F)
                 (fault-far 2) (dev-dma-read32 (+ +shared-pa+ +mb-u-af-val+))))
         (list #x24 0 #x0B +va-af0+ +af-val+))
  (check "EL0 UXN Instruction Abort (EC=0x20 IFSC=0x0F) recovered"
         (let ((esr (fault-esr 3)))
           (list (ash esr -26) (logand esr #x3F)
                 (fault-far 3) (dev-dma-read32 (+ +shared-pa+ +mb-u-uxn-val+))))
         (list #x20 #x0F +va-uxn+ +uxn-ret+))
  (check "EL0 SVC #0x77 transitioned back to EL1h"
         (dev-dma-read32 (+ +shared-pa+ +mb-svc-seen+))
         1)
  (check "EL1 PXN Instruction Abort (EC=0x21 IFSC=0x0F) recovered via TLBI VMALLE1"
         (let ((esr (fault-esr 4)))
           (list (ash esr -26) (logand esr #x3F)
                 (fault-far 4) (dev-dma-read32 (+ +shared-pa+ +mb-k-pxn-val+))))
         (list #x21 #x0F +va-pxn+ +pxn-ret+))
  (check "EL1 L3 demand-paging Data Abort (EC=0x25 DFSC=0x07) recovered"
         (let ((esr (fault-esr 5)))
           (list (ash esr -26) (logand (ash esr -6) 1) (logand esr #x3F)
                 (fault-far 5) (dev-dma-read32 (+ +shared-pa+ +mb-k-dem-val+))))
         (list #x25 0 #x07 +va-demand+ +demand-val+))
  (check "fault counts and completion sentinel match"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-el0-cnt+))
               (dev-dma-read32 (+ +shared-pa+ +mb-el1-cnt+))
               (dev-dma-read32 (+ +shared-pa+ +mb-done+)))
         (list 4 2 +done-sentinel+))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_mmu_perm_faults: all passed~%"))

(run-test)
