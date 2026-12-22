;;;; ccplex_at_dczva_excl_wfe.lisp - Slice 105 AArch64 EL1h/EL0t AT S1E1R/W
;;;; & S1E0R/W address translation (PAR_EL1), DCZID_EL0, DC ZVA / cache
;;;; maintenance & Device alignment fault, cross-core LDXR/STXR exclusive
;;;; monitor invalidation on store snoop, CLREX, and WFE/SEV wakeup on T210
;;;; CCPLEX Cortex-A57:
;;;;   1. Core 0 boots Secure EL3 (TZRAM, HCR_EL2.RW=1, SCR_EL3.RW|NS) ->
;;;;      NS EL1h high-VA kernel with L1[2] identity trampoline in TTBR0_EL1,
;;;;      TTBR1_EL1 global kernel DRAM block, and 4 KiB L3 pages for:
;;;;        - +va-u-rw+   (EL0/EL1 RW Normal WB-WA, AttrIdx=0, SH=3)
;;;;        - +va-u-ro+   (EL0/EL1 RO Normal WB-WA, AttrIdx=0, SH=3)
;;;;        - +va-k-only+ (EL1-only RW Normal WB-WA, AttrIdx=0, SH=3)
;;;;        - +va-dev+    (EL1-only RW Device-nGnRE, AttrIdx=1, SH=0)
;;;;        - +va-unmap+  (unmapped L3 entry)
;;;;   2. AT S1E1R/W & AT S1E0R/W populate PAR_EL1 (PA, NS, SH, Attr, RES1
;;;;      bit 11, or F=1 with L3 Translation/Permission FST).
;;;;   3. DCZID_EL0 reports 64-byte block (4); DC ZVA zeroes only the target
;;;;      64-byte granule; DC CVAC/CIVAC/IVAC and IC IVAU/IALLU execute
;;;;      cleanly; DC ZVA on Device memory traps EC=0x25 DFSC=0x21 (Alignment
;;;;      fault, WnR=1) via VBAR_EL1+0x200.
;;;;   4. Core 0 + Core 1 SMP handshake verifies:
;;;;        - Phase A: Core 1 store to same 64-byte granule clears Core 0's
;;;;          LDXR reservation -> Core 0 STXR returns 1 (failed).
;;;;        - Phase B: Core 1 store to different 64-byte granule preserves
;;;;          Core 0's LDXR reservation -> Core 0 STXR returns 0 (ok).
;;;;        - Phase C: CLREX clears local monitor -> STXR returns 1.
;;;;        - Phase D: Core 1 sleeps in WFE (checking flag before WFE),
;;;;          Core 0 sets flag and executes SEV -> Core 1 wakes and reports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-at-dczva-excl-wfe
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-at-dczva-excl-wfe)

(defconstant +all+ #xFFFFFFFF)

;; SoC MMIO physical bases
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +pmc+     #x7000E400)
(defconstant +tzram+   #x7C010000)

;; High-VA kernel offset
(defconstant +kva-off+ #xFFFFFF8000000000)

;; Kernel DRAM layout (PA)
(defconstant +c0-el1-pa+     #x80010000)
(defconstant +c1-el1-pa+     #x80011000)
(defconstant +vbar-pa+       #x80012000)
(defconstant +sp0-pa+        #x80018000)
(defconstant +sp1-pa+        #x80019000)
(defconstant +shared-pa+     #x80020000)
(defconstant +excl-pa+       #x80022000)

;; Kernel high VAs
(defconstant +c0-el1-va+     (+ +kva-off+ +c0-el1-pa+))
(defconstant +vbar-va+       (+ +kva-off+ +vbar-pa+))
(defconstant +sp0-va+        (+ +kva-off+ +sp0-pa+))
(defconstant +shared-va+     (+ +kva-off+ +shared-pa+))

;; Stage-1 page tables (4 KiB aligned in DRAM)
(defconstant +pt-l1+         #x80040000) ; L1 (both TTBR0_EL1 & TTBR1_EL1 base)
(defconstant +pt-l2+         #x80041000) ; L2 for VA 0x00000000..0x3FFFFFFF
(defconstant +pt-l3+         #x80042000) ; L3 for VA 0x00000000..0x001FFFFF

;; Mapped test VAs (TTBR0_EL1 L3)
(defconstant +va-u-rw+       #x00100000)
(defconstant +va-u-ro+       #x00101000)
(defconstant +va-k-only+     #x00102000)
(defconstant +va-dev+        #x00103000)
(defconstant +va-unmap+      #x00104000)

;; Backing physical pages
(defconstant +pa-u-rw+       #x80200000)
(defconstant +pa-u-ro+       #x80201000)
(defconstant +pa-k-only+     #x80202000)
(defconstant +pa-dev+        #x80203000)

;; Shared mailbox offsets from +shared-pa+
(defconstant +mb-par-e1r-rw+   #x00) ; u64
(defconstant +mb-par-e0r-ro+   #x08) ; u64
(defconstant +mb-par-e0w-ro+   #x10) ; u64
(defconstant +mb-par-e0r-ko+   #x18) ; u64
(defconstant +mb-par-e1r-ko+   #x20) ; u64
(defconstant +mb-par-e1r-unm+  #x28) ; u64
(defconstant +mb-par-e1r-dev+  #x30) ; u64
(defconstant +mb-dczid+        #x38) ; u64
(defconstant +mb-zva-esr+      #x40) ; u32
(defconstant +mb-zva-cnt+      #x44) ; u32
(defconstant +mb-zva-far+      #x48) ; u64
(defconstant +mb-stxr-same+    #x50) ; u32 (expect 1 = failed)
(defconstant +mb-stxr-diff+    #x54) ; u32 (expect 0 = succeeded)
(defconstant +mb-stxr-clrex+   #x58) ; u32 (expect 1 = failed)
(defconstant +mb-c0-held+      #x60) ; u32 handshake
(defconstant +mb-c1-wrote+     #x64) ; u32 handshake
(defconstant +mb-c1-wfe-rdy+   #x68) ; u32 handshake
(defconstant +mb-sev-go+       #x6C) ; u32 handshake
(defconstant +mb-c1-woke+      #x70) ; u32 handshake
(defconstant +mb-done+         #x74) ; u32 completion sentinel

(defconstant +done-sentinel+   #xC0105D0E)
(defconstant +fill-word+       #xDEADBEEF)
(defconstant +excl-init+       #x11112222)
(defconstant +c1-same-val+     #xCAFEBABE)
(defconstant +c1-diff-val+     #x33445566)
(defconstant +c0-win-val+      #x55667788)

;; MAIR_EL1: Attr0 = 0xFF (Normal WB-WA), Attr1 = 0x04 (Device-nGnRE)
(defconstant +mair-val+        #x00000000000004FF)

;; TCR_EL1: T0SZ=25 (39-bit), T1SZ=25 (39-bit), TG0=0 (4K), TG1=2 (4K),
;;          IRGN0/ORGN0=1 (WB-WA), SH0=3 (IS), IRGN1/ORGN1=1, SH1=3, IPS=2 (40b)
(defconstant +tcr-val+
  (logior 25 (ash 1 8) (ash 1 10) (ash 3 12)
          (ash 25 16) (ash 1 24) (ash 1 26) (ash 3 28) (ash 2 30) (ash 2 32)))

;; SCTLR_EL1: M (0), C (2), I (12)
(defconstant +sctlr-on+ (logior 1 (ash 1 2) (ash 1 12)))

;; Descriptor helpers
(defun pte-block-el1 (pa)
  "1 GiB L1 block, EL1 RW only, AF=1, SH=3, AttrIdx=0, Valid=1"
  (logior (logand pa #xC0000000) (ash 3 8) (ash 1 10) 1))

(defun pte-table (next-pa)
  (logior (logand next-pa #xFFFFF000) 3))

(defun pte-l3 (pa attr-idx ap sh)
  (logior (logand pa #xFFFFF000)
          (ash attr-idx 2)
          (ash ap 6)
          (ash sh 8)
          (ash 1 10)
          3))

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w64-dram (addr v)
  (dev-dma-write32 addr (logand v #xFFFFFFFF))
  (dev-dma-write32 (+ addr 4) (logand (ash v -32) #xFFFFFFFF)))
(defun r64-dram (addr)
  (logior (dev-dma-read32 addr)
          (ash (dev-dma-read32 (+ addr 4)) 32)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))

(defun a64-nop ()               #xD503201F)
(defun a64-wfi ()               #xD503207F)
(defun a64-wfe ()               #xD503205F)
(defun a64-sev ()               #xD503209F)
(defun a64-clrex ()             #xD5033F5F)
(defun a64-dsb-sy ()            #xD5033F9F)
(defun a64-isb ()               #xD5033FDF)
(defun a64-eret ()              #xD69F03E0)
(defun a64-br (rn)              (logior #xD61F0000 (ash rn 5)))
(defun a64-b (off-words)        (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-cbz-w (rt off-words) (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-words)(logior #x35000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cmp-w-imm (rn imm)   (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b-ne (off-words)     (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-x-imm (rd rn imm)(logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-movz-x (rd imm hw)   (logior #xD2800000 (ash hw 21) (ash (logand imm #xFFFF) 5) rd))
(defun a64-movk-x (rd imm hw)   (logior #xF2800000 (ash hw 21) (ash (logand imm #xFFFF) 5) rd))
(defun a64-mov-w-imm (rd imm)   (logior #x52800000 (ash (logand imm #xFFFF) 5) rd))
(defun a64-mov-x-sp (rd)        (logior #x91000000 (ash 31 5) rd))
(defun a64-mov-sp-x (rn)        (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn imm)    (logior #xB9400000 (ash (floor imm 4) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn imm)    (logior #xB9000000 (ash (floor imm 4) 10) (ash rn 5) rt))
(defun a64-ldr-x (rt rn imm)    (logior #xF9400000 (ash (floor imm 8) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn imm)    (logior #xF9000000 (ash (floor imm 8) 10) (ash rn 5) rt))
(defun a64-ldxr-w (rt rn)       (logior #x885F7C00 (ash rn 5) rt))
(defun a64-stxr-w (rs rt rn)    (logior #x88007C00 (ash rs 16) (ash rn 5) rt))
(defun a64-msr-imm-spsel (v)    (logior #xD50040BF (ash (logand v 1) 8)))
(defun a64-sysreg-enc (op0 op1 crn crm op2)
  (logior (ash op0 19) (ash op1 16) (ash crn 12) (ash crm 8) (ash op2 5)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (a64-sysreg-enc op0 op1 crn crm op2) rt))
(defun a64-mrs (rt op0 op1 crn crm op2)
  (logior #xD5200000 (a64-sysreg-enc op0 op1 crn crm op2) rt))

;; SYS AT / DC / IC helpers
(defun a64-at-s1e1r (rt)  (logior #xD5087800 rt))
(defun a64-at-s1e0r (rt)  (logior #xD5087840 rt))
(defun a64-at-s1e0w (rt)  (logior #xD5087860 rt))
(defun a64-dc-zva (rt)    (logior #xD50B7420 rt))
(defun a64-dc-cvac (rt)   (logior #xD50B7A20 rt))
(defun a64-dc-civac (rt)  (logior #xD50B7E20 rt))
(defun a64-dc-ivac (rt)   (logior #xD5087620 rt))
(defun a64-ic-ivau (rt)   (logior #xD50B7520 rt))
(defun a64-ic-iallu ()    #xD508751F)

(defun emit-mov64 (rd val)
  (let ((lo0 (logand val #xFFFF))
        (lo1 (logand (ash val -16) #xFFFF))
        (hi0 (logand (ash val -32) #xFFFF))
        (hi1 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz-x rd lo0 0))
    (when (/= lo1 0) (emit (a64-movk-x rd lo1 1)))
    (when (/= hi0 0) (emit (a64-movk-x rd hi0 2)))
    (when (/= hi1 0) (emit (a64-movk-x rd hi1 3)))))

;; EL3 -> NS EL1h trampoline (always sets HCR_EL2.RW = 1!)
(defun emit-el3-to-el1h (base-pa entry-pa sp-pa)
  (setq *cursor* base-pa)
  (emit-mov64 0 #x00000401)                 ; SCR_EL3 = RW (bit 10) | NS (bit 0)
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-mov64 0 #x80000000)                 ; HCR_EL2.RW = 1 (AArch64 EL1)
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-mov64 0 sp-pa)                      ; SP_EL1
  (emit (a64-msr 3 4 4 1 0 0))
  (emit-mov64 0 entry-pa)                   ; ELR_EL3
  (emit (a64-msr 3 6 4 0 1 0))
  (emit-mov64 0 #x3C5)                      ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; --- Build page tables -----------------------------------------------------
(defun build-page-tables ()
  (dotimes (i 1024)
    (dev-dma-write32 (+ +pt-l1+ (* 4 i)) 0)
    (dev-dma-write32 (+ +pt-l2+ (* 4 i)) 0)
    (dev-dma-write32 (+ +pt-l3+ (* 4 i)) 0))
  ;; L1[2]: 1 GiB EL1-only identity DRAM block (required for MMU-on trampoline
  ;; and shared by TTBR1_EL1 for high-VA kernel at +kva-off+ + DRAM!)
  (w64-dram (+ +pt-l1+ (* 2 8)) (pte-block-el1 #x80000000))
  ;; L1[0] -> L2[0] (0x00000000..0x001FFFFF) -> L3[256..260] (VA 0x00100000..0x00104FFF)
  (w64-dram (+ +pt-l1+ (* 0 8)) (pte-table +pt-l2+))
  (w64-dram (+ +pt-l2+ (* 0 8)) (pte-table +pt-l3+))
  ;; L3 entries for 0x00100000..0x00104000 (indices 256..260)
  (w64-dram (+ +pt-l3+ (* 256 8)) (pte-l3 +pa-u-rw+   0 1 3)) ; EL0/EL1 RW Normal WB-WA IS
  (w64-dram (+ +pt-l3+ (* 257 8)) (pte-l3 +pa-u-ro+   0 3 3)) ; EL0/EL1 RO Normal WB-WA IS
  (w64-dram (+ +pt-l3+ (* 258 8)) (pte-l3 +pa-k-only+ 0 0 3)) ; EL1-only RW Normal WB-WA IS
  (w64-dram (+ +pt-l3+ (* 259 8)) (pte-l3 +pa-dev+    1 0 0)) ; EL1-only RW Device-nGnRE OSH/NS
  (w64-dram (+ +pt-l3+ (* 260 8)) 0))                         ; Unmapped

;; --- Build EL1h exception vector table (VBAR_EL1+0x200 same-EL SPx sync) ---
(defun build-vbar ()
  (setq *cursor* (+ +vbar-pa+ #x200))
  (emit-mov64 20 +shared-va+)
  (emit (a64-mrs 21 3 0 5 2 0))             ; ESR_EL1
  (emit (a64-mrs 22 3 0 6 0 0))             ; FAR_EL1
  (emit (a64-str-w 21 20 +mb-zva-esr+))
  (emit (a64-str-x 22 20 +mb-zva-far+))
  (emit (a64-ldr-w 23 20 +mb-zva-cnt+))
  (emit (a64-add-x-imm 23 23 1))
  (emit (a64-str-w 23 20 +mb-zva-cnt+))
  ;; Advance ELR_EL1 += 4 to skip faulting DC ZVA on Device page
  (emit (a64-mrs 24 3 0 4 0 1))
  (emit (a64-add-x-imm 24 24 4))
  (emit (a64-msr 3 0 4 0 1 24))
  (emit (a64-isb))
  (emit (a64-eret)))

;; --- Core 0 NS EL1h code ---------------------------------------------------
(defun build-core0-el1 ()
  (setq *cursor* +c0-el1-pa+)
  ;; Enable Stage-1 MMU (TTBR0_EL1 + TTBR1_EL1 both +pt-l1+, ASID 0)
  (emit-mov64 0 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 0))             ; MAIR_EL1
  (emit-mov64 0 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 0))              ; TCR_EL1
  (emit-mov64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 0))              ; TTBR0_EL1
  (emit (a64-msr 3 0 2 0 1 0))              ; TTBR1_EL1
  (emit-mov64 0 +vbar-va+)
  (emit (a64-msr 3 0 12 0 0 0))             ; VBAR_EL1
  (emit (a64-isb))
  (emit-mov64 0 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 0))              ; SCTLR_EL1
  (emit (a64-isb))
  ;; Jump to high VA (mov64 emits 4 words for 64-bit high VA + 1 br word = 20 bytes)
  (let* ((hi-off (+ (- *cursor* +c0-el1-pa+) 20))
         (hi-va (+ +c0-el1-va+ hi-off)))
    (emit-mov64 0 hi-va)
    (emit (a64-br 0)))
  (emit-mov64 0 +sp0-va+)
  (emit (a64-mov-sp-x 0))
  (emit-mov64 19 +shared-va+)

  ;; 1. AT S1E1R/W & AT S1E0R/W tests -> PAR_EL1
  (emit-mov64 1 (+ +va-u-rw+ #x123))
  (emit (a64-at-s1e1r 1))
  (emit (a64-mrs 2 3 0 7 4 0))              ; PAR_EL1
  (emit (a64-str-x 2 19 +mb-par-e1r-rw+))

  (emit-mov64 1 +va-u-ro+)
  (emit (a64-at-s1e0r 1))
  (emit (a64-mrs 2 3 0 7 4 0))
  (emit (a64-str-x 2 19 +mb-par-e0r-ro+))

  (emit-mov64 1 +va-u-ro+)
  (emit (a64-at-s1e0w 1))
  (emit (a64-mrs 2 3 0 7 4 0))
  (emit (a64-str-x 2 19 +mb-par-e0w-ro+))

  (emit-mov64 1 +va-k-only+)
  (emit (a64-at-s1e0r 1))
  (emit (a64-mrs 2 3 0 7 4 0))
  (emit (a64-str-x 2 19 +mb-par-e0r-ko+))

  (emit-mov64 1 +va-k-only+)
  (emit (a64-at-s1e1r 1))
  (emit (a64-mrs 2 3 0 7 4 0))
  (emit (a64-str-x 2 19 +mb-par-e1r-ko+))

  (emit-mov64 1 +va-unmap+)
  (emit (a64-at-s1e1r 1))
  (emit (a64-mrs 2 3 0 7 4 0))
  (emit (a64-str-x 2 19 +mb-par-e1r-unm+))

  (emit-mov64 1 +va-dev+)
  (emit (a64-at-s1e1r 1))
  (emit (a64-mrs 2 3 0 7 4 0))
  (emit (a64-str-x 2 19 +mb-par-e1r-dev+))

  ;; 2. DCZID_EL0 + DC ZVA + cache maintenance + Device DC ZVA fault
  (emit (a64-mrs 2 3 3 0 0 7))              ; DCZID_EL0
  (emit (a64-str-x 2 19 +mb-dczid+))

  (emit-mov64 1 (+ +va-u-rw+ #x20))         ; mid-granule address in [0x00..0x3F]
  (emit (a64-dc-zva 1))
  (emit (a64-dc-cvac 1))
  (emit (a64-dc-civac 1))
  (emit (a64-dc-ivac 1))
  (emit (a64-ic-ivau 1))
  (emit (a64-ic-iallu))
  (emit (a64-dsb-sy))
  (emit (a64-isb))

  ;; DC ZVA on Device page -> traps EC=0x25 DFSC=0x21 Alignment fault
  (emit-mov64 1 +va-dev+)
  (emit (a64-dc-zva 1))

  ;; 3. Cross-core LDXR/STXR exclusive monitor snoop + CLREX + WFE/SEV
  (emit-mov64 18 (+ +kva-off+ +excl-pa+))

  ;; Phase A: same-granule store from Core 1 clears Core 0 reservation
  (emit (a64-ldxr-w 3 18))
  (emit (a64-mov-w-imm 4 1))
  (emit (a64-str-w 4 19 +mb-c0-held+))
  (emit (a64-dsb-sy))
  (emit (a64-sev))
  ;; Wait loop: check flag BEFORE WFE
  (let ((loop-a *cursor*))
    (emit (a64-ldr-w 5 19 +mb-c1-wrote+))
    (emit (a64-cmp-w-imm 5 1))
    (emit (a64-b-ne 2))
    (emit (a64-b 3))
    (emit (a64-wfe))
    (emit (a64-b (floor (- loop-a *cursor*) 4))))
  (emit-mov64 6 +c0-win-val+)
  (emit (a64-stxr-w 7 6 18))                ; expect 7 == 1 (cleared by Core 1)
  (emit (a64-str-w 7 19 +mb-stxr-same+))

  ;; Phase B: different-granule store from Core 1 preserves Core 0 reservation
  (emit (a64-ldxr-w 3 18))
  (emit (a64-mov-w-imm 4 2))
  (emit (a64-str-w 4 19 +mb-c0-held+))
  (emit (a64-dsb-sy))
  (emit (a64-sev))
  (let ((loop-b *cursor*))
    (emit (a64-ldr-w 5 19 +mb-c1-wrote+))
    (emit (a64-cmp-w-imm 5 2))
    (emit (a64-b-ne 2))
    (emit (a64-b 3))
    (emit (a64-wfe))
    (emit (a64-b (floor (- loop-b *cursor*) 4))))
  (emit-mov64 6 +c0-win-val+)
  (emit (a64-stxr-w 7 6 18))                ; expect 7 == 0 (preserved)
  (emit (a64-str-w 7 19 +mb-stxr-diff+))

  ;; Phase C: CLREX clears local monitor
  (emit (a64-ldxr-w 3 18))
  (emit (a64-clrex))
  (emit-mov64 6 +c0-win-val+)
  (emit (a64-stxr-w 7 6 18))                ; expect 7 == 1 (cleared by CLREX)
  (emit (a64-str-w 7 19 +mb-stxr-clrex+))

  ;; Phase D: Wake Core 1 from WFE with SEV
  (let ((loop-d1 *cursor*))
    (emit (a64-ldr-w 5 19 +mb-c1-wfe-rdy+))
    (emit (a64-cbnz-w 5 3))
    (emit (a64-wfe))
    (emit (a64-b (floor (- loop-d1 *cursor*) 4))))
  (dotimes (i 8) (emit (a64-nop)))
  (emit (a64-mov-w-imm 4 1))
  (emit (a64-str-w 4 19 +mb-sev-go+))
  (emit (a64-dsb-sy))
  (emit (a64-sev))
  (let ((loop-d2 *cursor*))
    (emit (a64-ldr-w 5 19 +mb-c1-woke+))
    (emit (a64-cbnz-w 5 3))
    (emit (a64-wfe))
    (emit (a64-b (floor (- loop-d2 *cursor*) 4))))

  ;; Done!
  (emit-mov64 8 +done-sentinel+)
  (emit (a64-str-w 8 19 +mb-done+))
  (emit (a64-dsb-sy))
  (emit (a64-wfi))
  (emit (a64-b -1)))

;; --- Core 1 NS EL1h code (runs with MMU off on identity DRAM PA) -----------
(defun build-core1-el1 ()
  (setq *cursor* +c1-el1-pa+)
  (emit-mov64 19 +shared-pa+)
  (emit-mov64 18 +excl-pa+)

  ;; Wait for Phase A (MB_C0_HELD == 1), check before WFE
  (let ((la *cursor*))
    (emit (a64-ldr-w 5 19 +mb-c0-held+))
    (emit (a64-cmp-w-imm 5 1))
    (emit (a64-b-ne 2))
    (emit (a64-b 3))
    (emit (a64-wfe))
    (emit (a64-b (floor (- la *cursor*) 4))))
  ;; Write to SAME 64-byte granule (+0x10)
  (emit-mov64 6 +c1-same-val+)
  (emit (a64-str-w 6 18 #x10))
  (emit (a64-mov-w-imm 4 1))
  (emit (a64-str-w 4 19 +mb-c1-wrote+))
  (emit (a64-dsb-sy))
  (emit (a64-sev))

  ;; Wait for Phase B (MB_C0_HELD == 2), check before WFE
  (let ((lb *cursor*))
    (emit (a64-ldr-w 5 19 +mb-c0-held+))
    (emit (a64-cmp-w-imm 5 2))
    (emit (a64-b-ne 2))
    (emit (a64-b 3))
    (emit (a64-wfe))
    (emit (a64-b (floor (- lb *cursor*) 4))))
  ;; Write to DIFFERENT 64-byte granule (+0x40)
  (emit-mov64 6 +c1-diff-val+)
  (emit (a64-str-w 6 18 #x40))
  (emit (a64-mov-w-imm 4 2))
  (emit (a64-str-w 4 19 +mb-c1-wrote+))
  (emit (a64-dsb-sy))
  (emit (a64-sev))

  ;; Phase D: signal ready, wait in WFE for Core 0's SEV
  (emit (a64-mov-w-imm 4 1))
  (emit (a64-str-w 4 19 +mb-c1-wfe-rdy+))
  (emit (a64-dsb-sy))
  (emit (a64-sev))
  (let ((ld *cursor*))
    (emit (a64-ldr-w 5 19 +mb-sev-go+))
    (emit (a64-cbnz-w 5 3))
    (emit (a64-wfe))
    (emit (a64-b (floor (- ld *cursor*) 4))))
  (emit (a64-mov-w-imm 4 1))
  (emit (a64-str-w 4 19 +mb-c1-woke+))
  (emit (a64-dsb-sy))
  (emit (a64-sev))
  (emit (a64-wfi))
  (emit (a64-b -1)))

;; --- Test runner -----------------------------------------------------------
(defun check (name got want)
  (if (equal got want)
      (format t "ok ~a~%" name)
      (progn
        (format t "FAIL ~a: got ~s want ~s~%" name got want)
        (error "test failed"))))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  ;; Zero shared mailbox and test pages
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared-pa+ (* 4 i)) 0)
    (dev-dma-write32 (+ +excl-pa+ (* 4 i)) 0))
  (dotimes (i 32)
    (dev-dma-write32 (+ +pa-u-rw+ (* 4 i)) +fill-word+))
  (dev-dma-write32 +excl-pa+ +excl-init+)

  (build-page-tables)
  (build-vbar)
  (build-core0-el1)
  (build-core1-el1)
  (emit-el3-to-el1h +tzram+ +c0-el1-pa+ +sp0-pa+)
  (emit-el3-to-el1h (+ +tzram+ #x100) +c1-el1-pa+ +sp1-pa+)

  ;; Power Core 0 partitions (CRAIL=0, C0NC=15, CE0=14) and release Core 0 at EL3
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)     ; FLOW_CTLR_RAM_REPAIR
  (w32-mmio (+ +sb+ #x230) +tzram+) ; SB_AA64_RESET_LOW
  (w32-mmio (+ +sb+ #x234) 0)       ; SB_AA64_RESET_HIGH
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Step once so Core 0 latches RVBAR = +tzram+ before updating SB_AA64_RESET_LOW for Core 1
  (ccplex-step)

  ;; Power Core 1 partition (CE1=9) and release Core 1 at TZRAM+0x100
  (w32-mmio (+ +pmc+ #x30) (logior #x100 9))
  (w32-mmio (+ +sb+ #x230) (+ +tzram+ #x100))
  (w32-mmio (+ +car+ #x454) (logior 2 (ash 1 17) (ash 1 29)))

  (let ((steps 0))
    (loop while (and (< steps 4000)
                     (/= (dev-dma-read32 (+ +shared-pa+ +mb-done+)) +done-sentinel+))
          do (ccplex-step)
             (incf steps)))

  ;; PAR_EL1 helper checks: normal translated = Attr<<56 | PA | 0x800 | NS<<9 | SH<<7
  (let ((par-e1r-rw  (r64-dram (+ +shared-pa+ +mb-par-e1r-rw+)))
        (par-e0r-ro  (r64-dram (+ +shared-pa+ +mb-par-e0r-ro+)))
        (par-e0w-ro  (r64-dram (+ +shared-pa+ +mb-par-e0w-ro+)))
        (par-e0r-ko  (r64-dram (+ +shared-pa+ +mb-par-e0r-ko+)))
        (par-e1r-ko  (r64-dram (+ +shared-pa+ +mb-par-e1r-ko+)))
        (par-e1r-unm (r64-dram (+ +shared-pa+ +mb-par-e1r-unm+)))
        (par-e1r-dev (r64-dram (+ +shared-pa+ +mb-par-e1r-dev+))))
    (check "AT S1E1R on EL0/EL1 RW Normal WB-WA page sets PAR_EL1 PA/NS/SH/Attr"
           par-e1r-rw
           (logior (ash #xFF 56) +pa-u-rw+ #x800 (ash 1 9) (ash 3 7)))
    (check "AT S1E0R on EL0/EL1 RO Normal WB-WA page succeeds"
           par-e0r-ro
           (logior (ash #xFF 56) +pa-u-ro+ #x800 (ash 1 9) (ash 3 7)))
    (check "AT S1E0W on EL0/EL1 RO page reports F=1 L3 Permission fault (0x0F)"
           (list (logand par-e0w-ro 1) (logand (ash par-e0w-ro -1) #x3F) (logand (ash par-e0w-ro -11) 1))
           (list 1 #x0F 1))
    (check "AT S1E0R on EL1-only page reports F=1 L3 Permission fault (0x0F)"
           (list (logand par-e0r-ko 1) (logand (ash par-e0r-ko -1) #x3F))
           (list 1 #x0F))
    (check "AT S1E1R on EL1-only page succeeds"
           (logand par-e1r-ko #xFFFFFFFFF000)
           +pa-k-only+)
    (check "AT S1E1R on unmapped L3 entry reports F=1 L3 Translation fault (0x07)"
           (list (logand par-e1r-unm 1) (logand (ash par-e1r-unm -1) #x3F))
           (list 1 #x07))
    (check "AT S1E1R on Device-nGnRE page reports Attr=0x04"
           (list (logand par-e1r-dev #xFFFFFFFFF000) (ash par-e1r-dev -56))
           (list +pa-dev+ #x04)))

  (check "DCZID_EL0 reports 64-byte block (4) and DZP=0"
         (r64-dram (+ +shared-pa+ +mb-dczid+))
         4)
  (check "DC ZVA zeroes only the target 64-byte granule [0x00..0x3F]"
         (let ((zero-ok t) (keep-ok t))
           (dotimes (i 16)
             (when (/= (dev-dma-read32 (+ +pa-u-rw+ (* 4 i))) 0) (setq zero-ok nil)))
           (dotimes (i 16)
             (when (/= (dev-dma-read32 (+ +pa-u-rw+ #x40 (* 4 i))) +fill-word+) (setq keep-ok nil)))
           (list zero-ok keep-ok))
         (list t t))
  (check "DC ZVA on Device page traps EC=0x25 DFSC=0x21 Alignment fault WnR=1"
         (let ((esr (dev-dma-read32 (+ +shared-pa+ +mb-zva-esr+))))
           (list (ash esr -26)
                 (logand esr #x3F)
                 (logand (ash esr -6) 1)
                 (dev-dma-read32 (+ +shared-pa+ +mb-zva-cnt+))
                 (r64-dram (+ +shared-pa+ +mb-zva-far+))))
         (list #x25 #x21 1 1 +va-dev+))
  (check "cross-core LDXR/STXR same-granule snoop fails, diff-granule succeeds, CLREX fails"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-stxr-same+))
               (dev-dma-read32 (+ +shared-pa+ +mb-stxr-diff+))
               (dev-dma-read32 (+ +shared-pa+ +mb-stxr-clrex+))
               (dev-dma-read32 +excl-pa+)
               (dev-dma-read32 (+ +excl-pa+ #x10))
               (dev-dma-read32 (+ +excl-pa+ #x40)))
         (list 1 0 1 +c0-win-val+ +c1-same-val+ +c1-diff-val+))
  (check "Core 1 woke from WFE on Core 0 SEV and completion sentinel set"
         (list (dev-dma-read32 (+ +shared-pa+ +mb-c1-woke+))
               (dev-dma-read32 (+ +shared-pa+ +mb-done+)))
         (list 1 +done-sentinel+))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_at_dczva_excl_wfe: all passed~%"))

(run-test)
