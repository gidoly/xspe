;;;; ccplex_ttbr1_epd_tbi_split.lisp - Slice 111 AArch64 Stage-1 MMU split
;;;; TTBR0_EL1 / TTBR1_EL1 distinct PA mapping, TCR_EL1.EPD0 / EPD1 translation
;;;; walk disable faults (EC=0x25/0x21, DFSC/IFSC=0x04) with clean ERET retry
;;;; recovery, non-canonical VA faults, and TCR_EL1.TBI0 / TBI1 tagged pointers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-ttbr1-epd-tbi-split
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-ttbr1-epd-tbi-split)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Physical DRAM layout
(defconstant +el1-entry+  #x80010000)
(defconstant +el1-high+   #x80010400)
(defconstant +el1-low+    #x80010600)
(defconstant +vbar-pa+    #x80014000)
(defconstant +sp3+        #x80018000)
(defconstant +sp1+        #x8001A000)
(defconstant +mb-pa+      #x80020000)
(defconstant +alias-off+  #x80030000)
(defconstant +stub-off+   #x80031000)
(defconstant +pt0-l1+     #x80040000)
(defconstant +pt0-l2+     #x80041000)
(defconstant +pt0-l3+     #x80042000)
(defconstant +pt1-l1+     #x80044000)
(defconstant +pt1-l2+     #x80045000)
(defconstant +pt1-l3+     #x80046000)
(defconstant +page-a-pa+  #x80050000)
(defconstant +page-b-pa+  #x80051000)
(defconstant +stub-pa+    #x80052000)

;; Virtual addresses
(defconstant +hi-base+      #xFFFFFFFF00000000)
(defconstant +va-hi-entry+  #xFFFFFFFF80010400)
(defconstant +va-hi-vbar+   #xFFFFFFFF80014000)
(defconstant +va-lo-vbar+   #x0000000080014000)
(defconstant +va-lo-alias+  #x0000000080030000)
(defconstant +va-hi-alias+  #xFFFFFFFF80030000)
(defconstant +va-lo-stub+   #x0000000080031000)
(defconstant +va-nc-low+    #x0000008000000000)
(defconstant +va-nc-high+   #xFFFFFF7F80000000)
(defconstant +va-tag-low+   #xAB00000080030000)
(defconstant +va-tag-high+  #xCDFFFFFF80030000)

;; TCR_EL1 encodings: T0SZ=25, T1SZ=25, TG0=0 (4K), TG1=2 (4K), IPS=0 (32b)
(defconstant +tcr-base+ #x0000000080190019)
(defconstant +tcr-epd0+ #x0000000080190099) ; EPD0 (bit 7) = 1
(defconstant +tcr-epd1+ #x0000000080990019) ; EPD1 (bit 23) = 1
(defconstant +tcr-tbi+  #x0000006080190019) ; TBI0 (bit 37) | TBI1 (bit 38)

;; Expected markers and mailbox layout
(defconstant +marker-a+     #x11223344)
(defconstant +marker-b+     #xAABBCCDD)
(defconstant +marker-b-new+ #x55667788)
(defconstant +stub-ret+     #x4242)
(defconstant +done-val+     #xC0111D0E)

(defconstant +mb-fault-cnt+  #x00)
(defconstant +mb-slots+      #x10) ; 5 slots x 16 bytes: [+0]=ESR(w32), [+8]=FAR(u64)
(defconstant +mb-lo-rd1+     #x60)
(defconstant +mb-hi-rd1+     #x64)
(defconstant +mb-epd0-rd+    #x68)
(defconstant +mb-epd0-ret+   #x6C)
(defconstant +mb-tbi-lo+     #x70)
(defconstant +mb-tbi-hi+     #x74)
(defconstant +mb-done+       #x78)

;; Expected ESR_EL1 values (IL=1 bit 25)
(defconstant +esr-dabt-rd-l0+ #x96000004) ; EC=0x25, IL=1, WnR=0, DFSC=0x04
(defconstant +esr-dabt-wr-l0+ #x96000044) ; EC=0x25, IL=1, WnR=1, DFSC=0x04
(defconstant +esr-iabt-l0+    #x86000004) ; EC=0x21, IL=1, IFSC=0x04

;; Page-table descriptor attributes
(defconstant +pte-table+  #x3)
(defconstant +pte-norm+   #x703) ; AF=1, SH=3 (IS), AttrIndx=0 (Normal WB), Page=1
(defconstant +pte-norm-b+ #x701) ; 2 MiB / 1 GiB block

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))
(defun w64-dma (addr v)
  (dev-dma-write32 addr (logand v #xFFFFFFFF))
  (dev-dma-write32 (+ addr 4) (logand (ash v -32) #xFFFFFFFF)))
(defun r64-dma (addr)
  (logior (dev-dma-read32 addr) (ash (dev-dma-read32 (+ addr 4)) 32)))

(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-wfi ()                #xD503207F)
(defun a64-eret ()               #xD69F03E0)
(defun a64-ret ()                #xD65F03C0)
(defun a64-blr (rn)              (logior #xD63F0000 (ash rn 5)))
(defun a64-br (rn)               (logior #xD61F0000 (ash rn 5)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-cmp-w-imm (rn imm)    (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b-lt (off-words)      (logior #x5400000B (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn imm) (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm12 (rd rn imm) (logior #x91400000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm sh) (logior #x8B000000 (ash rm 16) (ash (logand sh #x3F) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)     (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-movz (rd imm16 hw)    (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)    (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movn (rd imm16 hw)    (logior #x92800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

(defun emit-imm64 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun check (name got want)
  (if (equal got want)
      (format t "ok ~A~%" name)
      (progn (format t "FAIL ~A: got ~S want ~S~%" name got want)
             (setq *exit-code* 1))))

;; --- Page tables: distinct TTBR0 (ASID 1) and TTBR1 (ASID 2) ----------------
(defun build-page-tables ()
  (dotimes (i 512)
    (w64-dma (+ +pt0-l1+ (* i 8)) 0)
    (w64-dma (+ +pt0-l2+ (* i 8)) 0)
    (w64-dma (+ +pt0-l3+ (* i 8)) 0)
    (w64-dma (+ +pt1-l1+ (* i 8)) 0)
    (w64-dma (+ +pt1-l2+ (* i 8)) 0)
    (w64-dma (+ +pt1-l3+ (* i 8)) 0))
  ;; TTBR0 L1[2] -> L2, L2[0] -> L3
  (w64-dma (+ +pt0-l1+ (* 2 8)) (logior +pt0-l2+ +pte-table+))
  (w64-dma (+ +pt0-l2+ (* 0 8)) (logior +pt0-l3+ +pte-table+))
  ;; TTBR1 L1[0x1FE] (VA 0xFFFFFFFF80000000) -> L2, L2[0] -> L3
  (w64-dma (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64-dma (+ +pt1-l2+ (* 0 8)) (logior +pt1-l3+ +pte-table+))
  ;; Map 0x80010000..0x8002FFFF (L3 indices 0x10..0x2F) in both tables
  (loop for i from #x10 to #x2F do
    (let ((pa (+ #x80000000 (* i #x1000))))
      (w64-dma (+ +pt0-l3+ (* i 8)) (logior pa +pte-norm+))
      (w64-dma (+ +pt1-l3+ (* i 8)) (logior pa +pte-norm+))))
  ;; Distinct alias at offset 0x80030000 (L3 index 0x30):
  ;;   TTBR0 low-VA  -> Page A (0x80050000)
  ;;   TTBR1 high-VA -> Page B (0x80051000)
  (w64-dma (+ +pt0-l3+ (* #x30 8)) (logior +page-a-pa+ +pte-norm+))
  (w64-dma (+ +pt1-l3+ (* #x30 8)) (logior +page-b-pa+ +pte-norm+))
  ;; Low stub VA 0x0000000080031000 -> Stub PA (0x80052000) in TTBR0 only
  (w64-dma (+ +pt0-l3+ (* #x31 8)) (logior +stub-pa+ +pte-norm+)))

;; --- Guest code generation --------------------------------------------------
(defun emit-el3-stub ()
  ;; Runs at TZRAM 0x7C010000: drop EL3 -> NS EL1h at +el1-entry+
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 #x00000401)              ; SCR_EL3: NS(0)=1, RW(10)=1
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x80000000)              ; HCR_EL2: RW(31)=1 for AArch64 NS EL1h
  (emit (a64-msr 3 4 1 1 0 0))
  (emit (a64-isb))
  (emit-imm64 0 #x3C5)                   ; SPSR_EL3: EL1h + DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 0))           ; ELR_EL3
  (emit (a64-isb))
  (emit (a64-eret)))

(defun emit-vbar-el1 ()
  ;; Vector slot +0x200 (Sync Current EL with SPx) branches to +0x800
  (emit-at (+ +vbar-pa+ #x200) (a64-b #x180)) ; (+0x800 - +0x200) / 4 = 0x180
  ;; Handler at +0x800: uses ONLY X20..X24 (never clobbers X0..X19)
  (setq *cursor* (+ +vbar-pa+ #x800))
  ;; X20 = VBAR_EL1 + 0xC000 (high-VA mailbox when VBAR is high, low-VA when low)
  (emit (a64-mrs 3 0 12 0 0 20))         ; MRS X20, VBAR_EL1
  (emit (a64-add-x-imm12 20 20 #xC))     ; ADD X20, X20, #0xC, LSL #12
  ;; Load/increment fault index (W24 = old index)
  (emit (a64-ldr-w 24 20 +mb-fault-cnt+))
  (emit (a64-add-w-imm 23 24 1))
  (emit (a64-str-w 23 20 +mb-fault-cnt+))
  ;; Record ESR_EL1 (W21) and FAR_EL1 (X22) into slot +0x10 + (old_idx << 4)
  (emit (a64-mrs 3 0 5 2 0 21))          ; MRS X21, ESR_EL1
  (emit (a64-mrs 3 0 6 0 0 22))          ; MRS X22, FAR_EL1
  (emit (a64-add-x-imm 23 20 +mb-slots+))
  (emit (a64-add-x-lsl 23 23 24 4))      ; X23 += X24 << 4
  (emit (a64-str-w 21 23 0))
  (emit (a64-str-x 22 23 8))
  ;; Restore TCR_EL1 = +tcr-base+ (clears EPD0/EPD1 for ERET retry)
  (emit-imm64 21 +tcr-base+)
  (emit (a64-msr 3 0 2 0 2 21))          ; MSR TCR_EL1, X21
  (emit (a64-isb))
  ;; For faults 0, 1, 2 (EPD0 read, EPD0 fetch, EPD1 write): retry exact insn.
  ;; For faults 3, 4 (non-canonical low/high): skip faulting LDR (ELR_EL1 += 4).
  (emit (a64-cmp-w-imm 24 3))
  (emit (a64-b-lt 4))                    ; skip 3 insns -> ERET
  (emit (a64-mrs 3 0 4 0 1 21))          ; MRS X21, ELR_EL1
  (emit (a64-add-x-imm 21 21 4))
  (emit (a64-msr 3 0 4 0 1 21))          ; MSR ELR_EL1, X21
  (emit (a64-eret)))

(defun emit-el1-tests ()
  ;; Low stub at +stub-pa+: MOV W0, #0x4242; RET
  (setq *cursor* +stub-pa+)
  (emit (a64-movz 0 +stub-ret+ 0))
  (emit (a64-ret))

  ;; Phase 1: identity PA/VA EL1 entry -> enable split TTBR0/TTBR1 MMU
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 #x00000000000000FF)     ; MAIR_EL1: idx0=Normal WB, idx1=Device
  (emit (a64-msr 3 0 10 2 0 0))
  (emit-imm64 0 (logior (ash 1 48) +pt0-l1+)) ; TTBR0_EL1 (ASID 1)
  (emit (a64-msr 3 0 2 0 0 0))
  (emit-imm64 0 (logior (ash 2 48) +pt1-l1+)) ; TTBR1_EL1 (ASID 2)
  (emit (a64-msr 3 0 2 0 1 0))
  (emit-imm64 0 +tcr-base+)              ; TCR_EL1
  (emit (a64-msr 3 0 2 0 2 0))
  (emit-imm64 0 +va-hi-vbar+)            ; VBAR_EL1 (high VA)
  (emit (a64-msr 3 0 12 0 0 0))
  (emit (a64-isb))
  (emit-imm64 0 #x1005)                  ; SCTLR_EL1: M(0)=1, C(2)=1, I(12)=1
  (emit (a64-msr 3 0 1 0 0 0))
  (emit (a64-isb))
  ;; Jump into high-VA TTBR1 code
  (emit-imm64 0 +va-hi-entry+)
  (emit (a64-br 0))

  ;; Phase 2: running in TTBR1 high-VA (+el1-high+)
  (setq *cursor* +el1-high+)
  (emit-imm64 9 (logior +hi-base+ +mb-pa+)) ; X9 = high-VA mailbox
  (emit-imm64 11 +va-lo-alias+)             ; X11 = low alias (Page A)
  (emit-imm64 12 +va-lo-stub+)              ; X12 = low stub
  (emit-imm64 14 +va-hi-alias+)             ; X14 = high alias (Page B)
  ;; Verify split TTBR0 vs TTBR1 distinct PA mappings
  (emit (a64-ldr-w 1 11 0))
  (emit (a64-str-w 1 9 +mb-lo-rd1+))
  (emit (a64-ldr-w 2 14 0))
  (emit (a64-str-w 2 9 +mb-hi-rd1+))
  ;; Fault 0: EPD0=1 -> data read from low alias -> retry succeeds
  (emit-imm64 3 +tcr-epd0+)
  (emit (a64-msr 3 0 2 0 2 3))
  (emit (a64-isb))
  (emit (a64-ldr-w 10 11 0))
  (emit (a64-str-w 10 9 +mb-epd0-rd+))
  ;; Fault 1: EPD0=1 -> instruction fetch from low stub -> retry succeeds
  (emit-imm64 3 +tcr-epd0+)
  (emit (a64-msr 3 0 2 0 2 3))
  (emit (a64-isb))
  (emit (a64-blr 12))
  (emit (a64-str-w 0 9 +mb-epd0-ret+))
  ;; Switch VBAR_EL1 to low-VA and jump to low-VA code for EPD1=1 test
  (emit-imm64 3 +va-lo-vbar+)
  (emit (a64-msr 3 0 12 0 0 3))
  (emit (a64-isb))
  (emit-imm64 3 +el1-low+)
  (emit (a64-br 3))

  ;; Phase 3: running in TTBR0 low-VA (+el1-low+)
  (setq *cursor* +el1-low+)
  (emit-imm64 9 +mb-pa+)                 ; X9 = low-VA mailbox
  (emit-imm64 13 +marker-b-new+)         ; W13 = new value for Page B
  ;; Fault 2: EPD1=1 -> data write to high alias -> retry succeeds
  (emit-imm64 3 +tcr-epd1+)
  (emit (a64-msr 3 0 2 0 2 3))
  (emit (a64-isb))
  (emit (a64-str-w 13 14 0))
  ;; Fault 3: non-canonical low VA (bit 55=0, bit 39=1)
  (emit-imm64 18 +va-nc-low+)
  (emit (a64-ldr-w 31 18 0))
  ;; Fault 4: non-canonical high VA (bit 55=1, bit 39=0)
  (emit-imm64 19 +va-nc-high+)
  (emit (a64-ldr-w 31 19 0))
  ;; Tagged pointers with TBI0=1 & TBI1=1
  (emit-imm64 3 +tcr-tbi+)
  (emit (a64-msr 3 0 2 0 2 3))
  (emit (a64-isb))
  (emit-imm64 15 +va-tag-low+)
  (emit (a64-ldr-w 4 15 0))
  (emit (a64-str-w 4 9 +mb-tbi-lo+))
  (emit-imm64 16 +va-tag-high+)
  (emit (a64-ldr-w 5 16 0))
  (emit (a64-str-w 5 9 +mb-tbi-hi+))
  ;; Completion sentinel
  (emit-imm64 6 +done-val+)
  (emit (a64-str-w 6 9 +mb-done+))
  (emit (a64-dsb-sy))
  (emit (a64-wfi)))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  ;; Clear mailbox and seed Page A / Page B with distinct markers
  (dotimes (i 32) (emit-at (+ +mb-pa+ (* i 4)) 0))
  (emit-at +page-a-pa+ +marker-a+)
  (emit-at +page-b-pa+ +marker-b+)
  ;; Build page tables, EL3 stub, VBAR_EL1, and EL1 test sequence
  (build-page-tables)
  (emit-el3-stub)
  (emit-vbar-el1)
  (emit-el1-tests)
  ;; Boot CCPLEX core 0 from TZRAM (EL3 -> NS EL1h)
  (w32-mmio (+ #x7000E400 #x30) (logior #x100 0))
  (w32-mmio (+ #x7000E400 #x30) (logior #x100 15))
  (w32-mmio (+ #x7000E400 #x30) (logior #x100 14))
  (w32-mmio (+ #x60007000 #x40) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ #x60006000 #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (let ((steps 0))
    (loop while (and (< steps 4000)
                     (/= (dev-dma-read32 (+ +mb-pa+ +mb-done+)) +done-val+))
          do (ccplex-step)
             (incf steps)))

  ;; Verify results
  (check "split TTBR0/TTBR1 distinct PA mappings"
         (list (dev-dma-read32 (+ +mb-pa+ +mb-lo-rd1+))
               (dev-dma-read32 (+ +mb-pa+ +mb-hi-rd1+)))
         (list +marker-a+ +marker-b+))
  (check "EPD0=1 data read fault + ERET retry recovery"
         (list (dev-dma-read32 (+ +mb-pa+ +mb-slots+ 0))
               (r64-dma (+ +mb-pa+ +mb-slots+ 8))
               (dev-dma-read32 (+ +mb-pa+ +mb-epd0-rd+)))
         (list +esr-dabt-rd-l0+ +va-lo-alias+ +marker-a+))
  (check "EPD0=1 instruction fetch fault + ERET retry recovery"
         (list (dev-dma-read32 (+ +mb-pa+ +mb-slots+ #x10))
               (r64-dma (+ +mb-pa+ +mb-slots+ #x18))
               (dev-dma-read32 (+ +mb-pa+ +mb-epd0-ret+)))
         (list +esr-iabt-l0+ +va-lo-stub+ +stub-ret+))
  (check "EPD1=1 data write fault + ERET retry isolation"
         (list (dev-dma-read32 (+ +mb-pa+ +mb-slots+ #x20))
               (r64-dma (+ +mb-pa+ +mb-slots+ #x28))
               (dev-dma-read32 +page-a-pa+)
               (dev-dma-read32 +page-b-pa+))
         (list +esr-dabt-wr-l0+ +va-hi-alias+ +marker-a+ +marker-b-new+))
  (check "non-canonical low/high VA translation faults"
         (list (dev-dma-read32 (+ +mb-pa+ +mb-slots+ #x30))
               (r64-dma (+ +mb-pa+ +mb-slots+ #x38))
               (dev-dma-read32 (+ +mb-pa+ +mb-slots+ #x40))
               (r64-dma (+ +mb-pa+ +mb-slots+ #x48)))
         (list +esr-dabt-rd-l0+ +va-nc-low+ +esr-dabt-rd-l0+ +va-nc-high+))
  (check "TBI0/TBI1 tagged pointers, fault count, done, unmapped == 0"
         (list (dev-dma-read32 (+ +mb-pa+ +mb-tbi-lo+))
               (dev-dma-read32 (+ +mb-pa+ +mb-tbi-hi+))
               (dev-dma-read32 (+ +mb-pa+ +mb-fault-cnt+))
               (dev-dma-read32 (+ +mb-pa+ +mb-done+))
               *soc-unmapped*)
         (list +marker-a+ +marker-b-new+ 5 +done-val+ 0))
  (format t "nx_ccplex_ttbr1_epd_tbi_split: all passed~%"))

(run-test)
