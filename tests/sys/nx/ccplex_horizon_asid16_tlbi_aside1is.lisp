;;;; ccplex_horizon_asid16_tlbi_aside1is.lisp - Slice 206 Horizon OS 16-bit ASIDs
;;;; (TCR_EL1.AS=1), TTBR1-selected ASID (TCR_EL1.A1=1), and TLBI ASIDE1IS
;;;; selective invalidation preserving other ASIDs and global (nG=0) entries.
;;;; Live Core 0 Secure EL3 -> NS EL1h (4 KiB split MMU, TCR_EL1.AS=1):
;;;;   Part 1 (16-bit ASID isolation): map VA 0x00400000 (nG=1) to PA-A
;;;;     (0x11110206) in table A (ASID=0x0101) and PA-B (0x22220206) in table B
;;;;     (ASID=0x0201, same low 8 bits 0x01); verify switching TTBR0_EL1 reads
;;;;     0x11110206 and 0x22220206 with zero aliasing.
;;;;   Part 2 (TLBI ASIDE1IS selective flush): in ASID=0x0101, warm TLB on
;;;;     VA 0x00400000 (nG=1, 0x11110206) and global VA 0x00401000 (nG=0,
;;;;     0x610B0206); rewrite table A L3 PTEs to PA-C (0x33330206) and decoy
;;;;     (0xDEAD0206) without writing TTBR0_EL1; TLBI ASIDE1IS for 0x0201 must
;;;;     leave 0x00400000 cached at 0x11110206; TLBI ASIDE1IS for 0x0101 must
;;;;     refresh 0x00400000 to 0x33330206 while preserving global 0x00401000 at
;;;;     0x610B0206.
;;;;   Part 3 (TCR_EL1.A1=1 TTBR1-selected ASID): set TCR_EL1.A1=1 with
;;;;     TTBR1_EL1[63:48]=0x0305 and TTBR0_EL1[63:48]=0; warm TLB on 0x00400000
;;;;     (0x33330206), rewrite PTE to PA-D (0x44440206) without writing TTBRx;
;;;;     TLBI ASIDE1IS for 0x0000 must leave it cached at 0x33330206; TLBI
;;;;     ASIDE1IS for 0x0305 must refresh it to 0x44440206.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-asid16-tlbi-aside1is
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-asid16-tlbi-aside1is)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Identity-mapped 4 KiB split MMU DRAM layout
;; Collision-free 64-entry TLB slots across all active VAs:
;;   idx  0: +va-target+   (0x00400000, nG=1)
;;   idx  1: +va-global+   (0x00401000, nG=0)
;;   idx  4: +pt-l3-lo-a+  (0x80044000, rewritten in place by EL1)
;;   idx 16: +el1-entry+   (0x80010000)
;;   idx 20: +vbar-el1-pa+ (0x80014000)
;;   idx 26: +sp1+         (0x8001A000)
;;   idx 32: +el1-mb+      (0x80020000)
(defconstant +el1-entry+    #x80010000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3+          #x80018000)
(defconstant +sp1+          #x8001A000)
(defconstant +el1-mb+       #x80020000)

(defconstant +pt-l1-a+      #x80040000)
(defconstant +pt-l2-a+      #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l2-lo-a+   #x80043000)
(defconstant +pt-l3-lo-a+   #x80044000)
(defconstant +pt-l1-b+      #x80045000)
(defconstant +pt-l2-lo-b+   #x80046000)
(defconstant +pt-l3-lo-b+   #x80047000)

(defconstant +va-target+    #x00400000)
(defconstant +va-global+    #x00401000)

(defconstant +pa-a+         #x80240000)
(defconstant +pa-b+         #x80241000)
(defconstant +pa-c+         #x80242000)
(defconstant +pa-d+         #x80243000)
(defconstant +pa-global+    #x80244000)
(defconstant +pa-decoy+     #x80245000)

;; Page-table & TCR_EL1 encodings
;; T0SZ=25, T1SZ=25, TG0=4K(0), TG1=4K(2), AS=1(bit 36), A1=1(bit 22)
(defconstant +tcr-as16+     #x0000001080190019)
(defconstant +tcr-as16-a1+  (logior +tcr-as16+ (ash 1 22)))
(defconstant +sctlr-base+   #x01005) ; M(0) | C(2) | I(12)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-g+    #x703)   ; AF=1, SH=3, AP=00 (EL1 RW), nG=0 (global)
(defconstant +pte-el1-ng+   #xF03)   ; AF=1, SH=3, AP=00 (EL1 RW), nG=1 (non-global)

;; 16-bit ASIDs (#x0101 and #x0201 share low 8 bits 0x01)
(defconstant +asid-a+       #x0101)
(defconstant +asid-b+       #x0201)
(defconstant +asid-t1+      #x0305)

;; Test payload values
(defconstant +val-a+        #x11110206)
(defconstant +val-b+        #x22220206)
(defconstant +val-c+        #x33330206)
(defconstant +val-d+        #x44440206)
(defconstant +val-global+   #x610B0206)
(defconstant +val-decoy+    #xDEAD0206)
(defconstant +done-val+     #xC0206D0E)

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb-p1-a+      #x00)
(defconstant +mb-p1-b+      #x04)
(defconstant +mb-p2-warm+   #x08)
(defconstant +mb-p2-gwarm+  #x0C)
(defconstant +mb-p2-wrong+  #x10)
(defconstant +mb-p2-hit+    #x14)
(defconstant +mb-p2-gafter+ #x18)
(defconstant +mb-p3-warm+   #x1C)
(defconstant +mb-p3-wrong+  #x20)
(defconstant +mb-p3-hit+    #x24)
(defconstant +mb-done+      #x28)
(defconstant +mb-unexp-cnt+ #x30)
(defconstant +mb-unexp-esr+ #x34)

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))
(defun w64-dma (addr v)
  (dev-dma-write32 addr (logand v #xFFFFFFFF))
  (dev-dma-write32 (+ addr 4) (logand (ash v -32) #xFFFFFFFF)))

(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-tlbi-aside1is (rt)    (logior #xD5088340 rt)) ; SYS #0, C8, C3, #2, Xt
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)     (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-movz (rd imm16 hw)    (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)    (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

(defun emit-imm64 (rd val)
  (let ((w0 (logand val #xFFFF))
        (w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd w0 0))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

;; Build 4 KiB L1 -> L2 -> L3 tables A and B
(defun build-page-tables ()
  (dotimes (i 512)
    (w64-dma (+ +pt-l1-a+ (* i 8)) 0)
    (w64-dma (+ +pt-l2-a+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el1+ (* i 8)) 0)
    (w64-dma (+ +pt-l2-lo-a+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-lo-a+ (* i 8)) 0)
    (w64-dma (+ +pt-l1-b+ (* i 8)) 0)
    (w64-dma (+ +pt-l2-lo-b+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-lo-b+ (* i 8)) 0))
  ;; Shared EL1 identity mapping: L1[2] -> L2_a[0] -> L3_el1
  (w64-dma (+ +pt-l1-a+ (* 2 8)) (logior +pt-l2-a+ +pte-table+))
  (w64-dma (+ +pt-l1-b+ (* 2 8)) (logior +pt-l2-a+ +pte-table+))
  (w64-dma (+ +pt-l2-a+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  ;; Map EL1 code, VBAR, stack, mailbox, and +pt-l3-lo-a+ (idx 68) as global EL1 RW
  (dolist (idx '(16 20 26 32 68))
    (let ((pa (+ #x80000000 (* idx #x1000))))
      (w64-dma (+ +pt-l3-el1+ (* idx 8)) (logior pa +pte-el1-g+))))
  ;; Table A low VA: 0x00400000 -> PA-A (nG=1), 0x00401000 -> PA-global (nG=0)
  (w64-dma (+ +pt-l1-a+ (* 0 8)) (logior +pt-l2-lo-a+ +pte-table+))
  (w64-dma (+ +pt-l2-lo-a+ (* 2 8)) (logior +pt-l3-lo-a+ +pte-table+))
  (w64-dma (+ +pt-l3-lo-a+ (* 0 8)) (logior +pa-a+ +pte-el1-ng+))
  (w64-dma (+ +pt-l3-lo-a+ (* 1 8)) (logior +pa-global+ +pte-el1-g+))
  ;; Table B low VA: 0x00400000 -> PA-B (nG=1)
  (w64-dma (+ +pt-l1-b+ (* 0 8)) (logior +pt-l2-lo-b+ +pte-table+))
  (w64-dma (+ +pt-l2-lo-b+ (* 2 8)) (logior +pt-l3-lo-b+ +pte-table+))
  (w64-dma (+ +pt-l3-lo-b+ (* 0 8)) (logior +pa-b+ +pte-el1-ng+)))

;; Minimal VBAR_EL1 to catch and record any unexpected fault
(defun emit-vbar-el1 ()
  (dotimes (i 1024)
    (emit-at (+ +vbar-el1-pa+ (* i 4)) 0))
  (emit-at (+ +vbar-el1-pa+ #x200) (a64-b (ash (- #x800 #x200) -2)))
  (setq *cursor* (+ +vbar-el1-pa+ #x800))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-ldr-w 17 16 +mb-unexp-cnt+))
  (emit (a64-add-w-imm 17 17 1))
  (emit (a64-str-w 17 16 +mb-unexp-cnt+))
  (emit (a64-mrs 3 0 5 2 0 18)) ; ESR_EL1
  (emit (a64-str-w 18 16 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Secure EL3 stub -> NS EL1h
(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 #x80000000)      ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 #x501)           ; SCR_EL3: NS=1 | SMD=1 | RW=1
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C5)           ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; NS EL1h main test sequence
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0)) ; VBAR_EL1
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0)) ; MAIR_EL1 (attr0 = normal)
  (emit-imm64 0 +tcr-as16+)
  (emit (a64-msr 3 0 2 0 2 0))  ; TCR_EL1 (AS=1, A1=0)
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 2 0 1 0))  ; TTBR1_EL1 = 0
  (emit-imm64 0 (logior (ash +asid-a+ 48) +pt-l1-a+))
  (emit (a64-msr 3 0 2 0 0 0))  ; TTBR0_EL1 (ASID=0x0101, table A)
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-base+)
  (emit (a64-msr 3 0 1 0 0 0))  ; SCTLR_EL1 (enable MMU)
  (emit (a64-isb))

  ;; Base registers: X19 = +el1-mb+, X20 = +pt-l3-lo-a+, X21 = +va-target+, X22 = +va-global+
  (emit-imm64 19 +el1-mb+)
  (emit-imm64 20 +pt-l3-lo-a+)
  (emit-imm64 21 +va-target+)
  (emit-imm64 22 +va-global+)

  ;; --- Part 1: 16-bit ASID isolation (0x0101 vs 0x0201) ---
  (emit (a64-ldr-w 1 21 0))
  (emit (a64-str-w 1 19 +mb-p1-a+))
  (emit-imm64 0 (logior (ash +asid-b+ 48) +pt-l1-b+))
  (emit (a64-msr 3 0 2 0 0 0))  ; TTBR0_EL1 (ASID=0x0201, table B)
  (emit (a64-isb))
  (emit (a64-ldr-w 1 21 0))
  (emit (a64-str-w 1 19 +mb-p1-b+))

  ;; --- Part 2: TLBI ASIDE1IS selective flush ---
  (emit-imm64 0 (logior (ash +asid-a+ 48) +pt-l1-a+))
  (emit (a64-msr 3 0 2 0 0 0))  ; TTBR0_EL1 (ASID=0x0101, table A)
  (emit (a64-isb))
  ;; Warm TLB on target (nG=1) and global (nG=0)
  (emit (a64-ldr-w 1 21 0))
  (emit (a64-str-w 1 19 +mb-p2-warm+))
  (emit (a64-ldr-w 1 22 0))
  (emit (a64-str-w 1 19 +mb-p2-gwarm+))
  ;; Rewrite L3 PTEs in place WITHOUT writing TTBR0_EL1
  (emit-imm64 2 (logior +pa-c+ +pte-el1-ng+))
  (emit (a64-str-x 2 20 0))
  (emit-imm64 2 (logior +pa-decoy+ +pte-el1-g+))
  (emit (a64-str-x 2 20 8))
  (emit (a64-dsb-sy))
  ;; Wrong ASID 0x0201 (same low 8 bits 0x01!) must NOT flush 0x0101
  (emit-imm64 3 (ash +asid-b+ 48))
  (emit (a64-tlbi-aside1is 3))
  (emit (a64-dsb-sy))
  (emit (a64-isb))
  (emit (a64-ldr-w 1 21 0))
  (emit (a64-str-w 1 19 +mb-p2-wrong+))
  ;; Matching ASID 0x0101 flushes nG=1 target but preserves global nG=0
  (emit-imm64 3 (ash +asid-a+ 48))
  (emit (a64-tlbi-aside1is 3))
  (emit (a64-dsb-sy))
  (emit (a64-isb))
  (emit (a64-ldr-w 1 21 0))
  (emit (a64-str-w 1 19 +mb-p2-hit+))
  (emit (a64-ldr-w 1 22 0))
  (emit (a64-str-w 1 19 +mb-p2-gafter+))

  ;; --- Part 3: TCR_EL1.A1=1 (TTBR1-selected 16-bit ASID) ---
  (emit-imm64 0 +tcr-as16-a1+)
  (emit (a64-msr 3 0 2 0 2 0))  ; TCR_EL1 (AS=1, A1=1)
  (emit-imm64 0 (ash +asid-t1+ 48))
  (emit (a64-msr 3 0 2 0 1 0))  ; TTBR1_EL1[63:48] = 0x0305
  (emit-imm64 0 +pt-l1-a+)
  (emit (a64-msr 3 0 2 0 0 0))  ; TTBR0_EL1[63:48] = 0x0000
  (emit (a64-isb))
  ;; Warm TLB on target (now PA-C = 0x33330206 under ASID 0x0305)
  (emit (a64-ldr-w 1 21 0))
  (emit (a64-str-w 1 19 +mb-p3-warm+))
  ;; Rewrite L3 PTE to PA-D WITHOUT writing TTBRx
  (emit-imm64 2 (logior +pa-d+ +pte-el1-ng+))
  (emit (a64-str-x 2 20 0))
  (emit (a64-dsb-sy))
  ;; TLBI ASIDE1IS for TTBR0's 0x0000 must NOT flush A1=1's 0x0305
  (emit-imm64 3 0)
  (emit (a64-tlbi-aside1is 3))
  (emit (a64-dsb-sy))
  (emit (a64-isb))
  (emit (a64-ldr-w 1 21 0))
  (emit (a64-str-w 1 19 +mb-p3-wrong+))
  ;; TLBI ASIDE1IS for TTBR1's 0x0305 flushes nG=1 target -> walks PA-D
  (emit-imm64 3 (ash +asid-t1+ 48))
  (emit (a64-tlbi-aside1is 3))
  (emit (a64-dsb-sy))
  (emit (a64-isb))
  (emit (a64-ldr-w 1 21 0))
  (emit (a64-str-w 1 19 +mb-p3-hit+))

  ;; Done
  (emit (a64-dsb-sy))
  (emit-imm64 8 +done-val+)
  (emit (a64-str-w 8 19 +mb-done+))
  (emit (a64-b 0)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (w32-mmio #x700F0000 1)
  (dotimes (i 16)
    (emit-at (+ +el1-mb+ (* i 4)) 0))
  (emit-at +pa-a+ +val-a+)
  (emit-at +pa-b+ +val-b+)
  (emit-at +pa-c+ +val-c+)
  (emit-at +pa-d+ +val-d+)
  (emit-at +pa-global+ +val-global+)
  (emit-at +pa-decoy+ +val-decoy+)

  (build-page-tables)
  (emit-vbar-el1)
  (emit-el3-stub)
  (emit-el1-entry)

  ;; Release CCPLEX core 0 from TZRAM (EL3 -> NS EL1h)
  (w32-mmio (+ +pmc+ #x30) (logior #x100 0))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 15))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 14))
  (w32-mmio (+ +flow+ #x40) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0))
    (loop while (and (< steps 4000)
                     (/= (dev-dma-read32 (+ +el1-mb+ +mb-done+)) +done-val+))
          do (ccplex-step)
             (incf steps)))

  (check "Part 1 16-bit ASID isolation (0x0101 vs 0x0201)"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-p1-a+))
               (dev-dma-read32 (+ +el1-mb+ +mb-p1-b+)))
         (list +val-a+ +val-b+))
  (check "Part 2 TLBI ASIDE1IS selective flush and global nG=0 preservation"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-p2-warm+))
               (dev-dma-read32 (+ +el1-mb+ +mb-p2-gwarm+))
               (dev-dma-read32 (+ +el1-mb+ +mb-p2-wrong+))
               (dev-dma-read32 (+ +el1-mb+ +mb-p2-hit+))
               (dev-dma-read32 (+ +el1-mb+ +mb-p2-gafter+)))
         (list +val-a+ +val-global+ +val-a+ +val-c+ +val-global+))
  (check "Part 3 TCR_EL1.A1=1 TTBR1-selected ASID (0x0305 vs 0x0000)"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-p3-warm+))
               (dev-dma-read32 (+ +el1-mb+ +mb-p3-wrong+))
               (dev-dma-read32 (+ +el1-mb+ +mb-p3-hit+)))
         (list +val-c+ +val-c+ +val-d+))
  (check "Zero unexpected faults, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-unexp-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-unexp-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-done+))
               *soc-unmapped*)
         (list 0 0 +done-val+ 0))
  (format t "nx_ccplex_horizon_asid16_tlbi_aside1is: all passed~%"))

(run-test)
