;;;; ccplex_horizon_el0_cntkctl_jit_cache.lisp - Slice 196 Horizon OS EL0 timer &
;;;; cache-maintenance trap controls plus live EL0 JIT self-modifying code coherency.
;;;; Live Core 0 Secure EL3 -> NS EL1h (4 KiB split MMU, ASID=1) -> EL0t:
;;;;   1. CNTKCTL_EL1.EL0VCTEN=0 traps EL0 MRS CNTVCT_EL0 (EC=0x18); EL1h sets bit 1
;;;;      and ERETs to retry; after (soc-advance 10) CNTVCT_EL0 is non-zero and monotonic.
;;;;   2. SCTLR_EL1.UCT=0, DZE=0, UCI=0 trap EL0 MRS CTR_EL0, DC ZVA, and DC CVAU
;;;;      (EC=0x18); EL1h enables each control bit and ERETs to retry cleanly;
;;;;      DC ZVA zeroes 64 bytes; IC IVAU succeeds without trapping once UCI=1.
;;;;   3. Live EL0 JIT SMC: patch writable+executable page (MOVZ W0, #0x196; RET ->
;;;;      MOVZ W0, #0x596; RET), execute DC CVAU + DSB ISH + IC IVAU + DSB ISH + ISB,
;;;;      and invoke twice via BLR verifying 0x196 then 0x596.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-el0-cntkctl-jit-cache
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-el0-cntkctl-jit-cache)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; L2[0] -> L3 EL1 table (0x80000000..0x801FFFFF): EL1 RWX, EL0 no access
(defconstant +el1-entry+    #x80010000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3+          #x80018000)
(defconstant +sp1+          #x8001A000)
(defconstant +el1-mb+       #x80020000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l3-el0+    #x80043000)

;; L2[1] -> L3 EL0 table (0x80200000..0x803FFFFF): EL0 RWX, EL1 RW (non-exec)
(defconstant +el0-entry+    #x80200000)
(defconstant +sp0+          #x80210000)
(defconstant +el0-mb+       #x80220000)
(defconstant +zva-buf+      #x80230000)
(defconstant +jit-buf+      #x80231000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-val+      #x0000000080190019)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703) ; 4 KiB page, AP[2:1]=00 (EL1 RW), AF=1, SH=3, Attr=0
(defconstant +pte-el0-attr+ #x743) ; 4 KiB page, AP[2:1]=01 (EL0 RW), AF=1, SH=3, Attr=0
(defconstant +asid-1+       1)

;; SCTLR_EL1 initial: M(0) | C(2) | I(12), with DZE(14)=0, UCT(15)=0, UCI(26)=0
(defconstant +sctlr-base+ #x1005)
(defconstant +bit-dze+    (ash 1 14))
(defconstant +bit-uct+    (ash 1 15))
(defconstant +bit-uci+    (ash 1 26))

;; Expected constants
(defconstant +a57-ctr+      #x8444C004)
(defconstant +sentinel+     #xDEADBEEF)
(defconstant +jit-val-1+    #x196)
(defconstant +jit-val-2+    #x596)
(defconstant +done-val+     #xC0196D0E)

;; Expected ESR_EL1 values (EC=0x18 << 26 | IL=1 << 25 = #x62000000)
(defconstant +esr-cntvct+  (logior #x62000000 (ash 3 20) (ash 2 17) (ash 3 14) (ash 14 10) (ash 0 5) (ash 0 1) 1))
(defconstant +esr-ctr+     (logior #x62000000 (ash 3 20) (ash 1 17) (ash 3 14) (ash 0 10)  (ash 1 5) (ash 0 1) 1))
(defconstant +esr-dczva+   (logior #x62000000 (ash 1 20) (ash 1 17) (ash 3 14) (ash 7 10)  (ash 2 5) (ash 4 1) 0))
(defconstant +esr-dccvau+  (logior #x62000000 (ash 1 20) (ash 1 17) (ash 3 14) (ash 7 10)  (ash 2 5) (ash 11 1) 0))

;; EL1 mailbox layout (+el1-mb+)
(defconstant +mb1-fault-cnt+  #x00)
(defconstant +mb1-unexpected+ #x04)
(defconstant +mb1-slots+      #x10) ; 4 x 4-byte ESR_EL1 words

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-stage+   #x00)
(defconstant +mb0-go+      #x04)
(defconstant +mb0-vct0+    #x08) ; u64
(defconstant +mb0-vct1+    #x10) ; u64
(defconstant +mb0-ctr+     #x18) ; u32
(defconstant +mb0-jit1+    #x1C) ; u32
(defconstant +mb0-jit2+    #x20) ; u32
(defconstant +mb0-done+    #x24) ; u32

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))
(defun w64-dma (addr v)
  (dev-dma-write32 addr (logand v #xFFFFFFFF))
  (dev-dma-write32 (+ addr 4) (logand (ash v -32) #xFFFFFFFF)))
(defun r64-dma (addr)
  (logior (dev-dma-read32 addr)
          (ash (dev-dma-read32 (+ addr 4)) 32)))

(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-dsb-sy ()              #xD5033F9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-ret ()                 #xD65F03C0)
(defun a64-blr (rn)               (logior #xD63F0000 (ash rn 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-cbz-w (rt off-words)   (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm)  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-ldr-w (rt rn off)      (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)      (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)      (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-str-w-reg-lsl2 (rt rn rm) (logior #xB8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-movz-w (rd imm16)      (logior #x52800000 (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-sys (op1 crn crm op2 rt)
  (logior #xD5080000 (ash (logand op1 7) 16) (ash (logand crn 15) 12)
          (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

(defun emit-imm64 (rd val)
  (let ((w0 (logand val #xFFFF))
        (w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd w0 0))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

;; 4 KiB L1 -> L2 -> L3 split page tables
(defun build-page-tables ()
  (dotimes (i 512)
    (w64-dma (+ +pt-l1+ (* i 8)) 0)
    (w64-dma (+ +pt-l2+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el1+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el0+ (* i 8)) 0))
  ;; L1[2] -> 0x80000000..0xBFFFFFFF
  (w64-dma (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  ;; L2[0] -> 4 KiB L3 table for EL1 region (0x80000000..0x801FFFFF)
  (w64-dma (+ +pt-l2+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  ;; Map 0x80010000..0x8002FFFF (L3 indices 16..47) as EL1 RWX
  (loop for idx from 16 to 47
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el1+ (* idx 8)) (logior pa +pte-el1-attr+)))
  ;; L2[1] -> 4 KiB L3 table for EL0 region (0x80200000..0x803FFFFF)
  (w64-dma (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  ;; Map 0x80200000..0x8023FFFF (L3 indices 0..63) as EL0 RWX (includes +jit-buf+)
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el0+ (* idx 8)) (logior pa +pte-el0-attr+))))

;; Secure EL3 stub at TZRAM: configure HCR_EL2.RW=1, SCR_EL3, drop to NS EL1h
(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 #x80000000)             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz
  (emit (a64-msr 3 3 14 0 0 0))
  (emit-imm64 0 #x501)                  ; SCR_EL3: NS=1 | SMD=1 | RW=1
  (emit (a64-msr 3 6 1 1 0 0))
  (emit-imm64 0 #x3C5)                  ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; EL1h setup: install VBAR_EL1, 4 KiB split MMU (ASID=1), CNTKCTL_EL1=0, drop to EL0t
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0))         ; VBAR_EL1
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))         ; MAIR_EL1: Attr0 = Normal WB
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 0))          ; TCR_EL1
  (emit-imm64 0 (logior (ash +asid-1+ 48) +pt-l1+))
  (emit (a64-msr 3 0 2 0 0 0))          ; TTBR0_EL1 (ASID=1)
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 1 0))          ; TTBR1_EL1
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 14 1 0 0))         ; CNTKCTL_EL1 = 0 (EL0VCTEN=0, EL0PCTEN=0)
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-base+)
  (emit (a64-msr 3 0 1 0 0 0))          ; SCTLR_EL1: M|C|I, DZE=0, UCT=0, UCI=0
  (emit (a64-isb))
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))          ; SP_EL0
  (emit-imm64 0 0)
  (emit (a64-msr 3 0 4 0 0 0))          ; SPSR_EL1: EL0t, DAIF unmasked
  (emit-imm64 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

(defun emit-set-sctlr-bit (slot bit-mask)
  (emit (a64-cmp-w-imm 17 slot))
  (let ((br-pos *cursor*))
    (emit 0)
    (emit (a64-mrs 3 0 1 0 0 19))       ; x19 = SCTLR_EL1
    (emit-imm64 20 bit-mask)
    (emit (a64-orr-x 19 19 20))
    (emit (a64-msr 3 0 1 0 0 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-pos (a64-b-ne (ash (- *cursor* br-pos) -2)))))

;; VBAR_EL1: keep every vector slot tiny (<= 16 insns); handlers live at +0x800 / +0x900
(defun emit-vbar-el1 ()
  (dolist (off '(#x000 #x080 #x200 #x280 #x480 #x600 #x680))
    (emit-at (+ +vbar-el1-pa+ off) (a64-b (ash (- #x900 off) -2))))
  (emit-at (+ +vbar-el1-pa+ #x400) (a64-b (ash #x400 -2)))
  ;; Unexpected vector handler at +0x900
  (setq *cursor* (+ +vbar-el1-pa+ #x900))
  (emit-imm64 16 +el1-mb+)
  (emit-imm64 17 1)
  (emit (a64-str-w 17 16 +mb1-unexpected+))
  (emit (a64-b 0))
  ;; Sync-from-lower-EL AArch64 handler at +0x800 (uses x16..x20 only)
  (setq *cursor* (+ +vbar-el1-pa+ #x800))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-ldr-w 17 16 +mb1-fault-cnt+)) ; w17 = slot (0..3)
  (emit (a64-mrs 3 0 5 2 0 18))            ; x18 = ESR_EL1
  (emit-imm64 19 (+ +el1-mb+ +mb1-slots+))
  (emit (a64-str-w-reg-lsl2 18 19 17))     ; mb1.slots[slot] = w18
  (emit (a64-add-w-imm 19 17 1))
  (emit (a64-str-w 19 16 +mb1-fault-cnt+)) ; fault_cnt = slot + 1
  ;; Slot 0: CNTKCTL_EL1.EL0VCTEN (bit 1) = 1
  (emit (a64-cmp-w-imm 17 0))
  (let ((br-pos *cursor*))
    (emit 0)
    (emit (a64-mrs 3 0 14 1 0 19))
    (emit-imm64 20 2)
    (emit (a64-orr-x 19 19 20))
    (emit (a64-msr 3 0 14 1 0 19))
    (emit (a64-isb))
    (emit (a64-eret))
    (emit-at br-pos (a64-b-ne (ash (- *cursor* br-pos) -2))))
  ;; Slot 1: SCTLR_EL1.UCT (bit 15) = 1
  (emit-set-sctlr-bit 1 +bit-uct+)
  ;; Slot 2: SCTLR_EL1.DZE (bit 14) = 1
  (emit-set-sctlr-bit 2 +bit-dze+)
  ;; Slot 3: SCTLR_EL1.UCI (bit 26) = 1
  (emit-set-sctlr-bit 3 +bit-uci+)
  ;; Unexpected extra fault
  (emit-imm64 17 1)
  (emit (a64-str-w 17 16 +mb1-unexpected+))
  (emit (a64-b 0)))

;; EL0t test sequence at +el0-entry+
(defun emit-el0-tests ()
  (setq *cursor* +el0-entry+)
  (emit-imm64 10 +el0-mb+)              ; x10 = EL0 mailbox
  (emit-imm64 2 +zva-buf+)              ; x2  = 64-byte DC ZVA buffer
  (emit-imm64 3 +jit-buf+)              ; x3  = writable+executable JIT buffer
  ;; Part 1: CNTKCTL_EL1.EL0VCTEN=0 traps MRS X0, CNTVCT_EL0 (slot 0 -> retry)
  (emit (a64-mrs 3 3 14 0 2 0))         ; x0 = CNTVCT_EL0
  (emit (a64-str-x 0 10 +mb0-vct0+))
  (emit-imm64 8 1)
  (emit (a64-str-w 8 10 +mb0-stage+))   ; signal host to call (soc-advance 10)
  (let ((wait-pc *cursor*))
    (emit (a64-ldr-w 8 10 +mb0-go+))
    (emit (a64-cbz-w 8 (ash (- wait-pc *cursor*) -2))))
  (emit (a64-mrs 3 3 14 0 2 9))         ; x9 = CNTVCT_EL0 after (soc-advance 10)
  (emit (a64-str-x 9 10 +mb0-vct1+))
  ;; Part 2: SCTLR_EL1.UCT, DZE, UCI trap and enable (slots 1, 2, 3)
  (emit (a64-mrs 3 3 0 0 1 1))          ; x1 = CTR_EL0 (slot 1 -> UCT=1)
  (emit (a64-str-w 1 10 +mb0-ctr+))
  (emit (a64-sys 3 7 4 1 2))            ; DC ZVA, x2 (slot 2 -> DZE=1)
  (emit (a64-sys 3 7 11 1 2))           ; DC CVAU, x2 (slot 3 -> UCI=1)
  (emit (a64-sys 3 7 5 1 2))            ; IC IVAU, x2 (allowed without trap)
  ;; Part 3: Live EL0 JIT Self-Modifying Code
  (emit-imm64 11 (a64-movz-w 0 +jit-val-1+))
  (emit (a64-str-w 11 3 0))             ; jit[0] = MOVZ W0, #0x196
  (emit-imm64 12 (a64-ret))
  (emit (a64-str-w 12 3 4))             ; jit[1] = RET
  (emit (a64-sys 3 7 11 1 3))           ; DC CVAU, x3
  (emit (a64-dsb-ish))                  ; DSB ISH
  (emit (a64-sys 3 7 5 1 3))            ; IC IVAU, x3
  (emit (a64-dsb-ish))                  ; DSB ISH
  (emit (a64-isb))                      ; ISB
  (emit (a64-blr 3))                    ; call jit -> w0 = 0x196
  (emit (a64-str-w 0 10 +mb0-jit1+))
  ;; Patch jit[0] to MOVZ W0, #0x596
  (emit-imm64 11 (a64-movz-w 0 +jit-val-2+))
  (emit (a64-str-w 11 3 0))             ; jit[0] = MOVZ W0, #0x596
  (emit (a64-sys 3 7 11 1 3))           ; DC CVAU, x3
  (emit (a64-dsb-ish))                  ; DSB ISH
  (emit (a64-sys 3 7 5 1 3))            ; IC IVAU, x3
  (emit (a64-dsb-ish))                  ; DSB ISH
  (emit (a64-isb))                      ; ISB
  (emit (a64-blr 3))                    ; call jit -> w0 = 0x596
  (emit (a64-str-w 0 10 +mb0-jit2+))
  ;; Completion
  (emit (a64-dsb-sy))
  (emit-imm64 8 +done-val+)
  (emit (a64-str-w 8 10 +mb0-done+))
  (emit (a64-b 0)))

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want))
  (format t "ok ~A~%" label))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (w32-mmio #x700F0000 1)               ; SYSCTR_CNTCR.EN = 1 so CNTVCT_EL0 ticks on soc-advance
  (dotimes (i 16)
    (emit-at (+ +el1-mb+ (* i 4)) 0)
    (emit-at (+ +el0-mb+ (* i 4)) 0)
    (emit-at (+ +jit-buf+ (* i 4)) 0)
    (emit-at (+ +zva-buf+ (* i 4)) +sentinel+))
  (build-page-tables)
  (emit-el3-stub)
  (emit-el1-entry)
  (emit-vbar-el1)
  (emit-el0-tests)
  ;; Release CCPLEX core 0 from TZRAM (EL3 -> NS EL1h -> EL0t)
  (w32-mmio (+ +pmc+ #x30) (logior #x100 0))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 15))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 14))
  (w32-mmio (+ +flow+ #x40) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  ;; Run until EL0 completes Part 1 first CNTVCT_EL0 read
  (let ((steps 0))
    (loop while (and (< steps 2000)
                     (= (dev-dma-read32 (+ +el0-mb+ +mb0-stage+)) 0))
          do (ccplex-step)
             (incf steps)))
  ;; Advance SoC counter by 10 us and release EL0
  (soc-advance 10)
  (emit-at (+ +el0-mb+ +mb0-go+) 1)
  ;; Run to completion
  (let ((steps 0))
    (loop while (and (< steps 4000)
                     (/= (dev-dma-read32 (+ +el0-mb+ +mb0-done+)) +done-val+))
          do (ccplex-step)
             (incf steps)))

  (check "Part 1 CNTKCTL_EL1.EL0VCTEN trap EC=0x18 + monotonic CNTVCT_EL0"
         (let ((esr  (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 0)))
               (vct0 (r64-dma (+ +el0-mb+ +mb0-vct0+)))
               (vct1 (r64-dma (+ +el0-mb+ +mb0-vct1+))))
           (list esr (> vct1 0) (> vct1 vct0)))
         (list +esr-cntvct+ t t))
  (check "Part 2 SCTLR_EL1.UCT trap EC=0x18 + CTR_EL0 retry"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 4))
               (dev-dma-read32 (+ +el0-mb+ +mb0-ctr+)))
         (list +esr-ctr+ +a57-ctr+))
  (check "Part 2 SCTLR_EL1.DZE trap EC=0x18 + DC ZVA zeroes 64 bytes"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 8))
               (dev-dma-read32 +zva-buf+)
               (dev-dma-read32 (+ +zva-buf+ 60)))
         (list +esr-dczva+ 0 0))
  (check "Part 2 SCTLR_EL1.UCI trap EC=0x18 + DC CVAU/IC IVAU retry"
         (dev-dma-read32 (+ +el1-mb+ +mb1-slots+ 12))
         +esr-dccvau+)
  (check "Part 3 live EL0 JIT SMC 0x196 -> 0x596"
         (list (dev-dma-read32 (+ +el0-mb+ +mb0-jit1+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-jit2+)))
         (list +jit-val-1+ +jit-val-2+))
  (check "Zero unexpected faults, exact trap count 4, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb1-fault-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb1-unexpected+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 4 0 +done-val+ 0))
  (format t "nx_ccplex_horizon_el0_cntkctl_jit_cache: all passed~%"))

(run-test)
