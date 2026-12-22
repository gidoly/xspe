;;;; ccplex_horizon_milestone_slice205.lisp - Slice 205 Grand Milestone:
;;;; Unified Horizon OS Full EL3/EL2/EL1/EL0 Security, Virtualization &
;;;; Exception Grand Milestone (combining Slices 201-204 in one live Core 0 run).
;;;;
;;;; Core 0 boots Secure EL3 -> NS EL2h (CNTHCTL_EL2=3, VBAR_EL2 1-insn stub
;;;; at +0x400 -> +0x800) -> NS EL1h (4 KiB split MMU, TTBR0_EL1 ASID=1,
;;;; TTBR1_EL1, GICC #x50042000 mapped at L3[48] VA #x80030000, EL1/EL0 code
;;;; pages RO #x783/#x7C3 for WXN=1, VBAR_EL1 1-insn stubs -> +0x800+) -> EL0t:
;;;;   Stage 1 (MMU Security - Slice 201):
;;;;     - TBI0=0 L0 fault (EC=0x24, DFSC=0x04) -> TBI0=1 tagged load 0xAB00000000400000
;;;;     - SCTLR_EL1.WXN=1 (EC=0x20, IFSC=0x0F) -> WXN=0 exec
;;;;     - PXN=1 at EL1 (EC=0x21, IFSC=0x0F, X30 recovery)
;;;;     - TCR_EL1.EPD1=1 AT S1E1R (PAR_EL1=0x809) -> EPD1=0 ok
;;;;   Stage 2 (Exception Matrix - Slice 202):
;;;;     - EL0t UDF #0 (EC=0x00, ISS=0)
;;;;     - HCR_EL2.TSC=1 trapping EL1 SMC #0 to EL2 (EC=0x17, ISS=0)
;;;;     - Nested EL1h -> EL1h BRK #0x205 (+0x400 -> +0x200 saving/restoring ELR/SPSR)
;;;;   Stage 3 (SPSel + Exclusive Monitor - Slice 203):
;;;;     - EL1t (SPSel=0) BRK #0x101 -> VBAR_EL1+0x000 (SPSR[3:0]=4, SP_EL0)
;;;;     - EL1h (SPSel=1) BRK #0x102 -> VBAR_EL1+0x200 (SPSR[3:0]=5, SP_EL1)
;;;;     - EL0t LDAXR -> SVC #0x20 -> ERET -> STLXR fails (W2==1)
;;;;   Stage 4 (Hypervisor Virtual Interrupts + Dual Timers - Slice 204):
;;;;     - HCR_EL2.IMO+VI vIRQ -> EL1h +0x280 (cleared via HVC #2)
;;;;     - HCR_EL2.FMO+VF vFIQ -> EL1h +0x300 (cleared via HVC #4)
;;;;     - Dual Timer CNTP (PPI 30) + CNTV (PPI 27) via (soc-advance 10) ->
;;;;       EL1h +0x280 reading GICC_IAR (30, 27)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-ccplex-horizon-milestone-slice205
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-horizon-milestone-slice205)

;; SoC MMIO physical bases
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +pmc+   #x7000E400)
(defconstant +tzram+ #x7C010000)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)

;; Identity-mapped 4 KiB split MMU DRAM layout (ASID=1)
;; Collision-free 64-entry TLB slots across all 11 active EL1/EL0 pages:
;;   idx  0: +tbi-va+      (0x00400000 -> PA 0x80240000, tagged 0xAB00000000400000)
;;   idx  1: +el0-entry+   (0x80201000, AP=11 EL1/EL0 RO for WXN=1)
;;   idx 16: +el1-entry+   (0x80010000, AP=10 EL1 RO for WXN=1)
;;   idx 19: +sp0+         (0x80213000, AP=01 EL1/EL0 RW)
;;   idx 20: +vbar-el1-pa+ (0x80014000, AP=10 EL1 RO for WXN=1)
;;   idx 26: +sp1+         (0x8001A000, AP=00 EL1 RW)
;;   idx 32: +el1-mb+      (0x80020000, AP=00 EL1 RW)
;;   idx 36: +el0-mb+      (0x80224000, AP=01 EL1/EL0 RW)
;;   idx 37: +wxn-page+    (0x80225000, AP=01 EL1/EL0 RW, UXN=0)
;;   idx 38: +pxn-page+    (0x80226000, AP=10 EL1 RO, PXN=1)
;;   idx 48: +gicc-va+     (0x80030000 -> PA 0x50042000, L3[48], AP=00 EL1 RW)
;; Physical-only (EL3/EL2, MMU off):
;;   +sp3+         = 0x80018000
;;   +sp2+         = 0x8001C000
;;   +vbar-el2-pa+ = 0x80050000
;;   +el2-entry+   = 0x80052000
(defconstant +el1-entry+    #x80010000)
(defconstant +vbar-el1-pa+  #x80014000)
(defconstant +sp3+          #x80018000)
(defconstant +sp1+          #x8001A000)
(defconstant +sp2+          #x8001C000)
(defconstant +el1-mb+       #x80020000)
(defconstant +gicc-va+      #x80030000)
(defconstant +pt-l1+        #x80040000)
(defconstant +pt-l2+        #x80041000)
(defconstant +pt-l3-el1+    #x80042000)
(defconstant +pt-l3-el0+    #x80043000)
(defconstant +pt-l2-lo+     #x80044000)
(defconstant +pt-l3-lo+     #x80045000)
(defconstant +vbar-el2-pa+  #x80050000)
(defconstant +el2-entry+    #x80052000)

(defconstant +el0-entry+    #x80201000)
(defconstant +sp0+          #x80213000)
(defconstant +el0-mb+       #x80224000)
(defconstant +wxn-page+     #x80225000)
(defconstant +pxn-page+     #x80226000)
(defconstant +tbi-pa+       #x80240000)
(defconstant +tbi-va+       #x00400000)
(defconstant +tbi-tagged+   #xAB00000000400000)
(defconstant +epd1-va+      #xFFFFFFFF80400000)

;; Page-table descriptors (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, IPS=0)
(defconstant +tcr-base+     #x0000000080190019)
(defconstant +tcr-tbi0+     (logior +tcr-base+ (ash 1 37))) ; TBI0 (bit 37)
(defconstant +tcr-epd1+     (logior +tcr-tbi0+ (ash 1 23))) ; TBI0 | EPD1 (bit 23)
(defconstant +pte-table+    #x3)
(defconstant +pte-el1-attr+ #x703)                          ; AF=1, SH=3, AP=00 (EL1 RW)
(defconstant +pte-el1-ro+   #x783)                          ; AF=1, SH=3, AP=10 (EL1 RO)
(defconstant +pte-el0-attr+ #x743)                          ; AF=1, SH=3, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ro+   #x7C3)                          ; AF=1, SH=3, AP=11 (EL1/EL0 RO)
(defconstant +pte-pxn-attr+ (logior (ash 1 53) #x783))      ; PXN=1, AF=1, SH=3, AP=10 (EL1 RO, PXN)
(defconstant +asid-1+       1)

;; SCTLR_EL1 / SCR_EL3 / HCR_EL2 control values
(defconstant +sctlr-base+    #x01005)      ; M(0) | C(2) | I(12)
(defconstant +sctlr-wxn+     #x81005)      ; M(0) | C(2) | I(12) | WXN(19)
(defconstant +scr-hce-smd+   #x581)        ; RW(10) | HCE(8) | SMD(7) | NS(0)
(defconstant +hcr-rw+        #x80000000)   ; RW(31)
(defconstant +hcr-rw-tsc+    #x80080000)   ; RW(31) | TSC(19)
(defconstant +hcr-rw-vi-imo+ #x80000090)   ; RW(31) | VI(7) | IMO(4)
(defconstant +hcr-rw-vf-fmo+ #x80000048)   ; RW(31) | VF(6) | FMO(3)

;; Expected ESR / PAR values (IL=1 << 25)
(defconstant +esr-undef+    #x02000000) ; EC=0x00, ISS=0
(defconstant +esr-svc-10+   #x56000010) ; EC=0x15, ISS=0x10
(defconstant +esr-svc-20+   #x56000020) ; EC=0x15, ISS=0x20
(defconstant +esr-svc-205+  #x56000205) ; EC=0x15, ISS=0x205
(defconstant +esr-hvc-1+    #x5A000001) ; EC=0x16, ISS=1
(defconstant +esr-hvc-2+    #x5A000002) ; EC=0x16, ISS=2
(defconstant +esr-hvc-3+    #x5A000003) ; EC=0x16, ISS=3
(defconstant +esr-hvc-4+    #x5A000004) ; EC=0x16, ISS=4
(defconstant +esr-hvc-10+   #x5A000010) ; EC=0x16, ISS=0x10
(defconstant +esr-smc-0+    #x5E000000) ; EC=0x17, ISS=0
(defconstant +esr-wxn-el0+  #x8200000F) ; EC=0x20, IFSC=0x0F (EL0)
(defconstant +esr-pxn-el1+  #x8600000F) ; EC=0x21, IFSC=0x0F (EL1)
(defconstant +esr-tbi-l0+   #x92000004) ; EC=0x24, DFSC=0x04 (L0 trans fault)
(defconstant +esr-brk-101+  #xF2000101) ; EC=0x3C, ISS=0x101
(defconstant +esr-brk-102+  #xF2000102) ; EC=0x3C, ISS=0x102
(defconstant +esr-brk-205+  #xF2000205) ; EC=0x3C, ISS=0x205
(defconstant +par-epd1-l0+  #x00000809) ; RES1(11) | FST=0x04(6:1) | F=1(0)

;; Test sentinels
(defconstant +tbi-want+     #x7B100205)
(defconstant +wxn-want+     #x00000205)
(defconstant +excl-init+    #x11112222)
(defconstant +excl-ok-val+  #x00003333)
(defconstant +excl-bad-val+ #x00004444)
(defconstant +done-val+     #xC0205D0E)

;; EL1/shared mailbox layout (+el1-mb+)
(defconstant +mb-unexp+       #x00)
(defconstant +mb-unexp-esr+   #x04)
;; Stage 1 (MMU security)
(defconstant +mb-tbi-cnt+     #x08)
(defconstant +mb-tbi-esr+     #x0C)
(defconstant +mb-tbi-far+     #x10) ; u64
(defconstant +mb-wxn-cnt+     #x18)
(defconstant +mb-wxn-esr+     #x1C)
(defconstant +mb-wxn-far+     #x20) ; u64
(defconstant +mb-svc10-cnt+   #x28)
(defconstant +mb-pxn-cnt+     #x2C)
(defconstant +mb-pxn-esr+     #x30)
(defconstant +mb-pxn-far+     #x38) ; u64
(defconstant +mb-after-pxn+   #x40)
(defconstant +mb-saved-elr+   #x48) ; u64
(defconstant +mb-par-epd1+    #x50) ; u64
(defconstant +mb-par-epd0+    #x58) ; u64
;; Stage 2 (Exception matrix)
(defconstant +mb-el2-hvc-cnt+ #x60)
(defconstant +mb-el2-smc-cnt+ #x64)
(defconstant +mb-el2-smc-esr+ #x68)
(defconstant +mb-udf-cnt+     #x6C)
(defconstant +mb-udf-esr+     #x70)
(defconstant +mb-svc205-cnt+  #x74)
(defconstant +mb-brk205-cnt+  #x78)
(defconstant +mb-brk205-esr+  #x7C)
(defconstant +mb-nested-ok+   #x80)
;; Stage 3 (SPSel + Exclusive monitor)
(defconstant +mb-el1t-cnt+    #x84)
(defconstant +mb-el1t-esr+    #x88)
(defconstant +mb-el1t-spsr+   #x8C)
(defconstant +mb-el1t-sp+     #x90)
(defconstant +mb-el1h-cnt+    #x94)
(defconstant +mb-el1h-esr+    #x98)
(defconstant +mb-el1h-spsr+   #x9C)
(defconstant +mb-el1h-sp+     #xA0)
(defconstant +mb-svc20-cnt+   #xA4)
(defconstant +mb-svc20-esr+   #xA8)
;; Stage 4 (Hypervisor virtual interrupts + dual timers)
(defconstant +mb-phase+       #xAC)
(defconstant +mb-virq-cnt+    #xB0)
(defconstant +mb-vfiq-cnt+    #xB4)
(defconstant +mb-arm-timers+  #xB8)
(defconstant +mb-cntp-cnt+    #xBC)
(defconstant +mb-cntp-iar+    #xC0)
(defconstant +mb-cntv-cnt+    #xC4)
(defconstant +mb-cntv-iar+    #xC8)

;; EL0 mailbox layout (+el0-mb+)
(defconstant +mb0-tbi-val+    #x00)
(defconstant +mb0-wxn-val+    #x04)
(defconstant +mb0-after-udf+  #x08)
(defconstant +mb0-after-svc+  #x0C)
(defconstant +mb0-excl-word+  #x10)
(defconstant +mb0-ok-old+     #x14)
(defconstant +mb0-ok-st+      #x18)
(defconstant +mb0-ok-mem+     #x1C)
(defconstant +mb0-eret-old+   #x20)
(defconstant +mb0-eret-st+    #x24)
(defconstant +mb0-eret-mem+   #x28)
(defconstant +mb0-done+       #x2C)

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

(defun a64-dsb-sy ()             #xD5033F9F)
(defun a64-isb ()                #xD5033FDF)
(defun a64-eret ()               #xD69F03E0)
(defun a64-ret ()                #xD65F03C0)
(defun a64-tlbi-vmalle1 ()       #xD508871F)
(defun a64-udf0 ()               #x00000000)
(defun a64-svc (imm16)           (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-hvc (imm16)           (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)           (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-brk (imm16)           (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-blr (rn)              (logior #xD63F0000 (ash rn 5)))
(defun a64-b (off-words)         (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)      (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)      (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm) (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn imm) (logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-x-imm (rd rn imm) (logior #xD1000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-mov-sp-x (rn)         (logior #x91000000 (ash rn 5) 31))
(defun a64-mov-x-sp (rd)         (logior #x91000000 (ash 31 5) rd))
(defun a64-and-w-imm-f (rd rn)   (logior #x12000C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xF
(defun a64-ldr-w (rt rn off)     (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn off)     (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldr-x (rt rn off)     (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn off)     (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)       (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)    (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-cmp-w-imm (rn imm)    (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-movz-w (rd imm16)     (logior #x52800000 (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movz (rd imm16 hw)    (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)    (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-msr-spsel (imm1)      (logior #xD50040BF (ash (logand imm1 1) 8)))
(defun a64-msr-daifset (imm4)    (logior #xD50340DF (ash (logand imm4 #xF) 8)))
(defun a64-msr-daifclr (imm4)    (logior #xD50340FF (ash (logand imm4 #xF) 8)))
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

(defun emit-cmp-branch (reg want tmp)
  (emit-imm64 tmp want)
  (emit (logior #xEB00001F (ash tmp 16) (ash reg 5))) ; CMP xreg, xtmp
  (let ((br-pos *cursor*))
    (emit 0)
    br-pos))

;; 4 KiB L1 -> L2 -> L3 split page tables (TTBR0_EL1 + TTBR1_EL1)
(defun build-page-tables ()
  (dotimes (i 512)
    (w64-dma (+ +pt-l1+ (* i 8)) 0)
    (w64-dma (+ +pt-l2+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el1+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-el0+ (* i 8)) 0)
    (w64-dma (+ +pt-l2-lo+ (* i 8)) 0)
    (w64-dma (+ +pt-l3-lo+ (* i 8)) 0))
  ;; L1[0] -> L2_lo[2] -> L3_lo[0]: VA 0x00400000 -> PA 0x80240000 (EL0 RW)
  ;; L1[#x1FE] -> L2_lo[2] -> L3_lo[0]: TTBR1 VA 0xFFFFFFFF80400000 -> PA 0x80240000 (EPD1 probe)
  (w64-dma (+ +pt-l1+ (* 0 8)) (logior +pt-l2-lo+ +pte-table+))
  (w64-dma (+ +pt-l1+ (* #x1FE 8)) (logior +pt-l2-lo+ +pte-table+))
  (w64-dma (+ +pt-l2-lo+ (* 2 8)) (logior +pt-l3-lo+ +pte-table+))
  (w64-dma (+ +pt-l3-lo+ (* 0 8)) (logior +tbi-pa+ +pte-el0-attr+))
  ;; L1[2] -> L2[0] -> L3_el1: 0x80010000..0x8002FFFF (EL1 code pages RO for WXN=1)
  (w64-dma (+ +pt-l1+ (* 2 8)) (logior +pt-l2+ +pte-table+))
  (w64-dma (+ +pt-l2+ (* 0 8)) (logior +pt-l3-el1+ +pte-table+))
  (loop for idx from 16 to 47
        for pa = (+ #x80000000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el1+ (* idx 8))
                    (if (or (= pa +el1-entry+) (= pa +vbar-el1-pa+))
                        (logior pa +pte-el1-ro+)
                        (logior pa +pte-el1-attr+))))
  ;; Map VA 0x80030000 (L3[48]) -> PA GICC (0x50042000) for EL1h IRQ handler
  (w64-dma (+ +pt-l3-el1+ (* 48 8)) (logior +gicc+ +pte-el1-attr+))
  ;; L1[2] -> L2[1] -> L3_el0: 0x80200000..0x8023FFFF (+el0-entry+ RO for WXN=1, +pxn-page+ PXN=1)
  (w64-dma (+ +pt-l2+ (* 1 8)) (logior +pt-l3-el0+ +pte-table+))
  (loop for idx from 0 to 63
        for pa = (+ #x80200000 (* idx #x1000))
        do (w64-dma (+ +pt-l3-el0+ (* idx 8))
                    (cond ((= pa +pxn-page+) (logior pa +pte-pxn-attr+))
                          ((= pa +el0-entry+) (logior pa +pte-el0-ro+))
                          (t (logior pa +pte-el0-attr+))))))

;; Executable helper pages for Stage 1 (WXN and PXN)
(defun emit-helper-pages ()
  ;; +wxn-page+: MOVZ W0, #0x205; RET
  (setq *cursor* +wxn-page+)
  (emit (a64-movz-w 0 +wxn-want+))
  (emit (a64-ret))
  ;; +pxn-page+: MOVZ W0, #0xBAD; RET (must never execute at EL1)
  (setq *cursor* +pxn-page+)
  (emit (a64-movz-w 0 #x0BAD))
  (emit (a64-ret)))

;; Secure EL3 stub: configure GICv2 Group 1 NS PPI 27 & 30, install VBAR_EL2, drop to NS EL2h
(defun emit-el3-stub ()
  (setq *cursor* +tzram+)
  (emit-imm64 0 +sp3+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 19200000)                ; CNTFRQ_EL0 = 19.2 MHz
  (emit (a64-msr 3 3 14 0 0 0))
  ;; Configure GICv2 Distributor & CPU Interface for Group 1 NS PPI 27 (CNTV) & PPI 30 (CNTP)
  (emit-imm64 8 +gicd+)
  (emit-imm64 9 #xFFFFFFFF)
  (emit (a64-str-w 9 8 #x080))           ; GICD_IGROUPR0 = all Group 1 NS
  (emit-imm64 9 3)
  (emit (a64-str-w 9 8 #x000))           ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-imm64 9 (logior (ash 1 27) (ash 1 30)))
  (emit (a64-str-w 9 8 #x100))           ; GICD_ISENABLER0 = PPI 27 | PPI 30
  (emit-imm64 8 +gicc+)
  (emit-imm64 9 #xFF)
  (emit (a64-str-w 9 8 #x004))           ; GICC_PMR = 0xFF
  (emit-imm64 9 3)
  (emit (a64-str-w 9 8 #x000))           ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Install VBAR_EL2, SCR_EL3 = RW | HCE | SMD | NS, drop to NS EL2h
  (emit-imm64 0 +vbar-el2-pa+)
  (emit (a64-msr 3 4 12 0 0 0))          ; VBAR_EL2
  (emit-imm64 0 +scr-hce-smd+)
  (emit (a64-msr 3 6 1 1 0 0))           ; SCR_EL3
  (emit-imm64 0 #x3C9)                   ; SPSR_EL3: EL2h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-imm64 0 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; NS EL2h entry: set SP_EL2, HCR_EL2 = RW, CNTHCTL_EL2 = 3, drop to NS EL1h
(defun emit-el2-entry ()
  (setq *cursor* +el2-entry+)
  (emit-imm64 0 +sp2+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +hcr-rw+)                ; HCR_EL2.RW=1
  (emit (a64-msr 3 4 1 1 0 0))
  (emit-imm64 0 3)                       ; CNTHCTL_EL2: EL1PCEN=1 | EL1PCTEN=1
  (emit (a64-msr 3 4 14 1 0 0))
  (emit-imm64 0 #x3C5)                   ; SPSR_EL2: EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 0))
  (emit-imm64 0 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL2: 1-insn stub at +0x400 (Lower-EL AArch64 Sync) -> handler at +0x800
;; Dispatches:
;;   HVC #0x10 -> enable HCR_EL2.TSC=1
;;   SMC #0    -> record EC=0x17, advance ELR_EL2+4, clear TSC=0
;;   HVC #1/#2 -> set/clear HCR_EL2.IMO+VI
;;   HVC #3/#4 -> set/clear HCR_EL2.FMO+VF
(defun emit-vbar-el2 ()
  (emit-at (+ +vbar-el2-pa+ #x400) (a64-b (ash #x400 -2)))
  (setq *cursor* (+ +vbar-el2-pa+ #x800))
  (emit-imm64 26 +el1-mb+)
  (emit (a64-mrs 3 4 5 2 0 25))          ; X25 = ESR_EL2
  (let ((b-hvc10 (emit-cmp-branch 25 +esr-hvc-10+ 27))
        (b-smc0  (emit-cmp-branch 25 +esr-smc-0+  27))
        (b-hvc1  (emit-cmp-branch 25 +esr-hvc-1+  27))
        (b-hvc2  (emit-cmp-branch 25 +esr-hvc-2+  27))
        (b-hvc3  (emit-cmp-branch 25 +esr-hvc-3+  27))
        (b-hvc4  (emit-cmp-branch 25 +esr-hvc-4+  27)))
    ;; Unexpected EL2 exception
    (emit (a64-ldr-w 28 26 +mb-unexp+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-str-w 28 26 +mb-unexp+))
    (emit (a64-str-w 25 26 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; HVC #0x10: set HCR_EL2 = RW | TSC
    (let ((lbl *cursor*))
      (emit-at b-hvc10 (a64-b-eq (ash (- lbl b-hvc10) -2)))
      (emit-imm64 28 +hcr-rw-tsc+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldr-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; SMC #0 trapped by HCR_EL2.TSC=1 (EC=0x17, ISS=0)
    (let ((lbl *cursor*))
      (emit-at b-smc0 (a64-b-eq (ash (- lbl b-smc0) -2)))
      (emit (a64-ldr-w 28 26 +mb-el2-smc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-el2-smc-cnt+))
      (emit (a64-str-w 25 26 +mb-el2-smc-esr+))
      (emit (a64-mrs 3 4 4 0 1 28))      ; ELR_EL2 += 4
      (emit (a64-add-x-imm 28 28 4))
      (emit (a64-msr 3 4 4 0 1 28))
      (emit-imm64 28 +hcr-rw+)
      (emit (a64-msr 3 4 1 1 0 28))      ; clear TSC=0
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; HVC #1: set HCR_EL2 = RW | VI | IMO
    (let ((lbl *cursor*))
      (emit-at b-hvc1 (a64-b-eq (ash (- lbl b-hvc1) -2)))
      (emit-imm64 28 +hcr-rw-vi-imo+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldr-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; HVC #2: clear VI | IMO
    (let ((lbl *cursor*))
      (emit-at b-hvc2 (a64-b-eq (ash (- lbl b-hvc2) -2)))
      (emit-imm64 28 +hcr-rw+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldr-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; HVC #3: set HCR_EL2 = RW | VF | FMO
    (let ((lbl *cursor*))
      (emit-at b-hvc3 (a64-b-eq (ash (- lbl b-hvc3) -2)))
      (emit-imm64 28 +hcr-rw-vf-fmo+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldr-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; HVC #4: clear VF | FMO
    (let ((lbl *cursor*))
      (emit-at b-hvc4 (a64-b-eq (ash (- lbl b-hvc4) -2)))
      (emit-imm64 28 +hcr-rw+)
      (emit (a64-msr 3 4 1 1 0 28))
      (emit (a64-ldr-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-add-w-imm 28 28 1))
      (emit (a64-str-w 28 26 +mb-el2-hvc-cnt+))
      (emit (a64-isb))
      (emit (a64-eret)))))

;; NS EL1h entry: enable 4 KiB split MMU (TBI0=0, WXN=1, EPD1=0),
;; run Stage 2b (TSC=1 SMC #0), Stage 3a (SPSel EL1t/EL1h), Stage 4 (vIRQ,
;; vFIQ, dual timer CNTP+CNTV), then drop to EL0t for Stages 1, 2a/2c, 3b.
(defun emit-el1-entry ()
  (setq *cursor* +el1-entry+)
  (emit-imm64 0 +sp1+)
  (emit (a64-mov-sp-x 0))
  (emit-imm64 0 +sp0+)
  (emit (a64-msr 3 0 4 1 0 0))           ; SP_EL0
  (emit-imm64 0 +vbar-el1-pa+)
  (emit (a64-msr 3 0 12 0 0 0))          ; VBAR_EL1
  ;; Configure and enable 4 KiB split MMU (TBI0=0, WXN=1, EPD1=0)
  (emit-imm64 0 #xFF)
  (emit (a64-msr 3 0 10 2 0 0))          ; MAIR_EL1
  (emit-imm64 0 +tcr-base+)
  (emit (a64-msr 3 0 2 0 2 0))           ; TCR_EL1
  (emit-imm64 0 (logior (ash +asid-1+ 48) +pt-l1+))
  (emit (a64-msr 3 0 2 0 0 0))           ; TTBR0_EL1 (ASID=1)
  (emit-imm64 0 +pt-l1+)
  (emit (a64-msr 3 0 2 0 1 0))           ; TTBR1_EL1 (EPD1 probe)
  (emit (a64-isb))
  (emit-imm64 0 +sctlr-wxn+)
  (emit (a64-msr 3 0 1 0 0 0))           ; SCTLR_EL1: M|C|I|WXN
  (emit (a64-isb))

  ;; Stage 2b: HVC #0x10 -> EL2 sets HCR_EL2.TSC=1; SMC #0 traps to EL2 (EC=0x17)
  (emit-imm64 16 +el1-mb+)
  (emit (a64-hvc #x10))
  (emit (a64-smc 0))

  ;; Stage 3a: SPSel=0 (EL1t) -> +0x000, SPSel=1 (EL1h) -> +0x200
  (emit (a64-msr-spsel 0))
  (emit (a64-mov-x-sp 1))
  (emit (a64-str-w 1 16 +mb-el1t-sp+))
  (emit (a64-brk #x101))
  (emit (a64-msr-spsel 1))
  (emit (a64-mov-x-sp 1))
  (emit (a64-str-w 1 16 +mb-el1h-sp+))
  (emit (a64-brk #x102))

  ;; Stage 4 Phase 1: Virtual IRQ (HCR_EL2.IMO+VI -> EL1h +0x280)
  (emit-imm64 1 1)
  (emit (a64-str-w 1 16 +mb-phase+))
  (emit (a64-msr-daifclr 2))             ; PSTATE.I = 0
  (emit (a64-hvc 1))                     ; EL2 sets IMO|VI
  (let ((spin1 *cursor*))
    (emit (a64-ldr-w 2 16 +mb-virq-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin1 *cursor*) -2))))
  (emit (a64-msr-daifset 3))             ; mask I and F

  ;; Stage 4 Phase 2: Virtual FIQ (HCR_EL2.FMO+VF -> EL1h +0x300)
  (emit-imm64 1 2)
  (emit (a64-str-w 1 16 +mb-phase+))
  (emit (a64-msr-daifclr 1))             ; PSTATE.F = 0
  (emit (a64-hvc 3))                     ; EL2 sets FMO|VF
  (let ((spin2 *cursor*))
    (emit (a64-ldr-w 2 16 +mb-vfiq-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin2 *cursor*) -2))))
  (emit (a64-msr-daifset 3))             ; mask I and F

  ;; Stage 4 Phase 3: Dual Timer CNTP (PPI 30) + CNTV (PPI 27)
  (emit-imm64 1 3)
  (emit (a64-str-w 1 16 +mb-phase+))
  (emit-imm64 1 40)
  (emit (a64-msr 3 3 14 2 0 1))          ; CNTP_TVAL_EL0 = 40
  (emit-imm64 1 1)
  (emit (a64-msr 3 3 14 2 1 1))          ; CNTP_CTL_EL0 = 1
  (emit-imm64 1 80)
  (emit (a64-msr 3 3 14 3 0 1))          ; CNTV_TVAL_EL0 = 80
  (emit-imm64 1 1)
  (emit (a64-msr 3 3 14 3 1 1))          ; CNTV_CTL_EL0 = 1
  (emit (a64-dsb-sy))
  (emit (a64-str-w 1 16 +mb-arm-timers+))
  (emit (a64-msr-daifclr 2))             ; PSTATE.I = 0
  (let ((spin3 *cursor*))
    (emit (a64-ldr-w 2 16 +mb-cntp-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin3 *cursor*) -2)))
    (emit (a64-ldr-w 2 16 +mb-cntv-cnt+))
    (emit (a64-cmp-w-imm 2 1))
    (emit (a64-b-ne (ash (- spin3 *cursor*) -2))))
  (emit (a64-msr-daifset 3))             ; mask I and F

  ;; Drop to EL0t for Stages 1, 2a/2c, 3b
  (emit-imm64 0 0)                       ; SPSR_EL1: EL0t
  (emit (a64-msr 3 0 4 0 0 0))
  (emit-imm64 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; VBAR_EL1: 1-insn stubs routing to handlers at +0x800+
;;   +0x000 (EL1t Sync)     -> +0x800 (uses X16..X18)
;;   +0x200 (EL1h Sync)     -> +0x8A0 (uses X22..X25)
;;   +0x280 (EL1h IRQ)      -> +0x9C0 (uses X20..X23)
;;   +0x300 (EL1h FIQ)      -> +0xB00 (uses X20..X22)
;;   +0x400 (Lower-EL Sync) -> +0xB40 (uses X16..X21)
(defun emit-vbar-el1 ()
  (emit-at (+ +vbar-el1-pa+ #x000) (a64-b (ash #x800 -2)))
  (emit-at (+ +vbar-el1-pa+ #x200) (a64-b (ash #x6A0 -2)))
  (emit-at (+ +vbar-el1-pa+ #x280) (a64-b (ash #x740 -2)))
  (emit-at (+ +vbar-el1-pa+ #x300) (a64-b (ash #x800 -2)))
  (emit-at (+ +vbar-el1-pa+ #x400) (a64-b (ash #x740 -2)))

  ;; +0x800: EL1t Sync handler (BRK #0x101)
  (setq *cursor* (+ +vbar-el1-pa+ #x800))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 17))          ; ESR_EL1
  (let ((b-bad (emit-cmp-branch 17 +esr-brk-101+ 18)))
    (emit (a64-ldr-w 18 16 +mb-el1t-cnt+))
    (emit (a64-add-w-imm 18 18 1))
    (emit (a64-str-w 18 16 +mb-el1t-cnt+))
    (emit (a64-str-w 17 16 +mb-el1t-esr+))
    (emit (a64-mrs 3 0 4 0 0 18))        ; SPSR_EL1[3:0]
    (emit (a64-and-w-imm-f 18 18))
    (emit (a64-str-w 18 16 +mb-el1t-spsr+))
    (emit (a64-mrs 3 0 4 0 1 18))        ; ELR_EL1 += 4
    (emit (a64-add-x-imm 18 18 4))
    (emit (a64-msr 3 0 4 0 1 18))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((bad *cursor*))
      (emit-at b-bad (a64-b-ne (ash (- bad b-bad) -2)))
      (emit (a64-ldr-w 18 16 +mb-unexp+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-str-w 18 16 +mb-unexp+))
      (emit (a64-str-w 17 16 +mb-unexp-esr+))
      (emit (a64-b 0))))

  ;; +0x8A0: EL1h Sync handler (BRK #0x102, PXN EC=0x21, nested BRK #0x205)
  (setq *cursor* (+ +vbar-el1-pa+ #x8A0))
  (emit-imm64 22 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 23))          ; ESR_EL1
  (let ((b-102 (emit-cmp-branch 23 +esr-brk-102+ 24))
        (b-pxn (emit-cmp-branch 23 +esr-pxn-el1+ 24))
        (b-205 (emit-cmp-branch 23 +esr-brk-205+ 24)))
    ;; Unexpected EL1h Sync
    (emit (a64-ldr-w 24 22 +mb-unexp+))
    (emit (a64-add-w-imm 24 24 1))
    (emit (a64-str-w 24 22 +mb-unexp+))
    (emit (a64-str-w 23 22 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; BRK #0x102 (EL1h)
    (let ((lbl *cursor*))
      (emit-at b-102 (a64-b-eq (ash (- lbl b-102) -2)))
      (emit (a64-ldr-w 24 22 +mb-el1h-cnt+))
      (emit (a64-add-w-imm 24 24 1))
      (emit (a64-str-w 24 22 +mb-el1h-cnt+))
      (emit (a64-str-w 23 22 +mb-el1h-esr+))
      (emit (a64-mrs 3 0 4 0 0 24))      ; SPSR_EL1[3:0]
      (emit (a64-and-w-imm-f 24 24))
      (emit (a64-str-w 24 22 +mb-el1h-spsr+))
      (emit (a64-mrs 3 0 4 0 1 24))      ; ELR_EL1 += 4
      (emit (a64-add-x-imm 24 24 4))
      (emit (a64-msr 3 0 4 0 1 24))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; PXN=1 at EL1 (EC=0x21, IFSC=0x0F, recover via ELR_EL1 := X30)
    (let ((lbl *cursor*))
      (emit-at b-pxn (a64-b-eq (ash (- lbl b-pxn) -2)))
      (emit (a64-mrs 3 0 6 0 0 25))      ; FAR_EL1
      (emit (a64-ldr-w 24 22 +mb-pxn-cnt+))
      (emit (a64-add-w-imm 24 24 1))
      (emit (a64-str-w 24 22 +mb-pxn-cnt+))
      (emit (a64-str-w 23 22 +mb-pxn-esr+))
      (emit (a64-str-x 25 22 +mb-pxn-far+))
      (emit (a64-msr 3 0 4 0 1 30))      ; ELR_EL1 := X30
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Nested BRK #0x205 inside +0x400
    (let ((lbl *cursor*))
      (emit-at b-205 (a64-b-eq (ash (- lbl b-205) -2)))
      (emit (a64-ldr-w 24 22 +mb-brk205-cnt+))
      (emit (a64-add-w-imm 24 24 1))
      (emit (a64-str-w 24 22 +mb-brk205-cnt+))
      (emit (a64-str-w 23 22 +mb-brk205-esr+))
      (emit (a64-mrs 3 0 4 0 1 24))      ; ELR_EL1 += 4
      (emit (a64-add-x-imm 24 24 4))
      (emit (a64-msr 3 0 4 0 1 24))
      (emit (a64-isb))
      (emit (a64-eret))))

  ;; +0x9C0: EL1h IRQ handler (Phase 1 vIRQ, Phase 3 CNTP PPI 30 & CNTV PPI 27)
  (setq *cursor* (+ +vbar-el1-pa+ #x9C0))
  (emit-imm64 20 +el1-mb+)
  (emit (a64-ldr-w 21 20 +mb-phase+))
  (emit (a64-cmp-w-imm 21 1))
  (let ((b-phys *cursor*))
    (emit 0)
    ;; Phase 1: virtual IRQ
    (emit (a64-ldr-w 22 20 +mb-virq-cnt+))
    (emit (a64-add-w-imm 22 22 1))
    (emit (a64-str-w 22 20 +mb-virq-cnt+))
    (emit (a64-hvc 2))                   ; EL2 clears VI | IMO
    (emit (a64-isb))
    (emit (a64-eret))
    ;; Phase 3: physical timer IRQ (CNTP 30 / CNTV 27)
    (let ((phys *cursor*))
      (emit-at b-phys (a64-b-ne (ash (- phys b-phys) -2)))
      (emit-imm64 21 +gicc-va+)          ; mapped VA for GICC (#x50042000)
      (emit (a64-ldr-w 22 21 #x00C))     ; W22 = GICC_IAR
      (emit (a64-cmp-w-imm 22 30))
      (let ((b-not-30 *cursor*))
        (emit 0)
        ;; PPI 30: CNTP
        (emit (a64-msr 3 3 14 2 1 31))   ; CNTP_CTL_EL0 = 0
        (emit (a64-ldr-w 23 20 +mb-cntp-cnt+))
        (emit (a64-add-w-imm 23 23 1))
        (emit (a64-str-w 23 20 +mb-cntp-cnt+))
        (emit (a64-str-w 22 20 +mb-cntp-iar+))
        (emit (a64-str-w 22 21 #x010))   ; GICC_EOIR = W22
        (emit (a64-isb))
        (emit (a64-eret))
        (let ((chk-27 *cursor*))
          (emit-at b-not-30 (a64-b-ne (ash (- chk-27 b-not-30) -2)))
          (emit (a64-cmp-w-imm 22 27))
          (let ((b-bad *cursor*))
            (emit 0)
            ;; PPI 27: CNTV
            (emit (a64-msr 3 3 14 3 1 31)) ; CNTV_CTL_EL0 = 0
            (emit (a64-ldr-w 23 20 +mb-cntv-cnt+))
            (emit (a64-add-w-imm 23 23 1))
            (emit (a64-str-w 23 20 +mb-cntv-cnt+))
            (emit (a64-str-w 22 20 +mb-cntv-iar+))
            (emit (a64-str-w 22 21 #x010)) ; GICC_EOIR = W22
            (emit (a64-isb))
            (emit (a64-eret))
            (let ((bad *cursor*))
              (emit-at b-bad (a64-b-ne (ash (- bad b-bad) -2)))
              (emit (a64-ldr-w 23 20 +mb-unexp+))
              (emit (a64-add-w-imm 23 23 1))
              (emit (a64-str-w 23 20 +mb-unexp+))
              (emit (a64-str-w 22 20 +mb-unexp-esr+))
              (emit (a64-b 0))))))))

  ;; +0xB00: EL1h FIQ handler (Phase 2 vFIQ)
  (setq *cursor* (+ +vbar-el1-pa+ #xB00))
  (emit-imm64 20 +el1-mb+)
  (emit (a64-ldr-w 22 20 +mb-vfiq-cnt+))
  (emit (a64-add-w-imm 22 22 1))
  (emit (a64-str-w 22 20 +mb-vfiq-cnt+))
  (emit (a64-hvc 4))                     ; EL2 clears VF | FMO
  (emit (a64-isb))
  (emit (a64-eret))

  ;; +0xB40: Lower-EL Sync handler (TBI0, WXN, UDF #0, SVC #0x10, SVC #0x20, SVC #0x205)
  (setq *cursor* (+ +vbar-el1-pa+ #xB40))
  (emit-imm64 16 +el1-mb+)
  (emit (a64-mrs 3 0 5 2 0 17))          ; ESR_EL1
  (emit (a64-mrs 3 0 6 0 0 18))          ; FAR_EL1
  (emit (a64-mrs 3 0 4 0 1 19))          ; ELR_EL1
  (let ((b-tbi    (emit-cmp-branch 17 +esr-tbi-l0+  20))
        (b-wxn    (emit-cmp-branch 17 +esr-wxn-el0+ 20))
        (b-udf    (emit-cmp-branch 17 +esr-undef+   20))
        (b-svc10  (emit-cmp-branch 17 +esr-svc-10+  20))
        (b-svc20  (emit-cmp-branch 17 +esr-svc-20+  20))
        (b-svc205 (emit-cmp-branch 17 +esr-svc-205+ 20)))
    ;; Unexpected Lower-EL Sync
    (emit (a64-ldr-w 21 16 +mb-unexp+))
    (emit (a64-add-w-imm 21 21 1))
    (emit (a64-str-w 21 16 +mb-unexp+))
    (emit (a64-str-w 17 16 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; Case 1: TBI0=0 L0 fault -> set TBI0=1 and retry
    (let ((lbl *cursor*))
      (emit-at b-tbi (a64-b-eq (ash (- lbl b-tbi) -2)))
      (emit (a64-ldr-w 21 16 +mb-tbi-cnt+))
      (emit (a64-add-w-imm 21 21 1))
      (emit (a64-str-w 21 16 +mb-tbi-cnt+))
      (emit (a64-str-w 17 16 +mb-tbi-esr+))
      (emit (a64-str-x 18 16 +mb-tbi-far+))
      (emit-imm64 21 +tcr-tbi0+)
      (emit (a64-msr 3 0 2 0 2 21))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Case 2: WXN=1 EL0 IAbort -> clear WXN=0, TLBI VMALLE1, and retry
    (let ((lbl *cursor*))
      (emit-at b-wxn (a64-b-eq (ash (- lbl b-wxn) -2)))
      (emit (a64-ldr-w 21 16 +mb-wxn-cnt+))
      (emit (a64-add-w-imm 21 21 1))
      (emit (a64-str-w 21 16 +mb-wxn-cnt+))
      (emit (a64-str-w 17 16 +mb-wxn-esr+))
      (emit (a64-str-x 18 16 +mb-wxn-far+))
      (emit-imm64 21 +sctlr-base+)
      (emit (a64-msr 3 0 1 0 0 21))
      (emit (a64-tlbi-vmalle1))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Case 3: EL0t UDF #0 -> advance ELR_EL1 += 4 and ERET
    (let ((lbl *cursor*))
      (emit-at b-udf (a64-b-eq (ash (- lbl b-udf) -2)))
      (emit (a64-ldr-w 21 16 +mb-udf-cnt+))
      (emit (a64-add-w-imm 21 21 1))
      (emit (a64-str-w 21 16 +mb-udf-cnt+))
      (emit (a64-str-w 17 16 +mb-udf-esr+))
      (emit (a64-add-x-imm 19 19 4))
      (emit (a64-msr 3 0 4 0 1 19))
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Case 4: SVC #0x10 -> PXN=1 at EL1 (EC=0x21) + EPD1=1 AT S1E1R probe
    (let ((lbl *cursor*))
      (emit-at b-svc10 (a64-b-eq (ash (- lbl b-svc10) -2)))
      (emit (a64-ldr-w 21 16 +mb-svc10-cnt+))
      (emit (a64-add-w-imm 21 21 1))
      (emit (a64-str-w 21 16 +mb-svc10-cnt+))
      (emit (a64-str-x 19 16 +mb-saved-elr+))
      ;; PXN=1 BLR -> Current-EL Sync +0x200 recovers to X30
      (emit-imm64 2 +pxn-page+)
      (emit (a64-blr 2))
      (emit-imm64 16 +el1-mb+)
      (emit-imm64 21 1)
      (emit (a64-str-w 21 16 +mb-after-pxn+))
      ;; EPD1=1 + TLBI + ISB -> AT S1E1R on TTBR1 VA faults (PAR=0x809)
      (emit-imm64 2 +epd1-va+)
      (emit-imm64 21 +tcr-epd1+)
      (emit (a64-msr 3 0 2 0 2 21))
      (emit (a64-tlbi-vmalle1))
      (emit (a64-isb))
      (emit (logior #xD5087800 2))        ; AT S1E1R, X2
      (emit (a64-isb))
      (emit (a64-mrs 3 0 7 4 0 3))        ; PAR_EL1
      (emit (a64-str-x 3 16 +mb-par-epd1+))
      ;; Clear EPD1=0 + ISB -> AT S1E1R succeeds (F=0, PA=0x80240000)
      (emit-imm64 21 +tcr-tbi0+)
      (emit (a64-msr 3 0 2 0 2 21))
      (emit (a64-isb))
      (emit (logior #xD5087800 2))        ; AT S1E1R, X2
      (emit (a64-isb))
      (emit (a64-mrs 3 0 7 4 0 3))        ; PAR_EL1
      (emit (a64-str-x 3 16 +mb-par-epd0+))
      ;; Return to EL0t
      (emit (a64-ldr-x 19 16 +mb-saved-elr+))
      (emit (a64-msr 3 0 4 0 1 19))
      (emit-imm64 21 0)
      (emit (a64-msr 3 0 4 0 0 21))       ; SPSR_EL1: EL0t
      (emit (a64-isb))
      (emit (a64-eret)))
    ;; Case 5: SVC #0x20 -> immediate ERET clears exclusive monitor
    (let ((lbl *cursor*))
      (emit-at b-svc20 (a64-b-eq (ash (- lbl b-svc20) -2)))
      (emit (a64-ldr-w 21 16 +mb-svc20-cnt+))
      (emit (a64-add-w-imm 21 21 1))
      (emit (a64-str-w 21 16 +mb-svc20-cnt+))
      (emit (a64-str-w 17 16 +mb-svc20-esr+))
      (emit (a64-eret)))
    ;; Case 6: SVC #0x205 -> save outer ELR_EL1/SPSR_EL1 on SP_EL1, nested BRK #0x205
    (let ((lbl *cursor*))
      (emit-at b-svc205 (a64-b-eq (ash (- lbl b-svc205) -2)))
      (emit (a64-ldr-w 21 16 +mb-svc205-cnt+))
      (emit (a64-add-w-imm 21 21 1))
      (emit (a64-str-w 21 16 +mb-svc205-cnt+))
      (emit (a64-sub-x-imm 31 31 16))
      (emit (a64-str-x 19 31 0))          ; save outer ELR_EL1
      (emit (a64-mrs 3 0 4 0 0 21))       ; save outer SPSR_EL1
      (emit (a64-str-x 21 31 8))
      (emit (a64-brk #x205))              ; nested EL1h -> EL1h
      (emit-imm64 16 +el1-mb+)
      (emit-imm64 21 1)
      (emit (a64-str-w 21 16 +mb-nested-ok+))
      (emit (a64-ldr-x 21 31 0))          ; restore outer ELR_EL1
      (emit (a64-msr 3 0 4 0 1 21))
      (emit (a64-ldr-x 21 31 8))          ; restore outer SPSR_EL1
      (emit (a64-msr 3 0 4 0 0 21))
      (emit (a64-add-x-imm 31 31 16))
      (emit (a64-isb))
      (emit (a64-eret))))
  (when (> *cursor* (+ +vbar-el1-pa+ #x1000))
    (error "VBAR_EL1 overflow: ~X" *cursor*)))

;; EL0t entry: Stages 1 (TBI0, WXN, SVC #0x10 PXN/EPD1), 2 (UDF #0, SVC #0x205
;; nested BRK #0x205), and 3 (exclusive monitor across SVC #0x20 + ERET).
(defun emit-el0-entry ()
  (setq *cursor* +el0-entry+)
  (emit-imm64 10 +el0-mb+)

  ;; Stage 1a: Tagged pointer load (traps TBI0=0 L0 fault, retries with TBI0=1)
  (emit-imm64 1 +tbi-tagged+)
  (emit (a64-ldr-w 0 1 0))
  (emit (a64-str-w 0 10 +mb0-tbi-val+))

  ;; Stage 1b: BLR to writable page (traps WXN=1 EC=0x20, retries with WXN=0)
  (emit-imm64 2 +wxn-page+)
  (emit (a64-blr 2))
  (emit (a64-str-w 0 10 +mb0-wxn-val+))

  ;; Stages 1c & 1d: Enter EL1h via SVC #0x10 for PXN and EPD1 tests
  (emit (a64-svc #x10))

  ;; Stage 2a: EL0t UDF #0 (EC=0x00, ISS=0)
  (emit (a64-udf0))
  (emit-imm64 1 1)
  (emit (a64-str-w 1 10 +mb0-after-udf+))

  ;; Stage 2c: Nested EL1h -> EL1h BRK #0x205 via SVC #0x205
  (emit (a64-svc #x205))
  (emit-imm64 1 1)
  (emit (a64-str-w 1 10 +mb0-after-svc+))

  ;; Stage 3b: Exclusive monitor (baseline succeeds 0, across SVC+ERET fails 1)
  (emit-imm64 1 (+ +el0-mb+ +mb0-excl-word+))
  (emit (a64-ldaxr-w 0 1))
  (emit-imm64 3 +excl-ok-val+)
  (emit (a64-stlxr-w 2 3 1))
  (emit (a64-str-w 0 10 +mb0-ok-old+))
  (emit (a64-str-w 2 10 +mb0-ok-st+))
  (emit (a64-ldr-w 4 1 0))
  (emit (a64-str-w 4 10 +mb0-ok-mem+))
  (emit (a64-ldaxr-w 0 1))
  (emit (a64-svc #x20))
  (emit-imm64 3 +excl-bad-val+)
  (emit (a64-stlxr-w 2 3 1))
  (emit (a64-str-w 0 10 +mb0-eret-old+))
  (emit (a64-str-w 2 10 +mb0-eret-st+))
  (emit (a64-ldr-w 4 1 0))
  (emit (a64-str-w 4 10 +mb0-eret-mem+))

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
  (w32-mmio #x700F0000 1)
  (dotimes (i 56)
    (emit-at (+ +el1-mb+ (* i 4)) 0))
  (dotimes (i 24)
    (emit-at (+ +el0-mb+ (* i 4)) 0))
  (emit-at +tbi-pa+ +tbi-want+)
  (emit-at (+ +el0-mb+ +mb0-excl-word+) +excl-init+)

  (build-page-tables)
  (emit-helper-pages)
  (emit-el3-stub)
  (emit-el2-entry)
  (emit-vbar-el2)
  (emit-el1-entry)
  (emit-vbar-el1)
  (emit-el0-entry)

  ;; Release CCPLEX core 0 from TZRAM (EL3 -> NS EL2h -> NS EL1h -> EL0t)
  (w32-mmio (+ +pmc+ #x30) (logior #x100 0))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 15))
  (w32-mmio (+ +pmc+ #x30) (logior #x100 14))
  (w32-mmio (+ +flow+ #x40) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((steps 0)
        (advanced nil))
    (loop while (and (< steps 10000)
                     (/= (dev-dma-read32 (+ +el0-mb+ +mb0-done+)) +done-val+))
          do (ccplex-step)
             (incf steps)
             (when (and (not advanced)
                        (= (dev-dma-read32 (+ +el1-mb+ +mb-arm-timers+)) 1))
               (soc-advance 10)
               (setq advanced t))))

  (let ((par1 (r64-dma (+ +el1-mb+ +mb-par-epd1+)))
        (par0 (r64-dma (+ +el1-mb+ +mb-par-epd0+))))
    (check "Stage 1 MMU security (TBI0, WXN, PXN, EPD1)"
           (list (dev-dma-read32 (+ +el1-mb+ +mb-tbi-cnt+))
                 (dev-dma-read32 (+ +el1-mb+ +mb-tbi-esr+))
                 (r64-dma (+ +el1-mb+ +mb-tbi-far+))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-tbi-val+))
                 (dev-dma-read32 (+ +el1-mb+ +mb-wxn-cnt+))
                 (dev-dma-read32 (+ +el1-mb+ +mb-wxn-esr+))
                 (r64-dma (+ +el1-mb+ +mb-wxn-far+))
                 (dev-dma-read32 (+ +el0-mb+ +mb0-wxn-val+))
                 (dev-dma-read32 (+ +el1-mb+ +mb-svc10-cnt+))
                 (dev-dma-read32 (+ +el1-mb+ +mb-pxn-cnt+))
                 (dev-dma-read32 (+ +el1-mb+ +mb-pxn-esr+))
                 (r64-dma (+ +el1-mb+ +mb-pxn-far+))
                 (dev-dma-read32 (+ +el1-mb+ +mb-after-pxn+))
                 par1
                 (logand par0 1)
                 (logand par0 #xFFFFFFFFF000))
           (list 1 +esr-tbi-l0+ +tbi-tagged+ +tbi-want+
                 1 +esr-wxn-el0+ +wxn-page+ +wxn-want+
                 1 1 +esr-pxn-el1+ +pxn-page+ 1
                 +par-epd1-l0+ 0 +tbi-pa+)))
  (check "Stage 2 Exception matrix (UDF #0, TSC=1 SMC->EL2, nested BRK #0x205)"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-udf-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-udf-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-udf+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el2-smc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el2-smc-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-svc205-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-brk205-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-brk205-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-nested-ok+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-after-svc+)))
         (list 1 +esr-undef+ 1
               1 +esr-smc-0+
               1 1 +esr-brk-205+ 1 1))
  (check "Stage 3 SPSel (EL1t/EL1h) and exclusive monitor across SVC+ERET"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-el1t-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1t-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1t-spsr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1t-sp+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1h-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1h-esr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1h-spsr+))
               (dev-dma-read32 (+ +el1-mb+ +mb-el1h-sp+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-ok-old+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-ok-st+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-ok-mem+))
               (dev-dma-read32 (+ +el1-mb+ +mb-svc20-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-svc20-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-eret-old+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-eret-st+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-eret-mem+)))
         (list 1 +esr-brk-101+ 4 +sp0+
               1 +esr-brk-102+ 5 +sp1+
               +excl-init+ 0 +excl-ok-val+
               1 +esr-svc-20+
               +excl-ok-val+ 1 +excl-ok-val+))
  (check "Stage 4 Hypervisor vIRQ/vFIQ and dual timer CNTP/CNTV"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-el2-hvc-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-virq-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-vfiq-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-cntp-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-cntp-iar+))
               (dev-dma-read32 (+ +el1-mb+ +mb-cntv-cnt+))
               (dev-dma-read32 (+ +el1-mb+ +mb-cntv-iar+)))
         (list 5 1 1 1 30 1 27))
  (check "Zero unexpected faults, done, unmapped == 0"
         (list (dev-dma-read32 (+ +el1-mb+ +mb-unexp+))
               (dev-dma-read32 (+ +el1-mb+ +mb-unexp-esr+))
               (dev-dma-read32 (+ +el0-mb+ +mb0-done+))
               *soc-unmapped*)
         (list 0 0 +done-val+ 0))
  (format t "nx_ccplex_horizon_milestone_slice205: all passed~%"))

(run-test)
