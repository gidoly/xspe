;;;; Switch/NX LLE Grand Milestone Slice 250:
;;;; Unified 4-Core SMP Cold-Boot Milestone (BPMP -> CCPLEX EL3 -> EL2 -> EL1h -> EL0t)
;;;; combining Slices 246-249 under a live Stage-1 4 KiB L3 MMU:
;;;;
;;;;   1) Live BPMP -> 4-Core CCPLEX EL3 -> EL2h -> EL1h cold boot:
;;;;      - All 4 cores in EL3: CPTR_EL3=0, CNTFRQ_EL0=19200000, CNTHCTL_EL2=3, CNTKCTL_EL1=3,
;;;;        GICD_IGROUPR0=#xFFFFFFFF, GICD_ISENABLER0=#x4800FFFF (PPI 30 | PPI 27 | SGIs 0..15),
;;;;        GICC_PMR=#xFF, GICC_CTLR=#x0B.
;;;;      - Core 0 in EL3: GICD_IGROUPR2=#xFFFFFFFF, GICD_ITARGETSR16=#x00000004 (SPI 64 -> Core 2),
;;;;        GICD_IPRIORITYR16=#x00000020, GICD_ISENABLER2=1, GICD_CTLR=3, SYSCTR=1, wakes Cores 1..3.
;;;;   2) Stage-1 4 KiB L3 MMU (T0SZ=25, AS=1, A1=0) enabled on all 4 cores in EL1h:
;;;;      - EL1 code/data/tables: AP=00 (#x703); EL0 code/stack/shared: AP=01 (#x743).
;;;;      - Device-nGnRnE (#x707): GIC (#x50041000, #x50042000), PMC (#x7000E000), SYSCTR (#x700F0000).
;;;;      - VA_RO (#x80220000): AP=11 (#x7C3); VA_NX (#x80221000): UXN=1 | AP=01.
;;;;   3) Live GICv2 + Generic Timer tests with MMU enabled:
;;;;      - All 4 cores fire & handle CNTP (PPI 30, NS prio #x20) and CNTV (PPI 27, NS prio #x40)
;;;;        via live VBAR_EL1+0x280, verifying live GICC_RPR & GICD_ISACTIVER0 before EOIR and
;;;;        idle #xFF / 0 after EOIR.
;;;;      - Core 0 triggers GICD_SGIR Filter 1 (all other cores, SGI #5) -> Cores 1..3 only.
;;;;      - Core 0 pends SPI 64 (GICD_ISPENDR2) targeted to Core 2 -> Core 2 only.
;;;;   4) Core 0 ASID=1/2 switching & TLBI VAE1IS / TLBI VMALLE1IS live VA_ALIAS remap.
;;;;   5) All 4 cores drop to EL0t (no MPIDR_EL1 read in EL0):
;;;;      - Read VA_RO, fault on store (EC=#x24, DFSC=#x0F), recover (ELR_EL1 += 4).
;;;;      - Core 0 BLR VA_NX -> Instruction Abort (EC=#x20, IFSC=#x0F), resume via X30.
;;;;      - Finish cleanly via SVC #0x7F; Core 0 writes PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2500000.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-gic-timer-mmu-grand-milestone-slice250
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-gic-timer-mmu-grand-milestone-slice250)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice250 check failed"))))

;; Physical MMIO bases (Tegra X1)
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +sysctr+        #x700F0000)
(defconstant +tzram+         #x7C010000)

;; CCPLEX layout (TZRAM / DRAM, 4 KiB aligned)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011800)
(defconstant +sp3-base+      #x7C016800)
(defconstant +el1-entry+     #x80012000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-irq-el1h+  #x80014C00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)

;; 4 KiB Stage-1 page tables (T0SZ=25, TG0=4K, AS=1, A1=0)
(defconstant +pt1-l1+        #x80040000) ; ASID=1 L1
(defconstant +pt1-l2-lo+     #x80041000) ; ASID=1 L2 for VA_ALIAS (#x00400000)
(defconstant +pt1-l3-lo+     #x80042000) ; ASID=1 L3 for VA_ALIAS
(defconstant +pt-l2-dev+     #x80043000) ; shared L2 for 0x40000000..0x7FFFFFFF
(defconstant +pt-l3-gic+     #x80044000) ; shared L3 for 0x50000000..0x501FFFFF
(defconstant +pt-l3-pmc+     #x80045000) ; shared L3 for 0x70000000..0x701FFFFF
(defconstant +pt-l2-dram+    #x80046000) ; shared L2 for 0x80000000..0xBFFFFFFF
(defconstant +pt-l3-d0+      #x80047000) ; shared L3 for 0x80000000..0x801FFFFF
(defconstant +pt-l3-d1+      #x80048000) ; shared L3 for 0x80200000..0x803FFFFF
(defconstant +pt2-l1+        #x80049000) ; ASID=2 L1
(defconstant +pt2-l2-lo+     #x8004A000) ; ASID=2 L2 for VA_ALIAS
(defconstant +pt2-l3-lo+     #x8004B000) ; ASID=2 L3 for VA_ALIAS

;; EL2 / EL0 addresses
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Dedicated fault test pages & ASID alias backing pages
(defconstant +va-ro+         #x80220000)
(defconstant +va-nx+         #x80221000)
(defconstant +pa-a+          #x80230000)
(defconstant +pa-b+          #x80231000)
(defconstant +pa-c+          #x80232000)
(defconstant +va-alias+      #x00400000)

;; Stage-1 descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703) ; AttrIndx=0 Normal WB, AP=00, nG=0
(defconstant +pte-el1-dev+   #x707) ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0
(defconstant +pte-el0-rw+    #x743) ; AttrIndx=0 Normal WB, AP=01, nG=0
(defconstant +pte-ro+        #x7C3) ; AttrIndx=0 Normal WB, AP=11, nG=0
(defconstant +pte-nx+        (logior (ash 1 54) #x743)) ; UXN=1 | AP=01
(defconstant +pte-el1-ng+    #xF03) ; AttrIndx=0 Normal WB, AP=00, nG=1

;; MMU / control register constants
(defconstant +asid-1+        1)
(defconstant +asid-2+        2)
(defconstant +ttbr0-asid1+   (logior (ash +asid-1+ 48) +pt1-l1+))
(defconstant +ttbr0-asid2+   (logior (ash +asid-2+ 48) +pt2-l1+))
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005)         ; M=1, C=1, I=1
(defconstant +tlbi-va-asid1+ (logior (ash +asid-1+ 48) (ash +va-alias+ -12)))

;; Boot / completion / fault constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2500004)
(defconstant +done-mark+     #xD2500000)
(defconstant +ro-magic+      #x2020BEEF)
(defconstant +ro-bad-store+  #xBAD0DEAD)
(defconstant +magic-a+       #xA11A500A)
(defconstant +magic-b+       #xB11A500B)
(defconstant +magic-c+       #xC11A500C)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, imm16=0x7F
(defconstant +esr-ro-dabt+   #x9200004F) ; EC=0x24, IL=1, WnR=1, DFSC=0x0F (L3 perm)
(defconstant +esr-nx-iabt+   #x8200000F) ; EC=0x20, IL=1, IFSC=0x0F (L3 perm)

;; GICv2 / Generic Timer constants
(defconstant +ppi-cntp+      30)
(defconstant +ppi-cntv+      27)
(defconstant +sgi-other-id+  5)
(defconstant +spi-64+        64)
(defconstant +bit-cntp+      #x40000000) ; 1 << 30
(defconstant +bit-cntv+      #x08000000) ; 1 << 27
(defconstant +isenabler0+    #x4800FFFF) ; PPI 30 | PPI 27 | SGIs 0..15
(defconstant +iprio-r6+      #x40000000) ; ID 27 (CNTV) = #x40 (NS -> internal #xA0)
(defconstant +iprio-r7+      #x00200000) ; ID 30 (CNTP) = #x20 (NS -> internal #x90)
(defconstant +itarget-r16+   #x00000004) ; SPI 64 -> Core 2 (0x04)
(defconstant +iprio-r16+     #x00000020) ; SPI 64 = #x20 (NS)
(defconstant +sgi-other-5+   #x01000005) ; Filter 1 (all other), SGI #5
(defconstant +rpr-cntp+      #x20)
(defconstant +rpr-cntv+      #x40)
(defconstant +rpr-idle+      #xFF)

;; Mailbox offsets from +shared+ (all < #x300)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el0-seen+       #x030) ; 4 words
(defconstant +mb-el0-spsr+       #x040) ; 4 words
(defconstant +mb-done-esr+       #x050) ; 4 words
(defconstant +mb-el1-ready+      #x060)
(defconstant +mb-svc-done-cnt+   #x064)
(defconstant +mb-done-flag+      #x068)
(defconstant +mb-unexp-cnt+      #x06C)
(defconstant +mb-unexp-esr+      #x070)
(defconstant +mb-b1+             #x074) ; after CNTP
(defconstant +mb-b2+             #x078) ; after CNTV
(defconstant +mb-b-sgi-go+       #x07C) ; before SGI Filter 1 send
(defconstant +mb-b-sgi-done+     #x080) ; after SGI Filter 1
(defconstant +mb-b-spi-go+       #x084) ; before SPI 64 pend
(defconstant +mb-b-spi-done+     #x088) ; after SPI 64
(defconstant +mb-b-mmu+          #x08C) ; after Core 0 ASID/TLBI test
(defconstant +mb-sgi-total+      #x090)
(defconstant +mb-spi-total+      #x094)
;; CNTP (PPI 30) per-core results (4 words each)
(defconstant +mb-cntp-iar+       #x0A0)
(defconstant +mb-cntp-cnt+       #x0B0)
(defconstant +mb-cntp-ctl+       #x0C0)
(defconstant +mb-cntp-rpr-in+    #x0D0)
(defconstant +mb-cntp-act-in+    #x0E0)
(defconstant +mb-cntp-rpr-after+ #x0F0)
(defconstant +mb-cntp-act-after+ #x100)
;; CNTV (PPI 27) per-core results (4 words each)
(defconstant +mb-cntv-iar+       #x110)
(defconstant +mb-cntv-cnt+       #x120)
(defconstant +mb-cntv-ctl+       #x130)
(defconstant +mb-cntv-rpr-in+    #x140)
(defconstant +mb-cntv-act-in+    #x150)
(defconstant +mb-cntv-rpr-after+ #x160)
(defconstant +mb-cntv-act-after+ #x170)
;; SGI Filter 1 & SPI 64 results (4 words each)
(defconstant +mb-sgi-iar+        #x180) ; expected (0 5 5 5)
(defconstant +mb-sgi-cnt+        #x190) ; expected (0 1 1 1)
(defconstant +mb-spi-iar+        #x1A0) ; expected (0 0 64 0)
(defconstant +mb-spi-cnt+        #x1B0) ; expected (0 0 1 0)
;; ASID / TLBI results (written by Core 0 in EL1h)
(defconstant +mb-alias-a+        #x1C0)
(defconstant +mb-alias-b+        #x1C4)
(defconstant +mb-alias-c+        #x1C8)
(defconstant +mb-alias-b2+       #x1CC)
(defconstant +mb-alias-vmall+    #x1D0)
;; VA_RO read & Data Abort results (4 words each)
(defconstant +mb-ro-read+        #x1E0)
(defconstant +mb-ro-dabt-esr+    #x1F0)
(defconstant +mb-ro-dabt-far+    #x200)
(defconstant +mb-ro-dabt-cnt+    #x210)
;; VA_NX Instruction Abort results (Core 0)
(defconstant +mb-nx-iabt-esr+    #x220)
(defconstant +mb-nx-iabt-far+    #x224)
(defconstant +mb-nx-iabt-cnt+    #x228)
(defconstant +mb-nx-ret-ok+      #x22C)

;; Low-level SoC helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa (logand v #xFFFFFFFF) +all+))

(defun w64 (pa v)
  (declare (type u64 pa) (type u64 v))
  (w32 pa (logand v #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash v -32) #xFFFFFFFF)))

(defun r32 (pa)
  (declare (type u32 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

(defun r32-range (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

;; ARM32 (BPMP) helpers
(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 helpers
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-ret ()                 #xD65F03C0)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
(defun a64-blr (rn)               (logior #xD63F0000 (ash rn 5)))
(defun a64-tlbi-vae1is (rt)       (logior #xD5088320 (logand rt 31))) ; SYS #0,c8,c3,#1,Xt
(defun a64-tlbi-vmalle1is ()      #xD508831F)                        ; SYS #0,c8,c3,#0,XZR
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-w (rd rn rm)       (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-w-imm (rd rn s)    (logior #x53007C00 (ash (logand s 31) 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

(defvar *emit-pc* 0)
(declaim (type u32 *emit-pc*))

(defun emit-at (addr)
  (declare (type u32 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u32 addr insn))
  (w32 addr insn))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (let ((h0 (logand val #xFFFF))
        (h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd h0 0))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun emit-barrier (mb-off)
  (emit (a64-dsb-ish))
  (emit-imm32 24 (+ +shared+ mb-off))
  (emit-atomic-inc 24 25 26)
  (emit-wait-eq 20 mb-off 4))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

(defun emit-vec-branch (base off target)
  (let ((pc (+ base off)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr esr-op1)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 esr-op1 5 2 0 25))
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Stage 0: Build shared 4 KiB Stage-1 L1/L2/L3 page tables for ASID=1 and ASID=2
(defun zero-page (pa)
  (dotimes (i 1024)
    (w32 (+ pa (* i 4)) 0)))

(defun setup-page-tables ()
  (dolist (pt (list +pt1-l1+ +pt1-l2-lo+ +pt1-l3-lo+
                    +pt-l2-dev+ +pt-l3-gic+ +pt-l3-pmc+
                    +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+
                    +pt2-l1+ +pt2-l2-lo+ +pt2-l3-lo+))
    (zero-page pt))

  ;; ASID=1 L1: [0] -> VA_ALIAS L2, [1] -> dev L2, [2] -> DRAM L2
  (w64 (+ +pt1-l1+ (* 0 8)) (logior +pt1-l2-lo+ +pte-table+))
  (w64 (+ +pt1-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt1-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))

  ;; ASID=1 VA_ALIAS (#x00400000): L2[2] -> L3[0] = PA_A (nG=1, AP=00)
  (w64 (+ +pt1-l2-lo+ (* 2 8)) (logior +pt1-l3-lo+ +pte-table+))
  (w64 (+ +pt1-l3-lo+ (* 0 8)) (logior +pa-a+ +pte-el1-ng+))

  ;; ASID=2 L1: [0] -> VA_ALIAS L2 (PA_C), [1] -> dev L2, [2] -> DRAM L2
  (w64 (+ +pt2-l1+ (* 0 8)) (logior +pt2-l2-lo+ +pte-table+))
  (w64 (+ +pt2-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt2-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))

  ;; ASID=2 VA_ALIAS (#x00400000): L2[2] -> L3[0] = PA_C (nG=1, AP=00)
  (w64 (+ +pt2-l2-lo+ (* 2 8)) (logior +pt2-l3-lo+ +pte-table+))
  (w64 (+ +pt2-l3-lo+ (* 0 8)) (logior +pa-c+ +pte-el1-ng+))

  ;; Device mappings: GIC (#x50041000/#x50042000) -> L1[1], L2[128], L3[#x41/#x42]
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* #x41 8)) (logior #x50041000 +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* #x42 8)) (logior #x50042000 +pte-el1-dev+))

  ;; Device mappings: PMC (#x7000E000) & SYSCTR (#x700F0000) -> L1[1], L2[384], L3[#x0E/#xF0]
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* #x0E 8)) (logior #x7000E000 +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* #xF0 8)) (logior #x700F0000 +pte-el1-dev+))

  ;; DRAM L2: [0] = #x80000000..#x801FFFFF, [1] = #x80200000..#x803FFFFF
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))

  ;; L3 d0: EL1 RW (#x703, AP=00) everywhere, except +shared+ (#x80020000) = EL0 RW (#x743)
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))

  ;; L3 d1: EL0 RW (#x743, AP=01) everywhere, with overrides for VA_RO (#x7C3) and VA_NX (UXN=1)
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  (w64 (+ +pt-l3-d1+ (* #x20 8)) (logior +va-ro+ +pte-ro+))
  (w64 (+ +pt-l3-d1+ (* #x21 8)) (logior +va-nx+ +pte-nx+))

  ;; Seed VA_RO, VA_NX (RET instruction), and PA_A/PA_B/PA_C
  (w32 +va-ro+ +ro-magic+)
  (w32 +va-nx+ (a64-ret))
  (w32 +pa-a+  +magic-a+)
  (w32 +pa-b+  +magic-b+)
  (w32 +pa-c+  +magic-c+))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE
                       #x100                            ; 5: CRAIL (0)
                       #x10F                            ; 6: C0NC (15)
                       #x10E                            ; 7: CE0 (14)
                       (+ +sb+ #x30)                    ; 8: SB_AA64_RESET_LOW
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  (emit #xE3A00101)
  (emit #xE3800801)
  (emit #xE3800C08)
  (emit-bpmp-store-lit 0 1)
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core CCPLEX EL3 -> EL2h
(defun emit-ccplex-el3 ()
  (emit-unexp-handler +el3-unexp+ 6)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-at +tzram+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))                   ; CurrentEL = 12
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 = 3
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
  ;; Core 0 configures shared GICD SPI 64, enables GICD & SYSCTR, and wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x088))                         ; GICD_IGROUPR2 (SPI 64..95 -> Grp1 NS)
    (emit-imm32 9 +itarget-r16+)
    (emit (a64-strw 9 8 #x840))                         ; GICD_ITARGETSR16: SPI 64 -> Core 2
    (emit-imm32 9 +iprio-r16+)
    (emit (a64-strw 9 8 #x440))                         ; GICD_IPRIORITYR16: SPI 64 = #x20
    (emit-imm32 9 1)
    (emit (a64-strw 9 8 #x108))                         ; GICD_ISENABLER2: SPI 64
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR (EnableGrp0 | EnableGrp1)
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))                            ; SYSCTR enable
    (emit-imm32 11 +pmc-toggle+)
    (emit-imm32 9 #x109) (emit (a64-strw 9 11 0))       ; CE1
    (emit-imm32 9 #x10A) (emit (a64-strw 9 11 0))       ; CE2
    (emit-imm32 9 #x10B) (emit (a64-strw 9 11 0))       ; CE3
    (emit-imm32 11 (+ +sb+ #x30))
    (emit-imm32 9 +tzram+) (emit (a64-strw 9 11 0))
    (emit-imm32 9 0)       (emit (a64-strw 9 11 4))
    (emit-imm32 11 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+) (emit (a64-strw 9 11 0))
    (emit (a64-dsb-ish))
    (let ((lbl *emit-pc*)) (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  ;; Banked per-core GICD SGI/PPI config + GICC interface enable on ALL 4 cores in EL3
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 (SGIs/PPIs -> Grp1 NS)
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 (PPI 30 | PPI 27 | SGIs 0..15)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = 0xFF
  (emit-imm32 9 #x0B)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = 0x0B
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h -> EL1h
(defun emit-ccplex-el2 ()
  (emit-unexp-handler +el2-unexp+ 4)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit (a64-movz 9 #x8000 1))
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2 = RW(31)
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 3: 4-Core EL0t (+el0-entry+, X19 = core_id, never read MPIDR_EL1 in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))

  ;; All 4 cores: Read VA_RO (succeeds), then store to VA_RO (EL0 Data Abort, EC=#x24, DFSC=#x0F)
  (emit-imm32 9 +va-ro+)
  (emit (a64-ldrw 10 9 0))
  (emit (a64-strw 10 21 +mb-ro-read+))
  (emit-imm32 10 +ro-bad-store+)
  (emit (a64-strw 10 9 0))                              ; FAULTS -> handler does ELR_EL1 += 4

  ;; Core 0 only: BLR VA_NX (EL0 Instruction Abort, EC=#x20, IFSC=#x0F; handler sets ELR_EL1 = X30)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-skip *emit-pc*))
    (emit 0)
    (emit-imm32 9 +va-nx+)
    (emit (a64-blr 9))                                  ; FAULTS -> handler returns via X30
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-nx-ret-ok+))
    (let ((lbl *emit-pc*)) (patch32 b-skip (a64-b-ne (ash (- lbl b-skip) -2)))))

  ;; All 4 cores finish cleanly via SVC #0x7F
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core EL1h (MMU ON -> Timers -> SGI Filter 1 -> SPI 64 -> ASID/TLBI -> EL0t)
(defun emit-ccplex-el1 ()
  (emit-unexp-handler +el1-unexp+ 0)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-el1h+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)

  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1

  ;; Configure & enable Stage-1 4 KiB L3 MMU (ASID=1 initially)
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))                         ; MAIR_EL1
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))                          ; TCR_EL1
  (emit-imm64 9 +ttbr0-asid1+)
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1 (ASID=1, PT1)
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))                          ; SCTLR_EL1 (M=1, C=1, I=1)
  (emit (a64-isb))

  ;; Per-core banked GICC enable (NS view) and distinct PPI priorities
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = 1
  (emit-imm32 23 +gicd+)
  (emit-imm32 9 +iprio-r6+)
  (emit (a64-strw 9 23 #x418))                          ; GICD_IPRIORITYR6: PPI 27 (CNTV) = #x40
  (emit-imm32 9 +iprio-r7+)
  (emit (a64-strw 9 23 #x41C))                          ; GICD_IPRIORITYR7: PPI 30 (CNTP) = #x20
  (emit-barrier +mb-el1-ready+)

  ;; --- Test 1 (All 4): CNTP (PPI 30) ---
  (emit-imm32 9 16)
  (emit (a64-add-x-lsl 9 9 19 3))
  (emit (a64-msr 3 3 14 2 0 9))                         ; CNTP_TVAL_EL0
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 14 2 1 9))                         ; CNTP_CTL_EL0 = 1
  (emit (a64-isb))
  (emit (a64-daifclr-irq))
  (emit-wait-eq 21 +mb-cntp-cnt+ 1)
  (emit (a64-daifset-irq))
  (emit-imm32 8 +gicc+)
  (emit (a64-ldrw 9 8 #x014))                           ; GICC_RPR (idle #xFF)
  (emit (a64-strw 9 21 +mb-cntp-rpr-after+))
  (emit-imm32 23 +gicd+)
  (emit (a64-ldrw 9 23 #x300))                          ; GICD_ISACTIVER0
  (emit-imm32 10 +bit-cntp+)
  (emit (a64-and-w 9 9 10))
  (emit (a64-strw 9 21 +mb-cntp-act-after+))
  (emit-barrier +mb-b1+)

  ;; --- Test 2 (All 4): CNTV (PPI 27) ---
  (emit-imm32 9 16)
  (emit (a64-add-x-lsl 9 9 19 3))
  (emit (a64-msr 3 3 14 3 0 9))                         ; CNTV_TVAL_EL0
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 14 3 1 9))                         ; CNTV_CTL_EL0 = 1
  (emit (a64-isb))
  (emit (a64-daifclr-irq))
  (emit-wait-eq 21 +mb-cntv-cnt+ 1)
  (emit (a64-daifset-irq))
  (emit-imm32 8 +gicc+)
  (emit (a64-ldrw 9 8 #x014))                           ; GICC_RPR (idle #xFF)
  (emit (a64-strw 9 21 +mb-cntv-rpr-after+))
  (emit-imm32 23 +gicd+)
  (emit (a64-ldrw 9 23 #x300))                          ; GICD_ISACTIVER0
  (emit-imm32 10 +bit-cntv+)
  (emit (a64-and-w 9 9 10))
  (emit (a64-strw 9 21 +mb-cntv-act-after+))
  (emit-barrier +mb-b2+)

  ;; --- Test 3 (All 4): GICD_SGIR Filter 1 (all other cores, SGI #5) ---
  (emit (a64-daifclr-irq))
  (emit-barrier +mb-b-sgi-go+)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 23 +gicd+)
    (emit-imm32 9 +sgi-other-5+)
    (emit (a64-strw 9 23 #xF00))                        ; GICD_SGIR: Filter 1, SGI #5
    (emit-wait-eq 20 +mb-sgi-total+ 3)
    (let ((b-done *emit-pc*))
      (emit 0)
      (let ((lbl *emit-pc*)) (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2))))
      (emit-wait-eq 21 +mb-sgi-cnt+ 1)
      (let ((lbl *emit-pc*)) (patch32 b-done (a64-b (ash (- lbl b-done) -2))))))
  (emit (a64-daifset-irq))
  (emit-barrier +mb-b-sgi-done+)

  ;; --- Test 4 (Core 0 -> Core 2): Targeted SPI 64 via GICD_ISPENDR2 ---
  (emit (a64-daifclr-irq))
  (emit-barrier +mb-b-spi-go+)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +gicd+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x208))                        ; GICD_ISPENDR2: pend SPI 64
    (let ((lbl *emit-pc*)) (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))
  (emit-wait-eq 20 +mb-spi-total+ 1)
  (emit (a64-daifset-irq))
  (emit-barrier +mb-b-spi-done+)

  ;; --- Test 5 (Core 0): ASID=1/2 switching + live TLBI VAE1IS / VMALLE1IS ---
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 9 +va-alias+)
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 20 +mb-alias-a+))                ; PA_A
    (emit-imm32 11 +pt1-l3-lo+)
    (emit-imm64 12 (logior +pa-b+ +pte-el1-ng+))
    (emit (a64-strx 12 11 0))
    (emit (a64-dsb-ish))
    (emit-imm64 13 +tlbi-va-asid1+)
    (emit (a64-tlbi-vae1is 13))
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 20 +mb-alias-b+))                ; PA_B
    (emit-imm64 13 +ttbr0-asid2+)
    (emit (a64-msr 3 0 2 0 0 13))
    (emit (a64-isb))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 20 +mb-alias-c+))                ; PA_C
    (emit-imm64 13 +ttbr0-asid1+)
    (emit (a64-msr 3 0 2 0 0 13))
    (emit (a64-isb))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 20 +mb-alias-b2+))               ; PA_B
    (emit (a64-dsb-ish))
    (emit (a64-tlbi-vmalle1is))
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 20 +mb-alias-vmall+))            ; PA_B
    (let ((lbl *emit-pc*)) (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-barrier +mb-b-mmu+)

  ;; Drop all 4 cores to EL0t (SPSR_EL1 = 0, SP_EL0 initialized)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; Live VBAR_EL1+0x280 IRQ handler (uses X10..X16; preserves X19, X20, X21, X23)
  (emit-at +el1-irq-el1h+)
  (emit-imm32 10 +gicc+)
  (emit (a64-ldrw 11 10 #x00C))                         ; w11 = GICC_IAR
  (emit-imm32 14 #x3FF)
  (emit (a64-and-w 14 11 14))                           ; w14 = INTID
  (emit-imm32 12 +shared+)
  (emit (a64-add-x-lsl 15 12 19 2))                     ; x15 = +shared+ + core*4
  (emit (a64-ldrw 16 10 #x014))                         ; w16 = GICC_RPR
  (emit-imm32 13 +gicd+)
  (emit (a64-ldrw 13 13 #x300))                         ; w13 = GICD_ISACTIVER0

  (let ((b-eoirs nil))
    ;; CNTP: PPI 30
    (emit (a64-cmp-w-imm 14 +ppi-cntp+))
    (let ((b-next *emit-pc*))
      (emit 0)
      (emit (a64-strw 11 15 +mb-cntp-iar+))
      (emit (a64-strw 16 15 +mb-cntp-rpr-in+))
      (emit (a64-strw 13 15 +mb-cntp-act-in+))
      (emit (a64-mrs 3 3 14 2 1 13))
      (emit (a64-strw 13 15 +mb-cntp-ctl+))
      (emit-imm32 13 0)
      (emit (a64-msr 3 3 14 2 1 13))                    ; Disable CNTP
      (emit (a64-ldrw 13 15 +mb-cntp-cnt+))
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 15 +mb-cntp-cnt+))
      (push *emit-pc* b-eoirs)
      (emit 0)
      (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

    ;; CNTV: PPI 27
    (emit (a64-cmp-w-imm 14 +ppi-cntv+))
    (let ((b-next *emit-pc*))
      (emit 0)
      (emit (a64-strw 11 15 +mb-cntv-iar+))
      (emit (a64-strw 16 15 +mb-cntv-rpr-in+))
      (emit (a64-strw 13 15 +mb-cntv-act-in+))
      (emit (a64-mrs 3 3 14 3 1 13))
      (emit (a64-strw 13 15 +mb-cntv-ctl+))
      (emit-imm32 13 0)
      (emit (a64-msr 3 3 14 3 1 13))                    ; Disable CNTV
      (emit (a64-ldrw 13 15 +mb-cntv-cnt+))
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 15 +mb-cntv-cnt+))
      (push *emit-pc* b-eoirs)
      (emit 0)
      (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

    ;; SGI #5 (Filter 1: Cores 1..3)
    (emit (a64-cmp-w-imm 14 +sgi-other-id+))
    (let ((b-next *emit-pc*))
      (emit 0)
      (emit (a64-strw 11 15 +mb-sgi-iar+))
      (emit (a64-ldrw 13 15 +mb-sgi-cnt+))
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 15 +mb-sgi-cnt+))
      (emit-imm32 13 (+ +shared+ +mb-sgi-total+))
      (emit-atomic-inc 13 15 16)
      (push *emit-pc* b-eoirs)
      (emit 0)
      (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

    ;; SPI 64 (Targeted to Core 2)
    (emit (a64-cmp-w-imm 14 +spi-64+))
    (let ((b-next *emit-pc*))
      (emit 0)
      (emit (a64-strw 11 15 +mb-spi-iar+))
      (emit (a64-ldrw 13 15 +mb-spi-cnt+))
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 15 +mb-spi-cnt+))
      (emit-imm32 13 (+ +shared+ +mb-spi-total+))
      (emit-atomic-inc 13 15 16)
      (push *emit-pc* b-eoirs)
      (emit 0)
      (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

    ;; Unexpected INTID
    (emit-imm32 13 (+ +shared+ +mb-unexp-cnt+))
    (emit-atomic-inc 13 15 16)
    (emit (a64-strw 11 12 +mb-unexp-esr+))

    ;; Common EOIR + ERET
    (let ((eoir-lbl *emit-pc*))
      (dolist (b b-eoirs)
        (patch32 b (a64-b (ash (- eoir-lbl b) -2))))
      (emit (a64-dsb-ish))
      (emit (a64-strw 11 10 #x010))                     ; GICC_EOIR
      (emit (a64-eret))))

  ;; VBAR_EL1+0x400: Synchronous exception handler from EL0t (uses X24..X27)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 24))                         ; X24 = ESR_EL1
  (emit (a64-lsr-w-imm 25 24 26))                       ; W25 = EC

  ;; Case 1: EL0 Data Abort (EC = #x24) -> VA_RO write permission fault
  (emit (a64-cmp-w-imm 25 #x24))
  (let ((b-not-dabt *emit-pc*))
    (emit 0)
    (emit (a64-mrs 3 0 6 0 0 26))                       ; X26 = FAR_EL1
    (emit (a64-strw 24 21 +mb-ro-dabt-esr+))
    (emit (a64-strw 26 21 +mb-ro-dabt-far+))
    (emit (a64-ldrw 27 21 +mb-ro-dabt-cnt+))
    (emit (a64-add-w-imm 27 27 1))
    (emit (a64-strw 27 21 +mb-ro-dabt-cnt+))
    (emit (a64-mrs 3 0 4 0 1 26))
    (emit (a64-add-x-imm 26 26 4))
    (emit (a64-msr 3 0 4 0 1 26))
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-not-dabt (a64-b-ne (ash (- lbl b-not-dabt) -2)))))

  ;; Case 2: EL0 Instruction Abort (EC = #x20) -> VA_NX execute permission fault
  (emit (a64-cmp-w-imm 25 #x20))
  (let ((b-not-iabt *emit-pc*))
    (emit 0)
    (emit (a64-mrs 3 0 6 0 0 26))                       ; X26 = FAR_EL1
    (emit (a64-strw 24 20 +mb-nx-iabt-esr+))
    (emit (a64-strw 26 20 +mb-nx-iabt-far+))
    (emit (a64-ldrw 27 20 +mb-nx-iabt-cnt+))
    (emit (a64-add-w-imm 27 27 1))
    (emit (a64-strw 27 20 +mb-nx-iabt-cnt+))
    (emit (a64-msr 3 0 4 0 1 30))                       ; ELR_EL1 = X30
    (emit (a64-eret))
    (let ((lbl *emit-pc*)) (patch32 b-not-iabt (a64-b-ne (ash (- lbl b-not-iabt) -2)))))

  ;; Case 3: SVC #0x7F (EC = #x15)
  (emit (a64-cmp-w-imm 25 #x15))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit (a64-strw 24 21 +mb-done-esr+))
    (emit (a64-mrs 3 0 4 0 0 25))
    (emit (a64-strw 25 21 +mb-el0-spsr+))
    (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
    (emit-atomic-inc 24 25 26)
    (emit (a64-cmp-w-imm 19 0))
    (let ((b-done-sec *emit-pc*))
      (emit 0)
      (emit-wait-eq 20 +mb-svc-done-cnt+ 4)
      (emit-imm32 26 +pmc+)
      (emit-imm32 27 4)
      (emit (a64-strw 27 26 #x05C))                     ; PMC_SCRATCH3 = 4
      (emit-imm32 27 +done-mark+)
      (emit (a64-strw 27 26 #x060))                     ; PMC_SCRATCH4 = +done-mark+
      (emit-imm32 27 1)
      (emit (a64-strw 27 20 +mb-done-flag+))
      (let ((lbl *emit-pc*)) (patch32 b-done-sec (a64-b-ne (ash (- lbl b-done-sec) -2)))))
    (emit (a64-b 0))
    (let ((lbl *emit-pc*)) (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))

  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 256) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-cntp-act-after+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-cntv-act-after+ (* c 4)) #xDEAD))

  (setup-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 360000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t and returned via SVC #0x7F"
         (list (r32-range (+ +shared+ +mb-el3-cur+) 4)
               (r32-range (+ +shared+ +mb-el2-cur+) 4)
               (r32-range (+ +shared+ +mb-el1-cur+) 4)
               (r32-range (+ +shared+ +mb-el0-seen+) 4)
               (mapcar (lambda (s) (logand s #x0FFFFFFF))
                       (r32-range (+ +shared+ +mb-el0-spsr+) 4))
               (r32-range (+ +shared+ +mb-done-esr+) 4))
         (list '(12 12 12 12) '(8 8 8 8) '(4 4 4 4) '(1 1 1 1)
               '(0 0 0 0)
               (list +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+)))

  (check "Per-core CNTP (PPI 30) and CNTV (PPI 27) fired on all 4 cores with live RPR and ISACTIVER0"
         (list (r32-range (+ +shared+ +mb-cntp-iar+) 4)
               (r32-range (+ +shared+ +mb-cntp-ctl+) 4)
               (r32-range (+ +shared+ +mb-cntp-rpr-in+) 4)
               (r32-range (+ +shared+ +mb-cntp-act-in+) 4)
               (r32-range (+ +shared+ +mb-cntp-rpr-after+) 4)
               (r32-range (+ +shared+ +mb-cntp-act-after+) 4)
               (r32-range (+ +shared+ +mb-cntv-iar+) 4)
               (r32-range (+ +shared+ +mb-cntv-ctl+) 4)
               (r32-range (+ +shared+ +mb-cntv-rpr-in+) 4)
               (r32-range (+ +shared+ +mb-cntv-act-in+) 4)
               (r32-range (+ +shared+ +mb-cntv-rpr-after+) 4)
               (r32-range (+ +shared+ +mb-cntv-act-after+) 4))
         (list (list +ppi-cntp+ +ppi-cntp+ +ppi-cntp+ +ppi-cntp+)
               '(5 5 5 5)
               (list +rpr-cntp+ +rpr-cntp+ +rpr-cntp+ +rpr-cntp+)
               (list +bit-cntp+ +bit-cntp+ +bit-cntp+ +bit-cntp+)
               (list +rpr-idle+ +rpr-idle+ +rpr-idle+ +rpr-idle+)
               '(0 0 0 0)
               (list +ppi-cntv+ +ppi-cntv+ +ppi-cntv+ +ppi-cntv+)
               '(5 5 5 5)
               (list +rpr-cntv+ +rpr-cntv+ +rpr-cntv+ +rpr-cntv+)
               (list +bit-cntv+ +bit-cntv+ +bit-cntv+ +bit-cntv+)
               (list +rpr-idle+ +rpr-idle+ +rpr-idle+ +rpr-idle+)
               '(0 0 0 0)))

  (check "GICD_SGIR Filter 1 (SGI #5) broadcast reached Cores 1..3 only; targeted SPI 64 reached Core 2 only"
         (list (r32-range (+ +shared+ +mb-sgi-iar+) 4)
               (r32-range (+ +shared+ +mb-sgi-cnt+) 4)
               (r32-range (+ +shared+ +mb-spi-iar+) 4)
               (r32-range (+ +shared+ +mb-spi-cnt+) 4))
         (list '(0 5 5 5)
               '(0 1 1 1)
               '(0 0 64 0)
               '(0 0 1 0)))

  (check "ASID=1/2 switching and TLBI VAE1IS / VMALLE1IS live remap isolated and updated VA_ALIAS"
         (list (r32 (+ +shared+ +mb-alias-a+))
               (r32 (+ +shared+ +mb-alias-b+))
               (r32 (+ +shared+ +mb-alias-c+))
               (r32 (+ +shared+ +mb-alias-b2+))
               (r32 (+ +shared+ +mb-alias-vmall+)))
         (list +magic-a+ +magic-b+ +magic-c+ +magic-b+ +magic-b+))

  (check "All 4 cores read VA_RO, faulted on store (EC=#x24, DFSC=#x0F), recovered, and kept memory intact"
         (list (r32-range (+ +shared+ +mb-ro-read+) 4)
               (r32-range (+ +shared+ +mb-ro-dabt-esr+) 4)
               (r32-range (+ +shared+ +mb-ro-dabt-far+) 4)
               (r32-range (+ +shared+ +mb-ro-dabt-cnt+) 4)
               (r32 +va-ro+))
         (list (list +ro-magic+ +ro-magic+ +ro-magic+ +ro-magic+)
               (list +esr-ro-dabt+ +esr-ro-dabt+ +esr-ro-dabt+ +esr-ro-dabt+)
               (list +va-ro+ +va-ro+ +va-ro+ +va-ro+)
               '(1 1 1 1)
               +ro-magic+))

  (check "Core 0 BLR VA_NX triggered EL0 Instruction Abort (EC=#x20, IFSC=#x0F) and resumed via X30"
         (list (r32 (+ +shared+ +mb-nx-iabt-esr+))
               (r32 (+ +shared+ +mb-nx-iabt-far+))
               (r32 (+ +shared+ +mb-nx-iabt-cnt+))
               (r32 (+ +shared+ +mb-nx-ret-ok+)))
         (list +esr-nx-iabt+ +va-nx+ 1 1))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_gic_timer_mmu_grand_milestone_slice250: all passed~%"))

(run-test)
