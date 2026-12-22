;;;; coldboot_smp4_el3_debug_pmu_neon_grand_milestone_slice265.lisp - Slice 265:
;;;;   Grand Milestone Unified 4-Core SMP BPMP -> CCPLEX LLE Verification
;;;;   Combines proven subsystems from Slices 261-264 in one live boot:
;;;;   1) EL3 Secure Monitor (SMC #0x61 world switch + CNTPS PPI 29 -> VBAR_EL3+0x500
;;;;      FIQ with IAR=29, CTL=5, count=1 + SMC #0x62 TPIDR_EL3 digest).
;;;;   2) 4-Core Advanced NEON Suite in EL1h under Stage-1 L3 Identity MMU
;;;;      (AP=00 #x703 EL1, AP=01 #x743 EL0/shared/wp/zva, Device #x707 GIC/PMC/SYSCTR,
;;;;       SCTLR_EL1.DZE=1 #x5005, CPACR_EL1=#x00300000):
;;;;      LD3/ST3, SMULL/SQXTN, CNT/RBIT, BSL, and FMAX/FCMEQ (4S).
;;;;   3) 4-Core EL0t Debug (BRK #0x65 EC=#x3C, HW BP EC=#x30, HW WP EC=#x34,
;;;;      SW Single-Step via SVC #0x65 EC=#x32 with X5 #x1000 -> #x1042) +
;;;;      PMU (PMUSERENR_EL0 trap EC=#x18 -> 5, PMCCNTR_EL0 cnt2 > cnt1) +
;;;;      TPIDRRO_EL0 write trap (EC=#x00, stays intact) +
;;;;      DC ZVA zeroing 4 x 64-byte blocks (DCZID_EL0=4).
;;;;   4) Clean EL0t SVC #0x7F completion, PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2650000,
;;;;      zero unexpected faults, zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-grand-milestone-slice265
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-grand-milestone-slice265)

(defvar *fails* 0)
(defvar *hwbp-target-pc* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

;; Hardware / SoC physical addresses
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

;; TZRAM layout (EL3 Secure Monitor)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-sync+      #x7C011800)
(defconstant +el3-fiq+       #x7C011A00)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000) ; L3 d0[#x20] -> AP=01 (#x743)
(defconstant +wp-buf+        #x80021000) ; L3 d0[#x21] -> AP=01 (#x743), 4 x 16B
(defconstant +zva-buf+       #x80021100) ; L3 d0[#x21] -> AP=01 (#x743), 4 x 64B
(defconstant +data-base+     #x80022000) ; L3 d0[#x22] -> AP=00 (#x703), NEON inputs
(defconstant +res-base+      #x80023000) ; L3 d0[#x23] -> AP=00 (#x703), 4 x #x100

;; Stage-1 4 KiB Identity Page Tables (T0SZ=25, TG0=4K)
(defconstant +pt-l1+         #x80040000)
(defconstant +pt-l2-dev+     #x80041000) ; 0x40000000..0x7FFFFFFF
(defconstant +pt-l3-gic+     #x80042000) ; 0x50000000..0x501FFFFF
(defconstant +pt-l3-pmc+     #x80043000) ; 0x70000000..0x701FFFFF
(defconstant +pt-l2-dram+    #x80044000) ; 0x80000000..0xBFFFFFFF
(defconstant +pt-l3-d0+      #x80045000) ; 0x80000000..0x801FFFFF
(defconstant +pt-l3-d1+      #x80046000) ; 0x80200000..0x803FFFFF

;; EL2 / EL0 layout
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050A00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Stage-1 descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; AttrIndx=0 Normal WB, AP=00, nG=0
(defconstant +pte-el1-dev+   #x707)      ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0
(defconstant +pte-el0-rw+    #x743)      ; AttrIndx=0 Normal WB, AP=01, nG=0

;; Control register & protocol constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +scr-el3-sec+   #x504)      ; RW(10) | HCE(8) | FIQ(2)
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on-dze+  #x00005005)         ; DZE(14) | I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000)         ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E)         ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +boot-seed+     #xB2650004)
(defconstant +done-mark+     #xD2650000)
(defconstant +tpidr3-base+   #xE3000265)
(defconstant +wp-base-val+   #xCAFE2650)
(defconstant +swstep-init+   #x1000)
(defconstant +swstep-delta+  #x42)
(defconstant +tpidrro-base+  #x52650000)
(defconstant +tpidr-clobber+ #xBAD02650)
(defconstant +zva-seed+      #xDEADBEEF)

;; Debug register values
(defconstant +mdscr-mde+     #x8000)     ; MDE(15)=1, KDE(13)=0, SS(0)=0
(defconstant +mdscr-mde-ss+  #x8001)     ; MDE(15)=1, KDE(13)=0, SS(0)=1
(defconstant +dbgbcr-el0+    #x1E5)      ; BAS=0xF(8:5), PMC=EL0(2:1=10), E=1(0)
(defconstant +dbgwcr-el0-st+ #x1F5)      ; BAS=0xF(12:5), LSC=store(4:3=10), PAC=EL0(2:1=10), E=1(0)

;; SMC / BRK / SVC immediates
(defconstant +smc-imm-arm+   #x61)
(defconstant +smc-imm-key+   #x62)
(defconstant +brk-imm-65+    #x65)
(defconstant +svc-imm-step+  #x65)
(defconstant +svc-imm-done+  #x7F)

;; Expected ESR values (IL=1 bit 25 set by a64-take)
(defconstant +esr-undef+       #x02000000) ; EC=0x00, IL=1, ISS=0 (EL0 MSR TPIDRRO_EL0)
(defconstant +esr-svc-65+      #x56000065) ; EC=0x15, IL=1, imm16=0x065
(defconstant +esr-svc-done+    #x5600007F) ; EC=0x15, IL=1, imm16=0x07F
(defconstant +esr-smc-61+      #x5E000061) ; EC=0x17, IL=1, imm16=0x061
(defconstant +esr-smc-62+      #x5E000062) ; EC=0x17, IL=1, imm16=0x062
(defconstant +esr-pmccntr-mrs+ #x6230E53B) ; EC=0x18, IL=1, MRS X9, PMCCNTR_EL0
(defconstant +esr-hw-bp+       #xC2000022) ; EC=0x30, IL=1, ISS=0x22
(defconstant +esr-sw-step+     #xCB000022) ; EC=0x32, IL=1, ISS=0x01000022
(defconstant +esr-hw-wp-w+     #xD2000062) ; EC=0x34, IL=1, ISS=0x62 (write)
(defconstant +esr-brk-65+      #xF2000065) ; EC=0x3C, IL=1, imm16=0x065

;; Shared mailbox offsets (+shared+, 4 words = 16 bytes per per-core array)
(defconstant +mb-el3-cur+          #x000)
(defconstant +mb-el2-cur+          #x010)
(defconstant +mb-el1-cur+          #x020)
(defconstant +mb-el0-seen+         #x030)
(defconstant +mb-el0-spsr+         #x040)
(defconstant +mb-done-esr+         #x050)
(defconstant +mb-tpidr-boot+       #x060)
(defconstant +mb-smc61-esr+        #x070)
(defconstant +mb-smc61-scr-sec+    #x080)
(defconstant +mb-smc61-scr-ns+     #x090)
(defconstant +mb-cntps-cnt+        #x0A0)
(defconstant +mb-cntps-iar+        #x0B0)
(defconstant +mb-cntps-ctl+        #x0C0)
(defconstant +mb-cntps-scr-sec+    #x0D0)
(defconstant +mb-cntps-scr-ns+     #x0E0)
(defconstant +mb-cntps-tpidr+      #x0F0)
(defconstant +mb-smc62-esr+        #x100)
(defconstant +mb-el1-spsr3+        #x110)
(defconstant +mb-el1-elr-ok+       #x120)
(defconstant +mb-smc62-el3+        #x130)
(defconstant +mb-smc62-el1+        #x140)
(defconstant +mb-cpacr-el1+        #x150)
(defconstant +mb-brk-esr+          #x160)
(defconstant +mb-brk-cnt+          #x170)
(defconstant +mb-brk-resumed+      #x180)
(defconstant +mb-hwbp-esr+         #x190)
(defconstant +mb-hwbp-elr-ok+      #x1A0)
(defconstant +mb-hwbp-resumed+     #x1B0)
(defconstant +mb-hwwp-esr+         #x1C0)
(defconstant +mb-hwwp-far+         #x1D0)
(defconstant +mb-hwwp-val+         #x1E0)
(defconstant +mb-svc65-esr+        #x1F0)
(defconstant +mb-swstep-start+     #x200)
(defconstant +mb-swstep-esr+       #x210)
(defconstant +mb-swstep-spsr+      #x220)
(defconstant +mb-swstep-elr-ok+    #x230)
(defconstant +mb-swstep-val+       #x240)
(defconstant +mb-pmu-trap-esr+     #x250)
(defconstant +mb-pmu-trap-cnt+     #x260)
(defconstant +mb-pmccntr-c1+       #x270)
(defconstant +mb-pmccntr-c2+       #x280)
(defconstant +mb-pmccntr-delta+    #x290)
(defconstant +mb-tpidrro-trap-esr+ #x2A0)
(defconstant +mb-tpidrro-trap-cnt+ #x2B0)
(defconstant +mb-tpidrro-read+     #x2C0)
(defconstant +mb-tpidrro-after+    #x2D0)
(defconstant +mb-dczid-el0+        #x2E0)
(defconstant +mb-svc-done-cnt+     #x2F0) ; scalar
(defconstant +mb-done-flag+        #x2F4) ; scalar
(defconstant +mb-unexp-cnt+        #x2F8) ; scalar
(defconstant +mb-unexp-esr+        #x2FC) ; scalar
(defconstant +mb-unexp-el+         #x300) ; scalar

;; NEON input offsets (+data-base+)
(defconstant +in-rgb-base+ #x000) ; 4 cores x #x30 = #xC0
(defconstant +in-mul-a+    #x0C0)
(defconstant +in-mul-b+    #x0D0)
(defconstant +in-nar+      #x0E0)
(defconstant +in-perm+     #x0F0)
(defconstant +in-bsl-d+    #x100)
(defconstant +in-bsl-n+    #x110)
(defconstant +in-bsl-m+    #x120)
(defconstant +in-fp-a+     #x130)
(defconstant +in-fp-b+     #x140)

;; Per-core NEON output offsets (+res-base+ + core * #x100)
(defconstant +out-ld3-r+   #x00)
(defconstant +out-ld3-g+   #x10)
(defconstant +out-ld3-b+   #x20)
(defconstant +out-st3-0+   #x30) ; 48B (#x30..#x5F)
(defconstant +out-smull+   #x60)
(defconstant +out-sqxtn+   #x70)
(defconstant +out-cnt+     #x80)
(defconstant +out-rbit+    #x90)
(defconstant +out-bsl+     #xA0)
(defconstant +out-fmax+    #xB0)
(defconstant +out-fcmeq+   #xC0)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w8  (pa val)
  (let* ((a (logand pa #xFFFFFFFC))
         (sh (* (logand pa 3) 8))
         (cur (r32 a))
         (mask (logand (lognot (ash #xFF sh)) #xFFFFFFFF)))
    (w32 a (logior (logand cur mask) (ash (logand val #xFF) sh)))))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))
(defun put-u32s (base vals)
  (let ((off 0))
    (dolist (v vals)
      (w32 (+ base off) v)
      (incf off 4))))
(defun read-vec4 (base)
  (list (r32 base) (r32 (+ base 4)) (r32 (+ base 8)) (r32 (+ base 12))))

;; ARM7TDMI self-branch
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-dc-zva (rt)            (logior #xD50B7420 (logand rt 31)))
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)            (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-brk (imm16)            (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-adr (rd imm-bytes)
  (let ((immlo (logand imm-bytes 3))
        (immhi (logand (ash imm-bytes -2) #x7FFFF)))
    (logior #x10000000 (ash immlo 29) (ash immhi 5) rd)))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-sub-x (rd rn rm)       (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsl-x-imm (rd rn sh)
  (let ((immr (logand (- 64 sh) 63))
        (imms (- 63 sh)))
    (logior #xD3400000 (ash immr 16) (ash imms 10) (ash rn 5) rd)))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-x (rd rn rm)       (logior #xCA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-bic-x-reg (rd rn rm)   (logior #x8A200000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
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

;; NEON / AdvSIMD encoders
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-d (rt rn off)      (logior #xFD000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-orr-v16b (rd rn rm)    (logior #x4EA01C00 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-v16b (rd rn)       (a64-orr-v16b rd rn rn))
(defun a64-ld3-16b (rt rn)        (logior #x4C404000 (ash rn 5) rt))
(defun a64-st3-16b (rt rn)        (logior #x4C004000 (ash rn 5) rt))
(defun a64-smull-4s (rd rn rm)    (logior #x0E60C000 (ash rm 16) (ash rn 5) rd))
(defun a64-sqxtn-4h (rd rn)       (logior #x0E614800 (ash rn 5) rd))
(defun a64-cnt-16b (rd rn)        (logior #x4E205800 (ash rn 5) rd))
(defun a64-rbit-16b (rd rn)       (logior #x6E605800 (ash rn 5) rd))
(defun a64-bsl-16b (rd rn rm)     (logior #x6E601C00 (ash rm 16) (ash rn 5) rd))
(defun a64-fmax-4s (rd rn rm)     (logior #x4E20F400 (ash rm 16) (ash rn 5) rd))
(defun a64-fcmeq-4s (rd rn rm)    (logior #x4E20E400 (ash rm 16) (ash rn 5) rd))

;; Emitter
(defvar *emit-pc* 0)
(defun emit-at (addr) (setq *emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *emit-pc* insn)
  (incf *emit-pc* 4))
(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))
(defun emit-imm64 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk rd h1 1)))
    (when (/= h2 0) (emit (a64-movk rd h2 2)))
    (when (/= h3 0) (emit (a64-movk rd h3 3)))))
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *emit-pc*) -2)))))
(defun emit-wait-eq (base-reg off want)
  (let ((loop *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 want))
    (emit (a64-b-ne (ash (- loop *emit-pc*) -2)))))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (logior #xE5901000 (logand (* addr-idx 4) #xFFF)))
  (emit (logior #xE5902000 (logand (* val-idx 4) #xFFF)))
  (emit #xE5812000))
(defun put-bpmp-lits (vals)
  (let ((addr +iram-lit+))
    (dolist (v vals)
      (w32 addr v)
      (incf addr 4))))
(defun emit-vec-branch (base off target)
  (let ((va (+ base off)))
    (w32 va (a64-b (ash (- target va) -2)))))
(defun emit-unexp-handler (addr el-tag)
  (emit-at addr)
  (emit-imm32 24 +shared+)
  (emit-imm32 26 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 26 27 28)
  (emit (a64-mrs 3 el-tag 5 2 0 25))
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit-imm32 25 el-tag)
  (emit (a64-strw 25 24 +mb-unexp-el+))
  (emit (a64-b 0)))

;; Seed NEON inputs (from Slice 264)
(defun seed-neon-inputs ()
  (dotimes (c 4)
    (let ((base (+ +data-base+ +in-rgb-base+ (* c #x30))))
      (dotimes (p 16)
        (w8 (+ base (* p 3) 0) (+ #x10 (* c #x10) p))
        (w8 (+ base (* p 3) 1) (+ #x40 (* c #x08) (* p 2)))
        (w8 (+ base (* p 3) 2) (+ #x80 (* c #x04) (* p 3))))))
  (put-u32s (+ +data-base+ +in-mul-a+) '(#x07D0FC18 #x7FFFFED4 #x00000000 #x00000000))
  (put-u32s (+ +data-base+ +in-mul-b+) '(#xFE0C012C #x0002FE70 #x00000000 #x00000000))
  (put-u32s (+ +data-base+ +in-nar+)   '(#x00009C40 #xFFFF63C0 #x000004D2 #xFFFFFB2E))
  (put-u32s (+ +data-base+ +in-perm+)  '(#xFF800100 #xAA55F00F #x78563412 #xF1DEBC9A))
  (put-u32s (+ +data-base+ +in-bsl-d+) '(#x55AA0FF0 #x33CC00FF #x18244281 #x7EBDDBE7))
  (put-u32s (+ +data-base+ +in-bsl-n+) '(#x44332211 #x88776655 #xCCBBAA99 #x00FFEEDD))
  (put-u32s (+ +data-base+ +in-bsl-m+) '(#xF00F5AA5 #x78563412 #xF0DEBC9A #x67452301))
  (put-u32s (+ +data-base+ +in-fp-a+)  '(#x3FC00000 #xC0200000 #x40800000 #x3E800000))
  (put-u32s (+ +data-base+ +in-fp-b+)  '(#x40400000 #xC0200000 #xBF800000 #x3F000000)))

;; Stage-1 4 KiB identity page tables (GIC/PMC/SYSCTR Device #x707; EL1 #x703; EL0 #x743)
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-gic+ +pt-l3-pmc+ +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: GICD (#x50041000) & GICC (#x50042000) -> L1[1], L2[128], L3[#x41/#x42]
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* #x41 8)) (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* #x42 8)) (logior +gicc+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000) & SYSCTR (#x700F0000) -> L1[1], L2[384], L3[14/240]
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 240 8)) (logior +sysctr+ +pte-el1-dev+))
  ;; DRAM L2
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  ;; L3 d0: AP=00 (#x703) everywhere except +shared+ (#x20) and +wp-buf+/+zva-buf+ (#x21) = AP=01 (#x743)
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +wp-buf+ +pte-el0-rw+))
  ;; L3 d1: AP=01 (#x743) everywhere for EL0 code and stacks
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+))))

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

;; Stage 2a: 4-Core CCPLEX EL3 Secure Monitor (+tzram+) & VBAR_EL3 (+vbar-el3+)
(defun emit-ccplex-el3 ()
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
  (emit (a64-msr 3 6 1 3 1 9))                          ; MDCR_EL3 = 0
  ;; Per-core TPIDR_EL3 = #xE3000265 + core_id
  (emit-imm32 9 +tpidr3-base+)
  (emit (a64-add-x-lsl 9 9 19 0))
  (emit (a64-msr 3 6 13 0 2 9))                         ; TPIDR_EL3
  (emit (a64-strw 9 21 +mb-tpidr-boot+))
  ;; Per-core timer & GICv2 banked PPI 29 (CNTPS = Group 0 FIQ) on ALL 4 cores
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 #xDFFFFFFF)                             ; PPI 29 Group 0, rest Group 1 NS
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0
  (emit-imm32 9 #x20000000)                             ; enable PPI 29 (CNTPS)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR
  (emit-imm32 9 #x0B)                                   ; FIQEn|AckCtl|EnableGrp1|EnableGrp0
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR
  ;; SCR_EL3 = #x505 (RW | HCE | FIQ | NS)
  (emit-imm32 9 +scr-el3-ns+)
  (emit (a64-msr 3 6 1 1 0 9))
  (emit (a64-isb))
  ;; Core 0 enables GICD_CTLR=3, SYSCTR=1, and wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR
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
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  ;; Drop EL3 -> NS EL2h
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL3 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-vec-branch +vbar-el3+ #x400 +el3-sync+)
  (emit-vec-branch +vbar-el3+ #x500 +el3-fiq+)
  (emit-unexp-handler +el3-unexp+ 6)

  ;; EL3 Lower-EL AArch64 Sync handler (SMC #0x61 and SMC #0x62)
  (emit-at +el3-sync+)
  (emit (a64-mrs 3 0 0 0 5 24))
  (emit (a64-and-w-3 24 24))
  (emit-imm32 28 +shared+)
  (emit (a64-add-x-lsl 29 28 24 2))
  (emit (a64-mrs 3 6 5 2 0 25))                         ; ESR_EL3
  (emit-imm32 26 #xFFFF)
  (emit (a64-and-x 26 25 26))                           ; imm16
  ;; SMC #0x61: arm per-core CNTPS
  (emit (a64-cmp-w-imm 26 +smc-imm-arm+))
  (let ((b-not-61 *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 29 +mb-smc61-esr+))
    (emit-imm32 27 1)
    (emit (a64-mrs 3 6 1 1 0 25))                       ; SCR_EL3
    (emit (a64-bic-x-reg 25 25 27))                     ; NS = 0
    (emit (a64-msr 3 6 1 1 0 25))
    (emit (a64-isb))
    (emit (a64-mrs 3 6 1 1 0 25))
    (emit (a64-strw 25 29 +mb-smc61-scr-sec+))
    (emit (a64-lsl-x-imm 25 24 3))                      ; core_id * 8
    (emit (a64-add-w-imm 25 25 16))                     ; + 16
    (emit (a64-msr 3 7 14 2 0 25))                      ; CNTPS_TVAL_EL1
    (emit (a64-msr 3 7 14 2 1 27))                      ; CNTPS_CTL_EL1 = 1
    (emit (a64-mrs 3 6 1 1 0 25))
    (emit (a64-orr-x 25 25 27))                         ; NS = 1
    (emit (a64-msr 3 6 1 1 0 25))
    (emit (a64-isb))
    (emit (a64-mrs 3 6 1 1 0 25))
    (emit (a64-strw 25 29 +mb-smc61-scr-ns+))
    (emit-imm32 0 0)
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-61 (a64-b-ne (ash (- lbl b-not-61) -2)))))
  ;; SMC #0x62: TPIDR_EL3 ^ (X0 << 8)
  (emit (a64-cmp-w-imm 26 +smc-imm-key+))
  (let ((b-not-62 *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 29 +mb-smc62-esr+))
    (emit (a64-mrs 3 6 4 0 0 25))
    (emit (a64-strw 25 29 +mb-el1-spsr3+))
    (emit (a64-mrs 3 6 4 0 1 25))
    (emit (a64-cmp-x 25 4))
    (let ((b-elr-bad *emit-pc*))
      (emit 0)
      (emit-imm32 25 1)
      (emit (a64-strw 25 29 +mb-el1-elr-ok+))
      (let ((lbl-ok *emit-pc*))
        (patch32 b-elr-bad (a64-b-ne (ash (- lbl-ok b-elr-bad) -2)))))
    (emit (a64-mrs 3 6 13 0 2 25))                      ; TPIDR_EL3
    (emit (a64-lsl-x-imm 27 0 8))                       ; X0 << 8
    (emit (a64-eor-x 0 25 27))
    (emit (a64-strw 0 29 +mb-smc62-el3+))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-62 (a64-b-ne (ash (- lbl b-not-62) -2)))))
  ;; Unknown SMC -> unexpected fault
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 27 29)
  (emit (a64-strw 25 28 +mb-unexp-esr+))
  (emit (a64-eret))

  ;; EL3 Lower-EL AArch64 FIQ handler (VBAR_EL3+0x500)
  (emit-at +el3-fiq+)
  (emit (a64-mrs 3 0 0 0 5 24))
  (emit (a64-and-w-3 24 24))
  (emit-imm32 28 +shared+)
  (emit (a64-add-x-lsl 29 28 24 2))
  (emit-imm32 25 +gicc+)
  (emit (a64-ldrw 26 25 #x00C))                         ; GICC_IAR FIRST (29)
  (emit (a64-strw 26 29 +mb-cntps-iar+))
  (emit-imm32 27 1)
  (emit (a64-mrs 3 6 1 1 0 24))
  (emit (a64-bic-x-reg 24 24 27))                       ; NS = 0
  (emit (a64-msr 3 6 1 1 0 24))
  (emit (a64-isb))
  (emit (a64-mrs 3 6 1 1 0 24))
  (emit (a64-strw 24 29 +mb-cntps-scr-sec+))
  (emit (a64-mrs 3 7 14 2 1 24))                        ; CNTPS_CTL_EL1 == 5
  (emit (a64-strw 24 29 +mb-cntps-ctl+))
  (emit-imm32 24 0)
  (emit (a64-msr 3 7 14 2 1 24))                        ; disable CNTPS
  (emit (a64-mrs 3 6 1 1 0 24))
  (emit (a64-orr-x 24 24 27))                           ; NS = 1
  (emit (a64-msr 3 6 1 1 0 24))
  (emit (a64-isb))
  (emit (a64-mrs 3 6 1 1 0 24))
  (emit (a64-strw 24 29 +mb-cntps-scr-ns+))
  (emit (a64-mrs 3 6 13 0 2 24))
  (emit (a64-strw 24 29 +mb-cntps-tpidr+))
  (emit (a64-ldrw 24 29 +mb-cntps-cnt+))
  (emit (a64-add-w-imm 24 24 1))
  (emit (a64-strw 24 29 +mb-cntps-cnt+))
  (emit (a64-strw 26 25 #x010))                         ; GICC_EOIR
  (emit (a64-eret)))

;; Stage 2b: 4-Core NS EL2 (+el2-entry+ & +vbar-el2+)
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))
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
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 1 9))                          ; MDCR_EL2 = 0 (TDE=0 -> debug to EL1)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)                                  ; EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 9))
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 4: 4-Core EL0t (+el0-entry+, emitted BEFORE EL1 so *hwbp-target-pc* is known)
;; Enters with X0=wp_addr, X1=zva_addr, X2=+shared+, X3=core_id (NO MPIDR_EL1 read in EL0!)
;; Uses X19..X22 across exceptions; EL1h handler uses X23..X29 only.
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = wp_addr
  (emit (a64-add-x-imm 20 1 0))                         ; X20 = zva_addr
  (emit (a64-add-x-imm 21 3 0))                         ; X21 = core_id
  (emit (a64-add-x-lsl 22 2 21 2))                      ; X22 = +shared+ + core_id*4
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 +mb-el0-seen+))
  ;; 1) BRK #0x65 (EC=#x3C)
  (emit (a64-brk +brk-imm-65+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 +mb-brk-resumed+))
  ;; 2) HW Breakpoint (EC=#x30)
  (setq *hwbp-target-pc* *emit-pc*)
  (emit (a64-nop))
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 +mb-hwbp-resumed+))
  ;; 3) HW Watchpoint (EC=#x34, store completes)
  (emit-imm32 9 +wp-base-val+)
  (emit (a64-add-x-lsl 9 9 21 0))                       ; #xCAFE2650 + core_id
  (emit (a64-strw 9 19 0))                              ; traps EC=#x34, then completes
  (emit (a64-ldrw 9 19 0))
  (emit (a64-strw 9 22 +mb-hwwp-val+))
  ;; 4) SW Single-Step via SVC #0x65 (X5 #x1000 -> #x1042, NEVER X24)
  (emit-imm32 5 +swstep-init+)
  (emit (a64-svc +svc-imm-step+))
  (emit (a64-add-w-imm 5 5 +swstep-delta+))
  (emit (a64-strw 5 22 +mb-swstep-val+))
  ;; 5) PMU trap: MRS PMCCNTR_EL0 with PMUSERENR_EL0=0 -> EC=#x18 -> handler sets 5
  (emit (a64-mrs 3 3 9 13 0 9))                         ; traps EC=#x18, re-executes
  (emit (a64-add-x-imm 10 9 0))                         ; X10 = cnt1
  (dotimes (i 12) (emit (a64-nop)))                     ; advance cycle counter
  (emit (a64-mrs 3 3 9 13 0 11))                        ; X11 = cnt2
  (emit (a64-sub-x 12 11 10))
  (emit (a64-strw 10 22 +mb-pmccntr-c1+))
  (emit (a64-strw 11 22 +mb-pmccntr-c2+))
  (emit (a64-strw 12 22 +mb-pmccntr-delta+))
  ;; 6) TPIDRRO_EL0 read, trapped write (EC=#x00, skipped), re-read intact
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit (a64-strw 9 22 +mb-tpidrro-read+))
  (emit-imm32 9 +tpidr-clobber+)
  (emit (a64-msr 3 3 13 0 3 9))                         ; traps EC=#x00, skipped
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit (a64-strw 9 22 +mb-tpidrro-after+))
  ;; 7) DC ZVA (DCZID_EL0=4, zeroes 64 bytes at X20)
  (emit (a64-mrs 3 3 0 0 7 9))
  (emit (a64-strw 9 22 +mb-dczid-el0+))
  (emit (a64-dc-zva 20))
  (emit (a64-dsb-ish))
  ;; 8) Clean completion via SVC #0x7F
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 3: 4-Core NS EL1h (+el1-entry+ & +vbar-el1+)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1

  ;; 1) EL3 Secure Monitor: SMC #0x61 (CNTPS PPI 29 FIQ) + SMC #0x62 (TPIDR_EL3 digest)
  (emit (a64-smc +smc-imm-arm+))
  (emit-wait-eq 21 +mb-cntps-cnt+ 1)
  (emit (a64-add-w-imm 0 19 1))
  (emit (a64-adr 4 8))
  (emit (a64-smc +smc-imm-key+))
  (emit (a64-strw 0 21 +mb-smc62-el1+))

  ;; 2) Enable FP/SIMD (CPACR_EL1), PMU (PMUSERENR_EL0=0), TPIDRRO_EL0
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))
  (emit (a64-isb))
  (emit (a64-mrs 3 0 1 0 2 9))
  (emit (a64-strw 9 21 +mb-cpacr-el1+))
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 9 12 0 9))                         ; PMCR_EL0.E = 1
  (emit-imm32 9 #x80000000)
  (emit (a64-msr 3 3 9 12 1 9))                         ; PMCNTENSET_EL0 bit 31
  (emit-imm32 9 0)
  (emit (a64-msr 3 3 9 14 0 9))                         ; PMUSERENR_EL0 = 0
  (emit-imm32 9 +tpidrro-base+)
  (emit (a64-add-x-lsl 9 9 19 0))
  (emit (a64-msr 3 3 13 0 3 9))                         ; TPIDRRO_EL0

  ;; 3) Enable Stage-1 L3 Identity MMU with SCTLR_EL1.DZE=1 (#x5005)
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm32 9 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 9))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on-dze+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; 4) Compact 4-core Advanced NEON suite in EL1h (under Stage-1 L3 MMU!)
  (emit-imm32 22 +res-base+)
  (emit (a64-add-x-lsl 22 22 19 8))                     ; +res-base+ + core*#x100
  (emit-imm32 24 +data-base+)
  (emit (a64-add-x-lsl 25 24 19 5))                     ; +32*core
  (emit (a64-add-x-lsl 25 25 19 4))                     ; +48*core
  ;; LD3 / ST3
  (emit (a64-ld3-16b 0 25))
  (emit (a64-str-q 0 22 +out-ld3-r+))
  (emit (a64-str-q 1 22 +out-ld3-g+))
  (emit (a64-str-q 2 22 +out-ld3-b+))
  (emit (a64-add-x-imm 26 22 +out-st3-0+))
  (emit (a64-st3-16b 0 26))
  ;; SMULL / SQXTN
  (emit (a64-ldr-q 4 24 +in-mul-a+))
  (emit (a64-ldr-q 5 24 +in-mul-b+))
  (emit (a64-smull-4s 3 4 5))
  (emit (a64-str-q 3 22 +out-smull+))
  (emit (a64-ldr-q 9 24 +in-nar+))
  (emit (a64-sqxtn-4h 8 9))
  (emit (a64-str-d 8 22 +out-sqxtn+))
  ;; CNT / RBIT
  (emit (a64-ldr-q 12 24 +in-perm+))
  (emit (a64-cnt-16b 11 12))
  (emit (a64-rbit-16b 13 12))
  (emit (a64-str-q 11 22 +out-cnt+))
  (emit (a64-str-q 13 22 +out-rbit+))
  ;; BSL
  (emit (a64-ldr-q 16 24 +in-bsl-d+))
  (emit (a64-ldr-q 17 24 +in-bsl-n+))
  (emit (a64-ldr-q 18 24 +in-bsl-m+))
  (emit (a64-mov-v16b 19 16))
  (emit (a64-bsl-16b 19 17 18))
  (emit (a64-str-q 19 22 +out-bsl+))
  ;; FMAX / FCMEQ (4S)
  (emit (a64-ldr-q 26 24 +in-fp-a+))
  (emit (a64-ldr-q 27 24 +in-fp-b+))
  (emit (a64-fmax-4s 28 26 27))
  (emit (a64-fcmeq-4s 30 26 27))
  (emit (a64-str-q 28 22 +out-fmax+))
  (emit (a64-str-q 30 22 +out-fcmeq+))

  ;; 5) Program self-hosted debug registers for EL0t
  (emit-imm32 22 +wp-buf+)
  (emit (a64-add-x-lsl 22 22 19 4))                     ; wp_addr = +wp-buf+ + core*16
  (emit-imm32 9 0)
  (emit (a64-strw 9 22 0))
  (emit-imm32 9 *hwbp-target-pc*)
  (emit (a64-msr 2 0 0 0 4 9))                          ; DBGBVR0_EL1
  (emit-imm32 9 +dbgbcr-el0+)
  (emit (a64-msr 2 0 0 0 5 9))                          ; DBGBCR0_EL1
  (emit (a64-msr 2 0 0 0 6 22))                         ; DBGWVR0_EL1
  (emit-imm32 9 +dbgwcr-el0-st+)
  (emit (a64-msr 2 0 0 0 7 9))                          ; DBGWCR0_EL1
  (emit-imm32 9 +mdscr-mde+)
  (emit (a64-msr 2 0 0 2 2 9))                          ; MDSCR_EL1
  (emit (a64-isb))

  ;; 6) Drop to EL0t with (wp_addr, zva_addr, +shared+, core_id) in X0..X3
  (emit (a64-add-x-imm 0 22 0))
  (emit-imm32 1 +zva-buf+)
  (emit (a64-add-x-lsl 1 1 19 6))                       ; +zva-buf+ + core*64
  (emit (a64-add-x-imm 2 20 0))
  (emit (a64-add-x-imm 3 19 0))
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380
                 #x480 #x500 #x580 #x600 #x680 #x700 #x780))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; EL1h Lower-EL AArch64 Sync handler (uses X23..X29 ONLY)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))                     ; X26 = &shared[core_id]
  (emit (a64-mrs 3 0 5 2 0 27))                         ; X27 = ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; X28 = EC

  ;; EC == #x3C (BRK #0x65)
  (emit (a64-cmp-w-imm 28 #x3C))
  (let ((b *emit-pc*)) (emit 0)
    (emit (a64-strw 27 26 +mb-brk-esr+))
    (emit (a64-ldrw 29 26 +mb-brk-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-brk-cnt+))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit (a64-add-x-imm 29 29 4))
    (emit (a64-msr 3 0 4 0 1 29))
    (emit (a64-eret))
    (patch32 b (a64-b-ne (ash (- *emit-pc* b) -2))))

  ;; EC == #x30 (HW Breakpoint)
  (emit (a64-cmp-w-imm 28 #x30))
  (let ((b *emit-pc*)) (emit 0)
    (emit (a64-strw 27 26 +mb-hwbp-esr+))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit (a64-mrs 2 0 0 0 4 23))
    (emit (a64-cmp-x 29 23))
    (let ((bne *emit-pc*)) (emit 0)
      (emit-imm32 29 1)
      (emit (a64-strw 29 26 +mb-hwbp-elr-ok+))
      (patch32 bne (a64-b-ne (ash (- *emit-pc* bne) -2))))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 0 5 29))                       ; DBGBCR0_EL1 = 0
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b (a64-b-ne (ash (- *emit-pc* b) -2))))

  ;; EC == #x34 (HW Watchpoint)
  (emit (a64-cmp-w-imm 28 #x34))
  (let ((b *emit-pc*)) (emit 0)
    (emit (a64-strw 27 26 +mb-hwwp-esr+))
    (emit (a64-mrs 3 0 6 0 0 29))                       ; FAR_EL1
    (emit (a64-strw 29 26 +mb-hwwp-far+))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 0 7 29))                       ; DBGWCR0_EL1 = 0
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b (a64-b-ne (ash (- *emit-pc* b) -2))))

  ;; EC == #x32 (SW Single-Step)
  (emit (a64-cmp-w-imm 28 #x32))
  (let ((b *emit-pc*)) (emit 0)
    (emit (a64-strw 27 26 +mb-swstep-esr+))
    (emit (a64-mrs 3 0 4 0 0 29))
    (emit-imm32 23 #x0FFFFFFF)
    (emit (a64-and-x 29 29 23))
    (emit (a64-strw 29 26 +mb-swstep-spsr+))
    (emit (a64-movz 23 #x0020 1))                       ; #x200000 (SS bit 21)
    (emit (a64-bic-x-reg 29 29 23))
    (emit (a64-msr 3 0 4 0 0 29))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit (a64-ldrw 23 26 +mb-swstep-start+))
    (emit (a64-add-x-imm 23 23 4))
    (emit (a64-cmp-x 29 23))
    (let ((bne *emit-pc*)) (emit 0)
      (emit-imm32 29 1)
      (emit (a64-strw 29 26 +mb-swstep-elr-ok+))
      (patch32 bne (a64-b-ne (ash (- *emit-pc* bne) -2))))
    (emit-imm32 29 +mdscr-mde+)
    (emit (a64-msr 2 0 0 2 2 29))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b (a64-b-ne (ash (- *emit-pc* b) -2))))

  ;; EC == #x18 (trapped MRS PMCCNTR_EL0)
  (emit (a64-cmp-w-imm 28 #x18))
  (let ((b *emit-pc*)) (emit 0)
    (emit (a64-strw 27 26 +mb-pmu-trap-esr+))
    (emit (a64-ldrw 29 26 +mb-pmu-trap-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-pmu-trap-cnt+))
    (emit-imm32 29 5)                                   ; EN(0) | CR(2)
    (emit (a64-msr 3 3 9 14 0 29))                      ; PMUSERENR_EL0 = 5
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b (a64-b-ne (ash (- *emit-pc* b) -2))))

  ;; EC == #x00 (UNDEF: EL0 MSR TPIDRRO_EL0)
  (emit (a64-cmp-w-imm 28 #x00))
  (let ((b *emit-pc*)) (emit 0)
    (emit (a64-strw 27 26 +mb-tpidrro-trap-esr+))
    (emit (a64-ldrw 29 26 +mb-tpidrro-trap-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-tpidrro-trap-cnt+))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit (a64-add-x-imm 29 29 4))
    (emit (a64-msr 3 0 4 0 1 29))
    (emit (a64-eret))
    (patch32 b (a64-b-ne (ash (- *emit-pc* b) -2))))

  ;; EC == #x15 (SVC #0x65 single-step arm, SVC #0x7F completion)
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-not-svc *emit-pc*)) (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))
    ;; SVC #0x65
    (emit (a64-cmp-w-imm 28 +svc-imm-step+))
    (let ((b-not-65 *emit-pc*)) (emit 0)
      (emit (a64-strw 27 26 +mb-svc65-esr+))
      (emit (a64-mrs 3 0 4 0 1 29))
      (emit (a64-strw 29 26 +mb-swstep-start+))
      (emit (a64-mrs 3 0 4 0 0 29))
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-movz 23 #x0020 1))
      (emit (a64-orr-x 29 29 23))                       ; SPSR_EL1.SS = 1
      (emit (a64-msr 3 0 4 0 0 29))
      (emit-imm32 29 +mdscr-mde-ss+)
      (emit (a64-msr 2 0 0 2 2 29))
      (emit (a64-isb))
      (emit (a64-eret))
      (patch32 b-not-65 (a64-b-ne (ash (- *emit-pc* b-not-65) -2))))
    ;; SVC #0x7F
    (emit (a64-cmp-w-imm 28 +svc-imm-done+))
    (let ((b-not-7f *emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*)) (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2650000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-not-7f (a64-b-ne (ash (- *emit-pc* b-not-7f) -2))))
    (patch32 b-not-svc (a64-b-ne (ash (- *emit-pc* b-not-svc) -2))))

  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 256) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 16)  (w32 (+ +wp-buf+ (* i 4)) 0))
  (dotimes (i 64)  (w32 (+ +zva-buf+ (* i 4)) +zva-seed+))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  ;; Sentinels so 0-valued mailbox checks are proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-swstep-spsr+ (* c 4)) #x200000))
  (seed-neon-inputs)
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 120000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h -> EL0t with TPIDR_EL3 and CPACR_EL1"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el0-seen+ 0)) (r32 (+ +shared+ +mb-el0-seen+ 4))
               (r32 (+ +shared+ +mb-el0-seen+ 8)) (r32 (+ +shared+ +mb-el0-seen+ 12))
               (r32 (+ +shared+ +mb-tpidr-boot+ 0)) (r32 (+ +shared+ +mb-tpidr-boot+ 4))
               (r32 (+ +shared+ +mb-tpidr-boot+ 8)) (r32 (+ +shared+ +mb-tpidr-boot+ 12))
               (r32 (+ +shared+ +mb-cpacr-el1+ 0)) (r32 (+ +shared+ +mb-cpacr-el1+ 4))
               (r32 (+ +shared+ +mb-cpacr-el1+ 8)) (r32 (+ +shared+ +mb-cpacr-el1+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 1 1 1
               (+ +tpidr3-base+ 0) (+ +tpidr3-base+ 1)
               (+ +tpidr3-base+ 2) (+ +tpidr3-base+ 3)
               +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+ +cpacr-fpen+))

  (let ((ok t))
    (dotimes (c 4)
      (let* ((off (* c 4))
             (want-dig (logxor (+ +tpidr3-base+ c) (ash (+ c 1) 8))))
        (when (or (/= (r32 (+ +shared+ +mb-smc61-esr+ off)) +esr-smc-61+)
                  (/= (r32 (+ +shared+ +mb-smc61-scr-sec+ off)) +scr-el3-sec+)
                  (/= (r32 (+ +shared+ +mb-smc61-scr-ns+ off)) +scr-el3-ns+)
                  (/= (r32 (+ +shared+ +mb-cntps-cnt+ off)) 1)
                  (/= (r32 (+ +shared+ +mb-cntps-iar+ off)) 29)
                  (/= (r32 (+ +shared+ +mb-cntps-ctl+ off)) 5)
                  (/= (r32 (+ +shared+ +mb-cntps-scr-sec+ off)) +scr-el3-sec+)
                  (/= (r32 (+ +shared+ +mb-cntps-scr-ns+ off)) +scr-el3-ns+)
                  (/= (r32 (+ +shared+ +mb-cntps-tpidr+ off)) (+ +tpidr3-base+ c))
                  (/= (r32 (+ +shared+ +mb-smc62-esr+ off)) +esr-smc-62+)
                  (/= (logand (r32 (+ +shared+ +mb-el1-spsr3+ off)) #x0FFFFFFF) #x3C5)
                  (/= (r32 (+ +shared+ +mb-el1-elr-ok+ off)) 1)
                  (/= (r32 (+ +shared+ +mb-smc62-el3+ off)) want-dig)
                  (/= (r32 (+ +shared+ +mb-smc62-el1+ off)) want-dig))
          (setq ok nil))))
    (check "EL3 SMC #0x61 CNTPS FIQ (IAR=29, CTL=5, count=1) and SMC #0x62 TPIDR_EL3 digest" ok t))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100)))
            (ib (+ +data-base+ +in-rgb-base+ (* c #x30))))
        (dotimes (p 16)
          (let* ((wr (logand (+ #x10 (* c #x10) p) #xFF))
                 (wg (logand (+ #x40 (* c #x08) (* p 2)) #xFF))
                 (wb (logand (+ #x80 (* c #x04) (* p 3)) #xFF))
                 (gr (logand (ash (r32 (+ rb +out-ld3-r+ (logand p #xFC))) (* -8 (logand p 3))) #xFF))
                 (gg (logand (ash (r32 (+ rb +out-ld3-g+ (logand p #xFC))) (* -8 (logand p 3))) #xFF))
                 (gb (logand (ash (r32 (+ rb +out-ld3-b+ (logand p #xFC))) (* -8 (logand p 3))) #xFF)))
            (when (or (/= gr wr) (/= gg wg) (/= gb wb)) (setq ok nil))))
        (dotimes (w 12)
          (when (/= (r32 (+ rb +out-st3-0+ (* w 4))) (r32 (+ ib (* w 4)))) (setq ok nil)))
        (when (or (not (equal (read-vec4 (+ rb +out-smull+)) '(#xFFFB6C20 #xFFF0BDC0 #x0001D4C0 #x0000FFFE)))
                  (not (equal (read-vec4 (+ rb +out-sqxtn+)) '(#x80007FFF #xFB2E04D2 #x00000000 #x00000000)))
                  (not (equal (read-vec4 (+ rb +out-cnt+))   '(#x08010100 #x04040404 #x04040302 #x05060504)))
                  (not (equal (read-vec4 (+ rb +out-rbit+))  '(#xFF018000 #x55AA0FF0 #x1E6A2C48 #x8F7B3D59)))
                  (not (equal (read-vec4 (+ rb +out-bsl+))   '(#xE4275215 #x48563455 #xE8FABE9B #x01FDEAC5)))
                  (not (equal (read-vec4 (+ rb +out-fmax+))  '(#x40400000 #xC0200000 #x40800000 #x3F000000)))
                  (not (equal (read-vec4 (+ rb +out-fcmeq+)) '(#x00000000 #xFFFFFFFF #x00000000 #x00000000))))
          (setq ok nil))))
    (check "4-core EL1h NEON (LD3/ST3, SMULL/SQXTN, CNT/RBIT, BSL, FMAX/FCMEQ) under Stage-1 L3 MMU" ok t))

  (let ((ok t))
    (dotimes (c 4)
      (let ((off (* c 4)))
        (when (or (/= (r32 (+ +shared+ +mb-brk-esr+ off)) +esr-brk-65+)
                  (/= (r32 (+ +shared+ +mb-brk-cnt+ off)) 1)
                  (/= (r32 (+ +shared+ +mb-brk-resumed+ off)) 1)
                  (/= (r32 (+ +shared+ +mb-hwbp-esr+ off)) +esr-hw-bp+)
                  (/= (r32 (+ +shared+ +mb-hwbp-elr-ok+ off)) 1)
                  (/= (r32 (+ +shared+ +mb-hwbp-resumed+ off)) 1)
                  (/= (r32 (+ +shared+ +mb-hwwp-esr+ off)) +esr-hw-wp-w+)
                  (/= (r32 (+ +shared+ +mb-hwwp-far+ off)) (+ +wp-buf+ (* c 16)))
                  (/= (r32 (+ +shared+ +mb-hwwp-val+ off)) (+ +wp-base-val+ c))
                  (/= (r32 (+ +shared+ +mb-svc65-esr+ off)) +esr-svc-65+)
                  (/= (r32 (+ +shared+ +mb-swstep-esr+ off)) +esr-sw-step+)
                  (/= (r32 (+ +shared+ +mb-swstep-spsr+ off)) 0)
                  (/= (r32 (+ +shared+ +mb-swstep-elr-ok+ off)) 1)
                  (/= (r32 (+ +shared+ +mb-swstep-val+ off)) (+ +swstep-init+ +swstep-delta+)))
          (setq ok nil))))
    (check "4-core EL0t debug (BRK #0x65, HW BP, HW WP, SW single-step X5 #x1000->#x1042)" ok t))

  (let ((ok t))
    (dotimes (c 4)
      (let ((off (* c 4)))
        (when (or (/= (r32 (+ +shared+ +mb-pmu-trap-esr+ off)) +esr-pmccntr-mrs+)
                  (/= (r32 (+ +shared+ +mb-pmu-trap-cnt+ off)) 1)
                  (not (> (r32 (+ +shared+ +mb-pmccntr-c2+ off))
                          (r32 (+ +shared+ +mb-pmccntr-c1+ off))))
                  (= (r32 (+ +shared+ +mb-pmccntr-delta+ off)) 0)
                  (/= (r32 (+ +shared+ +mb-tpidrro-trap-esr+ off)) +esr-undef+)
                  (/= (r32 (+ +shared+ +mb-tpidrro-trap-cnt+ off)) 1)
                  (/= (r32 (+ +shared+ +mb-tpidrro-read+ off)) (+ +tpidrro-base+ c))
                  (/= (r32 (+ +shared+ +mb-tpidrro-after+ off)) (+ +tpidrro-base+ c))
                  (/= (r32 (+ +shared+ +mb-dczid-el0+ off)) 4))
          (setq ok nil))
        (dotimes (w 16)
          (when (/= (r32 (+ +zva-buf+ (* c 64) (* w 4))) 0)
            (setq ok nil)))))
    (check "4-core EL0t PMU trap (PMUSERENR_EL0=5, cnt2>cnt1), TPIDRRO_EL0 trap, and DC ZVA (4x64B)" ok t))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-el0-spsr+ 0)) (r32 (+ +shared+ +mb-el0-spsr+ 4))
               (r32 (+ +shared+ +mb-el0-spsr+ 8)) (r32 (+ +shared+ +mb-el0-spsr+ 12))
               (r32 (+ +shared+ +mb-done-esr+ 0)) (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8)) (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 0 0 0 0
               +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+
               4 1 4 +done-mark+
               0 0 0))

  (when (zerop *fails*)
    (format t "nx_coldboot_smp4_el3_debug_pmu_neon_grand_milestone_slice265: all passed~%")))

(run-test)
