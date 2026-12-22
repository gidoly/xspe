;;;; coldboot_smp4_soc_gm20b_xusb_ape_slice242.lisp - Switch/NX LLE Slice 242:
;;;;   Live 4-Core SMP Tegra X1 remaining SoC peripherals probe from CCPLEX EL1h
;;;;   after cold-boot (BPMP -> EL3 -> EL2 -> EL1h -> EL0t):
;;;;   - Pillar 1 (Core 0): GM20B Advanced Sub-Engines (#x57000000) & GIC SPI 157
;;;;       PTIMER LO/HI increment (+9400h/+9410h), PTOP LTC/FBP/DEVICE_INFO/PBDMA_MAP,
;;;;       PRI ring master START_RESULTS/ENUM_*, MMU_CTRL PRI_FIFO, and
;;;;       NV_PMC_INTR_EN_SET_0/INTR_0 -> GICD_ISPENDR[5] bit 29 (INTID 189) -> CLR.
;;;;   - Pillar 2 (Core 1): XUSB Complex (#x7009xxxx / #x700Dxxxx)
;;;;       HCFG/DCFG PCI vendor/device IDs, HIPFS idle bits, xHCI USBSTS reset,
;;;;       PADCTL UPHY_PLL_P0_CTL_1/2 lock & cal handshake, and DCTL EP_HALT/RELOAD/STCHG.
;;;;   - Pillar 3 (Core 2): SDMMC1 (#x700B0000), ACTMON (#x6000C800),
;;;;       SOR1 (#x54580000) & DPAUX1 (#x545C0000)
;;;;       SDMMC1 capabilities/version/DLLCAL/AUTO_CAL self-clear & status,
;;;;       ACTMON GLB_STATUS & DEV_AVG_COUNT, SOR1 SOR_PWR & DPAUX1 DP_AUXCTL/AUXSTAT.
;;;;   - Pillar 4 (Core 3): APE (#x702EC000/#x702EF000) & NVJPG (#x54380000)
;;;;       AMISC PERIPHBASE/L2_REGFILEBASE/reset/SHRD_SMP_STA SET & CLR,
;;;;       AMC reset value, and NVJPG Falcon HWCFG/MAILBOX0/SCRATCH/STARTCPU.
;;;;   - Completion:
;;;;       All 4 cores drop to EL0t (core ID passed in X19, never reads
;;;;       MPIDR_EL1 from EL0), return via SVC #0x7F (SPSR_EL1 masked with
;;;;       #x0FFFFFFF), write PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2420000,
;;;;       mb-unexp-cnt=0, sys.nx.soc::*soc-unmapped*=0.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-soc-gm20b-xusb-ape-slice242
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-soc-gm20b-xusb-ape-slice242)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn (format t "FAIL ~a: got ~s want ~s~%" label got want) (fail))))

;; Hardware addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +nvjpg+         #x54380000)
(defconstant +sor1+          #x54580000)
(defconstant +dpaux1+        #x545C0000)
(defconstant +gm20b+         #x57000000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +actmon+        #x6000C800)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +xusb-xhci+     #x70090000)
(defconstant +xusb-hcfg+     #x70098000)
(defconstant +xusb-hipfs+    #x70099000)
(defconstant +xusb-padctl+   #x7009F000)
(defconstant +sdmmc1+        #x700B0000)
(defconstant +xusb-dctl+     #x700D0000)
(defconstant +xusb-dcfg+     #x700D8000)
(defconstant +sysctr+        #x700F0000)
(defconstant +amisc+         #x702EC000)
(defconstant +amc+           #x702EF000)

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C80)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Control / protocol constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2420004)
(defconstant +done-mark+     #xD2420000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; Falcon media offsets (verified in src/sys/nx/soc/soc.lisp)
(defconstant +fal-mb0+       #x1040)
(defconstant +fal-scratch+   #x1048)
(defconstant +fal-cpuctl+    #x1100)
(defconstant +fal-hwcfg+     #x1108)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el0-seen+       #x030) ; 4 words
(defconstant +mb-el0-spsr+       #x040) ; 4 words
(defconstant +mb-done-esr+       #x050) ; 4 words
(defconstant +mb-el1-ready+      #x060)
(defconstant +mb-p0-done+        #x064)
(defconstant +mb-p1-done+        #x068)
(defconstant +mb-p2-done+        #x06C)
(defconstant +mb-p3-done+        #x070)
(defconstant +mb-svc-done-cnt+   #x078)
(defconstant +mb-done-flag+      #x07C)
(defconstant +mb-unexp-cnt+      #x080)
(defconstant +mb-unexp-esr+      #x084)

;; Pillar 1: GM20B advanced sub-engines + GIC SPI 157
(defconstant +mb-gm-ptimer-lo1+  #x090)
(defconstant +mb-gm-ptimer-lo2+  #x094)
(defconstant +mb-gm-ptimer-hi+   #x098)
(defconstant +mb-gm-ltc-per-fbp+ #x09C)
(defconstant +mb-gm-num-ltcs+    #x0A0)
(defconstant +mb-gm-slices-ltc+  #x0A4)
(defconstant +mb-gm-devinfo0+    #x0A8)
(defconstant +mb-gm-pbdma-map0+  #x0AC)
(defconstant +mb-gm-ring-start+  #x0B0)
(defconstant +mb-gm-ring-ltc+    #x0B4)
(defconstant +mb-gm-ring-fbp+    #x0B8)
(defconstant +mb-gm-ring-gpc+    #x0BC)
(defconstant +mb-gm-mmu-ctrl+    #x0C0)
(defconstant +mb-gm-intr-en+     #x0C4)
(defconstant +mb-gm-intr-hit+    #x0C8)
(defconstant +mb-gic-ispendr5-h+ #x0CC)
(defconstant +mb-gm-intr-clr+    #x0D0)
(defconstant +mb-gic-ispendr5-c+ #x0D4)

;; Pillar 2: XUSB complex
(defconstant +mb-xusb-hcfg-id+   #x0E0)
(defconstant +mb-xusb-dcfg-id+   #x0E4)
(defconstant +mb-xusb-hipfs-cfg+ #x0E8)
(defconstant +mb-xusb-xhci-sts+  #x0EC)
(defconstant +mb-xusb-pll1-rst+  #x0F0)
(defconstant +mb-xusb-pll1-lck+  #x0F4)
(defconstant +mb-xusb-pll2-cal+  #x0F8)
(defconstant +mb-xusb-dctl-rld+  #x0FC)
(defconstant +mb-xusb-dctl-chg1+ #x100)
(defconstant +mb-xusb-dctl-chg2+ #x104)

;; Pillar 3: SDMMC1 + ACTMON + SOR1 + DPAUX1
(defconstant +mb-sdmmc-cap0+     #x110)
(defconstant +mb-sdmmc-cap1+     #x114)
(defconstant +mb-sdmmc-ver+      #x118)
(defconstant +mb-sdmmc-dll-cfg+  #x11C)
(defconstant +mb-sdmmc-dll-sta+  #x120)
(defconstant +mb-sdmmc-acal-cfg+ #x124)
(defconstant +mb-sdmmc-acal-sta+ #x128)
(defconstant +mb-actmon-avg+     #x12C)
(defconstant +mb-actmon-glb+     #x130)
(defconstant +mb-sor1-pwr+       #x134)
(defconstant +mb-dpaux1-ctl+     #x138)
(defconstant +mb-dpaux1-stat+    #x13C)

;; Pillar 4: APE + NVJPG
(defconstant +mb-ape-periph+     #x150)
(defconstant +mb-ape-l2base+     #x154)
(defconstant +mb-ape-r50+        #x158)
(defconstant +mb-ape-r54+        #x15C)
(defconstant +mb-ape-smp-set+    #x160)
(defconstant +mb-ape-smp-clr+    #x164)
(defconstant +mb-amc-r08+        #x168)
(defconstant +mb-nvjpg-hwcfg+    #x16C)
(defconstant +mb-nvjpg-mb0+      #x170)
(defconstant +mb-nvjpg-scr+      #x174)
(defconstant +mb-nvjpg-cpuctl+   #x178)

;; Memory helpers
(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun r32-range (base n)
  (loop for i below n collect (r32 (+ base (* i 4)))))

;; ARM32 (BPMP) helpers
(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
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

;; Emitter state & helpers
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u64 addr) (type u32 insn))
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

(defun emit-read-mb (addr mb-off)
  (emit-imm32 23 addr)
  (emit (a64-ldrw 9 23 0))
  (emit (a64-strw 9 20 mb-off)))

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

;; Stage 1: BPMP cold-boot program (exact Slice 241 sequence)
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE (+pmc+ #x030)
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
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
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

;; Stage 2a: 4-Core CCPLEX EL3 (+tzram+)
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
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
  ;; Core 0 configures GICv2 (IGROUPR5 = Group 1 NS so EL1h observes SPI 157 / INTID 189) & wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x094))                         ; GICD_IGROUPR5 (INTID 160..191 -> Group 1 NS)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR
    (emit-imm32 8 +gicc+)
    (emit-imm32 9 #xFF)
    (emit (a64-strw 9 8 #x004))                         ; GICC_PMR
    (emit-imm32 9 #x0B)
    (emit (a64-strw 9 8 #x000))                         ; GICC_CTLR
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))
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
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-unexp-handler +el3-unexp+ 6))

;; Stage 2b: 4-Core CCPLEX EL2 (+el2-entry+)
(defun emit-ccplex-el2 ()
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
  (emit-imm32 9 #x80000000)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2.RW = 1
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 2c: EL0t entry (never reads MPIDR_EL1; core_id arrives in X19)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2d: 4-Core CCPLEX EL1h (+el1-entry+) — Live Tegra X1 Remaining SoC Probe
(defun emit-ccplex-el1 ()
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

  ;; Barrier: wait for all 4 cores at EL1h
  (emit-imm32 22 (+ +shared+ +mb-el1-ready+))
  (emit-atomic-inc 22 9 10)
  (emit-wait-eq 20 +mb-el1-ready+ 4)

  ;; Pillar 1: Core 0 probes GM20B PTIMER, PTOP, PRI ring master, MMU_CTRL & GIC SPI 157
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    (emit-read-mb (+ +gm20b+ #x9400)   +mb-gm-ptimer-lo1+)
    (emit-read-mb (+ +gm20b+ #x9400)   +mb-gm-ptimer-lo2+)
    (emit-read-mb (+ +gm20b+ #x9410)   +mb-gm-ptimer-hi+)
    (emit-read-mb (+ +gm20b+ #x22450)  +mb-gm-ltc-per-fbp+)
    (emit-read-mb (+ +gm20b+ #x22454)  +mb-gm-num-ltcs+)
    (emit-read-mb (+ +gm20b+ #x2245C)  +mb-gm-slices-ltc+)
    (emit-read-mb (+ +gm20b+ #x22700)  +mb-gm-devinfo0+)
    (emit-read-mb (+ +gm20b+ #x2390)   +mb-gm-pbdma-map0+)
    (emit-read-mb (+ +gm20b+ #x120050) +mb-gm-ring-start+)
    (emit-read-mb (+ +gm20b+ #x12006C) +mb-gm-ring-ltc+)
    (emit-read-mb (+ +gm20b+ #x120074) +mb-gm-ring-fbp+)
    (emit-read-mb (+ +gm20b+ #x120078) +mb-gm-ring-gpc+)
    (emit-read-mb (+ +gm20b+ #x100C80) +mb-gm-mmu-ctrl+)
    ;; NV_PMC_INTR_EN_SET_0 (+144h) / INTR_0 (+100h) -> GICD_ISPENDR[5] bit 29 (INTID 189)
    (emit-imm32 23 +gm20b+)
    (emit-imm32 24 +gicd+)
    (emit-imm32 9 #x00001000)                           ; PGRAPH intr bit 12
    (emit (a64-strw 9 23 #x144))
    (emit (a64-ldrw 10 23 #x148))
    (emit (a64-strw 10 20 +mb-gm-intr-en+))
    (emit (a64-strw 9 23 #x100))
    (emit (a64-ldrw 10 23 #x110))
    (emit (a64-strw 10 20 +mb-gm-intr-hit+))
    (emit (a64-ldrw 10 24 #x214))                       ; GICD_ISPENDR[5]
    (emit (a64-strw 10 20 +mb-gic-ispendr5-h+))
    (emit (a64-strw 9 23 #x148))                        ; INTR_EN_CLR_0
    (emit (a64-ldrw 10 23 #x110))
    (emit (a64-strw 10 20 +mb-gm-intr-clr+))
    (emit (a64-ldrw 10 24 #x214))                       ; GICD_ISPENDR[5]
    (emit (a64-strw 10 20 +mb-gic-ispendr5-c+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p0-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))

  ;; Pillar 2: Core 1 probes XUSB complex (HCFG, DCFG, HIPFS, xHCI, PADCTL UPHY PLL, DCTL)
  (emit (a64-cmp-w-imm 19 1))
  (let ((b-not1 *emit-pc*))
    (emit 0)
    (emit-read-mb +xusb-hcfg+            +mb-xusb-hcfg-id+)
    (emit-read-mb +xusb-dcfg+            +mb-xusb-dcfg-id+)
    (emit-read-mb (+ +xusb-hipfs+ #x180) +mb-xusb-hipfs-cfg+)
    (emit-read-mb (+ +xusb-xhci+ #x024)  +mb-xusb-xhci-sts+)
    (emit-imm32 23 +xusb-padctl+)
    (emit (a64-ldrw 9 23 #x360))
    (emit (a64-strw 9 20 +mb-xusb-pll1-rst+))
    (emit-imm32 9 #x0190001F)                           ; set ENABLE (bit 3) -> LOCKDET_STATUS (bit 15)
    (emit (a64-strw 9 23 #x360))
    (emit (a64-ldrw 9 23 #x360))
    (emit (a64-strw 9 20 +mb-xusb-pll1-lck+))
    (emit-imm32 9 1)                                    ; set CAL_EN (bit 0) -> CAL_DONE (bit 1)
    (emit (a64-strw 9 23 #x364))
    (emit (a64-ldrw 9 23 #x364))
    (emit (a64-strw 9 20 +mb-xusb-pll2-cal+))
    (emit-imm32 23 +xusb-dctl+)
    (emit-imm32 9 5)
    (emit (a64-strw 9 23 #x050))                        ; EP_HALT <- 5 (sets EP_STCHG bits 0,2)
    (emit-imm32 9 #xFF)
    (emit (a64-strw 9 23 #x058))                        ; EP_RELOAD self-clears to 0
    (emit (a64-ldrw 9 23 #x058))
    (emit (a64-strw 9 20 +mb-xusb-dctl-rld+))
    (emit (a64-ldrw 9 23 #x05C))
    (emit (a64-strw 9 20 +mb-xusb-dctl-chg1+))          ; 5
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x05C))                        ; W1C bit 0
    (emit (a64-ldrw 9 23 #x05C))
    (emit (a64-strw 9 20 +mb-xusb-dctl-chg2+))          ; 4
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p1-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not1 (a64-b-ne (ash (- lbl b-not1) -2)))))

  ;; Pillar 3: Core 2 probes SDMMC1, ACTMON, SOR1 & DPAUX1
  (emit (a64-cmp-w-imm 19 2))
  (let ((b-not2 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +sdmmc1+)
    (emit (a64-ldrw 9 23 #x040))
    (emit (a64-strw 9 20 +mb-sdmmc-cap0+))
    (emit (a64-ldrw 9 23 #x044))
    (emit (a64-strw 9 20 +mb-sdmmc-cap1+))
    (emit (a64-ldrw 9 23 #x0FC))
    (emit (a64-strw 9 20 +mb-sdmmc-ver+))
    (emit-imm32 9 #x80000001)                           ; DLLCAL_CFG.CALIBRATE self-clears
    (emit (a64-strw 9 23 #x1B0))
    (emit (a64-ldrw 9 23 #x1B0))
    (emit (a64-strw 9 20 +mb-sdmmc-dll-cfg+))
    (emit (a64-ldrw 9 23 #x1BC))
    (emit (a64-strw 9 20 +mb-sdmmc-dll-sta+))
    (emit-imm32 9 #x80000022)                           ; AUTO_CAL_CONFIG.START self-clears
    (emit (a64-strw 9 23 #x1E4))
    (emit (a64-ldrw 9 23 #x1E4))
    (emit (a64-strw 9 20 +mb-sdmmc-acal-cfg+))
    (emit (a64-ldrw 9 23 #x1EC))
    (emit (a64-strw 9 20 +mb-sdmmc-acal-sta+))
    (emit-imm32 23 +actmon+)
    (emit-imm32 9 #x80000000)
    (emit (a64-strw 9 23 #x080))
    (emit-imm32 9 #x00002420)
    (emit (a64-strw 9 23 #x08C))
    (emit (a64-ldrw 9 23 #x0A0))                        ; DEV_AVG_COUNT reads +08Ch
    (emit (a64-strw 9 20 +mb-actmon-avg+))
    (emit (a64-ldrw 9 23 #x000))                        ; GLB_STATUS = 0
    (emit (a64-strw 9 20 +mb-actmon-glb+))
    (emit-imm32 23 +sor1+)
    (emit-imm32 9 #x80000001)                           ; SOR_PWR.SETTING_NEW self-clears
    (emit (a64-strw 9 23 #x550))
    (emit (a64-ldrw 9 23 #x550))
    (emit (a64-strw 9 20 +mb-sor1-pwr+))
    (emit-imm32 23 +dpaux1+)
    (emit-imm32 9 #x00000105)                           ; DP_AUXCTL.TRANSACTREQ self-clears
    (emit (a64-strw 9 23 #x038))
    (emit (a64-ldrw 9 23 #x038))
    (emit (a64-strw 9 20 +mb-dpaux1-ctl+))
    (emit (a64-ldrw 9 23 #x03C))                        ; DP_AUXSTAT idle = 0
    (emit (a64-strw 9 20 +mb-dpaux1-stat+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p2-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not2 (a64-b-ne (ash (- lbl b-not2) -2)))))

  ;; Pillar 4: Core 3 probes APE (AMISC/AMC) & NVJPG Falcon
  (emit (a64-cmp-w-imm 19 3))
  (let ((b-not3 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +amisc+)
    (emit (a64-ldrw 9 23 #x008))
    (emit (a64-strw 9 20 +mb-ape-periph+))
    (emit (a64-ldrw 9 23 #x010))
    (emit (a64-strw 9 20 +mb-ape-l2base+))
    (emit (a64-ldrw 9 23 #x050))
    (emit (a64-strw 9 20 +mb-ape-r50+))
    (emit (a64-ldrw 9 23 #x054))
    (emit (a64-strw 9 20 +mb-ape-r54+))
    (emit-imm32 9 #x5A)
    (emit (a64-strw 9 23 #x020))                        ; SHRD_SMP_STA_SET
    (emit (a64-ldrw 9 23 #x01C))
    (emit (a64-strw 9 20 +mb-ape-smp-set+))
    (emit-imm32 9 #x12)
    (emit (a64-strw 9 23 #x024))                        ; SHRD_SMP_STA_CLR
    (emit (a64-ldrw 9 23 #x01C))
    (emit (a64-strw 9 20 +mb-ape-smp-clr+))
    (emit-imm32 23 +amc+)
    (emit (a64-ldrw 9 23 #x008))
    (emit (a64-strw 9 20 +mb-amc-r08+))
    (emit-imm32 23 +nvjpg+)
    (emit (a64-ldrw 9 23 +fal-hwcfg+))
    (emit (a64-strw 9 20 +mb-nvjpg-hwcfg+))
    (emit-imm32 9 #x24207760)
    (emit (a64-strw 9 23 +fal-mb0+))
    (emit (a64-ldrw 9 23 +fal-mb0+))
    (emit (a64-strw 9 20 +mb-nvjpg-mb0+))
    (emit-imm32 9 #x24200001)
    (emit (a64-strw 9 23 +fal-scratch+))
    (emit (a64-ldrw 9 23 +fal-scratch+))
    (emit (a64-strw 9 20 +mb-nvjpg-scr+))
    (emit-imm32 9 2)                                    ; STARTCPU -> HALTED (bit 4)
    (emit (a64-strw 9 23 +fal-cpuctl+))
    (emit (a64-ldrw 9 23 +fal-cpuctl+))
    (emit (a64-strw 9 20 +mb-nvjpg-cpuctl+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p3-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not3 (a64-b-ne (ash (- lbl b-not3) -2)))))

  ;; Wait for all 4 pillars before dropping to EL0t
  (emit-wait-eq 20 +mb-p0-done+ 1)
  (emit-wait-eq 20 +mb-p1-done+ 1)
  (emit-wait-eq 20 +mb-p2-done+ 1)
  (emit-wait-eq 20 +mb-p3-done+ 1)

  ;; Drop to EL0t with core_id in X19 (no MPIDR_EL1 read in EL0)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; Lower-EL AArch64 Sync handler: SVC #0x7F completion barrier
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 27))                         ; X27 = ESR_EL1
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 19 2))
  (emit (a64-mrs 3 0 4 0 0 29))                         ; X29 = SPSR_EL1
  (emit (a64-strw 29 26 +mb-el0-spsr+))
  (emit (a64-strw 27 26 +mb-done-esr+))
  (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
  (emit-atomic-inc 24 27 28)
  (emit (a64-cmp-w-imm 27 4))
  (let ((b-not4 *emit-pc*))
    (emit 0)
    (emit-imm32 24 +pmc+)
    (emit-imm32 27 4)
    (emit (a64-strw 27 24 #x05C))                       ; PMC_SCRATCH3 = 4
    (emit-imm32 27 +done-mark+)
    (emit (a64-strw 27 24 #x060))                       ; PMC_SCRATCH4 = #xD2420000
    (emit-imm32 27 1)
    (emit (a64-strw 27 25 +mb-done-flag+))
    (let ((lbl *emit-pc*)) (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  ;; Sentinels so 0 values are proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (w32 (+ +shared+ +mb-gm-ptimer-hi+)   #xDEAD)
  (w32 (+ +shared+ +mb-gm-intr-clr+)    #xDEAD)
  (w32 (+ +shared+ +mb-gic-ispendr5-c+) #xDEAD)
  (w32 (+ +shared+ +mb-xusb-dctl-rld+)  #xDEAD)
  (w32 (+ +shared+ +mb-sdmmc-dll-sta+)  #xDEAD)
  (w32 (+ +shared+ +mb-actmon-glb+)     #xDEAD)
  (w32 (+ +shared+ +mb-dpaux1-stat+)    #xDEAD)

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 80000)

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

  (check "Pillar 1 (GM20B): PTIMER, PTOP, PRI ring, MMU_CTRL, and GIC SPI 157 IRQ/clear"
         (list (r32 (+ +shared+ +mb-gm-ptimer-lo1+))
               (r32 (+ +shared+ +mb-gm-ptimer-lo2+))
               (r32 (+ +shared+ +mb-gm-ptimer-hi+))
               (r32 (+ +shared+ +mb-gm-ltc-per-fbp+))
               (r32 (+ +shared+ +mb-gm-num-ltcs+))
               (r32 (+ +shared+ +mb-gm-slices-ltc+))
               (r32 (+ +shared+ +mb-gm-devinfo0+))
               (r32 (+ +shared+ +mb-gm-pbdma-map0+))
               (r32 (+ +shared+ +mb-gm-ring-start+))
               (r32 (+ +shared+ +mb-gm-ring-ltc+))
               (r32 (+ +shared+ +mb-gm-ring-fbp+))
               (r32 (+ +shared+ +mb-gm-ring-gpc+))
               (r32 (+ +shared+ +mb-gm-mmu-ctrl+))
               (r32 (+ +shared+ +mb-gm-intr-en+))
               (r32 (+ +shared+ +mb-gm-intr-hit+))
               (r32 (+ +shared+ +mb-gic-ispendr5-h+))
               (r32 (+ +shared+ +mb-gm-intr-clr+))
               (r32 (+ +shared+ +mb-gic-ispendr5-c+)))
         (list 1000 2000 0 1 1 2 #x8006183E 1 1 1 1 1 #x00088000
               #x00001000 #x00001000 #x20000000 0 0))

  (check "Pillar 2 (XUSB): HCFG/DCFG IDs, HIPFS idle, xHCI status, PADCTL UPHY PLL, and DCTL ep"
         (list (r32 (+ +shared+ +mb-xusb-hcfg-id+))
               (r32 (+ +shared+ +mb-xusb-dcfg-id+))
               (r32 (+ +shared+ +mb-xusb-hipfs-cfg+))
               (r32 (+ +shared+ +mb-xusb-xhci-sts+))
               (r32 (+ +shared+ +mb-xusb-pll1-rst+))
               (r32 (+ +shared+ +mb-xusb-pll1-lck+))
               (r32 (+ +shared+ +mb-xusb-pll2-cal+))
               (r32 (+ +shared+ +mb-xusb-dctl-rld+))
               (r32 (+ +shared+ +mb-xusb-dctl-chg1+))
               (r32 (+ +shared+ +mb-xusb-dctl-chg2+)))
         (list #x0FAC10DE #x0FAD10DE #x800E8E40 #x00000801
               #x01900017 #x0190801F 3 0 5 4))

  (check "Pillar 3 (SDMMC1/ACTMON/SOR1/DPAUX1): SDMMC1 caps/cal, ACTMON avg, SOR1/DPAUX1 self-clear"
         (list (r32 (+ +shared+ +mb-sdmmc-cap0+))
               (r32 (+ +shared+ +mb-sdmmc-cap1+))
               (r32 (+ +shared+ +mb-sdmmc-ver+))
               (r32 (+ +shared+ +mb-sdmmc-dll-cfg+))
               (r32 (+ +shared+ +mb-sdmmc-dll-sta+))
               (r32 (+ +shared+ +mb-sdmmc-acal-cfg+))
               (r32 (+ +shared+ +mb-sdmmc-acal-sta+))
               (r32 (+ +shared+ +mb-actmon-avg+))
               (r32 (+ +shared+ +mb-actmon-glb+))
               (r32 (+ +shared+ +mb-sor1-pwr+))
               (r32 (+ +shared+ +mb-dpaux1-ctl+))
               (r32 (+ +shared+ +mb-dpaux1-stat+)))
         (list #x376CD08C #x10002F73 #x03030000 #x00000001 0 #x00000022 #x1010
               #x00002420 0 #x00000001 #x00000005 0))

  (check "Pillar 4 (APE/NVJPG): AMISC bases/semas, AMC reset, and NVJPG Falcon HWCFG/mailbox/start"
         (list (r32 (+ +shared+ +mb-ape-periph+))
               (r32 (+ +shared+ +mb-ape-l2base+))
               (r32 (+ +shared+ +mb-ape-r50+))
               (r32 (+ +shared+ +mb-ape-r54+))
               (r32 (+ +shared+ +mb-ape-smp-set+))
               (r32 (+ +shared+ +mb-ape-smp-clr+))
               (r32 (+ +shared+ +mb-amc-r08+))
               (r32 (+ +shared+ +mb-nvjpg-hwcfg+))
               (r32 (+ +shared+ +mb-nvjpg-mb0+))
               (r32 (+ +shared+ +mb-nvjpg-scr+))
               (r32 (+ +shared+ +mb-nvjpg-cpuctl+)))
         (list #x00C00000 #x00C02000 #x80000000 #x7F800000 #x5A #x48 #xF
               #x00000404 #x24207760 #x24200001 #x10))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_soc_gm20b_xusb_ape_slice242: all passed~%"))

(run-test)
