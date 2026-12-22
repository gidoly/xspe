;;;; coldboot_smp4_soc_host1x_smmu_dma_slice241.lisp - Switch/NX LLE Slice 241:
;;;;   Live 4-Core SMP Tegra X1 SoC probe from CCPLEX EL1h after cold-boot
;;;;   (BPMP -> EL3 -> EL2 -> EL1h -> EL0t):
;;;;   - Pillar 1: HOST1X (#x50000000) & GIC SPI 65 (INTID 97)
;;;;       SYNCPT_BASE_5 16-bit mask, MLOCK_0 acquire/owner/release,
;;;;       all 4 cores concurrently incrementing shared SYNCPT_10 via
;;;;       SYNCPT_CPU_INCR_0, private SYNCPT_20..23 readback, threshold
;;;;       hit (SYNCPT_THRESH_10 = 4), HOST1X_SYNC_INTSTATUS bit 30,
;;;;       GICD_ISPENDR[3] bit 1 (SPI 65 / INTID 97), and W1C ack.
;;;;   - Pillar 2: MC / SMMU (#x70019000)
;;;;       EMEM_CFG, CLIENT_HOTRESET_STATUS/1, SMMU_CONFIG enable,
;;;;       per-ASID SMMU_PTB_ASID/SMMU_PTB_DATA banking (ASID 7 and 12),
;;;;       SMMU_TLB_FLUSH / SMMU_PTC_FLUSH_0 / SMMU_PTC_FLUSH_1 counters,
;;;;       GPU_ASID (bit 31 hardwired 0), and GPUB_ASID (bit 31 hardwired 1).
;;;;   - Pillar 3: APBDMA (#x60020000), Falcon Media Engines & GM20B (#x57000000)
;;;;       APBDMA CHAN_WT_REG0, ch 3 AHB_SEQ/APB_SEQ reset values,
;;;;       IRQ_MASK_SET/CLR, ch 3 AHB_PTR/APB_PTR/WCOUNT;
;;;;       VIC FALCON_HWCFG, NVDEC/NVENC mailboxes & scratch, NVDEC IRQSTAT
;;;;       set/clear; GM20B NV_PMC_BOOT_0, PTOP NUM_GPCS/TPC_PER_GPC, and
;;;;       GPCPLL_CFG LOCK bit.
;;;;   - Completion:
;;;;       All 4 cores drop to EL0t (core ID passed in X19, never reads
;;;;       MPIDR_EL1 from EL0), return via SVC #0x7F (SPSR_EL1 masked with
;;;;       #x0FFFFFFF), write PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2410000,
;;;;       mb-unexp-cnt=0, sys.nx.soc::*soc-unmapped*=0.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-soc-host1x-smmu-dma-slice241
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-soc-host1x-smmu-dma-slice241)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn (format t "FAIL ~a: got ~s want ~s~%" label got want) (fail))))

;; Hardware addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +host1x+        #x50000000)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +vic+           #x54340000)
(defconstant +nvdec+         #x54480000)
(defconstant +nvenc+         #x544C0000)
(defconstant +gm20b+         #x57000000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +apbdma+        #x60020000)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +mc+            #x70019000)
(defconstant +sysctr+        #x700F0000)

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
(defconstant +boot-seed+     #xB2410004)
(defconstant +done-mark+     #xD2410000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; Host1x register offsets (verified in src/dev/soc/tegra/host1x.lisp)
(defconstant +h1x-intstatus+    #x2100)
(defconstant +h1x-mlock0+       #x23C0)
(defconstant +h1x-mlock-owner0+ #x2440)
(defconstant +h1x-base5+        #x2714)
(defconstant +h1x-cpu0-stat0+   #x2F80)
(defconstant +h1x-int-en0+      #x3020)
(defconstant +h1x-cpu-incr0+    #x3060)
(defconstant +h1x-syncpt10+     #x30A8)
(defconstant +h1x-syncpt20+     #x30D0)
(defconstant +h1x-thresh10+     #x33A8)
(defconstant +h1x-spt10-bit+    #x0400) ; (ash 1 10)

;; MC / SMMU register offsets (verified in src/dev/soc/tegra/mc.lisp)
(defconstant +mc-smmu-cfg+      #x010)
(defconstant +mc-ptb-asid+      #x01C)
(defconstant +mc-ptb-data+      #x020)
(defconstant +mc-tlb-flush+     #x030)
(defconstant +mc-ptc-flush0+    #x034)
(defconstant +mc-emem-cfg+      #x050)
(defconstant +mc-hrst-stat0+    #x204)
(defconstant +mc-hrst-stat1+    #x974)
(defconstant +mc-ptc-flush1+    #x9B8)
(defconstant +mc-gpu-asid+      #xAA8)
(defconstant +mc-gpub-asid+     #xAAC)

;; APBDMA register offsets (verified in src/dev/soc/tegra/apbdma.lisp)
(defconstant +dma-mask+         #x01C)
(defconstant +dma-mask-set+     #x020)
(defconstant +dma-mask-clr+     #x024)
(defconstant +dma-wt0+          #x044)
(defconstant +dma-ch3-ahb-ptr+  #x10D0)
(defconstant +dma-ch3-ahb-seq+  #x10D4)
(defconstant +dma-ch3-apb-ptr+  #x10D8)
(defconstant +dma-ch3-apb-seq+  #x10DC)
(defconstant +dma-ch3-wcount+   #x10E0)

;; Falcon media offsets (verified in src/sys/nx/soc/soc.lisp)
(defconstant +fal-irqstat-set+  #x1000)
(defconstant +fal-irqstat-clr+  #x1004)
(defconstant +fal-irqstat+      #x1008)
(defconstant +fal-irqmask-set+  #x1010)
(defconstant +fal-mb0+          #x1040)
(defconstant +fal-mb1+          #x1044)
(defconstant +fal-scratch+      #x1048)
(defconstant +fal-hwcfg+        #x1108)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el0-seen+       #x030) ; 4 words
(defconstant +mb-el0-spsr+       #x040) ; 4 words
(defconstant +mb-done-esr+       #x050) ; 4 words
(defconstant +mb-el1-ready+      #x060)
(defconstant +mb-h1x-phase+      #x064)
(defconstant +mb-h1x-incr-done+  #x068)
(defconstant +mb-mc-done+        #x06C)
(defconstant +mb-dma-done+       #x070)
(defconstant +mb-media-done+     #x074)
(defconstant +mb-svc-done-cnt+   #x078)
(defconstant +mb-done-flag+      #x07C)
(defconstant +mb-unexp-cnt+      #x080)
(defconstant +mb-unexp-esr+      #x084)

;; Pillar 1: HOST1X + GIC SPI 65
(defconstant +mb-h1x-base5+        #x090)
(defconstant +mb-h1x-mlock-acq+    #x094)
(defconstant +mb-h1x-mlock-own1+   #x098)
(defconstant +mb-h1x-mlock-own0+   #x09C)
(defconstant +mb-h1x-stat-pre+     #x0A0)
(defconstant +mb-h1x-spt10+        #x0A4)
(defconstant +mb-h1x-stat-hit+     #x0A8)
(defconstant +mb-h1x-intstat-hit+  #x0AC)
(defconstant +mb-gic-ispendr3-hit+ #x0B0)
(defconstant +mb-h1x-stat-clr+     #x0B4)
(defconstant +mb-h1x-intstat-clr+  #x0B8)
(defconstant +mb-gic-ispendr3-clr+ #x0BC)
(defconstant +mb-h1x-priv-spt+     #x0C0) ; 4 words

;; Pillar 2: MC / SMMU
(defconstant +mb-mc-emem-cfg+      #x0E0)
(defconstant +mb-mc-hrst0+         #x0E4)
(defconstant +mb-mc-hrst1+         #x0E8)
(defconstant +mb-mc-smmu-cfg+      #x0EC)
(defconstant +mb-mc-ptb7+          #x0F0)
(defconstant +mb-mc-ptb12+         #x0F4)
(defconstant +mb-mc-ptb7-re+       #x0F8)
(defconstant +mb-mc-gpu-asid+      #x0FC)
(defconstant +mb-mc-gpub-asid+     #x100)

;; Pillar 3: APBDMA + Media Falcons + GM20B
(defconstant +mb-dma-wt0+          #x110)
(defconstant +mb-dma-ahbseq+       #x114)
(defconstant +mb-dma-apbseq+       #x118)
(defconstant +mb-dma-mask-set+     #x11C)
(defconstant +mb-dma-mask-clr+     #x120)
(defconstant +mb-dma-wcount+       #x124)
(defconstant +mb-vic-hwcfg+        #x128)
(defconstant +mb-nvdec-mb0+        #x12C)
(defconstant +mb-nvdec-scr+        #x130)
(defconstant +mb-nvenc-mb1+        #x134)
(defconstant +mb-nvdec-irq-hit+    #x138)
(defconstant +mb-nvdec-irq-clr+    #x13C)
(defconstant +mb-gm20b-boot0+      #x140)
(defconstant +mb-gm20b-gpcs+       #x144)
(defconstant +mb-gm20b-tpcs+       #x148)
(defconstant +mb-gm20b-pll+        #x14C)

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
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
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

;; Stage 1: BPMP cold-boot program (exact Slice 238/240 sequence)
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
  ;; Core 0 configures GICv2 (IGROUPR3 = Group 1 NS so EL1h can observe SPI 65 / INTID 97) & wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x08C))                         ; GICD_IGROUPR3 (INTID 96..127 -> Group 1 NS)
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

;; Stage 2d: 4-Core CCPLEX EL1h (+el1-entry+) — Live Tegra X1 SoC Probe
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

  ;; Pillar 1a: Core 0 sets up HOST1X (BASE_5, MLOCK_0, SYNCPT_10 threshold=4)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +host1x+)
    (emit-imm32 9 #x00012345)
    (emit (a64-strw 9 23 +h1x-base5+))
    (emit (a64-ldrw 9 23 +h1x-base5+))
    (emit (a64-strw 9 20 +mb-h1x-base5+))               ; masked to #x2345
    (emit (a64-ldrw 9 23 +h1x-mlock0+))                 ; acquire -> 0
    (emit (a64-strw 9 20 +mb-h1x-mlock-acq+))
    (emit (a64-ldrw 9 23 +h1x-mlock-owner0+))           ; owner -> 2
    (emit (a64-strw 9 20 +mb-h1x-mlock-own1+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 +h1x-mlock0+))                 ; release
    (emit (a64-ldrw 9 23 +h1x-mlock-owner0+))           ; owner -> 0
    (emit (a64-strw 9 20 +mb-h1x-mlock-own0+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 +h1x-syncpt10+))
    (emit-imm32 9 4)
    (emit (a64-strw 9 23 +h1x-thresh10+))
    (emit-imm32 9 +h1x-spt10-bit+)
    (emit (a64-strw 9 23 +h1x-int-en0+))
    (emit (a64-ldrw 9 23 +h1x-cpu0-stat0+))
    (emit (a64-strw 9 20 +mb-h1x-stat-pre+))            ; 0 before increments
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-h1x-phase+))
    (let ((lbl *emit-pc*)) (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))

  ;; Pillar 1b: All 4 cores increment shared SYNCPT_10 via SYNCPT_CPU_INCR_0
  ;;            and write/read their own private SYNCPT_(20 + core_id)
  (emit-wait-eq 20 +mb-h1x-phase+ 1)
  (emit-imm32 23 +host1x+)
  (emit-imm32 9 +h1x-spt10-bit+)
  (emit (a64-strw 9 23 +h1x-cpu-incr0+))
  (emit (a64-add-x-lsl 24 23 19 2))
  (emit-imm32 9 #x100)
  (emit (a64-add-x-lsl 9 9 19 4))                       ; #x100 + core_id * #x10
  (emit (a64-strw 9 24 +h1x-syncpt20+))
  (emit (a64-ldrw 10 24 +h1x-syncpt20+))
  (emit (a64-strw 10 21 +mb-h1x-priv-spt+))
  (emit (a64-dsb-ish))
  (emit-imm32 22 (+ +shared+ +mb-h1x-incr-done+))
  (emit-atomic-inc 22 9 10)
  (emit-wait-eq 20 +mb-h1x-incr-done+ 4)

  ;; Pillar 1c: Core 0 checks threshold hit, INTSTATUS bit 30, GICD_ISPENDR[3] (INTID 97), and W1C ack
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +host1x+)
    (emit-imm32 24 +gicd+)
    (emit (a64-ldrw 9 23 +h1x-syncpt10+))
    (emit (a64-strw 9 20 +mb-h1x-spt10+))               ; 4
    (emit (a64-ldrw 9 23 +h1x-cpu0-stat0+))
    (emit (a64-strw 9 20 +mb-h1x-stat-hit+))            ; #x400
    (emit (a64-ldrw 9 23 +h1x-intstatus+))
    (emit (a64-strw 9 20 +mb-h1x-intstat-hit+))         ; #x40000000
    (emit (a64-ldrw 9 24 #x20C))                        ; GICD_ISPENDR[3]
    (emit (a64-strw 9 20 +mb-gic-ispendr3-hit+))        ; bit 1 (INTID 97 = SPI 65)
    (emit-imm32 9 +h1x-spt10-bit+)
    (emit (a64-strw 9 23 +h1x-cpu0-stat0+))             ; W1C ack
    (emit (a64-ldrw 9 23 +h1x-cpu0-stat0+))
    (emit (a64-strw 9 20 +mb-h1x-stat-clr+))            ; 0
    (emit (a64-ldrw 9 23 +h1x-intstatus+))
    (emit (a64-strw 9 20 +mb-h1x-intstat-clr+))         ; 0
    (emit (a64-ldrw 9 24 #x20C))                        ; GICD_ISPENDR[3]
    (emit (a64-strw 9 20 +mb-gic-ispendr3-clr+))        ; 0
    (let ((lbl *emit-pc*)) (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))

  ;; Pillar 2: Core 1 probes MC / SMMU (#x70019000)
  (emit (a64-cmp-w-imm 19 1))
  (let ((b-not1 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +mc+)
    (emit (a64-ldrw 9 23 +mc-emem-cfg+))
    (emit (a64-strw 9 20 +mb-mc-emem-cfg+))
    (emit (a64-ldrw 9 23 +mc-hrst-stat0+))
    (emit (a64-strw 9 20 +mb-mc-hrst0+))
    (emit (a64-ldrw 9 23 +mc-hrst-stat1+))
    (emit (a64-strw 9 20 +mb-mc-hrst1+))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 +mc-smmu-cfg+))
    (emit (a64-ldrw 9 23 +mc-smmu-cfg+))
    (emit (a64-strw 9 20 +mb-mc-smmu-cfg+))
    (emit-imm32 9 7)
    (emit (a64-strw 9 23 +mc-ptb-asid+))
    (emit-imm32 9 #xE0080010)
    (emit (a64-strw 9 23 +mc-ptb-data+))
    (emit (a64-ldrw 9 23 +mc-ptb-data+))
    (emit (a64-strw 9 20 +mb-mc-ptb7+))
    (emit-imm32 9 12)
    (emit (a64-strw 9 23 +mc-ptb-asid+))
    (emit-imm32 9 #xE0090020)
    (emit (a64-strw 9 23 +mc-ptb-data+))
    (emit (a64-ldrw 9 23 +mc-ptb-data+))
    (emit (a64-strw 9 20 +mb-mc-ptb12+))
    (emit-imm32 9 7)
    (emit (a64-strw 9 23 +mc-ptb-asid+))
    (emit (a64-ldrw 9 23 +mc-ptb-data+))
    (emit (a64-strw 9 20 +mb-mc-ptb7-re+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 +mc-tlb-flush+))
    (emit (a64-strw 9 23 +mc-ptc-flush0+))
    (emit (a64-strw 9 23 +mc-ptc-flush1+))
    (emit-imm32 9 #x80000005)
    (emit (a64-strw 9 23 +mc-gpu-asid+))
    (emit (a64-ldrw 9 23 +mc-gpu-asid+))
    (emit (a64-strw 9 20 +mb-mc-gpu-asid+))             ; bit 31 hardwired 0 -> #x00000005
    (emit-imm32 9 #x00000009)
    (emit (a64-strw 9 23 +mc-gpub-asid+))
    (emit (a64-ldrw 9 23 +mc-gpub-asid+))
    (emit (a64-strw 9 20 +mb-mc-gpub-asid+))            ; bit 31 hardwired 1 -> #x80000009
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-mc-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not1 (a64-b-ne (ash (- lbl b-not1) -2)))))

  ;; Pillar 3a: Core 2 probes APBDMA (#x60020000)
  (emit (a64-cmp-w-imm 19 2))
  (let ((b-not2 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +apbdma+)
    (emit (a64-ldrw 9 23 +dma-wt0+))
    (emit (a64-strw 9 20 +mb-dma-wt0+))
    (emit (a64-ldrw 9 23 +dma-ch3-ahb-seq+))
    (emit (a64-strw 9 20 +mb-dma-ahbseq+))
    (emit (a64-ldrw 9 23 +dma-ch3-apb-seq+))
    (emit (a64-strw 9 20 +mb-dma-apbseq+))
    (emit-imm32 9 8)
    (emit (a64-strw 9 23 +dma-mask-set+))
    (emit (a64-ldrw 9 23 +dma-mask+))
    (emit (a64-strw 9 20 +mb-dma-mask-set+))
    (emit-imm32 9 8)
    (emit (a64-strw 9 23 +dma-mask-clr+))
    (emit (a64-ldrw 9 23 +dma-mask+))
    (emit (a64-strw 9 20 +mb-dma-mask-clr+))
    (emit-imm32 9 #x80021000)
    (emit (a64-strw 9 23 +dma-ch3-ahb-ptr+))
    (emit-imm32 9 #x70006000)
    (emit (a64-strw 9 23 +dma-ch3-apb-ptr+))
    (emit-imm32 9 #x3C)
    (emit (a64-strw 9 23 +dma-ch3-wcount+))
    (emit (a64-ldrw 9 23 +dma-ch3-wcount+))
    (emit (a64-strw 9 20 +mb-dma-wcount+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-dma-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not2 (a64-b-ne (ash (- lbl b-not2) -2)))))

  ;; Pillar 3b: Core 3 probes VIC, NVDEC, NVENC & GM20B BAR0 (#x57000000)
  (emit (a64-cmp-w-imm 19 3))
  (let ((b-not3 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +vic+)
    (emit (a64-ldrw 9 23 +fal-hwcfg+))
    (emit (a64-strw 9 20 +mb-vic-hwcfg+))
    (emit-imm32 23 +nvdec+)
    (emit-imm32 9 #x1DEC2410)
    (emit (a64-strw 9 23 +fal-mb0+))
    (emit (a64-ldrw 9 23 +fal-mb0+))
    (emit (a64-strw 9 20 +mb-nvdec-mb0+))
    (emit-imm32 9 #x5C241000)
    (emit (a64-strw 9 23 +fal-scratch+))
    (emit (a64-ldrw 9 23 +fal-scratch+))
    (emit (a64-strw 9 20 +mb-nvdec-scr+))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 +fal-irqmask-set+))
    (emit (a64-strw 9 23 +fal-irqstat-set+))
    (emit (a64-ldrw 9 23 +fal-irqstat+))
    (emit (a64-strw 9 20 +mb-nvdec-irq-hit+))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 +fal-irqstat-clr+))
    (emit (a64-ldrw 9 23 +fal-irqstat+))
    (emit (a64-strw 9 20 +mb-nvdec-irq-clr+))
    (emit-imm32 23 +nvenc+)
    (emit-imm32 9 #x1E2C2410)
    (emit (a64-strw 9 23 +fal-mb1+))
    (emit (a64-ldrw 9 23 +fal-mb1+))
    (emit (a64-strw 9 20 +mb-nvenc-mb1+))
    (emit-imm32 23 +gm20b+)
    (emit (a64-ldrw 9 23 0))
    (emit (a64-strw 9 20 +mb-gm20b-boot0+))
    (emit-imm32 23 (+ +gm20b+ #x22430))
    (emit (a64-ldrw 9 23 0))
    (emit (a64-strw 9 20 +mb-gm20b-gpcs+))
    (emit-imm32 23 (+ +gm20b+ #x22434))
    (emit (a64-ldrw 9 23 0))
    (emit (a64-strw 9 20 +mb-gm20b-tpcs+))
    (emit-imm32 23 (+ +gm20b+ #x137000))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 0))
    (emit (a64-ldrw 9 23 0))
    (emit (a64-strw 9 20 +mb-gm20b-pll+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-media-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not3 (a64-b-ne (ash (- lbl b-not3) -2)))))

  ;; Wait for all pillars before dropping to EL0t
  (emit-wait-eq 20 +mb-mc-done+ 1)
  (emit-wait-eq 20 +mb-dma-done+ 1)
  (emit-wait-eq 20 +mb-media-done+ 1)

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
    (emit (a64-strw 27 24 #x060))                       ; PMC_SCRATCH4 = #xD2410000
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
  (w32 (+ +shared+ +mb-h1x-mlock-acq+) #xDEAD)
  (w32 (+ +shared+ +mb-h1x-mlock-own0+) #xDEAD)
  (w32 (+ +shared+ +mb-h1x-stat-pre+) #xDEAD)
  (w32 (+ +shared+ +mb-h1x-stat-clr+) #xDEAD)
  (w32 (+ +shared+ +mb-h1x-intstat-clr+) #xDEAD)
  (w32 (+ +shared+ +mb-gic-ispendr3-clr+) #xDEAD)
  (w32 (+ +shared+ +mb-dma-mask-clr+) #xDEAD)
  (w32 (+ +shared+ +mb-nvdec-irq-clr+) #xDEAD)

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

  (check "Pillar 1 (HOST1X): MLOCK, BASE, 4-core SYNCPT_10 threshold, GIC SPI 65, and W1C ack"
         (list (r32 (+ +shared+ +mb-h1x-base5+))
               (r32 (+ +shared+ +mb-h1x-mlock-acq+))
               (r32 (+ +shared+ +mb-h1x-mlock-own1+))
               (r32 (+ +shared+ +mb-h1x-mlock-own0+))
               (r32 (+ +shared+ +mb-h1x-stat-pre+))
               (r32 (+ +shared+ +mb-h1x-spt10+))
               (r32 (+ +shared+ +mb-h1x-stat-hit+))
               (r32 (+ +shared+ +mb-h1x-intstat-hit+))
               (r32 (+ +shared+ +mb-gic-ispendr3-hit+))
               (r32 (+ +shared+ +mb-h1x-stat-clr+))
               (r32 (+ +shared+ +mb-h1x-intstat-clr+))
               (r32 (+ +shared+ +mb-gic-ispendr3-clr+))
               (r32-range (+ +shared+ +mb-h1x-priv-spt+) 4))
         (list #x2345 0 2 0 0 4 +h1x-spt10-bit+ #x40000000 2 0 0 0
               '(#x100 #x110 #x120 #x130)))

  (check "Pillar 2 (MC/SMMU): EMEM_CFG, HOTRESET_STATUS, PTB ASID banking, flushes, and GPU/GPUB ASID"
         (list (r32 (+ +shared+ +mb-mc-emem-cfg+))
               (r32 (+ +shared+ +mb-mc-hrst0+))
               (r32 (+ +shared+ +mb-mc-hrst1+))
               (r32 (+ +shared+ +mb-mc-smmu-cfg+))
               (r32 (+ +shared+ +mb-mc-ptb7+))
               (r32 (+ +shared+ +mb-mc-ptb12+))
               (r32 (+ +shared+ +mb-mc-ptb7-re+))
               (dev.soc.tegra::tmc-tlb-flushes *mc*)
               (dev.soc.tegra::tmc-ptc-flushes *mc*)
               (r32 (+ +shared+ +mb-mc-gpu-asid+))
               (r32 (+ +shared+ +mb-mc-gpub-asid+)))
         (list (ldb (byte 32 0) (ash sys.nx.soc::*dram-size* -20))
               #xE05ECBCF #x39E7 1
               #xE0080010 #xE0090020 #xE0080010
               1 2 #x00000005 #x80000009))

  (check "Pillar 3 (APBDMA/Media/GM20B): APBDMA ch3, VIC/NVDEC/NVENC Falcons, and GM20B BAR0/GPCPLL"
         (list (r32 (+ +shared+ +mb-dma-wt0+))
               (r32 (+ +shared+ +mb-dma-ahbseq+))
               (r32 (+ +shared+ +mb-dma-apbseq+))
               (r32 (+ +shared+ +mb-dma-mask-set+))
               (r32 (+ +shared+ +mb-dma-mask-clr+))
               (r32 (+ +shared+ +mb-dma-wcount+))
               (r32 (+ +shared+ +mb-vic-hwcfg+))
               (r32 (+ +shared+ +mb-nvdec-mb0+))
               (r32 (+ +shared+ +mb-nvdec-scr+))
               (r32 (+ +shared+ +mb-nvenc-mb1+))
               (r32 (+ +shared+ +mb-nvdec-irq-hit+))
               (r32 (+ +shared+ +mb-nvdec-irq-clr+))
               (r32 (+ +shared+ +mb-gm20b-boot0+))
               (r32 (+ +shared+ +mb-gm20b-gpcs+))
               (r32 (+ +shared+ +mb-gm20b-tpcs+))
               (r32 (+ +shared+ +mb-gm20b-pll+)))
         (list #x11111111 #x26000000 #x20010000 8 0 #x3C
               #x00000404 #x1DEC2410 #x5C241000 #x1E2C2410 1 0
               #x12B000A1 1 2 #x00020001))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_soc_host1x_smmu_dma_slice241: all passed~%"))

(run-test)
