;;;; coldboot_smp4_horizon_tegra_sdmmc_i2c_uart_mc_slice279.lisp - Slice 279:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon Driver SVCs + Tegra X1
;;;;   SDMMC4 eMMC / I2C1 / I2C5 / UARTA / MC / FLOW_CTLR SoC MMIO
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2790004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR) -> NS EL2h -> EL1h with
;;;;      Stage-1 4 KiB MMU enabled mapping Device MMIO (AP=00 EL1-only):
;;;;        - GICD (#x50041000) & GICC (#x50042000)
;;;;        - Tegra CAR (#x60006000) & FLOW_CTLR (#x60007000)
;;;;        - UARTA (#x70006000), I2C1 (#x7000C000), I2C5 (#x7000D000),
;;;;          PMC (#x7000E000), MC (#x70019000), and SDMMC4 (#x700B0000)
;;;;   3) Horizon EL1 VBAR_EL1 + #x400 exposes live Tegra X1 driver SVCs:
;;;;      - SVC #0x38 SdmmcProbe():
;;;;        spinlock-serialized live Tegra X1 SDMMC4 (#x700B0600) register probe:
;;;;        CAPABILITIES (#x040), CAPABILITIES_HI (#x044), HOST_VERSION (#x0FC),
;;;;        AUTO_CAL_STATUS (#x1EC). Returns X0..X3.
;;;;      - SVC #0x39 SocBusProbe():
;;;;        spinlock-serialized live mapped UARTA (#x70006000: SPR R/W #xA5,
;;;;        LSR #x260), I2C1 (#x7000C000: SL_CNFG #x4, FIFO_STATUS #x80),
;;;;        I2C5 (#x7000D000: BUS_CLEAR_CONFIG #x00090004),
;;;;        MC (#x70019000: EMEM_CFG #x1000, CLIENT_HOTRESET_STATUS #xE05ECBCF),
;;;;        and FLOW_CTLR (#x60007000: HALT_COP_EVENTS #x40000000, RAM_REPAIR #x3).
;;;;        Returns X0..X8.
;;;;      - SVC #0x07 ExitProcess: marks core exited, writes PMC_SCRATCH3=4 and
;;;;        PMC_SCRATCH4=#xD2790000 on the 4th core.
;;;;   4) All 4 cores in EL0t (no MPIDR_EL1 read in EL0t; core_id passed in X0):
;;;;      - Invoke SVC #0x38 and SVC #0x39, verify exact live hardware readbacks,
;;;;        write per-core completion records to +shared+ + #x400 + core_id * #x100,
;;;;        exit via SVC #0x07, zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-tegra-sdmmc-i2c-uart-mc-slice279
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-tegra-sdmmc-i2c-uart-mc-slice279)

(defvar *s279-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s279-fails*)
        (format t "FAIL ~A: got ~S want ~S~%" label got want))))

;; Hardware / SoC physical addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000) ; HALT_COP_EVENTS (#x004), RAM_REPAIR (#x040)
(defconstant +sb+            #x6000C200)
(defconstant +uarta+         #x70006000) ; LSR (#x014), SPR (#x01C)
(defconstant +i2c1+          #x7000C000) ; SL_CNFG (#x020), FIFO_STATUS (#x060)
(defconstant +i2c5+          #x7000D000) ; BUS_CLEAR_CONFIG (#x084)
(defconstant +pmc-page+      #x7000E000)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +mc+            #x70019000) ; EMEM_CFG (#x050), CLIENT_HOTRESET_STATUS (#x204)
(defconstant +sdmmc-page+    #x700B0000)
(defconstant +sdmmc4+        #x700B0600) ; CAPABILITIES (#x040/#x044), VER (#x0FC), AUTO_CAL (#x1EC)
(defconstant +sysctr+        #x700F0000)

;; TZRAM layout (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200
(defconstant +kdata+         #x80030000) ; L3[#x30] AP=00 (EL1-only RW)

;; Kernel data offsets (+kdata+)
(defconstant +kd-drv-lock+   #x000)

;; Shared Stage-1 4 KiB page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)
(defconstant +pt-l3-ppsb+    #x8002B000) ; #x60000000..#x601FFFFF (CAR, FLOW_CTLR)

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 / EL0 layout
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050A00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core

;; Control register & GIC constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +isenabler0+    #x08000010) ; PPI 27 (CNTV) | SGI #4
(defconstant +iprio-r1+      #x00000020) ; ID 4 (SGI #4) = #x20
(defconstant +iprio-r6+      #x20000000) ; ID 27 (CNTV) = #x20

;; Test constants
(defconstant +boot-seed+     #xB2790004)
(defconstant +done-mark+     #xD2790000)
(defconstant +done-magic+    #x53444D00) ; "SDM\0"
(defconstant +uart-spr-pat+  #x000000A5)

;; Expected live Tegra X1 register values (verified against src/sys/nx/soc/soc.lisp & src/dev/soc/tegra/*.lisp)
(defconstant +want-sdmmc-cap0+  #x376CD08C)
(defconstant +want-sdmmc-cap1+  #x10002F73)
(defconstant +want-sdmmc-ver+   #x03030000)
(defconstant +want-sdmmc-acal+  #x00001010)
(defconstant +want-uart-lsr+    #x00000260) ; RX_FIFO_EMPTY | TMTY | THRE
(defconstant +want-i2c1-slcfg+  #x00000004)
(defconstant +want-i2c1-fstat+  #x00000080) ; RX=0, TX free=8
(defconstant +want-i2c5-bclr+   #x00090004)
(defconstant +want-mc-emem+     #x00001000) ; 4096 MiB
(defconstant +want-mc-hrstat+   #xE05ECBCF)
(defconstant +want-flow-cop+    #x40000000) ; BPMP HALT mode 2
(defconstant +want-flow-repair+ #x00000003) ; RAM_REPAIR requested + done

;; Horizon driver SVCs
(defconstant +svc-exit+        #x07)
(defconstant +svc-sdmmc-probe+ #x38)
(defconstant +svc-soc-bus+     #x39)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+       #x000) ; 4 words
(defconstant +mb-el2-cur+       #x010) ; 4 words
(defconstant +mb-el1-cur+       #x020) ; 4 words
(defconstant +mb-sdmmc-cnt+     #x040) ; scalar: SVC #0x38 calls (expect 4)
(defconstant +mb-bus-cnt+       #x044) ; scalar: SVC #0x39 calls (expect 4)
(defconstant +mb-svc-done-cnt+  #x060) ; scalar
(defconstant +mb-done-flag+     #x064) ; scalar
(defconstant +mb-unexp-cnt+     #x068) ; scalar
(defconstant +mb-unexp-esr+     #x06C) ; scalar
(defconstant +mb-unexp-el+      #x070) ; scalar
(defconstant +mb-bar-done+      #x0FC) ; scalar

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-sdmmc-cap0+   #x00)
(defconstant +rec-sdmmc-cap1+   #x04)
(defconstant +rec-sdmmc-ver+    #x08)
(defconstant +rec-sdmmc-acal+   #x0C)
(defconstant +rec-uart-spr+     #x10)
(defconstant +rec-uart-lsr+     #x14)
(defconstant +rec-i2c1-slcfg+   #x18)
(defconstant +rec-i2c1-fstat+   #x1C)
(defconstant +rec-i2c5-bclr+    #x20)
(defconstant +rec-mc-emem+      #x24)
(defconstant +rec-mc-hrstat+    #x28)
(defconstant +rec-flow-cop+     #x2C)
(defconstant +rec-flow-repair+  #x30)
(defconstant +rec-magic+        #x34)  ; #x53444D00 | core_id
(defconstant +rec-core-id+      #x38)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))

;; ARM7TDMI helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfe ()                 #xD503205F)
(defun a64-sev ()                 #xD503209F)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir #x3F) 16) (ash (logand is #x3F) 10) (ash rn 5) rd))
(defun a64-ubfx-x (rd rn lsb w)   (a64-ubfm-x rd rn lsb (+ lsb w -1)))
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

;; Emitter
(defvar *s279-emit-pc* 0)
(defun emit-at (addr) (setq *s279-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s279-emit-pc* insn)
  (incf *s279-emit-pc* 4))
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
  (let ((loop *s279-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s279-emit-pc*) -2)))))
(defun emit-spin-lock (lock-addr-reg tmp-reg status-reg)
  (let ((acq *s279-emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-reg 0))
    (let ((b-wait (- *s279-emit-pc* 4)))
      (emit-imm32 tmp-reg 1)
      (emit (a64-stlxr-w status-reg tmp-reg lock-addr-reg))
      (emit (a64-cbnz-w status-reg (ash (- acq *s279-emit-pc*) -2)))
      (let ((b-done *s279-emit-pc*)) (emit 0)
        (patch32 b-wait (a64-cbnz-w tmp-reg (ash (- *s279-emit-pc* b-wait) -2)))
        (emit (a64-wfe))
        (emit (a64-b (ash (- acq *s279-emit-pc*) -2)))
        (patch32 b-done (a64-b (ash (- *s279-emit-pc* b-done) -2)))))))
(defun emit-spin-unlock (lock-addr-reg tmp-reg status-reg)
  (let ((rel *s279-emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-stlxr-w status-reg 31 lock-addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- rel *s279-emit-pc*) -2))))
  (emit (a64-dsb-ish))
  (emit (a64-sev)))
(defun emit-barrier (mb-off)
  (emit-imm32 9 (+ +shared+ mb-off))
  (emit-atomic-inc 9 10 11)
  (emit (a64-dsb-ish))
  (let ((spin *s279-emit-pc*))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-cmp-w-imm 10 4))
    (emit (a64-b-ne (ash (- spin *s279-emit-pc*) -2)))))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (arm-ldr 1 0 (* addr-idx 4)))
  (emit (arm-ldr 2 0 (* val-idx 4)))
  (emit (arm-str 2 1 0)))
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

;; Shared Stage-1 4 KiB identity page tables
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+
                    +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+ +pt-l3-ppsb+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: GICD (#x50041000), GICC (#x50042000)
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: Tegra CAR (#x60006000), FLOW_CTLR (#x60007000)
  (w64 (+ +pt-l2-dev+ (* 256 8)) (logior +pt-l3-ppsb+ +pte-table+))
  (w64 (+ +pt-l3-ppsb+ (* 6 8))  (logior +car+ +pte-el1-dev+))
  (w64 (+ +pt-l3-ppsb+ (* 7 8))  (logior +flow+ +pte-el1-dev+))
  ;; Device: UARTA (#x70006000), I2C1 (#x7000C000), I2C5 (#x7000D000),
  ;;         PMC (#x7000E000), MC (#x70019000), SDMMC1-4 (#x700B0000)
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 6 8))   (logior +uarta+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 12 8))  (logior +i2c1+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 13 8))  (logior +i2c5+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior +pmc-page+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 25 8))  (logior +mc+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* #xB0 8)) (logior +sdmmc-page+ +pte-el1-dev+))
  ;; DRAM d0/d1
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+))
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; User RW pages in d0: +shared+ and +tls-base+ (+kdata+ stays EL1-only AP=00!)
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+)))

;; Stage 1: BPMP ARM7TDMI wakes CCPLEX Core 0 and halts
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
  ;; R0 = +iram-lit+ (#x40010800)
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

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + release Cores 1..3 -> NS EL2h)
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
  (emit (a64-msr 3 6 12 0 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +scr-el3-ns+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = #x505
  (emit (a64-isb))

  ;; Core 0 enables GICD, SYSCTR, and releases Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s279-emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))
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
    (patch32 b-sec (a64-b-ne (ash (- *s279-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 #x0B)
  (emit (a64-strw 9 8 #x000))

  ;; Drop EL3 -> NS EL2h
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-unexp-handler +el3-unexp+ 6))

;; Stage 2b: 4-Core NS EL2 -> NS EL1h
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
  (emit (a64-msr 3 4 12 0 0 9))
  (emit-imm32 9 (ash 1 31))                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 14 0 3 9))                         ; CNTVOFF_EL2 = 0
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 3: 4-Core EL0t user (no MPIDR_EL1 read; core_id passed in X0)
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]

  ;; 1) SVC #0x38: SdmmcProbe() -> X0=cap0, X1=cap1, X2=ver, X3=acal
  (emit (a64-svc +svc-sdmmc-probe+))
  (emit (a64-strw 0 21 +rec-sdmmc-cap0+))
  (emit (a64-strw 1 21 +rec-sdmmc-cap1+))
  (emit (a64-strw 2 21 +rec-sdmmc-ver+))
  (emit (a64-strw 3 21 +rec-sdmmc-acal+))

  ;; 2) SVC #0x39: SocBusProbe() -> X0..X8
  (emit (a64-svc +svc-soc-bus+))
  (emit (a64-strw 0 21 +rec-uart-spr+))
  (emit (a64-strw 1 21 +rec-uart-lsr+))
  (emit (a64-strw 2 21 +rec-i2c1-slcfg+))
  (emit (a64-strw 3 21 +rec-i2c1-fstat+))
  (emit (a64-strw 4 21 +rec-i2c5-bclr+))
  (emit (a64-strw 5 21 +rec-mc-emem+))
  (emit (a64-strw 6 21 +rec-mc-hrstat+))
  (emit (a64-strw 7 21 +rec-flow-cop+))
  (emit (a64-strw 8 21 +rec-flow-repair+))

  (emit-barrier +mb-bar-done+)

  ;; Record magic, core_id, and exit via SVC #0x07
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + SDMMC4 / UARTA / I2C / MC / FLOW_CTLR SVCs)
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
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))                          ; CPACR_EL1
  (emit-imm32 9 1)
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1.EL0PCTEN = 1

  ;; Enable Stage-1 MMU
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm32 9 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 9))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; NS GICv2 per-core interface
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))
  (emit-imm32 9 +iprio-r6+)
  (emit (a64-strw 9 8 #x418))

  ;; Per-core TPIDRRO_EL0 & SP_EL0, pass X0 = core_id, ERET to EL0t
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t, DAIF unmasked
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))
  (emit (a64-add-x-imm 0 19 0))                         ; X0 = core_id
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; Spurious-safe SPx IRQ handler (VBAR_EL1 + #x280 / #x480)
  (emit-at +el1-irq-spx+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s279-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400): SDMMC4, Bus Probe, Exit
  ;; Uses X0..X15 only; preserves X19..X23 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-ubfx-x 15 14 26 6))                        ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *s279-emit-pc*)) (emit 0)
    (emit (a64-ubfx-x 15 14 0 16))                      ; imm16

    ;; SVC #0x38: SdmmcProbe() -> X0=cap0, X1=cap1, X2=ver, X3=acal
    (emit (a64-cmp-w-imm 15 +svc-sdmmc-probe+))
    (let ((b-next *s279-emit-pc*)) (emit 0)
      (emit-imm32 9 (+ +kdata+ +kd-drv-lock+))
      (emit-spin-lock 9 10 11)
      (emit-imm32 10 +sdmmc4+)
      (emit (a64-ldrw 0 10 #x040))                      ; W0 = CAPABILITIES
      (emit (a64-ldrw 1 10 #x044))                      ; W1 = CAPABILITIES_HI
      (emit (a64-ldrw 2 10 #x0FC))                      ; W2 = HOST_CONTROLLER_VERSION
      (emit (a64-ldrw 3 10 #x1EC))                      ; W3 = AUTO_CAL_STATUS
      (emit-imm32 13 (+ +shared+ +mb-sdmmc-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-spin-unlock 9 10 11)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s279-emit-pc* b-next) -2))))

    ;; SVC #0x39: SocBusProbe() -> X0..X8
    (emit (a64-cmp-w-imm 15 +svc-soc-bus+))
    (let ((b-next *s279-emit-pc*)) (emit 0)
      (emit-imm32 9 (+ +kdata+ +kd-drv-lock+))
      (emit-spin-lock 9 10 11)
      ;; UARTA (#x70006000): SPR R/W (#x01C) + LSR (#x014)
      (emit-imm32 10 +uarta+)
      (emit-imm32 11 +uart-spr-pat+)
      (emit (a64-strw 11 10 #x01C))                     ; UARTA SPR = #xA5
      (emit (a64-ldrw 0 10 #x01C))                      ; W0 = UARTA SPR readback
      (emit (a64-ldrw 1 10 #x014))                      ; W1 = UARTA LSR
      ;; I2C1 (#x7000C000): SL_CNFG (#x020), FIFO_STATUS (#x060)
      (emit-imm32 10 +i2c1+)
      (emit (a64-ldrw 2 10 #x020))                      ; W2 = I2C1 SL_CNFG
      (emit (a64-ldrw 3 10 #x060))                      ; W3 = I2C1 FIFO_STATUS
      ;; I2C5 (#x7000D000): BUS_CLEAR_CONFIG (#x084)
      (emit-imm32 10 +i2c5+)
      (emit (a64-ldrw 4 10 #x084))                      ; W4 = I2C5 BUS_CLEAR_CONFIG
      ;; MC (#x70019000): EMEM_CFG (#x050), CLIENT_HOTRESET_STATUS (#x204)
      (emit-imm32 10 +mc+)
      (emit (a64-ldrw 5 10 #x050))                      ; W5 = MC EMEM_CFG
      (emit (a64-ldrw 6 10 #x204))                      ; W6 = MC CLIENT_HOTRESET_STATUS
      ;; FLOW_CTLR (#x60007000): HALT_COP_EVENTS (#x004), RAM_REPAIR (#x040)
      (emit-imm32 10 +flow+)
      (emit (a64-ldrw 7 10 #x004))                      ; W7 = FLOW HALT_COP_EVENTS
      (emit (a64-ldrw 8 10 #x040))                      ; W8 = FLOW RAM_REPAIR
      (emit-imm32 13 (+ +shared+ +mb-bus-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-spin-unlock 9 10 11)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s279-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s279-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s279-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2790000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s279-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128) (w32 (+ +kdata+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 280000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4))

  (let ((ok t))
    (dotimes (c 4)
      (let* ((rb (+ +res-base+ (* c #x100)))
             (cap0 (r32 (+ rb +rec-sdmmc-cap0+)))
             (cap1 (r32 (+ rb +rec-sdmmc-cap1+)))
             (ver  (r32 (+ rb +rec-sdmmc-ver+)))
             (acal (r32 (+ rb +rec-sdmmc-acal+))))
        (when (or (/= cap0 +want-sdmmc-cap0+)
                  (/= cap1 +want-sdmmc-cap1+)
                  (/= ver  +want-sdmmc-ver+)
                  (/= acal +want-sdmmc-acal+))
          (setq ok nil))))
    (check "Tegra SDMMC4 (SVC #0x38) verified on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-sdmmc-cnt+)))
           (list t 4)))

  (let ((ok t))
    (dotimes (c 4)
      (let* ((rb (+ +res-base+ (* c #x100)))
             (spr   (r32 (+ rb +rec-uart-spr+)))
             (lsr   (r32 (+ rb +rec-uart-lsr+)))
             (slcfg (r32 (+ rb +rec-i2c1-slcfg+)))
             (fstat (r32 (+ rb +rec-i2c1-fstat+)))
             (bclr  (r32 (+ rb +rec-i2c5-bclr+)))
             (emem  (r32 (+ rb +rec-mc-emem+)))
             (hrst  (r32 (+ rb +rec-mc-hrstat+)))
             (fcop  (r32 (+ rb +rec-flow-cop+)))
             (frep  (r32 (+ rb +rec-flow-repair+)))
             (magic (r32 (+ rb +rec-magic+)))
             (cid   (r32 (+ rb +rec-core-id+))))
        (when (or (/= spr   +uart-spr-pat+)
                  (/= lsr   +want-uart-lsr+)
                  (/= slcfg +want-i2c1-slcfg+)
                  (/= fstat +want-i2c1-fstat+)
                  (/= bclr  +want-i2c5-bclr+)
                  (/= emem  +want-mc-emem+)
                  (/= hrst  +want-mc-hrstat+)
                  (/= fcop  +want-flow-cop+)
                  (/= frep  +want-flow-repair+)
                  (/= magic (logior +done-magic+ c))
                  (/= cid   c))
          (setq ok nil))))
    (check "Tegra UARTA + I2C1/5 + MC + FLOW_CTLR (SVC #0x39) verified on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-bus-cnt+)))
           (list t 4)))

  (check "4-core ExitProcess, PMC_SCRATCH3/4, zero unexpected faults"
         (list (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 4 1 4 +done-mark+
               0 0 0))

  (when (zerop *s279-fails*)
    (format t "nx_coldboot_smp4_horizon_tegra_sdmmc_i2c_uart_mc_slice279: all passed~%")))

(run-test)
