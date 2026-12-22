;;;; coldboot_smp4_horizon_tegra_se_host1x_syncpt_slice276.lisp - Slice 276:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon Kernel + Tegra X1 Hardware MMIO
;;;;   Driver SVCs (Host1x Syncpoints + SE RNG + FUSE + TMRUS_CNTR_1US)
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2760004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR) -> NS EL2h -> EL1h with
;;;;      Stage-1 4 KiB MMU enabled mapping Device MMIO (AP=00 EL1-only):
;;;;        - Host1x syncpoints (#x50003000)
;;;;        - GICD (#x50041000) & GICC (#x50042000)
;;;;        - Tegra TMR (#x60005000)
;;;;        - PMC (#x7000E000), FUSE (#x7000F000), Tegra SE (#x70012000)
;;;;   3) Horizon EL1 VBAR_EL1 + #x400 exposes live Tegra X1 hardware driver SVCs:
;;;;      - SVC #0x30 NvHostSyncptIncr(syncpt_id): serialized write to
;;;;        HOST1X_SYNC_SYNCPT_CPU_INCR_0 (#x50003060) and readback from
;;;;        HOST1X_SYNC_SYNCPT_0 + 4*id (#x50003080 + 4*id); returns new value in X0.
;;;;      - SVC #0x31 SeCryptoCheck(): serialized live Tegra SE RNG operation
;;;;        (SE_CONFIG=#x2000, 16-byte block into +kdata+ + #x120) plus live
;;;;        FUSE_SKU_INFO (#x7000F910), FUSE_RESERVED_ODM4 (#x7000F9D8),
;;;;        FUSE_FUSECTRL (#x7000F800), and TMRUS_CNTR_1US (#x60005010) readbacks.
;;;;      - SVC #0x07 ExitProcess: marks core exited, increments PMC_SCRATCH3 to 4,
;;;;        writes PMC_SCRATCH4 = #xD2760000.
;;;;   4) All 4 cores in EL0t (no MPIDR_EL1 read in EL0t; core_id passed in X0):
;;;;      - Invoke SVC #0x30 4 times on per-core syncpoint (core_id -> 4) and
;;;;        4 times on shared syncpoint 4 (4 * 4 = 16 total).
;;;;      - Invoke SVC #0x31 verifying SE OP_DONE, ERR_STATUS=0, FUSE SKU/ODM4/CTRL,
;;;;        distinct non-zero SE RNG words across all 4 cores, and live TMRUS tick.
;;;;      - Write per-core verification records to +shared+ + #x400 + core_id * #x100,
;;;;        exit via SVC #0x07, zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-tegra-se-host1x-syncpt-slice276
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-tegra-se-host1x-syncpt-slice276)

(defvar *fails* 0)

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
(defconstant +host1x-p3+     #x50003000) ; SYNCPT_CPU_INCR_0 (#x3060), SYNCPT_0 (#x3080)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +tmr+           #x60005000) ; TMRUS_CNTR_1US (#x010)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +fuse-page+     #x7000F000)
(defconstant +fuse+          #x7000F800) ; CTRL (#x000), SKU_INFO (#x110), ODM4 (#x1D8)
(defconstant +se+            #x70012000) ; OP (#x008), INT (#x010), CFG (#x014), ERR (#x804)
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
(defconstant +kd-h1x-lock+   #x000)
(defconstant +kd-se-lock+    #x004)
(defconstant +kd-se-out-ll+  #x100)
(defconstant +kd-se-rng-buf+ #x120)

;; Shared Stage-1 4 KiB page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)
(defconstant +pt-l3-tmr+     #x8002B000)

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

(defconstant +boot-seed+     #xB2760004)
(defconstant +done-mark+     #xD2760000)
(defconstant +done-magic+    #x53505400) ; "SPT\0"
(defconstant +shared-syncpt+ 4)
(defconstant +iters+         4)
(defconstant +fuse-ctrl-ok+  #x00040000)
(defconstant +fuse-sku-want+ #x83)
(defconstant +fuse-odm4-want+ #x204)
(defconstant +se-int-done+   #x10)       ; SE_INT_STATUS.OP_DONE (bit 4)
(defconstant +se-int-w1c+    #x1A)       ; IN_DONE | OUT_DONE | OP_DONE

;; Horizon driver SVCs
(defconstant +svc-exit+      #x07)
(defconstant +svc-h1x-incr+  #x30)
(defconstant +svc-se-check+  #x31)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+       #x000) ; 4 words
(defconstant +mb-el2-cur+       #x010) ; 4 words
(defconstant +mb-el1-cur+       #x020) ; 4 words
(defconstant +mb-h1x-cnt+       #x040) ; scalar: SVC #0x30 calls (expect 32)
(defconstant +mb-se-cnt+        #x044) ; scalar: SVC #0x31 calls (expect 4)
(defconstant +mb-svc-done-cnt+  #x060) ; scalar
(defconstant +mb-done-flag+     #x064) ; scalar
(defconstant +mb-unexp-cnt+     #x068) ; scalar
(defconstant +mb-unexp-esr+     #x06C) ; scalar
(defconstant +mb-unexp-el+      #x070) ; scalar
(defconstant +mb-bar-init+      #x0F8) ; scalar
(defconstant +mb-bar-done+      #x0FC) ; scalar

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-own-last+     #x00) ; last value from per-core syncpt (expect 4)
(defconstant +rec-shr-last+     #x04) ; last value from shared syncpt 4 (1..16)
(defconstant +rec-rng0+         #x08) ; live SE RNG word 0
(defconstant +rec-se-int+       #x0C) ; SE_INT_STATUS (expect OP_DONE bit 4)
(defconstant +rec-se-err+       #x10) ; SE_ERR_STATUS (expect 0)
(defconstant +rec-fuse-sku+     #x14) ; FUSE_SKU_INFO (expect #x83)
(defconstant +rec-fuse-odm4+    #x18) ; FUSE_RESERVED_ODM4 (expect #x204)
(defconstant +rec-fuse-ctrl+    #x1C) ; FUSE_FUSECTRL (expect #x00040000)
(defconstant +rec-tmr-us+       #x20) ; TMRUS_CNTR_1US
(defconstant +rec-iters+        #x24) ; completed iterations (expect 4)
(defconstant +rec-magic+        #x28) ; #x53505400 | core_id
(defconstant +rec-core-id+      #x2C) ; core_id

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
(defun a64-b-cs (off-words)       (logior #x54000002 (ash (logand off-words #x7FFFF) 5)))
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
(defun a64-lslv-w (rd rn rm)      (logior #x1AC02000 (ash rm 16) (ash rn 5) rd))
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
(defun emit-spin-lock (lock-addr-reg tmp-reg status-reg)
  (let ((acq *emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-reg 0))
    (let ((b-wait (- *emit-pc* 4)))
      (emit-imm32 tmp-reg 1)
      (emit (a64-stlxr-w status-reg tmp-reg lock-addr-reg))
      (emit (a64-cbnz-w status-reg (ash (- acq *emit-pc*) -2)))
      (let ((b-done *emit-pc*)) (emit 0)
        (patch32 b-wait (a64-cbnz-w tmp-reg (ash (- *emit-pc* b-wait) -2)))
        (emit (a64-wfe))
        (emit (a64-b (ash (- acq *emit-pc*) -2)))
        (patch32 b-done (a64-b (ash (- *emit-pc* b-done) -2)))))))
(defun emit-spin-unlock (lock-addr-reg tmp-reg status-reg)
  (let ((rel *emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-stlxr-w status-reg 31 lock-addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- rel *emit-pc*) -2))))
  (emit (a64-dsb-ish))
  (emit (a64-sev)))
(defun emit-barrier (mb-off)
  (emit-imm32 9 (+ +shared+ mb-off))
  (emit-atomic-inc 9 10 11)
  (emit (a64-dsb-ish))
  (let ((spin *emit-pc*))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-cmp-w-imm 10 4))
    (emit (a64-b-ne (ash (- spin *emit-pc*) -2)))))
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
                    +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+ +pt-l3-tmr+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: Host1x (#x50003000), GICD (#x50041000), GICC (#x50042000)
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 3 8))   (logior +host1x-p3+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: Tegra TMR (#x60005000)
  (w64 (+ +pt-l2-dev+ (* 256 8)) (logior +pt-l3-tmr+ +pte-table+))
  (w64 (+ +pt-l3-tmr+ (* 5 8))   (logior +tmr+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000), FUSE (#x7000F000), Tegra SE (#x70012000)
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 15 8))  (logior +fuse-page+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc+ (* 18 8))  (logior +se+ +pte-el1-dev+))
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
  (let ((b-sec *emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *emit-pc* b-sec) -2))))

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
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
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

;; Stage 3: 4-Core EL0t userland test program (no MPIDR_EL1 read in EL0t!)
;; On entry from EL1: X0 = core_id, SP_EL0 = +sp0-base+ + core_id * #x2000
;; Preserves: X19=core_id, X20=+shared+, X21=&res[core_id], X23=iter
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]

  (emit-barrier +mb-bar-init+)

  ;; 1) Invoke SVC #0x30 (NvHostSyncptIncr) 4 times on per-core syncpoint (core_id)
  ;;    and 4 times on shared syncpoint 4 (total 16 increments on syncpoint 4)
  (emit-imm32 23 0)
  (let ((loop *emit-pc*))
    (emit (a64-add-x-imm 0 19 0))                       ; X0 = core_id
    (emit (a64-svc +svc-h1x-incr+))
    (emit (a64-strw 0 21 +rec-own-last+))
    (emit-imm32 0 +shared-syncpt+)                      ; X0 = 4
    (emit (a64-svc +svc-h1x-incr+))
    (emit (a64-strw 0 21 +rec-shr-last+))
    (emit (a64-add-w-imm 23 23 1))
    (emit (a64-cmp-w-imm 23 +iters+))
    (emit (a64-b-ne (ash (- loop *emit-pc*) -2))))
  (emit (a64-strw 23 21 +rec-iters+))

  ;; 2) Invoke SVC #0x31 (SeCryptoCheck + FUSE + TMRUS_CNTR_1US)
  (emit (a64-svc +svc-se-check+))
  (emit (a64-strw 0 21 +rec-rng0+))
  (emit (a64-strw 1 21 +rec-se-int+))
  (emit (a64-strw 2 21 +rec-se-err+))
  (emit (a64-strw 3 21 +rec-fuse-sku+))
  (emit (a64-strw 4 21 +rec-fuse-odm4+))
  (emit (a64-strw 5 21 +rec-fuse-ctrl+))
  (emit (a64-strw 6 21 +rec-tmr-us+))

  (emit-barrier +mb-bar-done+)

  ;; Record magic, core_id, and exit via SVC #0x07
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + Host1x/SE/FUSE/TMR driver SVCs)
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
  (let ((b-unexp-irq *emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400): Host1x, SE/FUSE/TMR, Exit
  ;; Uses X9..X15 only; preserves X19..X23 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-ubfx-x 15 14 26 6))                        ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit (a64-ubfx-x 15 14 0 16))                      ; imm16

    ;; SVC #0x30: NvHostSyncptIncr(X0 = syncpt_id < 32) -> X0 = new syncpt value
    (emit (a64-cmp-w-imm 15 +svc-h1x-incr+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit (a64-cmp-w-imm 0 32))
      (let ((b-oob *emit-pc*)) (emit 0)
        (emit-imm32 9 (+ +kdata+ +kd-h1x-lock+))
        (emit-spin-lock 9 10 11)
        (emit-imm32 10 +host1x-p3+)
        (emit-imm32 11 1)
        (emit (a64-lslv-w 11 11 0))                     ; W11 = 1 << syncpt_id
        (emit (a64-strw 11 10 #x060))                   ; HOST1X_SYNC_SYNCPT_CPU_INCR_0
        (emit (a64-add-x-lsl 12 10 0 2))                ; X12 = +host1x-p3+ + 4 * syncpt_id
        (emit (a64-ldrw 0 12 #x080))                    ; W0 = SYNCPT_n
        (emit-imm32 13 (+ +shared+ +mb-h1x-cnt+))
        (emit-atomic-inc 13 14 15)
        (emit-spin-unlock 9 10 11)
        (emit (a64-eret))
        (patch32 b-oob (a64-b-cs (ash (- +el1-unexp+ b-oob) -2))))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x31: SeCryptoCheck() -> X0=rng0, X1=int_stat, X2=err_stat,
    ;;            X3=fuse_sku, X4=fuse_odm4, X5=fuse_ctrl, X6=tmr_us
    (emit (a64-cmp-w-imm 15 +svc-se-check+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 9 (+ +kdata+ +kd-se-lock+))
      (emit-spin-lock 9 10 11)
      (emit-imm32 10 +se+)
      (emit-imm32 11 #x00002000)                        ; ALG_RNG -> mem
      (emit (a64-strw 11 10 #x014))                     ; SE_CONFIG
      (emit-imm32 11 0)
      (emit (a64-strw 11 10 #x304))                     ; SE_CRYPTO_CONFIG = 0
      (emit (a64-strw 11 10 #x318))                     ; SE_CRYPTO_LAST_BLOCK = 0 (1 block)
      (emit (a64-strw 11 10 #x018))                     ; SE_IN_LL_ADDR = 0
      (emit-imm32 11 (+ +kdata+ +kd-se-out-ll+))
      (emit (a64-strw 11 10 #x024))                     ; SE_OUT_LL_ADDR
      (emit-imm32 11 1)
      (emit (a64-strw 11 10 #x008))                     ; SE_OPERATION = START
      (emit (a64-ldrw 1 10 #x010))                      ; X1 = SE_INT_STATUS
      (emit (a64-ldrw 2 10 #x804))                      ; X2 = SE_ERR_STATUS
      (emit-imm32 11 +se-int-w1c+)
      (emit (a64-strw 11 10 #x010))                     ; W1C SE_INT_STATUS
      (emit-imm32 12 (+ +kdata+ +kd-se-rng-buf+))
      (emit (a64-ldrw 0 12 0))                          ; X0 = rng0
      (emit-imm32 12 +fuse+)
      (emit (a64-ldrw 3 12 #x110))                      ; X3 = FUSE_SKU_INFO
      (emit (a64-ldrw 4 12 #x1D8))                      ; X4 = FUSE_RESERVED_ODM4
      (emit (a64-ldrw 5 12 #x000))                      ; X5 = FUSE_FUSECTRL
      (emit-imm32 12 +tmr+)
      (emit (a64-ldrw 6 12 #x010))                      ; X6 = TMRUS_CNTR_1US
      (emit-imm32 13 (+ +shared+ +mb-se-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit-spin-unlock 9 10 11)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2760000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128) (w32 (+ +kdata+ (* i 4)) 0))
  ;; Initialize SE OUT linked list: count-1 = 0, addr = +kdata+ + #x120, size = 16
  (w32 (+ +kdata+ +kd-se-out-ll+ 0) 0)
  (w32 (+ +kdata+ +kd-se-out-ll+ 4) (+ +kdata+ +kd-se-rng-buf+))
  (w32 (+ +kdata+ +kd-se-out-ll+ 8) 16)
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 240000)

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
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-own-last+)) +iters+)
                  (< (r32 (+ rb +rec-shr-last+)) 1)
                  (> (r32 (+ rb +rec-shr-last+)) 16)
                  (/= (r32 (+ rb +rec-iters+)) +iters+)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))))
    (check "Host1x syncpts (SVC #0x30): per-core=4x4, shared[4]=16, calls=32"
           (list ok
                 (r32 (+ +host1x-p3+ #x080 0))
                 (r32 (+ +host1x-p3+ #x080 4))
                 (r32 (+ +host1x-p3+ #x080 8))
                 (r32 (+ +host1x-p3+ #x080 12))
                 (r32 (+ +host1x-p3+ #x080 16))
                 (r32 (+ +shared+ +mb-h1x-cnt+)))
           (list t 4 4 4 4 16 32)))

  (let ((ok t)
        (rngs nil))
    (dotimes (c 4)
      (let* ((rb (+ +res-base+ (* c #x100)))
             (rng0 (r32 (+ rb +rec-rng0+)))
             (se-int (r32 (+ rb +rec-se-int+)))
             (se-err (r32 (+ rb +rec-se-err+)))
             (sku (r32 (+ rb +rec-fuse-sku+)))
             (odm4 (r32 (+ rb +rec-fuse-odm4+)))
             (ctrl (r32 (+ rb +rec-fuse-ctrl+)))
             (tmr (r32 (+ rb +rec-tmr-us+))))
        (when (or (zerop rng0)
                  (member rng0 rngs)
                  (zerop (logand se-int +se-int-done+))
                  (/= se-err 0)
                  (/= sku +fuse-sku-want+)
                  (/= odm4 +fuse-odm4-want+)
                  (/= ctrl +fuse-ctrl-ok+)
                  (not (>= tmr 0)))
          (setq ok nil))
        (push rng0 rngs)))
    (check "Tegra SE RNG + FUSE + TMRUS (SVC #0x31) verified on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-se-cnt+)) (length rngs))
           (list t 4 4)))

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

  (when (zerop *fails*)
    (format t "nx_coldboot_smp4_horizon_tegra_se_host1x_syncpt_slice276: all passed~%")))

(run-test)
