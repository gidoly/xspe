;;;; coldboot_smp4_horizon_condvar_pwk_prodcons_slice286.lisp - Slice 286:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon Kernel Condition Variable SVCs
;;;;   (SVC #0x1C WaitProcessWideKeyAtomic + SVC #0x1D SignalProcessWideKey)
;;;;   Producer/Consumer Pipeline + GICv2 SGI #5 Wakeup
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2860004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR + SGI #5) -> NS EL2h -> EL1h with
;;;;      Stage-1 4 KiB MMU enabled (+shared+/+tls-base+ AP=01, +kdata+ AP=00).
;;;;   3) Horizon EL1 VBAR_EL1 + #x400 dispatches SVCs:
;;;;      - SVC #0x1A ArbitrateLock(mutex_addr, self_tag) -> LDAXR/STLXR + waiter bit
;;;;        (#x40000000) + DSB ISH + WFE spin until acquired with self_tag
;;;;      - SVC #0x1B ArbitrateUnlock(mutex_addr) -> atomic clear to 0, DSB ISH, SEV
;;;;      - SVC #0x1C WaitProcessWideKeyAtomic(mutex_addr, cond_addr, self_tag) ->
;;;;        snapshots cond sequence number, atomically releases mutex_addr (-> 0,
;;;;        DSB ISH, SEV), enters WFI waiting on GICv2 SGI #5 until cond_addr sequence
;;;;        advances past snapshot, then re-acquires mutex_addr (self_tag) before returning 0
;;;;      - SVC #0x1D SignalProcessWideKey(cond_addr, count) -> atomically increments
;;;;        cond_addr sequence counter, DSB ISH, broadcasts GICv2 SGI #5
;;;;        (GICD_SGIR = #x01008005) to wake waiting consumer cores, returns 0
;;;;      - SVC #0x07 ExitProcess -> marks core exited, increments PMC_SCRATCH3 to 4
;;;;   4) 4-core Producer/Consumer (Core 0 producer, Cores 1..3 consumers):
;;;;      - Core 0 produces 3 work items (#x50524F01, #x50524F02, #x50524F03) into a
;;;;        mutex-protected queue under SVC #0x1A/#0x1B and signals consumers via SVC #0x1D
;;;;      - Cores 1..3 acquire mutex, wait via SVC #0x1C while queue_count == 0, pop their
;;;;        item under the re-acquired mutex, add to consumed_sum (#xF0F6ED06), release
;;;;        mutex via SVC #0x1B, and exit cleanly via SVC #0x07
;;;;   5) All 4 cores write per-core verification records to +shared+ + #x400 + core_id * #x100,
;;;;      atomically increment PMC_SCRATCH3 to 4, write PMC_SCRATCH4 = #xD2860000,
;;;;      zero unexpected faults, and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-condvar-pwk-prodcons-slice286
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-condvar-pwk-prodcons-slice286)

(defvar *s286-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s286-fails*)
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

;; Shared Stage-1 4 KiB page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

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

(defconstant +sgi-cv+        5)
(defconstant +isenabler0+    #x00000020) ; SGI #5
(defconstant +iprio-r1+      #x00002000) ; ID 5 (SGI #5) = #x20
(defconstant +sgir-other-5+  #x01008005) ; Filter=01 (all other cores), NSATT=1, INTID=5

(defconstant +boot-seed+     #xB2860004)
(defconstant +done-mark+     #xD2860000)
(defconstant +done-magic+    #x43565000) ; "CVP\0"
(defconstant +waiter-bit+    #x40000000)
(defconstant +res-ok+        #x0000)

;; Work items produced by Core 0 and consumed by Cores 1..3
(defconstant +item-0+        #x50524F01)
(defconstant +item-1+        #x50524F02)
(defconstant +item-2+        #x50524F03)
(defconstant +item-sum+      #xF0F6ED06) ; +item-0+ + +item-1+ + +item-2+

;; Horizon SVCs
(defconstant +svc-exit+      #x07)
(defconstant +svc-arb-lock+  #x1A)
(defconstant +svc-arb-unlk+  #x1B)
(defconstant +svc-wait-pwk+  #x1C)
(defconstant +svc-sig-pwk+   #x1D)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+       #x000) ; 4 words
(defconstant +mb-el2-cur+       #x010) ; 4 words
(defconstant +mb-el1-cur+       #x020) ; 4 words
(defconstant +mb-mutex+         #x040) ; scalar: mutex word (tag | waiter_bit)
(defconstant +mb-cond-seq+      #x044) ; scalar: condition variable sequence counter
(defconstant +mb-q-head+        #x048) ; scalar: queue head index
(defconstant +mb-q-tail+        #x04C) ; scalar: queue tail index
(defconstant +mb-q-count+       #x050) ; scalar: queue item count
(defconstant +mb-prod-cnt+      #x054) ; scalar: items produced (expect 3)
(defconstant +mb-cons-cnt+      #x058) ; scalar: items consumed (expect 3)
(defconstant +mb-cons-sum+      #x05C) ; scalar: sum of consumed items (expect #xF0F6ED06)
(defconstant +mb-svc-done-cnt+  #x060) ; scalar
(defconstant +mb-done-flag+     #x064) ; scalar
(defconstant +mb-unexp-cnt+     #x068) ; scalar
(defconstant +mb-unexp-esr+     #x06C) ; scalar
(defconstant +mb-unexp-el+      #x070) ; scalar
(defconstant +mb-svc-lock-cnt+  #x074) ; scalar: SVC #0x1A calls
(defconstant +mb-svc-unlk-cnt+  #x078) ; scalar: SVC #0x1B calls
(defconstant +mb-svc-wait-cnt+  #x07C) ; scalar: SVC #0x1C calls
(defconstant +mb-svc-sig-cnt+   #x080) ; scalar: SVC #0x1D calls
(defconstant +mb-q-items+       #x0A0) ; 4 words: work item slots
(defconstant +mb-sgi5-irqs+     #x0C0) ; 4 words: per-core SGI #5 IRQ counts
(defconstant +mb-last-iar+      #x0D0) ; 4 words: per-core last GICC_IAR
(defconstant +mb-bar-init+      #x0F8) ; scalar
(defconstant +mb-bar-done+      #x0FC) ; scalar

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-core-id+      #x00)
(defconstant +rec-role+         #x04) ; 0=producer, 1=consumer
(defconstant +rec-item+         #x08) ; popped item (consumers) or 3 (producer)
(defconstant +rec-wait-res+     #x0C) ; return value from SVC #0x1C (consumers)
(defconstant +rec-sgi5-irqs+    #x10) ; snapshot of sgi5_irqs[core_id]
(defconstant +rec-waited+       #x14) ; 1 if consumer entered SVC #0x1C
(defconstant +rec-magic+        #x38)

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
(defun a64-wfi ()                 #xD503207F)
(defun a64-sev ()                 #xD503209F)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-tbnz (rt bit off-w)
  (logior #x37000000 (ash (logand (ash bit -5) 1) 31)
          (ash (logand bit #x1F) 19) (ash (logand off-w #x3FFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w (rd rn rm)       (logior #x0B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-w (rd rn rm)       (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w (rn rm)          (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir #x3F) 16) (ash (logand is #x3F) 10) (ash rn 5) rd))
(defun a64-lsr-x-imm (rd rn sh)   (a64-ubfm-x rd rn sh 63))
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
(defvar *s286-emit-pc* 0)
(defun emit-at (addr) (setq *s286-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s286-emit-pc* insn)
  (incf *s286-emit-pc* 4))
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
  (let ((loop *s286-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s286-emit-pc*) -2)))))
(defun emit-barrier (mb-off)
  (emit-imm32 9 (+ +shared+ mb-off))
  (emit-atomic-inc 9 10 11)
  (emit (a64-dsb-ish))
  (let ((spin *s286-emit-pc*))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-cmp-w-imm 10 4))
    (emit (a64-b-ne (ash (- spin *s286-emit-pc*) -2)))))
(defun emit-delay (iters)
  (emit-imm32 12 iters)
  (let ((loop *s286-emit-pc*))
    (emit (a64-sub-w-imm 12 12 1))
    (emit (a64-cbnz-w 12 (ash (- loop *s286-emit-pc*) -2)))))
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
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: GICD (#x50041000) & GICC (#x50042000)
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000)
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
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

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + SGI #5 + release Cores 1..3 -> NS EL2h)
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
  (let ((b-sec *s286-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s286-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #5 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = SGI #5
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

;; Helper: emit EL0t producer enqueue + signal of a single 32-bit item
(defun emit-produce-item (item)
  ;; Lock mutex: SVC #0x1A(mutex_addr=X0, self_tag=X1)
  (emit (a64-add-x-imm 0 22 0))
  (emit-imm32 1 1)                                      ; Core 0 self_tag = 1
  (emit (a64-svc +svc-arb-lock+))
  ;; Enqueue item at queue[tail], increment tail, count, prod_cnt
  (emit (a64-ldrw 9 20 +mb-q-tail+))
  (emit-imm32 10 (+ +shared+ +mb-q-items+))
  (emit (a64-add-x-lsl 10 10 9 2))
  (emit-imm32 11 item)
  (emit (a64-strw 11 10 0))
  (emit (a64-add-w-imm 9 9 1))
  (emit (a64-strw 9 20 +mb-q-tail+))
  (emit (a64-ldrw 9 20 +mb-q-count+))
  (emit (a64-add-w-imm 9 9 1))
  (emit (a64-strw 9 20 +mb-q-count+))
  (emit (a64-ldrw 9 20 +mb-prod-cnt+))
  (emit (a64-add-w-imm 9 9 1))
  (emit (a64-strw 9 20 +mb-prod-cnt+))
  (emit (a64-dsb-ish))
  ;; SignalProcessWideKey(cond_addr=X0, count=X1)
  (emit (a64-add-x-imm 0 23 0))
  (emit-imm32 1 1)
  (emit (a64-svc +svc-sig-pwk+))
  ;; ArbitrateUnlock(mutex_addr=X0)
  (emit (a64-add-x-imm 0 22 0))
  (emit (a64-svc +svc-arb-unlk+))
  (emit-delay 40))

;; Stage 3: 4-Core EL0t Producer/Consumer (no MPIDR_EL1 read in EL0t!)
;; On entry from EL1: X0 = core_id, SP_EL0 = +sp0-base+ + core_id * #x2000
;; Preserves: X19=core_id, X20=+shared+, X21=&res[core_id], X22=&mutex, X23=&cond
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]
  (emit-imm32 22 (+ +shared+ +mb-mutex+))               ; X22 = &mutex
  (emit-imm32 23 (+ +shared+ +mb-cond-seq+))            ; X23 = &cond_seq

  (emit-barrier +mb-bar-init+)

  ;; Branch by role: Core 0 = producer, Cores 1..3 = consumers
  (emit (a64-cbnz-w 19 0))
  (let ((b-consumer (- *s286-emit-pc* 4)))
    ;; --- Core 0: Producer ---
    (emit-imm32 9 0)
    (emit (a64-strw 9 21 +rec-role+))
    (emit-delay 80)                                     ; let consumers enter SVC #0x1C WFI
    (emit-produce-item +item-0+)
    (emit-produce-item +item-1+)
    (emit-produce-item +item-2+)
    (emit-imm32 9 3)
    (emit (a64-strw 9 21 +rec-item+))
    (let ((b-done-role *s286-emit-pc*)) (emit 0)

      ;; --- Cores 1..3: Consumers ---
      (patch32 b-consumer (a64-cbnz-w 19 (ash (- *s286-emit-pc* b-consumer) -2)))
      (emit-imm32 9 1)
      (emit (a64-strw 9 21 +rec-role+))
      ;; Lock mutex: SVC #0x1A(mutex_addr=X0, self_tag=X1)
      (emit (a64-add-x-imm 0 22 0))
      (emit (a64-add-w-imm 1 19 1))                     ; self_tag = core_id + 1
      (emit (a64-svc +svc-arb-lock+))
      ;; while (queue_count == 0) WaitProcessWideKeyAtomic(mutex, cond, self_tag)
      (let ((wait-loop *s286-emit-pc*))
        (emit (a64-ldrw 9 20 +mb-q-count+))
        (emit (a64-cbnz-w 9 0))
        (let ((b-have-item (- *s286-emit-pc* 4)))
          (emit-imm32 9 1)
          (emit (a64-strw 9 21 +rec-waited+))
          (emit (a64-add-x-imm 0 22 0))                 ; X0 = &mutex
          (emit (a64-add-x-imm 1 23 0))                 ; X1 = &cond_seq
          (emit (a64-add-w-imm 2 19 1))                 ; W2 = self_tag
          (emit (a64-svc +svc-wait-pwk+))
          (emit (a64-strw 0 21 +rec-wait-res+))
          (emit (a64-b (ash (- wait-loop *s286-emit-pc*) -2)))

          ;; Pop item under re-acquired mutex
          (patch32 b-have-item (a64-cbnz-w 9 (ash (- *s286-emit-pc* b-have-item) -2)))
          (emit (a64-ldrw 9 20 +mb-q-head+))
          (emit-imm32 10 (+ +shared+ +mb-q-items+))
          (emit (a64-add-x-lsl 10 10 9 2))
          (emit (a64-ldrw 11 10 0))                     ; W11 = popped item
          (emit (a64-strw 11 21 +rec-item+))
          (emit (a64-add-w-imm 9 9 1))
          (emit (a64-strw 9 20 +mb-q-head+))
          (emit (a64-ldrw 9 20 +mb-q-count+))
          (emit (a64-sub-w-imm 9 9 1))
          (emit (a64-strw 9 20 +mb-q-count+))
          (emit (a64-ldrw 9 20 +mb-cons-cnt+))
          (emit (a64-add-w-imm 9 9 1))
          (emit (a64-strw 9 20 +mb-cons-cnt+))
          (emit (a64-ldrw 9 20 +mb-cons-sum+))
          (emit (a64-add-w 9 9 11))
          (emit (a64-strw 9 20 +mb-cons-sum+))
          (emit (a64-dsb-ish))
          ;; Unlock mutex: SVC #0x1B(mutex_addr=X0)
          (emit (a64-add-x-imm 0 22 0))
          (emit (a64-svc +svc-arb-unlk+))))

      (patch32 b-done-role (a64-b (ash (- *s286-emit-pc* b-done-role) -2)))))

  (emit-barrier +mb-bar-done+)

  ;; Snapshot per-core SGI #5 count, write record magic & core_id, exit via SVC #0x07
  (emit (a64-add-x-lsl 10 20 19 2))
  (emit (a64-ldrw 9 10 +mb-sgi5-irqs+))
  (emit (a64-strw 9 21 +rec-sgi5-irqs+))
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + GICv2 SGI #5 + CondVar/Mutex/Exit SVCs)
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

  ;; NS GICv2 per-core interface + SGI #5 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #5 = #x20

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

  ;; VBAR_EL1 vectors (both #x280 and #x480 route to +el1-irq-spx+)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; ------------------------------------------------------------------
  ;; Current-EL SPx / Lower-EL IRQ Handler (VBAR_EL1 + #x280 / #x480)
  ;; Uses X24..X28 ONLY so X0..X23 in SVC #0x1C wait loop are untouched!
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-spx+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 25 25 24 2))                     ; X25 = +shared+ + core_id*4
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID
  (emit (a64-strw 27 25 +mb-last-iar+))

  ;; Check SGI #5 (SignalProcessWideKey wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-cv+))
  (let ((b-not-sgi *s286-emit-pc*)) (emit 0)
    (emit (a64-ldrw 28 25 +mb-sgi5-irqs+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 25 +mb-sgi5-irqs+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-eret))
    (patch32 b-not-sgi (a64-b-ne (ash (- *s286-emit-pc* b-not-sgi) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s286-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400):
  ;;   SVC #0x1A ArbitrateLock, SVC #0x1B ArbitrateUnlock,
  ;;   SVC #0x1C WaitProcessWideKeyAtomic, SVC #0x1D SignalProcessWideKey,
  ;;   SVC #0x07 ExitProcess
  ;; Uses X9..X15 only; preserves X19..X23 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *s286-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x1A: ArbitrateLock(mutex_addr=X0, self_tag=X1)
    (emit (a64-cmp-w-imm 15 +svc-arb-lock+))
    (let ((b-next *s286-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-lock-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 13 +waiter-bit+)
      (let ((lock-loop *s286-emit-pc*))
        (emit (a64-ldaxr-w 12 0))                       ; W12 = *mutex_addr
        (emit (a64-cbz-w 12 0))
        (let ((b-try (- *s286-emit-pc* 4)))
          (emit (a64-tbnz 12 30 0))                     ; waiter bit already set?
          (let ((b-wfe (- *s286-emit-pc* 4)))
            (emit (a64-orr-w 12 12 13))
            (emit (a64-stlxr-w 14 12 0))
            (emit (a64-cbnz-w 14 (ash (- lock-loop *s286-emit-pc*) -2)))
            (patch32 b-wfe (a64-tbnz 12 30 (ash (- *s286-emit-pc* b-wfe) -2)))
            (emit (a64-dsb-ish))
            (emit (a64-wfe))
            (emit (a64-b (ash (- lock-loop *s286-emit-pc*) -2)))
            (patch32 b-try (a64-cbz-w 12 (ash (- *s286-emit-pc* b-try) -2)))
            (emit (a64-stlxr-w 14 1 0))                 ; acquire with self_tag (W1)
            (emit (a64-cbnz-w 14 (ash (- lock-loop *s286-emit-pc*) -2)))
            (emit (a64-dsb-ish))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s286-emit-pc* b-next) -2))))

    ;; SVC #0x1B: ArbitrateUnlock(mutex_addr=X0)
    (emit (a64-cmp-w-imm 15 +svc-arb-unlk+))
    (let ((b-next *s286-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-unlk-cnt+))
      (emit-atomic-inc 11 12 13)
      (let ((unlk-loop *s286-emit-pc*))
        (emit (a64-ldaxr-w 12 0))
        (emit (a64-stlxr-w 14 31 0))                    ; WZR = 31
        (emit (a64-cbnz-w 14 (ash (- unlk-loop *s286-emit-pc*) -2))))
      (emit (a64-dsb-ish))
      (emit (a64-sev))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s286-emit-pc* b-next) -2))))

    ;; SVC #0x1C: WaitProcessWideKeyAtomic(mutex_addr=X0, cond_addr=X1, self_tag=X2)
    (emit (a64-cmp-w-imm 15 +svc-wait-pwk+))
    (let ((b-next *s286-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-wait-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Save EL0t SVC caller ELR_EL1 / SPSR_EL1 across any EL1h IRQ during WFI
      (emit (a64-mrs 3 0 4 0 1 13))                     ; X13 = saved ELR_EL1
      (emit (a64-mrs 3 0 4 0 0 14))                     ; X14 = saved SPSR_EL1
      ;; Snapshot cond_addr sequence number while still holding the mutex
      (emit (a64-ldrw 15 1 0))                          ; W15 = seq0
      ;; Atomically release mutex_addr -> 0, DSB ISH, SEV
      (let ((rel-loop *s286-emit-pc*))
        (emit (a64-ldaxr-w 9 0))
        (emit (a64-stlxr-w 10 31 0))                    ; WZR = 31
        (emit (a64-cbnz-w 10 (ash (- rel-loop *s286-emit-pc*) -2))))
      (emit (a64-dsb-ish))
      (emit (a64-sev))
      ;; Wait in EL1h with IRQs unmasked until *cond_addr != seq0
      (emit (a64-daifclr-irq))
      (let ((wait-loop *s286-emit-pc*))
        (emit (a64-ldrw 9 1 0))
        (emit (a64-cmp-w 9 15))
        (let ((b-woke *s286-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait-loop *s286-emit-pc*) -2)))
          (patch32 b-woke (a64-b-ne (ash (- *s286-emit-pc* b-woke) -2)))))
      ;; Mask IRQ and restore EL0t caller ELR_EL1 / SPSR_EL1
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 13))
      (emit (a64-msr 3 0 4 0 0 14))
      ;; Re-acquire mutex_addr with self_tag (W2) before returning to EL0t
      (emit-imm32 12 +waiter-bit+)
      (let ((reacq-loop *s286-emit-pc*))
        (emit (a64-ldaxr-w 9 0))
        (emit (a64-cbz-w 9 0))
        (let ((b-try (- *s286-emit-pc* 4)))
          (emit (a64-tbnz 9 30 0))
          (let ((b-wfe (- *s286-emit-pc* 4)))
            (emit (a64-orr-w 9 9 12))
            (emit (a64-stlxr-w 10 9 0))
            (emit (a64-cbnz-w 10 (ash (- reacq-loop *s286-emit-pc*) -2)))
            (patch32 b-wfe (a64-tbnz 9 30 (ash (- *s286-emit-pc* b-wfe) -2)))
            (emit (a64-dsb-ish))
            (emit (a64-wfe))
            (emit (a64-b (ash (- reacq-loop *s286-emit-pc*) -2)))
            (patch32 b-try (a64-cbz-w 9 (ash (- *s286-emit-pc* b-try) -2)))
            (emit (a64-stlxr-w 10 2 0))                 ; acquire with self_tag (W2)
            (emit (a64-cbnz-w 10 (ash (- reacq-loop *s286-emit-pc*) -2)))
            (emit (a64-dsb-ish))
            (emit-imm32 0 +res-ok+)
            (emit (a64-isb))
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s286-emit-pc* b-next) -2))))

    ;; SVC #0x1D: SignalProcessWideKey(cond_addr=X0, count=X1)
    (emit (a64-cmp-w-imm 15 +svc-sig-pwk+))
    (let ((b-next *s286-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-sig-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Atomically increment cond_addr sequence counter
      (emit-atomic-inc 0 12 13)
      (emit (a64-dsb-ish))
      ;; Broadcast GICv2 SGI #5 (GICD_SGIR = #x01008005)
      (emit-imm32 11 +gicd+)
      (emit-imm32 12 +sgir-other-5+)
      (emit (a64-strw 12 11 #xF00))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s286-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s286-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s286-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2860000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s286-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 64)  (w32 (+ +kdata+ (* i 4)) 0))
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

  (let ((ok t)
        (seen nil)
        (sum 0)
        (sgi-total 0))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-core-id+)) c)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c)))
          (setq ok nil))
        (incf sgi-total (r32 (+ rb +rec-sgi5-irqs+)))
        (if (= c 0)
            (when (or (/= (r32 (+ rb +rec-role+)) 0)
                      (/= (r32 (+ rb +rec-item+)) 3))
              (setq ok nil))
            (let ((it (r32 (+ rb +rec-item+))))
              (when (or (/= (r32 (+ rb +rec-role+)) 1)
                        (/= (r32 (+ rb +rec-wait-res+)) +res-ok+)
                        (not (member it (list +item-0+ +item-1+ +item-2+)))
                        (member it seen))
                (setq ok nil))
              (push it seen)
              (setq sum (logand (+ sum it) #xFFFFFFFF))))))
    (check "Condition variable PWK (SVC #0x1C/#0x1D) producer/consumer: 3 items, sum=#xF0F6ED06, SGI #5 delivered"
           (list ok
                 (r32 (+ +shared+ +mb-prod-cnt+))
                 (r32 (+ +shared+ +mb-cons-cnt+))
                 (r32 (+ +shared+ +mb-cons-sum+))
                 sum
                 (r32 (+ +shared+ +mb-q-count+))
                 (r32 (+ +shared+ +mb-mutex+))
                 (r32 (+ +shared+ +mb-cond-seq+))
                 (r32 (+ +shared+ +mb-svc-sig-cnt+))
                 (>= (r32 (+ +shared+ +mb-svc-wait-cnt+)) 1)
                 (>= sgi-total 3))
           (list t 3 3 +item-sum+ +item-sum+ 0 0 3 3 t t)))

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

  (when (zerop *s286-fails*)
    (format t "nx_coldboot_smp4_horizon_condvar_pwk_prodcons_slice286: all passed~%")))

(run-test)
