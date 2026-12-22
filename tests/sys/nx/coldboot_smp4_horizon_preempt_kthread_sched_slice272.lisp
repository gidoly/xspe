;;;; coldboot_smp4_horizon_preempt_kthread_sched_slice272.lisp - Slice 272:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Preemptive Kernel Thread Scheduler
;;;;   + Full GPR / SP_EL0 / ELR_EL1 / SPSR_EL1 / TPIDRRO_EL0 / NEON (Q0/Q1) Context Switch
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2720004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) Each of the 4 CCPLEX cores boots EL3 (GICv2 + SYSCTR + PPI 30 CNTP) -> NS EL2h -> EL1h
;;;;      with Stage-1 4 KiB MMU, FP/SIMD (CPACR_EL1=#x00300000), and GICv2 PPI 30 enabled.
;;;;   3) Each core initializes two EL0t userland thread control blocks (TCB0/TCB1) in EL1-only
;;;;      DRAM (+tcb-base+ + core_id * #x400 + tid * #x200) with distinct stacks, distinct
;;;;      TPIDRRO_EL0 TLS pointers, distinct live GPR canaries (X2..X5), and distinct 128-bit
;;;;      NEON Q0/Q1 seed vectors.
;;;;   4) Thread A starts in EL0t (no MPIDR_EL1 read in EL0t!) with CNTP_TVAL_EL0 armed so
;;;;      VBAR_EL1 + #x480 (Lower-EL IRQ, PPI 30) preempts it live into Thread B. Both threads
;;;;      then alternate via cooperative SVC #0x0B (SleepThread(0)) yields on VBAR_EL1 + #x400
;;;;      and/or timer preemptions, verifying zero GPR, SP_EL0, TLS, or NEON Q0/Q1 clobbering
;;;;      across switches.
;;;;   5) Both threads call SVC #0x07 (ExitThread). Once both threads on a core have exited,
;;;;      the kernel records per-core verification metrics (preempt_irqs >= 1, yield_svcs >= 2,
;;;;      thread_a_done == 1, thread_b_done == 1, preserved GPR/NEON/TLS flags & checksums) to
;;;;      +res-base+ + core_id * #x100, atomically increments PMC_SCRATCH3 to 4, writes
;;;;      PMC_SCRATCH4 = #xD2720000, zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-preempt-kthread-sched-slice272
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-preempt-kthread-sched-slice272)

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
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-irq-el0t+  #x80014B00)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x400 (2 threads x #x200)
(defconstant +vec-data+      #x80022000) ; L3[#x22] AP=01 (EL1/EL0 RW), initial Q0/Q1 seeds (4 cores x #x40)
(defconstant +tcb-base+      #x80030000) ; L3[#x30] AP=00 (EL1-only RW), 4 cores x #x400 (2 threads x #x200)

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
(defconstant +el0-thra+      #x80201000)
(defconstant +el0-thrb+      #x80202000)
(defconstant +sp0a-base+     #x80211000) ; stride #x2000 per core
(defconstant +sp0b-base+     #x80212000) ; stride #x2000 per core

;; Control register & GIC constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +ppi-cntp+      30)
(defconstant +isenabler0+    #x40000000) ; PPI 30 (CNTP)
(defconstant +iprio-r7+      #x00200000) ; ID 30 (CNTP) = #x20 (NS)

(defconstant +boot-seed+     #xB2720004)
(defconstant +done-mark+     #xD2720000)
(defconstant +done-magic+    #x53434800) ; "SCH\0"

;; Thread A / B live GPR canary bases (OR'd with core_id)
(defconstant +a-x2-base+     #x1A020000)
(defconstant +a-x3-base+     #x1A030000)
(defconstant +a-x4-base+     #x1A040000)
(defconstant +a-x5-base+     #x1A050000)
(defconstant +b-x2-base+     #x2B020000)
(defconstant +b-x3-base+     #x2B030000)
(defconstant +b-x4-base+     #x2B040000)
(defconstant +b-x5-base+     #x2B050000)

;; Horizon SVCs
(defconstant +svc-exit+      #x07)
(defconstant +svc-yield+     #x0B)       ; SleepThread(0)

;; TCB offsets (+tcb-base+ + core_id * #x400 + tid * #x200)
(defconstant +tcb-x0+        #x00)
(defconstant +tcb-sp0+       #x40)
(defconstant +tcb-elr+       #x48)
(defconstant +tcb-spsr+      #x50)
(defconstant +tcb-tpidrro+   #x58)
(defconstant +tcb-q0+        #x60)
(defconstant +tcb-q1+        #x70)
(defconstant +tcb-state+     #x80)      ; 0 = READY, 1 = EXITED

;; TLS scratch offsets (per thread at TPIDRRO_EL0)
(defconstant +tls-steps+     #x00)
(defconstant +tls-q0-tmp+    #x40)      ; 16-byte aligned
(defconstant +tls-q1-tmp+    #x50)      ; 16-byte aligned

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+      #x000)   ; 4 words
(defconstant +mb-el2-cur+      #x010)   ; 4 words
(defconstant +mb-el1-cur+      #x020)   ; 4 words
(defconstant +mb-svc-done-cnt+ #x060)   ; scalar
(defconstant +mb-done-flag+    #x064)   ; scalar
(defconstant +mb-unexp-cnt+    #x068)   ; scalar
(defconstant +mb-unexp-esr+    #x06C)   ; scalar
(defconstant +mb-unexp-el+     #x070)   ; scalar
(defconstant +mb-cur-tid+      #x080)   ; 4 words
(defconstant +mb-preempt-cnt+  #x090)   ; 4 words
(defconstant +mb-yield-cnt+    #x0A0)   ; 4 words
(defconstant +mb-exit-cnt+     #x0B0)   ; 4 words
(defconstant +mb-last-iar+     #x0C0)   ; 4 words
(defconstant +mb-switch-cnt+   #x0D0)   ; 4 words

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-a-done+      #x00)
(defconstant +rec-a-steps+     #x04)
(defconstant +rec-a-gpr-ok+    #x08)
(defconstant +rec-a-neon-ok+   #x0C)
(defconstant +rec-a-tls-ok+    #x10)
(defconstant +rec-a-csum+      #x14)
(defconstant +rec-b-done+      #x18)
(defconstant +rec-b-steps+     #x1C)
(defconstant +rec-b-gpr-ok+    #x20)
(defconstant +rec-b-neon-ok+   #x24)
(defconstant +rec-b-tls-ok+    #x28)
(defconstant +rec-b-csum+      #x2C)
(defconstant +rec-preempt+     #x30)
(defconstant +rec-yield+       #x34)
(defconstant +rec-switch+      #x38)
(defconstant +rec-exit+        #x3C)
(defconstant +rec-iar+         #x40)
(defconstant +rec-magic+       #x44)
(defconstant +rec-core-id+     #x48)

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
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ge (off-words)       (logior #x5400000A (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-w (rd rn rm)       (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w (rn rm)          (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldr-q (rt rn off)      (logior #x3DC00000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
(defun a64-str-q (rt rn off)      (logior #x3D800000 (ash (logand (ash off -4) #xFFF) 10) (ash rn 5) rt))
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

;; Seed vector helpers (per-core, per-thread Q0/Q1 values)
(defun vec-seed-addr (core tid)
  (+ +vec-data+ (* core #x40) (* tid #x20)))
(defun vec-seed-word (core tid q lane)
  (logand (if (= tid 0)
              (logior #xA0000000 (ash q 16) (ash lane 8) core)
              (logior #xB0000000 (ash q 16) (ash lane 8) (logxor core #x55)))
          #xFFFFFFFF))
(defun vec-seed-csum (core tid)
  (let ((acc 0))
    (dotimes (q 2)
      (dotimes (lane 4)
        (setq acc (logxor acc (vec-seed-word core tid q lane)))))
    (logand acc #xFFFFFFFF)))
(defun init-vec-seeds ()
  (dotimes (c 4)
    (dotimes (tid 2)
      (let ((base (vec-seed-addr c tid)))
        (dotimes (q 2)
          (dotimes (lane 4)
            (w32 (+ base (* q 16) (* lane 4)) (vec-seed-word c tid q lane))))))))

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
  ;; User RW pages in d0: +shared+, +tls-base+, +vec-data+ (+tcb-base+ stays EL1-only!)
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x22 8)) (logior +vec-data+ +pte-el0-rw+)))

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

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + PPI 30 + release Cores 1..3 + drop to NS EL2h)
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
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR = EnableGrp0 | EnableGrp1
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

  ;; Per-core banked GICv2 PPI 30 (CNTP) config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 = Group 1 NS
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = PPI 30
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = #xFF
  (emit-imm32 9 #x0B)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = #x0B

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

;; Standalone emitter for Thread A / Thread B (uses X6, X7 only until final Q0/Q1 check)
(defun emit-el0-thread (entry-addr tid x2-base x3-base x4-base x5-base
                        tls-off sp-base
                        rec-done rec-steps rec-gpr rec-neon rec-tls rec-csum
                        wait-preempt-p num-yields)
  (emit-at entry-addr)
  ;; Save SP_EL0 canary: [SP_EL0] = tid ^ #x5AA5 (X6 = SP_EL0)
  (emit (a64-add-x-imm 6 31 0))
  (emit-imm32 7 (logxor tid #x5AA5))
  (emit (a64-strw 7 6 0))

  ;; Optional: spin until at least 1 live CNTP PPI 30 preemption occurs on this core
  (when wait-preempt-p
    (emit-imm32 6 (+ +shared+ +mb-preempt-cnt+))
    (emit (a64-add-x-lsl 6 6 0 2))
    (let ((spin *emit-pc*))
      (emit (a64-ldrw 7 6 0))
      (emit (a64-cmp-w-imm 7 1))
      (let ((b-exit *emit-pc*)) (emit 0)
        (emit (a64-b (ash (- spin *emit-pc*) -2)))
        (patch32 b-exit (a64-b-ge (ash (- *emit-pc* b-exit) -2))))))

  ;; TLS steps = 0
  (emit (a64-mrs 3 3 13 0 3 6))
  (emit-imm32 7 0)
  (emit (a64-strw 7 6 +tls-steps+))

  ;; Cooperative SVC #0x0B yields
  (let ((loop-top *emit-pc*))
    (emit (a64-svc +svc-yield+))
    (emit (a64-mrs 3 3 13 0 3 6))
    (emit (a64-ldrw 7 6 +tls-steps+))
    (emit (a64-add-w-imm 7 7 1))
    (emit (a64-strw 7 6 +tls-steps+))
    (emit (a64-cmp-w-imm 7 num-yields))
    (emit (a64-b-ne (ash (- loop-top *emit-pc*) -2))))

  ;; Initialize res flags: gpr_ok = 1, neon_ok = 1, tls_ok = 1
  (emit-imm32 6 +res-base+)
  (emit (a64-add-x-lsl 6 6 0 8))
  (emit-imm32 7 1)
  (emit (a64-strw 7 6 rec-gpr))
  (emit (a64-strw 7 6 rec-neon))
  (emit (a64-strw 7 6 rec-tls))

  ;; Check X2..X5 == base | core_id
  (dolist (pair (list (cons 2 x2-base) (cons 3 x3-base) (cons 4 x4-base) (cons 5 x5-base)))
    (emit-imm32 7 (cdr pair))
    (emit (a64-orr-x 7 7 0))
    (emit (a64-cmp-w (car pair) 7))
    (let ((b-eq *emit-pc*)) (emit 0)
      (emit-imm32 7 0)
      (emit (a64-strw 7 6 rec-gpr))
      (patch32 b-eq (a64-b-eq (ash (- *emit-pc* b-eq) -2)))))

  ;; Check X1 == tid
  (emit (a64-cmp-w-imm 1 tid))
  (let ((b-eq *emit-pc*)) (emit 0)
    (emit-imm32 7 0)
    (emit (a64-strw 7 6 rec-gpr))
    (patch32 b-eq (a64-b-eq (ash (- *emit-pc* b-eq) -2))))

  ;; Check SP_EL0 == sp-base + core_id * #x2000 and [SP_EL0] == tid ^ #x5AA5
  (emit-imm32 7 sp-base)
  (emit (a64-add-x-lsl 7 7 0 13))
  (emit (a64-add-x-imm 6 31 0))
  (emit (a64-cmp-x 6 7))
  (let ((b-eq *emit-pc*)) (emit 0)
    (emit-imm32 6 +res-base+)
    (emit (a64-add-x-lsl 6 6 0 8))
    (emit-imm32 7 0)
    (emit (a64-strw 7 6 rec-gpr))
    (patch32 b-eq (a64-b-eq (ash (- *emit-pc* b-eq) -2))))
  (emit (a64-add-x-imm 6 31 0))
  (emit (a64-ldrw 6 6 0))
  (emit-imm32 7 (logxor tid #x5AA5))
  (emit (a64-cmp-w 6 7))
  (let ((b-eq *emit-pc*)) (emit 0)
    (emit-imm32 6 +res-base+)
    (emit (a64-add-x-lsl 6 6 0 8))
    (emit-imm32 7 0)
    (emit (a64-strw 7 6 rec-gpr))
    (patch32 b-eq (a64-b-eq (ash (- *emit-pc* b-eq) -2))))

  ;; Check TPIDRRO_EL0 == +tls-base+ + core_id * #x400 + tls-off
  (emit (a64-mrs 3 3 13 0 3 6))
  (emit-imm32 7 (+ +tls-base+ tls-off))
  (emit (a64-add-x-lsl 7 7 0 10))
  (emit (a64-cmp-x 6 7))
  (let ((b-eq *emit-pc*)) (emit 0)
    (emit-imm32 6 +res-base+)
    (emit (a64-add-x-lsl 6 6 0 8))
    (emit-imm32 7 0)
    (emit (a64-strw 7 6 rec-tls))
    (patch32 b-eq (a64-b-eq (ash (- *emit-pc* b-eq) -2))))

  ;; Save Q0/Q1 to TLS scratch, compare all 8 words against +vec-data+ seed, compute XOR csum
  (emit (a64-mrs 3 3 13 0 3 6))                         ; X6 = TPIDRRO_EL0
  (emit (a64-str-q 0 6 +tls-q0-tmp+))
  (emit (a64-str-q 1 6 +tls-q1-tmp+))
  (emit-imm32 2 0)                                      ; W2 = neon_csum (done checking X2 above!)
  (emit-imm32 3 (+ +vec-data+ (* tid #x20)))            ; X3 = seed_base + core_id * #x40
  (emit (a64-add-x-lsl 3 3 0 6))
  (dotimes (wi 8)
    (let ((off (* wi 4)))
      (emit (a64-ldrw 4 6 (+ +tls-q0-tmp+ off)))        ; got word
      (emit (a64-ldrw 5 3 off))                         ; want word
      (emit (a64-eor-w 2 2 4))                          ; csum ^= got
      (emit (a64-cmp-w 4 5))
      (let ((b-eq *emit-pc*)) (emit 0)
        (emit-imm32 4 +res-base+)
        (emit (a64-add-x-lsl 4 4 0 8))
        (emit-imm32 5 0)
        (emit (a64-strw 5 4 rec-neon))
        (patch32 b-eq (a64-b-eq (ash (- *emit-pc* b-eq) -2))))))

  ;; Write steps, csum, done = 1 to res_ptr
  (emit (a64-ldrw 7 6 +tls-steps+))
  (emit-imm32 6 +res-base+)
  (emit (a64-add-x-lsl 6 6 0 8))
  (emit (a64-strw 7 6 rec-steps))
  (emit (a64-strw 2 6 rec-csum))
  (emit-imm32 7 1)
  (emit (a64-strw 7 6 rec-done))

  ;; Exit thread via SVC #0x07
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Helper: emit save of X0..X7, SP_EL0, ELR_EL1, SPSR_EL1, TPIDRRO_EL0, Q0, Q1 into [X12]
;; Uses X13 as temp; does NOT clobber X0..X7, Q0, Q1, or X9..X11
(defun emit-save-tcb ()
  (dotimes (r 8)
    (emit (a64-strx r 12 (* r 8))))
  (emit (a64-mrs 3 0 4 1 0 13)) (emit (a64-strx 13 12 +tcb-sp0+))
  (emit (a64-mrs 3 0 4 0 1 13)) (emit (a64-strx 13 12 +tcb-elr+))
  (emit (a64-mrs 3 0 4 0 0 13)) (emit (a64-strx 13 12 +tcb-spsr+))
  (emit (a64-mrs 3 3 13 0 3 13)) (emit (a64-strx 13 12 +tcb-tpidrro+))
  (emit (a64-str-q 0 12 +tcb-q0+))
  (emit (a64-str-q 1 12 +tcb-q1+)))

;; Helper: emit restore from [X12] into SP_EL0, ELR_EL1, SPSR_EL1, TPIDRRO_EL0, Q0, Q1, X0..X7
(defun emit-restore-tcb ()
  (emit (a64-ldrx 13 12 +tcb-sp0+))     (emit (a64-msr 3 0 4 1 0 13))
  (emit (a64-ldrx 13 12 +tcb-elr+))     (emit (a64-msr 3 0 4 0 1 13))
  (emit (a64-ldrx 13 12 +tcb-spsr+))    (emit (a64-msr 3 0 4 0 0 13))
  (emit (a64-ldrx 13 12 +tcb-tpidrro+)) (emit (a64-msr 3 3 13 0 3 13))
  (emit (a64-ldr-q 0 12 +tcb-q0+))
  (emit (a64-ldr-q 1 12 +tcb-q1+))
  (dotimes (r 8)
    (emit (a64-ldrx r 12 (* r 8)))))

;; Stage 2c: 4-Core Horizon EL1 Kernel (TCB init + Preemptive CNTP Scheduler + SVC #0x0B/0x07)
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
  ;; Enable FP/SIMD
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))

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

  ;; NS GICv2 per-core interface + PPI 30 priority #x20
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = #xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = EnableGrp1
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r7+)
  (emit (a64-strw 9 8 #x41C))                           ; GICD_IPRIORITYR7: PPI 30 = #x20

  ;; Initialize TCB0 (Thread A) and TCB1 (Thread B) for this core
  (emit-imm32 10 +tcb-base+)
  (emit (a64-add-x-lsl 10 10 19 10))                    ; X10 = TCB0 = +tcb-base+ + core_id * #x400
  ;; --- TCB0 (Thread A) ---
  (emit (a64-strx 19 10 (+ +tcb-x0+ 0)))                ; X0 = core_id
  (emit-imm32 9 0)
  (emit (a64-strx 9 10 (+ +tcb-x0+ 8)))                 ; X1 = 0
  (emit-imm32 9 +a-x2-base+) (emit (a64-orr-x 9 9 19)) (emit (a64-strx 9 10 (+ +tcb-x0+ 16)))
  (emit-imm32 9 +a-x3-base+) (emit (a64-orr-x 9 9 19)) (emit (a64-strx 9 10 (+ +tcb-x0+ 24)))
  (emit-imm32 9 +a-x4-base+) (emit (a64-orr-x 9 9 19)) (emit (a64-strx 9 10 (+ +tcb-x0+ 32)))
  (emit-imm32 9 +a-x5-base+) (emit (a64-orr-x 9 9 19)) (emit (a64-strx 9 10 (+ +tcb-x0+ 40)))
  (emit-imm32 9 0)
  (emit (a64-strx 9 10 (+ +tcb-x0+ 48)))
  (emit (a64-strx 9 10 (+ +tcb-x0+ 56)))
  (emit-imm32 9 +sp0a-base+) (emit (a64-add-x-lsl 9 9 19 13)) (emit (a64-strx 9 10 +tcb-sp0+))
  (emit-imm32 9 +el0-thra+) (emit (a64-strx 9 10 +tcb-elr+))
  (emit-imm32 9 0) (emit (a64-strx 9 10 +tcb-spsr+))    ; EL0t, DAIF unmasked
  (emit-imm32 9 +tls-base+) (emit (a64-add-x-lsl 9 9 19 10)) (emit (a64-strx 9 10 +tcb-tpidrro+))
  (emit-imm32 9 +vec-data+) (emit (a64-add-x-lsl 9 9 19 6))
  (emit (a64-ldr-q 0 9 0)) (emit (a64-str-q 0 10 +tcb-q0+))
  (emit (a64-ldr-q 1 9 16)) (emit (a64-str-q 1 10 +tcb-q1+))
  (emit-imm32 9 0) (emit (a64-strw 9 10 +tcb-state+))

  ;; --- TCB1 (Thread B) ---
  (emit (a64-add-x-imm 11 10 #x200))                    ; X11 = TCB1 = TCB0 + #x200
  (emit (a64-strx 19 11 (+ +tcb-x0+ 0)))                ; X0 = core_id
  (emit-imm32 9 1)
  (emit (a64-strx 9 11 (+ +tcb-x0+ 8)))                 ; X1 = 1
  (emit-imm32 9 +b-x2-base+) (emit (a64-orr-x 9 9 19)) (emit (a64-strx 9 11 (+ +tcb-x0+ 16)))
  (emit-imm32 9 +b-x3-base+) (emit (a64-orr-x 9 9 19)) (emit (a64-strx 9 11 (+ +tcb-x0+ 24)))
  (emit-imm32 9 +b-x4-base+) (emit (a64-orr-x 9 9 19)) (emit (a64-strx 9 11 (+ +tcb-x0+ 32)))
  (emit-imm32 9 +b-x5-base+) (emit (a64-orr-x 9 9 19)) (emit (a64-strx 9 11 (+ +tcb-x0+ 40)))
  (emit-imm32 9 0)
  (emit (a64-strx 9 11 (+ +tcb-x0+ 48)))
  (emit (a64-strx 9 11 (+ +tcb-x0+ 56)))
  (emit-imm32 9 +sp0b-base+) (emit (a64-add-x-lsl 9 9 19 13)) (emit (a64-strx 9 11 +tcb-sp0+))
  (emit-imm32 9 +el0-thrb+) (emit (a64-strx 9 11 +tcb-elr+))
  (emit-imm32 9 0) (emit (a64-strx 9 11 +tcb-spsr+))    ; EL0t, DAIF unmasked
  (emit-imm32 9 (+ +tls-base+ #x200)) (emit (a64-add-x-lsl 9 9 19 10)) (emit (a64-strx 9 11 +tcb-tpidrro+))
  (emit-imm32 9 (+ +vec-data+ #x20)) (emit (a64-add-x-lsl 9 9 19 6))
  (emit (a64-ldr-q 0 9 0)) (emit (a64-str-q 0 11 +tcb-q0+))
  (emit (a64-ldr-q 1 9 16)) (emit (a64-str-q 1 11 +tcb-q1+))
  (emit-imm32 9 0) (emit (a64-strw 9 11 +tcb-state+))

  ;; cur_tid = 0
  (emit-imm32 9 0)
  (emit (a64-strw 9 21 +mb-cur-tid+))

  ;; Arm CNTP_TVAL_EL0 = 40 + core_id * 8, CNTP_CTL_EL0 = 1 (ENABLE=1, IMASK=0)
  (emit-imm32 9 40)
  (emit (a64-add-x-lsl 9 9 19 3))
  (emit (a64-msr 3 3 14 2 0 9))                         ; CNTP_TVAL_EL0
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 14 2 1 9))                         ; CNTP_CTL_EL0

  ;; Restore Thread A (TCB0) and ERET to EL0t!
  (emit (a64-add-x-imm 12 10 0))                        ; X12 = TCB0
  (emit-restore-tcb)
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; ------------------------------------------------------------------
  ;; Lower-EL IRQ Handler (VBAR_EL1 + #x480): CNTP PPI 30 Preemption!
  ;; Uses X9..X15 only; saves/restores X0..X7, SP_EL0, ELR, SPSR, TPIDRRO, Q0, Q1
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-el0t+)
  ;; Compute core_id in X9, mb_ptr (+shared+ + core*4) in X10
  (emit (a64-mrs 3 0 0 0 5 9))
  (emit (a64-and-w-3 9 9))
  (emit-imm32 10 +shared+)
  (emit (a64-add-x-lsl 10 10 9 2))
  ;; Read GICC_IAR (must be PPI 30)
  (emit-imm32 13 +gicc+)
  (emit (a64-ldrw 14 13 #x00C))                         ; W14 = GICC_IAR
  (emit-imm32 15 #x3FF)
  (emit (a64-and-x 15 14 15))
  (emit (a64-cmp-w-imm 15 +ppi-cntp+))
  (let ((b-bad *emit-pc*)) (emit 0)
    (emit (a64-strw 14 10 +mb-last-iar+))
    ;; Increment preempt_cnt[core_id]
    (emit (a64-ldrw 15 10 +mb-preempt-cnt+))
    (emit (a64-add-w-imm 15 15 1))
    (emit (a64-strw 15 10 +mb-preempt-cnt+))
    ;; Disable CNTP temporarily and EOIR
    (emit-imm32 15 0)
    (emit (a64-msr 3 3 14 2 1 15))                      ; CNTP_CTL_EL0 = 0
    (emit (a64-strw 14 13 #x010))                       ; GICC_EOIR = IAR

    ;; Save outgoing thread context into TCB[core_id][cur_tid]
    (emit (a64-ldrw 11 10 +mb-cur-tid+))                ; W11 = cur_tid
    (emit-imm32 12 +tcb-base+)
    (emit (a64-add-x-lsl 12 12 9 10))                   ; + core_id * #x400
    (emit (a64-add-x-lsl 12 12 11 9))                   ; + cur_tid * #x200
    (emit-save-tcb)

    ;; Try switching to other = cur_tid ^ 1 if READY (state == 0)
    (emit-imm32 14 1)
    (emit (a64-eor-w 14 11 14))                         ; W14 = other_tid
    (emit-imm32 12 +tcb-base+)
    (emit (a64-add-x-lsl 12 12 9 10))
    (emit (a64-add-x-lsl 12 12 14 9))                   ; X12 = &TCB[other]
    (emit (a64-ldrw 15 12 +tcb-state+))
    (emit (a64-cbnz-w 15 0))
    (let ((b-other-exited (- *emit-pc* 4)))
      ;; Switch to other!
      (emit (a64-strw 14 10 +mb-cur-tid+))
      (emit (a64-ldrw 15 10 +mb-switch-cnt+))
      (emit (a64-add-w-imm 15 15 1))
      (emit (a64-strw 15 10 +mb-switch-cnt+))
      ;; Rearm CNTP for next quantum while both threads run
      (emit-imm32 15 240)
      (emit (a64-msr 3 3 14 2 0 15))
      (emit-imm32 15 1)
      (emit (a64-msr 3 3 14 2 1 15))
      (emit (a64-b 0))
      (let ((b-restore (- *emit-pc* 4)))
        ;; other exited: stay on cur_tid, leave timer disabled
        (patch32 b-other-exited (a64-cbnz-w 15 (ash (- *emit-pc* b-other-exited) -2)))
        (emit-imm32 12 +tcb-base+)
        (emit (a64-add-x-lsl 12 12 9 10))
        (emit (a64-add-x-lsl 12 12 11 9))
        (patch32 b-restore (a64-b (ash (- *emit-pc* b-restore) -2)))))
    (emit-restore-tcb)
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-bad (a64-b-ne (ash (- +el1-unexp+ b-bad) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400): SVC #0x0B Yield & SVC #0x07 ExitThread
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 9))                          ; X9 = core_id
  (emit (a64-and-w-3 9 9))
  (emit-imm32 10 +shared+)
  (emit (a64-add-x-lsl 10 10 9 2))                      ; X10 = +shared+ + core*4
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; imm16

    ;; SVC #0x0B: SleepThread(0) cooperative yield
    (emit (a64-cmp-w-imm 15 +svc-yield+))
    (let ((b-not-yield *emit-pc*)) (emit 0)
      (emit (a64-ldrw 15 10 +mb-yield-cnt+))
      (emit (a64-add-w-imm 15 15 1))
      (emit (a64-strw 15 10 +mb-yield-cnt+))
      ;; Save outgoing thread context
      (emit (a64-ldrw 11 10 +mb-cur-tid+))
      (emit-imm32 12 +tcb-base+)
      (emit (a64-add-x-lsl 12 12 9 10))
      (emit (a64-add-x-lsl 12 12 11 9))
      (emit-save-tcb)
      ;; Pick other = cur_tid ^ 1 if READY
      (emit-imm32 14 1)
      (emit (a64-eor-w 14 11 14))
      (emit-imm32 12 +tcb-base+)
      (emit (a64-add-x-lsl 12 12 9 10))
      (emit (a64-add-x-lsl 12 12 14 9))
      (emit (a64-ldrw 15 12 +tcb-state+))
      (emit (a64-cbnz-w 15 0))
      (let ((b-other-exited (- *emit-pc* 4)))
        (emit (a64-strw 14 10 +mb-cur-tid+))
        (emit (a64-ldrw 15 10 +mb-switch-cnt+))
        (emit (a64-add-w-imm 15 15 1))
        (emit (a64-strw 15 10 +mb-switch-cnt+))
        (emit (a64-b 0))
        (let ((b-restore (- *emit-pc* 4)))
          (patch32 b-other-exited (a64-cbnz-w 15 (ash (- *emit-pc* b-other-exited) -2)))
          (emit-imm32 12 +tcb-base+)
          (emit (a64-add-x-lsl 12 12 9 10))
          (emit (a64-add-x-lsl 12 12 11 9))
          (patch32 b-restore (a64-b (ash (- *emit-pc* b-restore) -2)))))
      (emit-restore-tcb)
      (emit (a64-isb))
      (emit (a64-eret))
      (patch32 b-not-yield (a64-b-ne (ash (- *emit-pc* b-not-yield) -2))))

    ;; SVC #0x07: ExitThread
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *emit-pc*)) (emit 0)
      (emit (a64-ldrw 11 10 +mb-cur-tid+))
      ;; Mark cur_tid as EXITED (state = 1)
      (emit-imm32 12 +tcb-base+)
      (emit (a64-add-x-lsl 12 12 9 10))
      (emit (a64-add-x-lsl 12 12 11 9))
      (emit-imm32 15 1)
      (emit (a64-strw 15 12 +tcb-state+))
      ;; exit_cnt++
      (emit (a64-ldrw 15 10 +mb-exit-cnt+))
      (emit (a64-add-w-imm 15 15 1))
      (emit (a64-strw 15 10 +mb-exit-cnt+))
      ;; If other thread is still READY, switch to it!
      (emit-imm32 14 1)
      (emit (a64-eor-w 14 11 14))
      (emit-imm32 12 +tcb-base+)
      (emit (a64-add-x-lsl 12 12 9 10))
      (emit (a64-add-x-lsl 12 12 14 9))
      (emit (a64-ldrw 15 12 +tcb-state+))
      (emit (a64-cbnz-w 15 0))
      (let ((b-both-done (- *emit-pc* 4)))
        (emit (a64-strw 14 10 +mb-cur-tid+))
        (emit (a64-ldrw 15 10 +mb-switch-cnt+))
        (emit (a64-add-w-imm 15 15 1))
        (emit (a64-strw 15 10 +mb-switch-cnt+))
        ;; Disable timer now that only one thread remains
        (emit-imm32 15 0)
        (emit (a64-msr 3 3 14 2 1 15))
        (emit-restore-tcb)
        (emit (a64-isb))
        (emit (a64-eret))
        (patch32 b-both-done (a64-cbnz-w 15 (ash (- *emit-pc* b-both-done) -2))))

      ;; Both Thread A and Thread B on this core have exited!
      (emit-imm32 15 0)
      (emit (a64-msr 3 3 14 2 1 15))                    ; CNTP_CTL_EL0 = 0
      ;; Write per-core summary to +res-base+ + core_id * #x100
      (emit-imm32 12 +res-base+)
      (emit (a64-add-x-lsl 12 12 9 8))
      (emit (a64-ldrw 15 10 +mb-preempt-cnt+)) (emit (a64-strw 15 12 +rec-preempt+))
      (emit (a64-ldrw 15 10 +mb-yield-cnt+))   (emit (a64-strw 15 12 +rec-yield+))
      (emit (a64-ldrw 15 10 +mb-switch-cnt+))  (emit (a64-strw 15 12 +rec-switch+))
      (emit (a64-ldrw 15 10 +mb-exit-cnt+))    (emit (a64-strw 15 12 +rec-exit+))
      (emit (a64-ldrw 15 10 +mb-last-iar+))    (emit (a64-strw 15 12 +rec-iar+))
      (emit-imm32 15 +done-magic+)
      (emit (a64-orr-x 15 15 9))
      (emit (a64-strw 15 12 +rec-magic+))
      (emit (a64-strw 9 12 +rec-core-id+))

      ;; Atomically increment global done core count
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2720000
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
  (dotimes (i 1024) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +tcb-base+ (* i 4)) 0))
  (init-vec-seeds)
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-thread +el0-thra+ 0 +a-x2-base+ +a-x3-base+ +a-x4-base+ +a-x5-base+
                   #x000 +sp0a-base+
                   +rec-a-done+ +rec-a-steps+ +rec-a-gpr-ok+ +rec-a-neon-ok+ +rec-a-tls-ok+ +rec-a-csum+
                   t 2)
  (emit-el0-thread +el0-thrb+ 1 +b-x2-base+ +b-x3-base+ +b-x4-base+ +b-x5-base+
                   #x200 +sp0b-base+
                   +rec-b-done+ +rec-b-steps+ +rec-b-gpr-ok+ +rec-b-neon-ok+ +rec-b-tls-ok+ +rec-b-csum+
                   nil 3)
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
        (when (or (< (r32 (+ rb +rec-preempt+)) 1)
                  (< (r32 (+ rb +rec-yield+)) 2)
                  (< (r32 (+ rb +rec-switch+)) 4)
                  (/= (r32 (+ rb +rec-exit+)) 2)
                  (/= (r32 (+ rb +rec-iar+)) +ppi-cntp+))
          (setq ok nil))))
    (check "All 4 cores hit live CNTP PPI 30 preemption (>=1), SVC #0x0B yields (>=2), and >=4 context switches"
           ok t))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-a-done+)) 1)
                  (/= (r32 (+ rb +rec-a-steps+)) 2)
                  (/= (r32 (+ rb +rec-a-gpr-ok+)) 1)
                  (/= (r32 (+ rb +rec-a-neon-ok+)) 1)
                  (/= (r32 (+ rb +rec-a-tls-ok+)) 1)
                  (/= (r32 (+ rb +rec-a-csum+)) (vec-seed-csum c 0))
                  (/= (r32 (+ rb +rec-b-done+)) 1)
                  (/= (r32 (+ rb +rec-b-steps+)) 3)
                  (/= (r32 (+ rb +rec-b-gpr-ok+)) 1)
                  (/= (r32 (+ rb +rec-b-neon-ok+)) 1)
                  (/= (r32 (+ rb +rec-b-tls-ok+)) 1)
                  (/= (r32 (+ rb +rec-b-csum+)) (vec-seed-csum c 1))
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))))
    (check "Thread A & B preserved GPRs, SP_EL0, TPIDRRO_EL0, and 128-bit NEON Q0/Q1 across switches"
           ok t))

  (check "4-core ExitThread, PMC_SCRATCH3/4, zero unexpected faults"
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
    (format t "nx_coldboot_smp4_horizon_preempt_kthread_sched_slice272: all passed~%")))

(run-test)
