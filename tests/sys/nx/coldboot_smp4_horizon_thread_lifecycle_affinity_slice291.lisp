;;;; coldboot_smp4_horizon_thread_lifecycle_affinity_slice291.lisp - Slice 291:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Thread Lifecycle & Affinity SVCs
;;;;   (SVC #0x08 CreateThread + SVC #0x09 StartThread + SVC #0x0A ExitThread +
;;;;    SVC #0x0C SetThreadPriority + SVC #0x0D GetThreadPriority +
;;;;    SVC #0x0E GetThreadCoreMask + SVC #0x0F SetThreadCoreMask +
;;;;    SVC #0x18 WaitSynchronization + SVC #0x16 CloseHandle + SVC #0x07 ExitProcess)
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2910004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR + SGI #6/#7) -> NS EL2h (distinct
;;;;      per-core CNTVOFF_EL2 = (core_id + 1) * #x1000) -> EL1h with Stage-1 4 KiB MMU
;;;;      enabled (+shared+/+tls-base+ AP=01, +kdata+ AP=00) and CNTKCTL_EL1 = 3.
;;;;   3) Core 0 drops to EL0t and creates 3 worker threads (T1, T2, T3) via
;;;;      SVC #0x08 CreateThread (entry PC, arg, stack top, prio 44/40/36, ideal core 1/2/3),
;;;;      receiving unique handles #x00050001..#x00050003.
;;;;   4) Core 0 queries & updates priority (SVC #0x0D -> 44, SVC #0x0C -> 32, re-read -> 32,
;;;;      negative > 63 -> #xE001) and core affinity mask (SVC #0x0E, SVC #0x0F -> #xF,
;;;;      negative mask 0 -> #xE001).
;;;;   5) Core 0 starts T1..T3 via SVC #0x09 StartThread, which fires GICv2 SGI #6 to
;;;;      Cores 1..3; each secondary core enters EL1's worker launcher and ERETs into
;;;;      the exact requested EL0t entry PC, X0 = arg, SP_EL0 = worker_stack, and distinct
;;;;      TPIDRRO_EL0 TLS.
;;;;   6) Each worker executes live in EL0t (stack-local + arg compute, records SP_EL0 &
;;;;      TPIDRRO_EL0, checks monotonic CNTVCT_EL0), then calls SVC #0x0A ExitThread
;;;;      (marks thread exited/signaled, fires GICv2 SGI #7 to Core 0).
;;;;   7) Core 0 waits for T1..T3 via SVC #0x18 WaitSynchronization, verifies all 3
;;;;      worker results & exited states, closes all 3 handles via SVC #0x16 CloseHandle,
;;;;      and calls SVC #0x07 ExitProcess (releasing Cores 1..3 to exit cleanly).
;;;;      PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2910000, zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-thread-lifecycle-affinity-slice291
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-thread-lifecycle-affinity-slice291)

(defvar *s291-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s291-fails*)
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
(defconstant +el1-entry+         #x80010000)
(defconstant +vbar-el1+          #x80014000)
(defconstant +el1-irq-spx+       #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+     #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-worker-launch+ #x80016C00) ; secondary core EL1 -> EL0t worker launcher
(defconstant +el1-unexp+         #x80016F00)
(defconstant +sp1-base+          #x80019000)
(defconstant +shared+            #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+          #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+          #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200
(defconstant +kdata+             #x80030000) ; L3[#x30] AP=00 (EL1-only RW)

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
(defconstant +el0-entry+     #x80201000) ; Core 0 main thread
(defconstant +el0-worker1+   #x80202000) ; Worker T1 entry PC
(defconstant +el0-worker2+   #x80202400) ; Worker T2 entry PC
(defconstant +el0-worker3+   #x80202800) ; Worker T3 entry PC
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core

;; Control register & GIC constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +sgi-thr-start+ 6)
(defconstant +sgi-thr-exit+  7)
(defconstant +isenabler0+    #x000000C0) ; SGI #6 | SGI #7
(defconstant +iprio-r1+      #x20200000) ; ID 6 (SGI #6) = #x20, ID 7 (SGI #7) = #x20
(defconstant +sgir-core0-7+  #x00018007) ; Filter=00 (target list), CPU0 (bit 0), NSATT=1, INTID=7

(defconstant +boot-seed+     #xB2910004)
(defconstant +done-mark+     #xD2910000)
(defconstant +done-magic+    #x54485200) ; "THR\0"
(defconstant +res-ok+        #x0000)
(defconstant +res-inv-arg+   #xE001)
(defconstant +res-inv-hdl+   #xE401)

;; Thread constants
(defconstant +thr-handle-base+ #x00050000) ; atomic inc yields #x00050001..#x00050003
(defconstant +arg-w1+          #xC0DE0001)
(defconstant +arg-w2+          #xC0DE0002)
(defconstant +arg-w3+          #xC0DE0003)
(defconstant +tag-w1+          #xA1110001)
(defconstant +tag-w2+          #xA2220002)
(defconstant +tag-w3+          #xA3330003)

;; Horizon SVCs
(defconstant +svc-exit+          #x07)
(defconstant +svc-create-thread+ #x08)
(defconstant +svc-start-thread+  #x09)
(defconstant +svc-exit-thread+   #x0A)
(defconstant +svc-set-thr-prio+  #x0C)
(defconstant +svc-get-thr-prio+  #x0D)
(defconstant +svc-get-thr-mask+  #x0E)
(defconstant +svc-set-thr-mask+  #x0F)
(defconstant +svc-close-handle+  #x16)
(defconstant +svc-wait-sync+     #x18)

;; EL1-only kernel data offsets (+kdata+)
(defconstant +k-next-handle+ #x010) ; u32: starts at #x00050000
(defconstant +k-thr-table+   #x040) ; 4 slots x 64 bytes (stride lsl #6)
;; Thread slot fields (relative to &thr[slot]):
(defconstant +t-handle+      #x00)
(defconstant +t-entry+       #x04)
(defconstant +t-arg+         #x08)
(defconstant +t-stack+       #x0C)
(defconstant +t-prio+        #x10)
(defconstant +t-ideal-core+  #x14)
(defconstant +t-mask+        #x18)
(defconstant +t-state+       #x1C) ; 0=empty, 1=created, 2=started, 3=exited
(defconstant +t-signaled+    #x20) ; 0=unsignaled, 1=signaled
(defconstant +t-open+        #x24) ; 0=closed, 1=open
(defconstant +t-tls+         #x28)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el1-tls+        #x030) ; 4 words
(defconstant +mb-cntvoff-exp+    #x040) ; 4 words
(defconstant +mb-create-cnt+     #x050) ; scalar (expect 3)
(defconstant +mb-start-cnt+      #x054) ; scalar (expect 3)
(defconstant +mb-exit-thr-cnt+   #x058) ; scalar (expect 3)
(defconstant +mb-set-prio-cnt+   #x05C) ; scalar (expect 2: 1 valid + 1 neg > 63)
(defconstant +mb-set-mask-cnt+   #x060) ; scalar (expect 2: 1 valid + 1 neg mask=0)
(defconstant +mb-wait-sync-cnt+  #x064) ; scalar (expect 3)
(defconstant +mb-close-cnt+      #x068) ; scalar (expect 3)
(defconstant +mb-svc-done-cnt+   #x06C) ; scalar (expect 4)
(defconstant +mb-done-flag+      #x070) ; scalar
(defconstant +mb-shutdown-flag+  #x074) ; scalar (Core 0 sets 1 in ExitProcess)
(defconstant +mb-sgi6-cnt+       #x078) ; scalar
(defconstant +mb-sgi6-last-iar+  #x07C) ; scalar
(defconstant +mb-sgi7-cnt+       #x080) ; scalar
(defconstant +mb-sgi7-last-iar+  #x084) ; scalar
(defconstant +mb-unexp-cnt+      #x088) ; scalar
(defconstant +mb-unexp-esr+      #x08C) ; scalar
(defconstant +mb-unexp-el+       #x090) ; scalar
(defconstant +mb-core-launch-hdl+ #x0A0) ; 4 words (handle assigned to core 1..3)

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-core-id+        #x00)
(defconstant +rec-magic+          #x04)
(defconstant +rec-cntvct-mono+    #x08)
(defconstant +rec-cntvct-t0+      #x0C)
(defconstant +rec-cntvct-t1+      #x10)
;; Core 0 fields:
(defconstant +rec-c0-h1+          #x14)
(defconstant +rec-c0-h2+          #x18)
(defconstant +rec-c0-h3+          #x1C)
(defconstant +rec-c0-cr1-res+     #x20)
(defconstant +rec-c0-cr2-res+     #x24)
(defconstant +rec-c0-cr3-res+     #x28)
(defconstant +rec-c0-gp1-res+     #x2C)
(defconstant +rec-c0-gp1-val+     #x30)
(defconstant +rec-c0-sp1-res+     #x34)
(defconstant +rec-c0-gp2-res+     #x38)
(defconstant +rec-c0-gp2-val+     #x3C)
(defconstant +rec-c0-sp-bad-res+  #x40)
(defconstant +rec-c0-gm1-res+     #x44)
(defconstant +rec-c0-gm1-core+    #x48)
(defconstant +rec-c0-gm1-mask+    #x4C)
(defconstant +rec-c0-sm1-res+     #x50)
(defconstant +rec-c0-gm2-res+     #x54)
(defconstant +rec-c0-gm2-core+    #x58)
(defconstant +rec-c0-gm2-mask+    #x5C)
(defconstant +rec-c0-sm-bad-res+  #x60)
(defconstant +rec-c0-st1-res+     #x64)
(defconstant +rec-c0-st2-res+     #x68)
(defconstant +rec-c0-st3-res+     #x6C)
(defconstant +rec-c0-ws1-res+     #x70)
(defconstant +rec-c0-ws2-res+     #x74)
(defconstant +rec-c0-ws3-res+     #x78)
(defconstant +rec-c0-cl1-res+     #x7C)
(defconstant +rec-c0-cl2-res+     #x80)
(defconstant +rec-c0-cl3-res+     #x84)
(defconstant +rec-c0-verify-ok+   #x88)
;; Worker fields (Cores 1..3):
(defconstant +rec-w-arg+          #x14)
(defconstant +rec-w-result+       #x18)
(defconstant +rec-w-sp-el0+       #x1C)
(defconstant +rec-w-tpidrro+      #x20)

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
(defun a64-wfi ()                 #xD503207F)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-lo (off-words)       (logior #x54000003 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hi (off-words)       (logior #x54000008 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ls (off-words)       (logior #x54000009 (ash (logand off-words #x7FFFF) 5)))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-mov-x-sp (rd)          (logior #x910003E0 rd))
(defun a64-add-sp-imm (im)        (logior #x910003FF (ash (logand im #xFFF) 10)))
(defun a64-sub-sp-imm (im)        (logior #xD10003FF (ash (logand im #xFFF) 10)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w (rd rn rm)       (logior #x0B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-w (rd rn rm)       (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsl-w-reg (rd rn rm)   (logior #x1AC02000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w (rn rm)          (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir #x3F) 16) (ash (logand is #x3F) 10) (ash rn 5) rd))
(defun a64-lsr-x-imm (rd rn sh)   (a64-ubfm-x rd rn sh 63))
(defun a64-lsl-x-imm (rd rn sh)   (a64-ubfm-x rd rn (logand (- sh) 63) (- 63 sh)))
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
(defvar *s291-emit-pc* 0)
(defun emit-at (addr) (setq *s291-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s291-emit-pc* insn)
  (incf *s291-emit-pc* 4))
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
  (let ((loop *s291-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s291-emit-pc*) -2)))))
(defun emit-delay (iters)
  (emit-imm32 12 iters)
  (let ((loop *s291-emit-pc*))
    (emit (a64-sub-w-imm 12 12 1))
    (emit (a64-cbnz-w 12 (ash (- loop *s291-emit-pc*) -2)))))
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

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + SGI #6/#7 + release Cores 1..3 -> NS EL2h)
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
  (let ((b-sec *s291-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s291-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #6/#7 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = SGI #6 | #7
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

;; Stage 2b: 4-Core NS EL2 -> NS EL1h (programs distinct per-core CNTVOFF_EL2)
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
  ;; Distinct per-core CNTVOFF_EL2 = (core_id + 1) * #x1000
  (emit (a64-add-x-imm 9 19 1))
  (emit (a64-lsl-x-imm 9 9 12))
  (emit (a64-msr 3 4 14 0 3 9))                         ; CNTVOFF_EL2
  (emit (a64-strw 9 21 +mb-cntvoff-exp+))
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

;; Helper: emit an EL0t worker entry at `addr` with unique `tag`
;; On entry from EL1: X0 = arg, SP_EL0 = worker stack_top, TPIDRRO_EL0 = core TLS.
;; No MPIDR_EL1 read in EL0t! Does NOT use X24..X28 (reserved for IRQ handler).
(defun emit-el0-worker (addr tag)
  (emit-at addr)
  (emit (a64-mov-x-sp 19))                              ; X19 = original SP_EL0
  (emit (a64-add-x-imm 20 0 0))                         ; X20 = arg
  (emit (a64-and-w-3 21 20))                            ; X21 = core_id = arg & 3
  (emit-imm32 22 +res-base+)
  (emit (a64-add-x-lsl 22 22 21 8))                     ; X22 = &res[core_id]
  (emit (a64-mrs 3 3 13 0 3 23))                        ; X23 = TPIDRRO_EL0

  ;; Stack-local + arg computation using SP_EL0
  (emit (a64-sub-sp-imm 16))
  (emit (a64-strw 20 31 0))                             ; [SP] = arg
  (emit (a64-ldrw 9 31 0))                              ; W9 = stack-loaded arg
  (emit (a64-add-w-imm 10 21 #x11))                     ; stack-local salt = core_id + #x11
  (emit (a64-strw 10 31 4))
  (emit (a64-ldrw 10 31 4))
  (emit (a64-add-sp-imm 16))
  (emit (a64-add-w 9 9 10))                             ; W9 = arg + salt
  (emit-imm32 11 tag)
  (emit (a64-eor-w 9 9 11))                             ; W9 = (arg + salt) ^ tag
  (emit (a64-strw 9 22 +rec-w-result+))
  (emit (a64-strw 20 22 +rec-w-arg+))
  (emit (a64-strw 19 22 +rec-w-sp-el0+))
  (emit (a64-strw 23 22 +rec-w-tpidrro+))

  ;; Check monotonic CNTVCT_EL0
  (emit (a64-mrs 3 3 14 0 2 10))
  (emit (a64-strw 10 22 +rec-cntvct-t0+))
  (emit-delay 40)
  (emit (a64-mrs 3 3 14 0 2 11))
  (emit (a64-strw 11 22 +rec-cntvct-t1+))
  (emit (a64-cmp-x 11 10))
  (let ((b-not-mono *s291-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 22 +rec-cntvct-mono+))
    (patch32 b-not-mono (a64-b-ls (ash (- *s291-emit-pc* b-not-mono) -2))))

  ;; Record core_id & magic, then ExitThread (SVC #0x0A)
  (emit (a64-strw 21 22 +rec-core-id+))
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 21))
  (emit (a64-strw 9 22 +rec-magic+))
  (emit (a64-dsb-ish))
  (emit (a64-svc +svc-exit-thread+))
  (emit (a64-b 0)))

;; Stage 3: Core 0 EL0t Main Thread + 3 EL0t Worker Threads
;; Preserves X19..X23 ONLY (X24..X28 reserved for IRQ handler)!
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit-imm32 19 0)                                     ; X19 = 0
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)                            ; X21 = &res[0]

  ;; Core 0 monotonic CNTVCT_EL0 check
  (emit (a64-mrs 3 3 14 0 2 10))
  (emit (a64-strw 10 21 +rec-cntvct-t0+))
  (emit-delay 60)
  (emit (a64-mrs 3 3 14 0 2 11))
  (emit (a64-strw 11 21 +rec-cntvct-t1+))
  (emit (a64-cmp-x 11 10))
  (let ((b-not-mono *s291-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-cntvct-mono+))
    (patch32 b-not-mono (a64-b-ls (ash (- *s291-emit-pc* b-not-mono) -2))))

  ;; 1) CreateThread(entry, arg, stack_top, prio, ideal_core) for T1, T2, T3
  (emit-imm32 0 +el0-worker1+)
  (emit-imm32 1 +arg-w1+)
  (emit-imm32 2 (+ +sp0-base+ #x2000))
  (emit-imm32 3 44)
  (emit-imm32 4 1)
  (emit (a64-svc +svc-create-thread+))
  (emit (a64-strw 0 21 +rec-c0-cr1-res+))
  (emit (a64-strw 1 21 +rec-c0-h1+))
  (emit (a64-add-x-imm 23 1 0))                         ; X23 = T1 handle

  (emit-imm32 0 +el0-worker2+)
  (emit-imm32 1 +arg-w2+)
  (emit-imm32 2 (+ +sp0-base+ #x4000))
  (emit-imm32 3 40)
  (emit-imm32 4 2)
  (emit (a64-svc +svc-create-thread+))
  (emit (a64-strw 0 21 +rec-c0-cr2-res+))
  (emit (a64-strw 1 21 +rec-c0-h2+))

  (emit-imm32 0 +el0-worker3+)
  (emit-imm32 1 +arg-w3+)
  (emit-imm32 2 (+ +sp0-base+ #x6000))
  (emit-imm32 3 36)
  (emit-imm32 4 3)
  (emit (a64-svc +svc-create-thread+))
  (emit (a64-strw 0 21 +rec-c0-cr3-res+))
  (emit (a64-strw 1 21 +rec-c0-h3+))

  ;; 2) GetThreadPriority -> 44, SetThreadPriority -> 32, re-read -> 32, neg > 63 -> #xE001
  (emit (a64-add-x-imm 0 23 0))
  (emit (a64-svc +svc-get-thr-prio+))
  (emit (a64-strw 0 21 +rec-c0-gp1-res+))
  (emit (a64-strw 1 21 +rec-c0-gp1-val+))

  (emit (a64-add-x-imm 0 23 0))
  (emit-imm32 1 32)
  (emit (a64-svc +svc-set-thr-prio+))
  (emit (a64-strw 0 21 +rec-c0-sp1-res+))

  (emit (a64-add-x-imm 0 23 0))
  (emit (a64-svc +svc-get-thr-prio+))
  (emit (a64-strw 0 21 +rec-c0-gp2-res+))
  (emit (a64-strw 1 21 +rec-c0-gp2-val+))

  (emit (a64-add-x-imm 0 23 0))
  (emit-imm32 1 64)                                     ; invalid priority (> 63)
  (emit (a64-svc +svc-set-thr-prio+))
  (emit (a64-strw 0 21 +rec-c0-sp-bad-res+))

  ;; 3) GetThreadCoreMask, SetThreadCoreMask -> #xF, re-read, neg mask 0 -> #xE001
  (emit (a64-add-x-imm 0 23 0))
  (emit (a64-svc +svc-get-thr-mask+))
  (emit (a64-strw 0 21 +rec-c0-gm1-res+))
  (emit (a64-strw 1 21 +rec-c0-gm1-core+))
  (emit (a64-strw 2 21 +rec-c0-gm1-mask+))

  (emit (a64-add-x-imm 0 23 0))
  (emit-imm32 1 1)                                      ; ideal_core = 1
  (emit-imm32 2 #xF)                                    ; affinity mask = #xF (all 4 cores)
  (emit (a64-svc +svc-set-thr-mask+))
  (emit (a64-strw 0 21 +rec-c0-sm1-res+))

  (emit (a64-add-x-imm 0 23 0))
  (emit (a64-svc +svc-get-thr-mask+))
  (emit (a64-strw 0 21 +rec-c0-gm2-res+))
  (emit (a64-strw 1 21 +rec-c0-gm2-core+))
  (emit (a64-strw 2 21 +rec-c0-gm2-mask+))

  (emit (a64-add-x-imm 0 23 0))
  (emit-imm32 1 1)
  (emit-imm32 2 0)                                      ; invalid mask (0)
  (emit (a64-svc +svc-set-thr-mask+))
  (emit (a64-strw 0 21 +rec-c0-sm-bad-res+))

  ;; 4) StartThread T1, T2, T3
  (emit (a64-ldrw 0 21 +rec-c0-h1+))
  (emit (a64-svc +svc-start-thread+))
  (emit (a64-strw 0 21 +rec-c0-st1-res+))

  (emit (a64-ldrw 0 21 +rec-c0-h2+))
  (emit (a64-svc +svc-start-thread+))
  (emit (a64-strw 0 21 +rec-c0-st2-res+))

  (emit (a64-ldrw 0 21 +rec-c0-h3+))
  (emit (a64-svc +svc-start-thread+))
  (emit (a64-strw 0 21 +rec-c0-st3-res+))

  ;; 5) WaitSynchronization T1, T2, T3
  (emit (a64-ldrw 0 21 +rec-c0-h1+))
  (emit (a64-svc +svc-wait-sync+))
  (emit (a64-strw 0 21 +rec-c0-ws1-res+))

  (emit (a64-ldrw 0 21 +rec-c0-h2+))
  (emit (a64-svc +svc-wait-sync+))
  (emit (a64-strw 0 21 +rec-c0-ws2-res+))

  (emit (a64-ldrw 0 21 +rec-c0-h3+))
  (emit (a64-svc +svc-wait-sync+))
  (emit (a64-strw 0 21 +rec-c0-ws3-res+))

  ;; 6) Verify all 3 worker results & magic in res[1..3]
  (emit-imm32 10 1)                                     ; assume ok=1
  (dolist (spec (list (list 1 +arg-w1+ +tag-w1+)
                      (list 2 +arg-w2+ +tag-w2+)
                      (list 3 +arg-w3+ +tag-w3+)))
    (let* ((c (first spec))
           (arg (second spec))
           (tag (third spec))
           (want (logxor (+ arg (+ c #x11)) tag))
           (rb (+ +res-base+ (* c #x100))))
      (emit-imm32 11 rb)
      (emit (a64-ldrw 12 11 +rec-w-result+))
      (emit-imm32 13 want)
      (emit (a64-cmp-w 12 13))
      (let ((b-ok *s291-emit-pc*)) (emit 0)
        (emit-imm32 10 0)
        (patch32 b-ok (a64-b-eq (ash (- *s291-emit-pc* b-ok) -2))))
      (emit (a64-ldrw 12 11 +rec-magic+))
      (emit-imm32 13 (logior +done-magic+ c))
      (emit (a64-cmp-w 12 13))
      (let ((b-ok *s291-emit-pc*)) (emit 0)
        (emit-imm32 10 0)
        (patch32 b-ok (a64-b-eq (ash (- *s291-emit-pc* b-ok) -2))))))
  (emit (a64-strw 10 21 +rec-c0-verify-ok+))

  ;; 7) CloseHandle T1, T2, T3
  (emit (a64-ldrw 0 21 +rec-c0-h1+))
  (emit (a64-svc +svc-close-handle+))
  (emit (a64-strw 0 21 +rec-c0-cl1-res+))

  (emit (a64-ldrw 0 21 +rec-c0-h2+))
  (emit (a64-svc +svc-close-handle+))
  (emit (a64-strw 0 21 +rec-c0-cl2-res+))

  (emit (a64-ldrw 0 21 +rec-c0-h3+))
  (emit (a64-svc +svc-close-handle+))
  (emit (a64-strw 0 21 +rec-c0-cl3-res+))

  ;; 8) Record Core 0 magic & core_id, exit via SVC #0x07 ExitProcess
  (emit-imm32 9 +done-magic+)
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-dsb-ish))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0))

  ;; Emit the 3 distinct worker thread EL0t entry points
  (emit-el0-worker +el0-worker1+ +tag-w1+)
  (emit-el0-worker +el0-worker2+ +tag-w2+)
  (emit-el0-worker +el0-worker3+ +tag-w3+))

;; Helper: validate handle in W0 against +thr-handle-base+ + 1..3 and open==1.
;; On valid: falls through with X10 = &thr[slot].
;; On invalid: returns list of patch addresses (b-lo, b-hi, b-ne, b-closed).
(defun emit-validate-thr-handle ()
  (emit-imm32 12 (+ +thr-handle-base+ 1))
  (emit (a64-cmp-w 0 12))
  (let ((b-bad1 *s291-emit-pc*)) (emit 0)
    (emit-imm32 12 (+ +thr-handle-base+ 3))
    (emit (a64-cmp-w 0 12))
    (let ((b-bad2 *s291-emit-pc*)) (emit 0)
      (emit (a64-and-w-3 13 0))                         ; slot = handle & 3 (1..3)
      (emit-imm32 10 (+ +kdata+ +k-thr-table+))
      (emit (a64-add-x-lsl 10 10 13 6))                 ; &thr[slot] (stride 64)
      (emit (a64-ldrw 12 10 +t-handle+))
      (emit (a64-cmp-w 12 0))
      (let ((b-bad3 *s291-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 10 +t-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-bad4 (- *s291-emit-pc* 4)))
          (list b-bad1 b-bad2 b-bad3 b-bad4))))))

(defun patch-bad-thr-handle (patches)
  (let ((target *s291-emit-pc*))
    (patch32 (first patches)  (a64-b-lo  (ash (- target (first patches)) -2)))
    (patch32 (second patches) (a64-b-hi  (ash (- target (second patches)) -2)))
    (patch32 (third patches)  (a64-b-ne  (ash (- target (third patches)) -2)))
    (patch32 (fourth patches) (a64-cbz-w 12 (ash (- target (fourth patches)) -2)))))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + Thread Table + Thread Lifecycle/Affinity SVCs + SGI #6/#7)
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
  (emit-imm32 9 3)
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 = EL0VCTEN | EL0PCTEN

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

  ;; NS GICv2 per-core interface + SGI #6/#7 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #6/#7 = #x20

  ;; Per-core TPIDRRO_EL0 & SP_EL0
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))

  ;; Core 0 initializes thread handle counter and drops to EL0t main thread;
  ;; Cores 1..3 sleep in EL1 waiting for SGI #6 launch signal from StartThread.
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s291-emit-pc*)) (emit 0)
    (emit-imm32 9 +kdata+)
    (emit-imm32 10 +thr-handle-base+)
    (emit (a64-strw 10 9 +k-next-handle+))
    (emit (a64-dsb-ish))
    ;; Drop EL1h -> EL0t main thread
    (emit-imm32 9 0)
    (emit (a64-msr 3 0 4 0 0 9))                        ; SPSR_EL1 = EL0t, DAIF unmasked
    (emit-imm32 9 +el0-entry+)
    (emit (a64-msr 3 0 4 0 1 9))
    (emit-imm32 0 0)
    (emit (a64-isb))
    (emit (a64-eret))
    ;; Secondary cores wait for +mb-core-launch-hdl[core_id] != 0 via DAIFClr #2 / WFI
    (patch32 b-sec (a64-b-ne (ash (- *s291-emit-pc* b-sec) -2))))
  (emit (a64-daifclr-irq))
  (let ((wait-launch *s291-emit-pc*))
    (emit (a64-ldrw 9 21 +mb-core-launch-hdl+))
    (let ((b-have *s291-emit-pc*)) (emit 0)
      (emit (a64-wfi))
      (emit (a64-b (ash (- wait-launch *s291-emit-pc*) -2)))
      (patch32 b-have (a64-cbnz-w 9 (ash (- *s291-emit-pc* b-have) -2)))))
  (emit (a64-daifset-irq))
  (emit (a64-b (ash (- +el1-worker-launch+ *s291-emit-pc*) -2)))

  ;; VBAR_EL1 vectors (both #x280 and #x480 route to +el1-irq-spx+)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; ------------------------------------------------------------------
  ;; Current-EL SPx / Lower-EL IRQ Handler (VBAR_EL1 + #x280 / #x480)
  ;; Uses X24..X28 ONLY so EL0t / EL1 SVC registers are untouched!
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-spx+)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID

  ;; SGI #6 (StartThread wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-thr-start+))
  (let ((b-not6 *s291-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi6-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi6-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not6 (a64-b-ne (ash (- *s291-emit-pc* b-not6) -2))))

  ;; SGI #7 (ExitThread wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-thr-exit+))
  (let ((b-not7 *s291-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s291-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s291-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Secondary Core EL1 -> EL0t Worker Launcher (+el1-worker-launch+)
  ;; W9 = thread handle from +mb-core-launch-hdl[core_id]
  ;; ------------------------------------------------------------------
  (emit-at +el1-worker-launch+)
  (emit (a64-and-w-3 13 9))                             ; slot = handle & 3
  (emit-imm32 10 (+ +kdata+ +k-thr-table+))
  (emit (a64-add-x-lsl 10 10 13 6))                     ; &thr[slot]
  (emit (a64-ldrw 11 10 +t-stack+))
  (emit (a64-msr 3 0 4 1 0 11))                         ; SP_EL0 = thr.stack_top
  (emit (a64-ldrw 11 10 +t-tls+))
  (emit (a64-msr 3 3 13 0 3 11))                        ; TPIDRRO_EL0 = thr.tls
  (emit (a64-ldrw 11 10 +t-entry+))
  (emit (a64-msr 3 0 4 0 1 11))                         ; ELR_EL1 = thr.entry_pc
  (emit-imm32 11 0)
  (emit (a64-msr 3 0 4 0 0 11))                         ; SPSR_EL1 = EL0t, DAIF unmasked
  (emit (a64-ldrw 0 10 +t-arg+))                        ; X0 = thr.arg
  (emit (a64-isb))
  (emit (a64-eret))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 only; preserves EL0t X19..X23 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *s291-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x08: CreateThread(entry=W0, arg=W1, stack=W2, prio=W3, ideal_core=W4) -> X0=res, X1=handle
    (emit (a64-cmp-w-imm 15 +svc-create-thread+))
    (let ((b-next *s291-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-create-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Validate prio <= 63 and 1 <= ideal_core <= 3
      (emit (a64-cmp-w-imm 3 63))
      (let ((b-bad1 *s291-emit-pc*)) (emit 0)
        (emit (a64-cmp-w-imm 4 1))
        (let ((b-bad2 *s291-emit-pc*)) (emit 0)
          (emit (a64-cmp-w-imm 4 3))
          (let ((b-bad3 *s291-emit-pc*)) (emit 0)
            (emit-imm32 11 (+ +kdata+ +k-next-handle+))
            (emit-atomic-inc 11 12 13)                  ; W12 = #x00050001..#x00050003
            (emit (a64-and-w-3 13 12))                  ; slot = handle & 3
            (emit-imm32 10 (+ +kdata+ +k-thr-table+))
            (emit (a64-add-x-lsl 10 10 13 6))           ; &thr[slot]
            (emit (a64-strw 12 10 +t-handle+))
            (emit (a64-strw 0  10 +t-entry+))
            (emit (a64-strw 1  10 +t-arg+))
            (emit (a64-strw 2  10 +t-stack+))
            (emit (a64-strw 3  10 +t-prio+))
            (emit (a64-strw 4  10 +t-ideal-core+))
            (emit-imm32 14 1)
            (emit (a64-lsl-w-reg 14 14 4))              ; affinity_mask = 1 << ideal_core
            (emit (a64-strw 14 10 +t-mask+))
            (emit-imm32 14 1)
            (emit (a64-strw 14 10 +t-state+))           ; state = 1 (created)
            (emit-imm32 14 0)
            (emit (a64-strw 14 10 +t-signaled+))        ; signaled = 0
            (emit-imm32 14 1)
            (emit (a64-strw 14 10 +t-open+))            ; open = 1
            (emit-imm32 14 +tls-base+)
            (emit (a64-add-x-lsl 14 14 4 9))            ; tls = +tls-base+ + ideal_core * #x200
            (emit (a64-strw 14 10 +t-tls+))
            (emit (a64-dsb-ish))
            (emit-imm32 0 +res-ok+)
            (emit (a64-add-x-imm 1 12 0))               ; X1 = handle
            (emit (a64-eret))
            (patch32 b-bad1 (a64-b-hi (ash (- *s291-emit-pc* b-bad1) -2)))
            (patch32 b-bad2 (a64-b-lo (ash (- *s291-emit-pc* b-bad2) -2)))
            (patch32 b-bad3 (a64-b-hi (ash (- *s291-emit-pc* b-bad3) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit-imm32 1 0)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s291-emit-pc* b-next) -2))))

    ;; SVC #0x0D: GetThreadPriority(handle=W0) -> X0=res, X1=prio
    (emit (a64-cmp-w-imm 15 +svc-get-thr-prio+))
    (let ((b-next *s291-emit-pc*)) (emit 0)
      (let ((bad (emit-validate-thr-handle)))
        (emit (a64-ldrw 1 10 +t-prio+))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch-bad-thr-handle bad)
        (emit-imm32 0 +res-inv-hdl+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s291-emit-pc* b-next) -2))))

    ;; SVC #0x0C: SetThreadPriority(handle=W0, prio=W1) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-set-thr-prio+))
    (let ((b-next *s291-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-set-prio-cnt+))
      (emit-atomic-inc 11 12 13)
      (let ((bad (emit-validate-thr-handle)))
        (emit (a64-cmp-w-imm 1 63))
        (let ((b-badp *s291-emit-pc*)) (emit 0)
          (emit (a64-strw 1 10 +t-prio+))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-badp (a64-b-hi (ash (- *s291-emit-pc* b-badp) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch-bad-thr-handle bad)
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s291-emit-pc* b-next) -2))))

    ;; SVC #0x0E: GetThreadCoreMask(handle=W0) -> X0=res, X1=ideal_core, X2=mask
    (emit (a64-cmp-w-imm 15 +svc-get-thr-mask+))
    (let ((b-next *s291-emit-pc*)) (emit 0)
      (let ((bad (emit-validate-thr-handle)))
        (emit (a64-ldrw 1 10 +t-ideal-core+))
        (emit (a64-ldrw 2 10 +t-mask+))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch-bad-thr-handle bad)
        (emit-imm32 0 +res-inv-hdl+)
        (emit-imm32 1 0)
        (emit-imm32 2 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s291-emit-pc* b-next) -2))))

    ;; SVC #0x0F: SetThreadCoreMask(handle=W0, ideal_core=W1, mask=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-set-thr-mask+))
    (let ((b-next *s291-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-set-mask-cnt+))
      (emit-atomic-inc 11 12 13)
      (let ((bad (emit-validate-thr-handle)))
        (emit (a64-cbz-w 2 0))
        (let ((b-badm (- *s291-emit-pc* 4)))
          (emit (a64-strw 1 10 +t-ideal-core+))
          (emit (a64-strw 2 10 +t-mask+))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-badm (a64-cbz-w 2 (ash (- *s291-emit-pc* b-badm) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch-bad-thr-handle bad)
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s291-emit-pc* b-next) -2))))

    ;; SVC #0x09: StartThread(handle=W0) -> X0=res (fires GICv2 SGI #6 to ideal_core)
    (emit (a64-cmp-w-imm 15 +svc-start-thread+))
    (let ((b-next *s291-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-start-cnt+))
      (emit-atomic-inc 11 12 13)
      (let ((bad (emit-validate-thr-handle)))
        (emit-imm32 14 2)
        (emit (a64-strw 14 10 +t-state+))               ; state = 2 (started)
        (emit (a64-ldrw 14 10 +t-ideal-core+))          ; W14 = ideal_core (1..3)
        (emit-imm32 11 (+ +shared+ +mb-core-launch-hdl+))
        (emit (a64-add-x-lsl 11 11 14 2))
        (emit (a64-strw 0 11 0))                        ; publish handle to core
        (emit (a64-dsb-ish))
        ;; Fire GICv2 SGI #6 to ideal_core: ((1 << ideal_core) << 16) | #x8006
        (emit-imm32 13 1)
        (emit (a64-lsl-w-reg 13 13 14))
        (emit (a64-lsl-x-imm 13 13 16))
        (emit-imm32 12 #x8006)
        (emit (a64-orr-x 12 12 13))
        (emit-imm32 11 +gicd+)
        (emit (a64-strw 12 11 #xF00))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch-bad-thr-handle bad)
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s291-emit-pc* b-next) -2))))

    ;; SVC #0x0A: ExitThread() (marks exited/signaled, fires SGI #7 to Core 0, waits shutdown)
    (emit (a64-cmp-w-imm 15 +svc-exit-thread+))
    (let ((b-next *s291-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-exit-thr-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 14))
      (emit (a64-and-w-3 14 14))                        ; W14 = core_id (1..3)
      (emit-imm32 11 (+ +shared+ +mb-core-launch-hdl+))
      (emit (a64-add-x-lsl 11 11 14 2))
      (emit (a64-ldrw 12 11 0))                         ; W12 = handle
      (emit (a64-and-w-3 13 12))                        ; slot = handle & 3
      (emit-imm32 10 (+ +kdata+ +k-thr-table+))
      (emit (a64-add-x-lsl 10 10 13 6))
      (emit-imm32 14 3)
      (emit (a64-strw 14 10 +t-state+))                 ; state = 3 (exited)
      (emit-imm32 14 1)
      (emit (a64-strw 14 10 +t-signaled+))              ; signaled = 1
      (emit (a64-dsb-ish))
      ;; Fire GICv2 SGI #7 to Core 0
      (emit-imm32 11 +gicd+)
      (emit-imm32 12 +sgir-core0-7+)
      (emit (a64-strw 12 11 #xF00))
      (emit (a64-dsb-ish))
      ;; Wait for Core 0 to assert +mb-shutdown-flag+ in ExitProcess
      (emit-imm32 10 +shared+)
      (let ((wait-sd *s291-emit-pc*))
        (emit (a64-ldrw 12 10 +mb-shutdown-flag+))
        (emit (a64-cbz-w 12 (ash (- wait-sd *s291-emit-pc*) -2))))
      ;; Complete core exit accounting
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s291-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2910000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s291-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-next (a64-b-ne (ash (- *s291-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(handle=W0) -> X0=res, X1=idx
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s291-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-wait-sync-cnt+))
      (emit-atomic-inc 11 12 13)
      (let ((bad (emit-validate-thr-handle)))
        (emit (a64-mrs 3 0 4 0 1 17))                   ; save ELR_EL1
        (emit (a64-mrs 3 0 4 0 0 18))                   ; save SPSR_EL1
        (emit (a64-daifclr-irq))
        (let ((wait-sig *s291-emit-pc*))
          (emit (a64-ldrw 12 10 +t-signaled+))
          (let ((b-got *s291-emit-pc*)) (emit 0)
            (emit (a64-wfi))
            (emit (a64-b (ash (- wait-sig *s291-emit-pc*) -2)))
            (patch32 b-got (a64-cbnz-w 12 (ash (- *s291-emit-pc* b-got) -2)))))
        (emit (a64-daifset-irq))
        (emit (a64-msr 3 0 4 0 1 17))                   ; restore ELR_EL1
        (emit (a64-msr 3 0 4 0 0 18))                   ; restore SPSR_EL1
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch-bad-thr-handle bad)
        (emit-imm32 0 +res-inv-hdl+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s291-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(handle=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-close-handle+))
    (let ((b-next *s291-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-close-cnt+))
      (emit-atomic-inc 11 12 13)
      (let ((bad (emit-validate-thr-handle)))
        (emit-imm32 12 0)
        (emit (a64-strw 12 10 +t-open+))                ; open = 0
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch-bad-thr-handle bad)
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s291-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s291-emit-pc*)) (emit 0)
      (emit-imm32 13 +shared+)
      (emit-imm32 14 1)
      (emit (a64-strw 14 13 +mb-shutdown-flag+))        ; release Cores 1..3
      (emit (a64-dsb-ish))
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s291-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2910000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s291-emit-pc* b-not4) -2))))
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
  (bpmp-run-frame 400000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h (CNTVOFF_EL2) -> EL1h with distinct TPIDRRO_EL0"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 0)) (r32 (+ +shared+ +mb-cntvoff-exp+ 4))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 8)) (r32 (+ +shared+ +mb-cntvoff-exp+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               #x1000 #x2000 #x3000 #x4000
               (+ +tls-base+ #x000) (+ +tls-base+ #x200)
               (+ +tls-base+ #x400) (+ +tls-base+ #x600)))

  (let* ((rb0 +res-base+)
         (workers-ok t))
    (dolist (spec (list (list 1 +arg-w1+ +tag-w1+ (+ +sp0-base+ #x2000) (+ +tls-base+ #x200))
                        (list 2 +arg-w2+ +tag-w2+ (+ +sp0-base+ #x4000) (+ +tls-base+ #x400))
                        (list 3 +arg-w3+ +tag-w3+ (+ +sp0-base+ #x6000) (+ +tls-base+ #x600))))
      (let* ((c (first spec))
             (arg (second spec))
             (tag (third spec))
             (want-sp (fourth spec))
             (want-tls (fifth spec))
             (want-res (logxor (+ arg (+ c #x11)) tag))
             (rb (+ +res-base+ (* c #x100)))
             (tb (+ +kdata+ +k-thr-table+ (* c 64))))
        (when (or (/= (r32 (+ rb +rec-core-id+)) c)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-cntvct-mono+)) 1)
                  (/= (r32 (+ rb +rec-w-arg+)) arg)
                  (/= (r32 (+ rb +rec-w-result+)) want-res)
                  (/= (r32 (+ rb +rec-w-sp-el0+)) want-sp)
                  (/= (r32 (+ rb +rec-w-tpidrro+)) want-tls)
                  (/= (r32 (+ tb +t-state+)) 3)
                  (/= (r32 (+ tb +t-signaled+)) 1)
                  (/= (r32 (+ tb +t-open+)) 0))
          (setq workers-ok nil))))
    (check "Core 0 thread lifecycle: CreateThread/StartThread/ExitThread (SVC #0x08/#0x09/#0x0A), prio/mask (SVC #0x0C/#0x0D/#0x0E/#0x0F), WaitSync/CloseHandle (SVC #0x18/#0x16), SGI #6/#7"
           (list workers-ok
                 (r32 (+ rb0 +rec-core-id+))
                 (r32 (+ rb0 +rec-magic+))
                 (r32 (+ rb0 +rec-cntvct-mono+))
                 (r32 (+ rb0 +rec-c0-h1+))
                 (r32 (+ rb0 +rec-c0-h2+))
                 (r32 (+ rb0 +rec-c0-h3+))
                 (r32 (+ rb0 +rec-c0-gp1-res+)) (r32 (+ rb0 +rec-c0-gp1-val+))
                 (r32 (+ rb0 +rec-c0-sp1-res+))
                 (r32 (+ rb0 +rec-c0-gp2-res+)) (r32 (+ rb0 +rec-c0-gp2-val+))
                 (r32 (+ rb0 +rec-c0-sp-bad-res+))
                 (r32 (+ rb0 +rec-c0-gm1-res+)) (r32 (+ rb0 +rec-c0-gm1-core+)) (r32 (+ rb0 +rec-c0-gm1-mask+))
                 (r32 (+ rb0 +rec-c0-sm1-res+))
                 (r32 (+ rb0 +rec-c0-gm2-res+)) (r32 (+ rb0 +rec-c0-gm2-core+)) (r32 (+ rb0 +rec-c0-gm2-mask+))
                 (r32 (+ rb0 +rec-c0-sm-bad-res+))
                 (r32 (+ rb0 +rec-c0-st1-res+)) (r32 (+ rb0 +rec-c0-st2-res+)) (r32 (+ rb0 +rec-c0-st3-res+))
                 (r32 (+ rb0 +rec-c0-ws1-res+)) (r32 (+ rb0 +rec-c0-ws2-res+)) (r32 (+ rb0 +rec-c0-ws3-res+))
                 (r32 (+ rb0 +rec-c0-cl1-res+)) (r32 (+ rb0 +rec-c0-cl2-res+)) (r32 (+ rb0 +rec-c0-cl3-res+))
                 (r32 (+ rb0 +rec-c0-verify-ok+))
                 (r32 (+ +shared+ +mb-create-cnt+))
                 (r32 (+ +shared+ +mb-start-cnt+))
                 (r32 (+ +shared+ +mb-exit-thr-cnt+))
                 (r32 (+ +shared+ +mb-set-prio-cnt+))
                 (r32 (+ +shared+ +mb-set-mask-cnt+))
                 (r32 (+ +shared+ +mb-wait-sync-cnt+))
                 (r32 (+ +shared+ +mb-close-cnt+))
                 (>= (r32 (+ +shared+ +mb-sgi6-cnt+)) 1)
                 (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1))
           (list t
                 0 +done-magic+ 1
                 #x00050001 #x00050002 #x00050003
                 +res-ok+ 44
                 +res-ok+
                 +res-ok+ 32
                 +res-inv-arg+
                 +res-ok+ 1 #x2
                 +res-ok+
                 +res-ok+ 1 #xF
                 +res-inv-arg+
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 1
                 3 3 3 2 2 3 3
                 t t)))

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

  (when (zerop *s291-fails*)
    (format t "nx_coldboot_smp4_horizon_thread_lifecycle_affinity_slice291: all passed~%")))

(run-test)
