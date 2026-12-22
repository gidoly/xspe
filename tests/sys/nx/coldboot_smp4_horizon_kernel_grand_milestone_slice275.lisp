;;;; coldboot_smp4_horizon_kernel_grand_milestone_slice275.lisp - Slice 275 (Grand Milestone):
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Kernel — Unified End-to-End Cold-Boot
;;;;   Unifies Slices 271-274 into one continuous live execution:
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2750004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR + PPI 27 CNTV + SGI #4) -> NS EL2h -> EL1h
;;;;      with per-process TTBR0_EL1 (ASID=1..4, distinct L1/L2-DRAM/L3-d0 tables),
;;;;      CNTKCTL_EL1.EL0PCTEN=1, and per-core TPIDRRO_EL0 TLS pages.
;;;;   3) Slice 271 — Per-Process ASID Isolation + Dynamic SVC #0x13 (MapSharedMemory) + TLBI ASIDE1IS:
;;;;      Each core writes its tag to +user-priv-va+ (#x80040000, distinct PA per ASID),
;;;;      verifies isolation after barrier, dynamically maps +user-shm-va+ (#x80041000) via
;;;;      SVC #0x13 + TLBI ASIDE1IS, and verifies cross-process XOR=0 and weighted sum.
;;;;   4) Slice 274 — SVC #0x06 (QueryMemory) + SVC #0x1A/#0x1B Contended Mutex + EL0t CNTPCT_EL0:
;;;;      Each core queries a mapped user page (perm=3) and EL1-only page (perm=0), reads
;;;;      CNTPCT_EL0 (t0), runs 8 contended critical-section iterations (crit_cnt=32, crit_sum=80),
;;;;      and verifies t1 > t0.
;;;;   5) Slice 273 — Horizon Event Objects (SVC #0x45/#0x11/#0x12/#0x18) + CNTV PPI 27 Timeout
;;;;      + Cross-Core SGI #4 Signal:
;;;;      All 4 cores time out on unsignaled event_0 via live CNTV PPI 27 (#xEA01), then Core 0
;;;;      signals event_0 (SGI #4) waking Cores 1..3 cleanly with payload #xE275CAFE.
;;;;   6) Clean 4-core SVC #0x07 ExitProcess: per-core records in +shared+ + #x400 + core_id * #x100,
;;;;      atomic PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2750000, zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-kernel-grand-milestone-slice275
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-kernel-grand-milestone-slice275)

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
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 and #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80015000) ; leaves #x800 bytes for unified SVC dispatcher
(defconstant +sp1-base+      #x80016800) ; 4 cores x #x1000
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200
(defconstant +kdata+         #x80022000) ; L3[#x22] AP=00 (EL1-only RW)
(defconstant +evt-base+      #x80023000) ; L3[#x23] AP=00 (EL1-only RW, 4 events x #x10)

;; Shared Stage-1 4 KiB page tables
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

;; Per-process Stage-1 4 KiB page tables (4 cores, stride #x1000 each)
(defconstant +pt-l1-base+    #x80030000) ; #x80030000..#x80033000
(defconstant +pt-l2d-base+   #x80034000) ; #x80034000..#x80037000
(defconstant +pt-l3d0-base+  #x80038000) ; #x80038000..#x8003B000

;; User virtual addresses remapped per-process in L3[#x40] and L3[#x41]
(defconstant +user-priv-va+  #x80040000) ; L3[#x40] -> distinct +priv-pa-base+ + core_id * #x1000
(defconstant +user-shm-va+   #x80041000) ; L3[#x41] -> initially 0, mapped by SVC #0x13 to +shm-pa+
(defconstant +priv-l3-idx+   #x40)
(defconstant +shm-l3-idx+    #x41)

;; Physical backing pages for private and shared user mappings
(defconstant +priv-pa-base+  #x80060000) ; #x80060000..#x80063000 (4 distinct pages)
(defconstant +shm-pa+        #x80064000) ; #x80064000 (1 common shared memory page)

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ng-rw+ #xF43)      ; Normal WB, nG=1, AP=01 (per-ASID EL1/EL0 RW)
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
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +sgi-wake+      4)
(defconstant +ppi-cntv+      27)
(defconstant +isenabler0+    #x08000010) ; PPI 27 (CNTV) | SGI #4
(defconstant +iprio-r1+      #x00000020) ; ID 4 (SGI #4) = #x20
(defconstant +iprio-r6+      #x20000000) ; ID 27 (CNTV) = #x20
(defconstant +sgir-other-4+  #x01008004) ; Filter=01 (all other cores), NSATT=1, INTID=4

(defconstant +boot-seed+     #xB2750004)
(defconstant +done-mark+     #xD2750000)
(defconstant +priv-tag-base+ #x50524F00) ; "PRO\0"
(defconstant +done-magic+    #x474D5300) ; "GMS\0"
(defconstant +payload-1+     #xE275CAFE)
(defconstant +waiter-bit+    #x40000000)
(defconstant +iters+         8)

(defconstant +res-ok+        #x0000)
(defconstant +res-timed-out+ #xEA01)
(defconstant +res-bad-h+     #xE401)
(defconstant +evt-max+       4)

;; Horizon SVCs
(defconstant +svc-query-mem+ #x06)
(defconstant +svc-exit+      #x07)
(defconstant +svc-signal+    #x11)
(defconstant +svc-clear+     #x12)
(defconstant +svc-map-shm+   #x13)
(defconstant +svc-wait-sync+ #x18)
(defconstant +svc-arb-lock+  #x1A)
(defconstant +svc-arb-unlk+  #x1B)
(defconstant +svc-create-ev+ #x45)

;; Event table layout (+evt-base+ + handle * #x10)
(defconstant +evt-alloc+     #x00)
(defconstant +evt-signaled+  #x04)
(defconstant +evt-sig-cnt+   #x08)
(defconstant +evt-clr-cnt+   #x0C)

;; Shared mailbox offsets (+shared+, all strictly < #x400)
(defconstant +mb-el3-cur+      #x000) ; 4 words
(defconstant +mb-el2-cur+      #x010) ; 4 words
(defconstant +mb-el1-cur+      #x020) ; 4 words
(defconstant +mb-el1-asid+     #x030) ; 4 words
(defconstant +mb-el1-tls+      #x040) ; 4 words
(defconstant +mb-shm-pte-lo+   #x050) ; 4 words
(defconstant +mb-cntv-irqs+    #x060) ; 4 words
(defconstant +mb-sgi4-irqs+    #x070) ; 4 words
(defconstant +mb-last-iar+     #x080) ; 4 words
(defconstant +mb-timed-out+    #x090) ; 4 words

(defconstant +mb-unexp-cnt+    #x100)
(defconstant +mb-unexp-esr+    #x104)
(defconstant +mb-unexp-el+     #x108)
(defconstant +mb-svc13-cnt+    #x10C)
(defconstant +mb-qmem-cnt+     #x110)
(defconstant +mb-mutex+        #x114)
(defconstant +mb-crit-cnt+     #x118)
(defconstant +mb-crit-sum+     #x11C)
(defconstant +mb-svc-lock-cnt+ #x120)
(defconstant +mb-svc-unlk-cnt+ #x124)
(defconstant +mb-evt-alloc-n+  #x128)
(defconstant +mb-evt0-h+       #x12C)
(defconstant +mb-evt1-h+       #x130)
(defconstant +mb-evts-ready+   #x134)
(defconstant +mb-waiters-b+    #x138)
(defconstant +mb-payload1+     #x13C)
(defconstant +mb-svc-done-cnt+ #x140)
(defconstant +mb-done-flag+    #x144)

;; Barrier offsets
(defconstant +mb-bar-priv+     #x160)
(defconstant +mb-bar-shm+      #x164)
(defconstant +mb-bar-qmem+     #x168)
(defconstant +mb-bar-mtx+      #x16C)
(defconstant +mb-bar-evt-init+ #x170)
(defconstant +mb-bar-evt-a+    #x174)
(defconstant +mb-bar-evt-b+    #x178)

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-magic+       #x00)
(defconstant +rec-core-id+     #x04)
(defconstant +rec-tls-ptr+     #x08)
(defconstant +rec-priv-read+   #x0C)
(defconstant +rec-priv-after+  #x10)
(defconstant +rec-svc13-st+    #x14)
(defconstant +rec-shm-xor+     #x18)
(defconstant +rec-shm-wsum+    #x1C)
(defconstant +rec-quser-res+   #x20)
(defconstant +rec-quser-base+  #x24)
(defconstant +rec-quser-size+  #x28)
(defconstant +rec-quser-perm+  #x2C)
(defconstant +rec-qkern-res+   #x30)
(defconstant +rec-qkern-base+  #x34)
(defconstant +rec-qkern-size+  #x38)
(defconstant +rec-qkern-perm+  #x3C)
(defconstant +rec-t0-lo+       #x40) ; 64-bit
(defconstant +rec-t1-lo+       #x48) ; 64-bit
(defconstant +rec-t-mono+      #x50)
(defconstant +rec-iters+       #x54)
(defconstant +rec-timeout-res+ #x58)
(defconstant +rec-wait-res+    #x5C)
(defconstant +rec-payload1+    #x60)
(defconstant +rec-cntv-irqs+   #x64)
(defconstant +rec-sgi4-irqs+   #x68)
(defconstant +rec-last-iar+    #x6C)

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
(defun a64-wfi ()                 #xD503207F)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-tlbi-aside1is (rt)     (logior #xD5088340 (logand rt 31)))
(defun a64-eret ()                #xD69F03E0)
(defun a64-daifclr-irq ()         #xD50342FF)
(defun a64-daifset-irq ()         #xD50342DF)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hs (off-words)       (logior #x54000002 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ls (off-words)       (logior #x54000009 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-x (rt off-w)       (logior #xB4000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-tbz (rt bit off-w)
  (logior #x36000000 (ash (logand (ash bit -5) 1) 31)
          (ash (logand bit #x1F) 19) (ash (logand off-w #x3FFF) 5) rt))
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
(defun a64-eor-w (rd rn rm)       (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir #x3F) 16) (ash (logand is #x3F) 10) (ash rn 5) rd))
(defun a64-ubfx-x (rd rn lsb w)   (a64-ubfm-x rd rn lsb (+ lsb w -1)))
(defun a64-lsl-x-imm (rd rn sh)   (a64-ubfm-x rd rn (logand (- sh) #x3F) (- 63 sh)))
(defun a64-lsr-x-imm (rd rn sh)   (a64-ubfm-x rd rn sh 63))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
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

;; Build 4 distinct per-process Stage-1 4 KiB page tables (shared device & d1 tables)
(defun build-page-tables ()
  (dolist (pg (list +pt-l2-dev+ +pt-l3-pmc+ +pt-l3-d1+ +pt-l3-gic+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  ;; Device: GICD (#x50041000) & GICC (#x50042000) -> L1[1], L2[128], L3[65/66]
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000) -> L1[1], L2[384], L3[14]
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  ;; L3 d1: AP=01 (#x743) everywhere for EL0 code and stacks
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; Per-process L1 / L2-DRAM / L3-d0 tables (4 distinct address spaces, ASID=1..4)
  (dotimes (c 4)
    (let ((l1   (+ +pt-l1-base+   (* c #x1000)))
          (l2d  (+ +pt-l2d-base+  (* c #x1000)))
          (l3d0 (+ +pt-l3d0-base+ (* c #x1000))))
      (dolist (pg (list l1 l2d l3d0))
        (dotimes (i 1024)
          (w32 (+ pg (* i 4)) 0)))
      (w64 (+ l1 (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
      (w64 (+ l1 (* 2 8)) (logior l2d +pte-table+))
      (w64 (+ l2d (* 0 8)) (logior l3d0 +pte-table+))
      (w64 (+ l2d (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
      ;; Identity map d0 as EL1 RW (#x703); +kdata+ (#x22) and +evt-base+ (#x23) remain EL1-only
      (dotimes (i 512)
        (w64 (+ l3d0 (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
      ;; +shared+ (#x20) and +tls-base+ (#x21): EL0 RW (#x743)
      (w64 (+ l3d0 (* #x20 8)) (logior +shared+ +pte-el0-rw+))
      (w64 (+ l3d0 (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
      ;; +user-priv-va+ (#x80040000, L3[#x40]): unique private PA per core, nG=1, EL0 RW
      (w64 (+ l3d0 (* +priv-l3-idx+ 8))
           (logior (+ +priv-pa-base+ (* c #x1000)) +pte-el0-ng-rw+))
      ;; +user-shm-va+ (#x80041000, L3[#x41]): initially UNMAPPED (0); mapped dynamically by SVC #0x13
      (w64 (+ l3d0 (* +shm-l3-idx+ 8)) 0))))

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

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + PPI 27 CNTV + SGI #4 + release Cores 1..3 -> NS EL2h)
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

  ;; Per-core banked GICv2 PPI 27 (CNTV) + SGI #4 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 = Group 1 NS
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = PPI 27 | SGI #4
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

;; Stage 3: 4-Core EL0t userland Grand Milestone program (NO MPIDR_EL1 read in EL0t!)
;; On entry from EL1: X0 = core_id, SP_EL0 = +sp0-base+ + core_id * #x2000
;; Preserves: X19=core_id, X20=+shared+, X21=&res[core_id], X22=mutex/evt0, X23=iter/evt1
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]

  ;; Read per-core TLS pointer via TPIDRRO_EL0
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +rec-tls-ptr+))

  ;; === Part 1 (Slice 271): ASID=1..4 Private VA Isolation + SVC #0x13 MapSharedMemory ===
  (emit-imm32 22 +priv-tag-base+)
  (emit (a64-orr-x 22 22 19))                           ; W22 = #x50524F00 | core_id
  (emit-imm32 2 +user-priv-va+)
  (emit (a64-strw 22 2 0))
  (emit (a64-dsb-ish))
  (emit (a64-ldrw 3 2 0))
  (emit (a64-strw 3 21 +rec-priv-read+))
  (emit-barrier +mb-bar-priv+)
  (emit-imm32 2 +user-priv-va+)
  (emit (a64-ldrw 3 2 0))
  (emit (a64-strw 3 21 +rec-priv-after+))

  ;; Dynamic SVC #0x13 (MapSharedMemory) + TLBI ASIDE1IS
  (emit (a64-svc +svc-map-shm+))
  (emit (a64-strw 0 21 +rec-svc13-st+))
  (emit-imm32 2 +user-shm-va+)
  (emit (a64-add-x-lsl 3 2 19 2))
  (emit (a64-strw 22 3 0))
  (emit (a64-dsb-ish))
  (emit-barrier +mb-bar-shm+)
  (emit (a64-ldrw 3 2 0))                               ; s0
  (emit (a64-ldrw 4 2 4))                               ; s1
  (emit (a64-ldrw 5 2 8))                               ; s2
  (emit (a64-ldrw 6 2 12))                              ; s3
  (emit (a64-eor-w 7 3 4))
  (emit (a64-eor-w 7 7 5))
  (emit (a64-eor-w 7 7 6))
  (emit (a64-strw 7 21 +rec-shm-xor+))
  (emit (a64-add-w 8 3 4))
  (emit (a64-add-w 8 8 4))
  (emit (a64-add-w 8 8 5))
  (emit (a64-add-w 8 8 5))
  (emit (a64-add-w 8 8 5))
  (emit (a64-add-w 8 8 6))
  (emit (a64-add-w 8 8 6))
  (emit (a64-add-w 8 8 6))
  (emit (a64-add-w 8 8 6))
  (emit (a64-strw 8 21 +rec-shm-wsum+))

  ;; === Part 2 (Slice 274): QueryMemory + Contended Mutex + EL0t CNTPCT_EL0 ===
  (emit-imm32 0 (+ +shared+ #x120))
  (emit (a64-svc +svc-query-mem+))
  (emit (a64-strw 0 21 +rec-quser-res+))
  (emit (a64-strw 1 21 +rec-quser-base+))
  (emit (a64-strw 2 21 +rec-quser-size+))
  (emit (a64-strw 3 21 +rec-quser-perm+))

  (emit-imm32 0 (+ +kdata+ #x40))
  (emit (a64-svc +svc-query-mem+))
  (emit (a64-strw 0 21 +rec-qkern-res+))
  (emit (a64-strw 1 21 +rec-qkern-base+))
  (emit (a64-strw 2 21 +rec-qkern-size+))
  (emit (a64-strw 3 21 +rec-qkern-perm+))

  (emit-barrier +mb-bar-qmem+)

  ;; Read CNTPCT_EL0 (t0)
  (emit (a64-mrs 3 3 14 0 1 9))
  (emit (a64-strx 9 21 +rec-t0-lo+))

  ;; 8 contended iterations of mutex-protected critical section
  (emit-imm32 22 (+ +shared+ +mb-mutex+))               ; X22 = &mutex
  (emit-imm32 23 0)                                     ; X23 = iter (0..7)
  (let ((iter-loop *emit-pc*))
    (emit (a64-tbnz 23 0 0))
    (let ((b-odd-acq (- *emit-pc* 4)))
      (let ((fp-acq *emit-pc*))
        (emit (a64-ldaxr-w 9 22))
        (emit (a64-cbnz-w 9 0))
        (let ((b-contend (- *emit-pc* 4)))
          (emit (a64-add-w-imm 10 19 1))
          (emit (a64-stlxr-w 11 10 22))
          (emit (a64-cbnz-w 11 (ash (- fp-acq *emit-pc*) -2)))
          (let ((b-got-lock *emit-pc*)) (emit 0)
            (patch32 b-odd-acq (a64-tbnz 23 0 (ash (- *emit-pc* b-odd-acq) -2)))
            (patch32 b-contend (a64-cbnz-w 9 (ash (- *emit-pc* b-contend) -2)))
            (emit (a64-add-x-imm 0 9 0))
            (emit (a64-add-x-imm 1 22 0))
            (emit (a64-add-w-imm 2 19 1))
            (emit (a64-svc +svc-arb-lock+))
            (patch32 b-got-lock (a64-b (ash (- *emit-pc* b-got-lock) -2))))))
      ;; Plain non-atomic critical section
      (emit (a64-ldrw 9 20 +mb-crit-cnt+))
      (emit-imm32 12 16)
      (let ((delay *emit-pc*))
        (emit (a64-sub-w-imm 12 12 1))
        (emit (a64-cbnz-w 12 (ash (- delay *emit-pc*) -2))))
      (emit (a64-add-w-imm 9 9 1))
      (emit (a64-strw 9 20 +mb-crit-cnt+))
      (emit (a64-ldrw 9 20 +mb-crit-sum+))
      (emit (a64-add-w-imm 10 19 1))
      (emit (a64-add-w 9 9 10))
      (emit (a64-strw 9 20 +mb-crit-sum+))
      (emit (a64-dsb-ish))
      ;; Release
      (emit (a64-tbnz 23 0 0))
      (let ((b-odd-rel (- *emit-pc* 4)))
        (let ((fp-rel *emit-pc*))
          (emit (a64-ldaxr-w 9 22))
          (emit (a64-tbnz 9 30 0))
          (let ((b-waiters (- *emit-pc* 4)))
            (emit (a64-stlxr-w 11 31 22))
            (emit (a64-cbnz-w 11 (ash (- fp-rel *emit-pc*) -2)))
            (let ((b-released *emit-pc*)) (emit 0)
              (patch32 b-odd-rel (a64-tbnz 23 0 (ash (- *emit-pc* b-odd-rel) -2)))
              (patch32 b-waiters (a64-tbnz 9 30 (ash (- *emit-pc* b-waiters) -2)))
              (emit (a64-add-x-imm 0 22 0))
              (emit (a64-svc +svc-arb-unlk+))
              (patch32 b-released (a64-b (ash (- *emit-pc* b-released) -2)))))))
      (emit (a64-add-w-imm 23 23 1))
      (emit (a64-cmp-w-imm 23 +iters+))
      (emit (a64-b-ne (ash (- iter-loop *emit-pc*) -2)))))

  ;; Read CNTPCT_EL0 (t1) and verify t1 > t0
  (emit (a64-mrs 3 3 14 0 1 9))
  (emit (a64-strx 9 21 +rec-t1-lo+))
  (emit (a64-ldrx 10 21 +rec-t0-lo+))
  (emit-imm32 11 0)
  (emit (a64-cmp-x 9 10))
  (let ((b-le *emit-pc*)) (emit 0)
    (emit-imm32 11 1)
    (patch32 b-le (a64-b-ls (ash (- *emit-pc* b-le) -2))))
  (emit (a64-strw 11 21 +rec-t-mono+))
  (emit (a64-strw 23 21 +rec-iters+))

  (emit-barrier +mb-bar-mtx+)

  ;; === Part 3 (Slice 273): Events + CNTV PPI 27 Timeout + Cross-Core SGI #4 Signal ===
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*)) (emit 0)
    (emit (a64-svc +svc-create-ev+))
    (emit (a64-strw 0 20 +mb-evt0-h+))
    (emit (a64-svc +svc-create-ev+))
    (emit (a64-strw 0 20 +mb-evt1-h+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-evts-ready+))
    (patch32 b-sec (a64-b-ne (ash (- *emit-pc* b-sec) -2))))

  (let ((spin *emit-pc*))
    (emit (a64-ldrw 9 20 +mb-evts-ready+))
    (emit (a64-cbz-w 9 (ash (- spin *emit-pc*) -2))))
  (emit (a64-ldrw 22 20 +mb-evt0-h+))                   ; X22 = evt0
  (emit (a64-ldrw 23 20 +mb-evt1-h+))                   ; X23 = evt1
  (emit-barrier +mb-bar-evt-init+)

  ;; Phase A: Timeout on all 4 cores (unsignaled evt0, timeout_ticks = 64 -> #xEA01)
  (emit (a64-add-x-imm 0 22 0))
  (emit-imm32 1 64)
  (emit (a64-svc +svc-wait-sync+))
  (emit (a64-strw 0 21 +rec-timeout-res+))
  (emit-barrier +mb-bar-evt-a+)

  ;; Phase B: Cross-core SignalEvent(evt0) wakes Cores 1..3 via SGI #4 with #xE275CAFE
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-waiter *emit-pc*)) (emit 0)
    (let ((spin *emit-pc*))
      (emit (a64-ldrw 9 20 +mb-waiters-b+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- spin *emit-pc*) -2))))
    (emit-imm32 9 +payload-1+)
    (emit (a64-strw 9 20 +mb-payload1+))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 22 0))
    (emit (a64-svc +svc-signal+))
    (emit (a64-strw 0 21 +rec-wait-res+))
    (emit (a64-ldrw 9 20 +mb-payload1+))
    (emit (a64-strw 9 21 +rec-payload1+))
    (let ((b-after-b *emit-pc*)) (emit 0)
      (patch32 b-waiter (a64-b-ne (ash (- *emit-pc* b-waiter) -2)))
      (emit-imm32 9 (+ +shared+ +mb-waiters-b+))
      (emit-atomic-inc 9 10 11)
      (emit (a64-dsb-ish))
      (emit (a64-add-x-imm 0 22 0))
      (emit-imm32 1 0)
      (emit (a64-svc +svc-wait-sync+))
      (emit (a64-strw 0 21 +rec-wait-res+))
      (emit (a64-ldrw 9 20 +mb-payload1+))
      (emit (a64-strw 9 21 +rec-payload1+))
      (patch32 b-after-b (a64-b (ash (- *emit-pc* b-after-b) -2)))))
  (emit-barrier +mb-bar-evt-b+)

  ;; === Part 4: Record IRQ metrics, completion magic, core_id, and SVC #0x07 Exit ===
  (emit (a64-add-x-lsl 10 20 19 2))
  (emit (a64-ldrw 9 10 +mb-cntv-irqs+)) (emit (a64-strw 9 21 +rec-cntv-irqs+))
  (emit (a64-ldrw 9 10 +mb-sgi4-irqs+)) (emit (a64-strw 9 21 +rec-sgi4-irqs+))
  (emit (a64-ldrw 9 10 +mb-last-iar+))  (emit (a64-strw 9 21 +rec-last-iar+))
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (per-process ASID MMU + GICv2 + Unified SVCs + SPx IRQ)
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

  ;; Enable Stage-1 MMU with per-process TTBR0_EL1 = ((core_id + 1) << 48) | (+pt-l1-base+ + core_id * #x1000)
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit (a64-add-w-imm 10 19 1))                        ; W10 = ASID (1..4)
  (emit (a64-lsl-x-imm 10 10 48))
  (emit-imm32 9 +pt-l1-base+)
  (emit (a64-add-x-lsl 9 9 19 12))
  (emit (a64-orr-x 9 9 10))
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; Record confirmed ASID from TTBR0_EL1[63:48]
  (emit (a64-mrs 3 0 2 0 0 9))
  (emit (a64-lsr-x-imm 9 9 48))
  (emit (a64-strw 9 21 +mb-el1-asid+))

  ;; NS GICv2 per-core interface + SGI #4 & PPI 27 priorities (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = #xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = EnableGrp1
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; SGI #4 = #x20
  (emit-imm32 9 +iprio-r6+)
  (emit (a64-strw 9 8 #x418))                           ; PPI 27 = #x20

  ;; Per-core TPIDRRO_EL0 & SP_EL0, pass X0 = core_id, ERET to EL0t
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))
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

  ;; VBAR_EL1 vectors (both #x280 and #x480 routed to +el1-irq-spx+)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; ------------------------------------------------------------------
  ;; SPx IRQ Handler (VBAR_EL1 + #x280 / #x480): CNTV PPI 27, SGI #4, spurious #x3FF
  ;; Uses X24..X28 ONLY so X0..X23 in SVC #0x18 wait loop are untouched!
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-spx+)
  (emit (a64-mrs 3 0 0 0 5 24))
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 25 25 24 2))
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; INTID
  (emit (a64-strw 27 25 +mb-last-iar+))

  ;; PPI 27 (CNTV timeout)
  (emit (a64-cmp-w-imm 28 +ppi-cntv+))
  (let ((b-not-cntv *emit-pc*)) (emit 0)
    (emit-imm32 28 0)
    (emit (a64-msr 3 3 14 3 1 28))                      ; CNTV_CTL_EL0 = 0
    (emit (a64-ldrw 28 25 +mb-cntv-irqs+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 25 +mb-cntv-irqs+))
    (emit-imm32 28 1)
    (emit (a64-strw 28 25 +mb-timed-out+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR
    (emit (a64-eret))
    (patch32 b-not-cntv (a64-b-ne (ash (- *emit-pc* b-not-cntv) -2))))

  ;; SGI #4 (Event signal wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-wake+))
  (let ((b-not-sgi *emit-pc*)) (emit 0)
    (emit (a64-ldrw 28 25 +mb-sgi4-irqs+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 25 +mb-sgi4-irqs+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR
    (emit (a64-eret))
    (patch32 b-not-sgi (a64-b-ne (ash (- *emit-pc* b-not-sgi) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Unified Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X15 ONLY so EL0t X19..X23 are preserved across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 9))                          ; X9 = core_id
  (emit (a64-and-w-3 9 9))
  (emit-imm32 10 +shared+)
  (emit (a64-add-x-lsl 10 10 9 2))                      ; X10 = +shared+ + core_id*4
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x13: MapSharedMemory (patch per-core L3[#x41], DSB ISH, TLBI ASIDE1IS, DSB ISH, ISB)
    (emit (a64-cmp-w-imm 15 +svc-map-shm+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 11 +pt-l3d0-base+)
      (emit (a64-add-x-lsl 11 11 9 12))
      (emit-imm32 12 (* +shm-l3-idx+ 8))
      (emit (a64-add-x-lsl 11 11 12 0))
      (let ((pte (logior +shm-pa+ +pte-el0-ng-rw+)))
        (emit-imm32 12 (logand pte #xFFFFFFFF))
        (emit (a64-strw 12 11 0))
        (emit (a64-strw 12 10 +mb-shm-pte-lo+))
        (emit-imm32 12 (logand (ash pte -32) #xFFFFFFFF))
        (emit (a64-strw 12 11 4)))
      (emit (a64-dsb-ish))
      (emit (a64-add-w-imm 12 9 1))
      (emit (a64-lsl-x-imm 12 12 48))
      (emit (a64-tlbi-aside1is 12))
      (emit (a64-dsb-ish))
      (emit (a64-isb))
      (emit-imm32 11 (+ +shared+ +mb-svc13-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x06: QueryMemory(va=X0) -> X0=0, X1=base_va, X2=#x1000, X3=perm
    (emit (a64-cmp-w-imm 15 +svc-query-mem+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-qmem-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-lsr-x-imm 1 0 12))
      (emit (a64-lsl-x-imm 1 1 12))
      (emit-imm32 2 #x1000)
      (emit (a64-mrs 3 0 2 0 0 11))                     ; TTBR0_EL1
      (emit (a64-ubfx-x 11 11 12 36))
      (emit (a64-lsl-x-imm 11 11 12))
      (emit (a64-ubfx-x 12 0 30 9))                     ; L1
      (emit (a64-add-x-lsl 11 11 12 3))
      (emit (a64-ldrx 11 11 0))
      (let ((b-l1-v *emit-pc*)) (emit 0)
        (let ((b-l1-t *emit-pc*)) (emit 0)
          (emit (a64-ubfx-x 11 11 12 36))
          (emit (a64-lsl-x-imm 11 11 12))
          (emit (a64-ubfx-x 12 0 21 9))                 ; L2
          (emit (a64-add-x-lsl 11 11 12 3))
          (emit (a64-ldrx 11 11 0))
          (let ((b-l2-v *emit-pc*)) (emit 0)
            (let ((b-l2-t *emit-pc*)) (emit 0)
              (emit (a64-ubfx-x 11 11 12 36))
              (emit (a64-lsl-x-imm 11 11 12))
              (emit (a64-ubfx-x 12 0 12 9))             ; L3
              (emit (a64-add-x-lsl 11 11 12 3))
              (emit (a64-ldrx 11 11 0))
              (let ((b-l3-v *emit-pc*)) (emit 0)
                (emit (a64-ubfx-x 12 11 6 2))           ; AP[2:1]
                (emit (a64-cmp-w-imm 12 1))
                (let ((b-not-rw *emit-pc*)) (emit 0)
                  (emit-imm32 3 3)
                  (emit-imm32 0 +res-ok+)
                  (emit (a64-eret))
                  (patch32 b-not-rw (a64-b-ne (ash (- *emit-pc* b-not-rw) -2))))
                (emit (a64-cmp-w-imm 12 3))
                (let ((b-not-ro *emit-pc*)) (emit 0)
                  (emit-imm32 3 1)
                  (emit-imm32 0 +res-ok+)
                  (emit (a64-eret))
                  (patch32 b-not-ro (a64-b-ne (ash (- *emit-pc* b-not-ro) -2))))
                (let ((pz *emit-pc*))
                  (patch32 b-l1-v (a64-tbz 11 0 (ash (- pz b-l1-v) -2)))
                  (patch32 b-l1-t (a64-tbz 11 1 (ash (- pz b-l1-t) -2)))
                  (patch32 b-l2-v (a64-tbz 11 0 (ash (- pz b-l2-v) -2)))
                  (patch32 b-l2-t (a64-tbz 11 1 (ash (- pz b-l2-t) -2)))
                  (patch32 b-l3-v (a64-tbz 11 0 (ash (- pz b-l3-v) -2))))
                (emit-imm32 3 0)
                (emit-imm32 0 +res-ok+)
                (emit (a64-eret)))))))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x1A: ArbitrateLock(owner_tag=X0, mutex_addr=X1, self_tag=X2)
    (emit (a64-cmp-w-imm 15 +svc-arb-lock+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-lock-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 13 +waiter-bit+)
      (let ((lock-loop *emit-pc*))
        (emit (a64-ldaxr-w 12 1))
        (emit (a64-cbz-w 12 0))
        (let ((b-try (- *emit-pc* 4)))
          (emit (a64-tbnz 12 30 0))
          (let ((b-wfe (- *emit-pc* 4)))
            (emit (a64-orr-w 12 12 13))
            (emit (a64-stlxr-w 14 12 1))
            (emit (a64-cbnz-w 14 (ash (- lock-loop *emit-pc*) -2)))
            (patch32 b-wfe (a64-tbnz 12 30 (ash (- *emit-pc* b-wfe) -2)))
            (emit (a64-dsb-ish))
            (emit (a64-wfe))
            (emit (a64-b (ash (- lock-loop *emit-pc*) -2)))
            (patch32 b-try (a64-cbz-w 12 (ash (- *emit-pc* b-try) -2)))
            (emit (a64-stlxr-w 14 2 1))
            (emit (a64-cbnz-w 14 (ash (- lock-loop *emit-pc*) -2)))
            (emit (a64-dsb-ish))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x1B: ArbitrateUnlock(mutex_addr=X0)
    (emit (a64-cmp-w-imm 15 +svc-arb-unlk+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-unlk-cnt+))
      (emit-atomic-inc 11 12 13)
      (let ((unlk-loop *emit-pc*))
        (emit (a64-ldaxr-w 12 0))
        (emit (a64-stlxr-w 14 31 0))
        (emit (a64-cbnz-w 14 (ash (- unlk-loop *emit-pc*) -2))))
      (emit (a64-dsb-ish))
      (emit (a64-sev))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x45: CreateEvent -> X0 = handle (0..3)
    (emit (a64-cmp-w-imm 15 +svc-create-ev+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-evt-alloc-n+))
      (let ((loop *emit-pc*))
        (emit (a64-ldaxr-w 12 11))
        (emit (a64-cmp-w-imm 12 +evt-max+))
        (let ((b-full *emit-pc*)) (emit 0)
          (emit (a64-add-w-imm 13 12 1))
          (emit (a64-stlxr-w 14 13 11))
          (emit (a64-cbnz-w 14 (ash (- loop *emit-pc*) -2)))
          (emit-imm32 11 +evt-base+)
          (emit (a64-add-x-lsl 11 11 12 4))
          (emit-imm32 13 1)
          (emit (a64-strw 13 11 +evt-alloc+))
          (emit-imm32 13 0)
          (emit (a64-strw 13 11 +evt-signaled+))
          (emit (a64-strw 13 11 +evt-sig-cnt+))
          (emit (a64-strw 13 11 +evt-clr-cnt+))
          (emit (a64-add-x-imm 0 12 0))
          (emit (a64-eret))
          (patch32 b-full (a64-b-hs (ash (- *emit-pc* b-full) -2)))
          (emit-imm32 0 +res-bad-h+)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x11: SignalEvent(handle=X0) -> sets signaled=1, broadcasts SGI #4
    (emit (a64-cmp-w-imm 15 +svc-signal+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit (a64-cmp-w-imm 0 +evt-max+))
      (let ((b-bad *emit-pc*)) (emit 0)
        (emit-imm32 11 +evt-base+)
        (emit (a64-add-x-lsl 11 11 0 4))
        (emit (a64-ldrw 12 11 +evt-alloc+))
        (emit (a64-cbz-w 12 0))
        (let ((b-unalloc (- *emit-pc* 4)))
          (emit-imm32 12 1)
          (emit (a64-strw 12 11 +evt-signaled+))
          (emit (a64-ldrw 12 11 +evt-sig-cnt+))
          (emit (a64-add-w-imm 12 12 1))
          (emit (a64-strw 12 11 +evt-sig-cnt+))
          (emit (a64-dsb-ish))
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-other-4+)
          (emit (a64-strw 12 11 #xF00))                 ; GICD_SGIR
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad (a64-b-hs (ash (- *emit-pc* b-bad) -2)))
          (patch32 b-unalloc (a64-cbz-w 12 (ash (- *emit-pc* b-unalloc) -2)))
          (emit-imm32 0 +res-bad-h+)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x12: ClearEvent(handle=X0)
    (emit (a64-cmp-w-imm 15 +svc-clear+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit (a64-cmp-w-imm 0 +evt-max+))
      (let ((b-bad *emit-pc*)) (emit 0)
        (emit-imm32 11 +evt-base+)
        (emit (a64-add-x-lsl 11 11 0 4))
        (emit (a64-ldrw 12 11 +evt-alloc+))
        (emit (a64-cbz-w 12 0))
        (let ((b-unalloc (- *emit-pc* 4)))
          (emit-imm32 12 0)
          (emit (a64-strw 12 11 +evt-signaled+))
          (emit (a64-ldrw 12 11 +evt-clr-cnt+))
          (emit (a64-add-w-imm 12 12 1))
          (emit (a64-strw 12 11 +evt-clr-cnt+))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad (a64-b-hs (ash (- *emit-pc* b-bad) -2)))
          (patch32 b-unalloc (a64-cbz-w 12 (ash (- *emit-pc* b-unalloc) -2)))
          (emit-imm32 0 +res-bad-h+)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(handle=X0, timeout_ticks=X1)
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit (a64-cmp-w-imm 0 +evt-max+))
      (let ((b-bad *emit-pc*)) (emit 0)
        (emit-imm32 11 +evt-base+)
        (emit (a64-add-x-lsl 11 11 0 4))
        (emit (a64-ldrw 12 11 +evt-alloc+))
        (emit (a64-cbz-w 12 0))
        (let ((b-unalloc (- *emit-pc* 4)))
          ;; Save EL0t SVC caller ELR_EL1 / SPSR_EL1 across any EL1h IRQ during WFI
          (emit (a64-mrs 3 0 4 0 1 13))
          (emit (a64-mrs 3 0 4 0 0 14))
          (emit (a64-ldrw 12 11 +evt-signaled+))
          (emit (a64-cbnz-w 12 0))
          (let ((b-fast-ok (- *emit-pc* 4)))
            (emit-imm32 12 0)
            (emit (a64-strw 12 10 +mb-timed-out+))
            (emit (a64-cbz-x 1 0))
            (let ((b-no-tmo (- *emit-pc* 4)))
              (emit (a64-msr 3 3 14 3 0 1))             ; CNTV_TVAL_EL0 = X1
              (emit-imm32 12 1)
              (emit (a64-msr 3 3 14 3 1 12))            ; CNTV_CTL_EL0 = 1
              (emit (a64-isb))
              (patch32 b-no-tmo (a64-cbz-x 1 (ash (- *emit-pc* b-no-tmo) -2))))
            (emit (a64-daifclr-irq))
            (let ((wait-loop *emit-pc*))
              (emit (a64-ldrw 12 11 +evt-signaled+))
              (emit (a64-cbnz-w 12 0))
              (let ((b-sig-ok (- *emit-pc* 4)))
                (emit (a64-ldrw 12 10 +mb-timed-out+))
                (emit (a64-cbnz-w 12 0))
                (let ((b-tmo (- *emit-pc* 4)))
                  (emit (a64-wfi))
                  (emit (a64-b (ash (- wait-loop *emit-pc*) -2)))
                  (patch32 b-fast-ok (a64-cbnz-w 12 (ash (- *emit-pc* b-fast-ok) -2)))
                  (patch32 b-sig-ok  (a64-cbnz-w 12 (ash (- *emit-pc* b-sig-ok) -2)))
                  (emit (a64-daifset-irq))
                  (emit (a64-msr 3 0 4 0 1 13))
                  (emit (a64-msr 3 0 4 0 0 14))
                  (emit-imm32 12 0)
                  (emit (a64-msr 3 3 14 3 1 12))
                  (emit-imm32 0 +res-ok+)
                  (emit (a64-isb))
                  (emit (a64-eret))
                  (patch32 b-tmo (a64-cbnz-w 12 (ash (- *emit-pc* b-tmo) -2)))
                  (emit (a64-daifset-irq))
                  (emit (a64-msr 3 0 4 0 1 13))
                  (emit (a64-msr 3 0 4 0 0 14))
                  (emit-imm32 12 0)
                  (emit (a64-msr 3 3 14 3 1 12))
                  (emit-imm32 0 +res-timed-out+)
                  (emit (a64-isb))
                  (emit (a64-eret))))))
          (patch32 b-bad (a64-b-hs (ash (- *emit-pc* b-bad) -2)))
          (patch32 b-unalloc (a64-cbz-w 12 (ash (- *emit-pc* b-unalloc) -2)))
          (emit-imm32 0 +res-bad-h+)
          (emit (a64-eret))))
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
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2750000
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
  (dotimes (i 64)  (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 64)  (w32 (+ +evt-base+ (* i 4)) 0))
  (dotimes (c 4)   (w32 (+ +priv-pa-base+ (* c #x1000)) 0))
  (dotimes (i 16)  (w32 (+ +shm-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 300000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h with distinct ASID=1..4 and TLS pages"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el1-asid+ 0)) (r32 (+ +shared+ +mb-el1-asid+ 4))
               (r32 (+ +shared+ +mb-el1-asid+ 8)) (r32 (+ +shared+ +mb-el1-asid+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 2 3 4
               (+ +tls-base+ #x000) (+ +tls-base+ #x200)
               (+ +tls-base+ #x400) (+ +tls-base+ #x600)))

  (let ((ok t)
        (want-wsum (logand (+ (* 1 (logior +priv-tag-base+ 0))
                              (* 2 (logior +priv-tag-base+ 1))
                              (* 3 (logior +priv-tag-base+ 2))
                              (* 4 (logior +priv-tag-base+ 3)))
                           #xFFFFFFFF)))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100)))
            (tag (logior +priv-tag-base+ c)))
        (when (or (/= (r32 (+ rb +rec-tls-ptr+)) (+ +tls-base+ (* c #x200)))
                  (/= (r32 (+ rb +rec-priv-read+)) tag)
                  (/= (r32 (+ rb +rec-priv-after+)) tag)
                  (/= (r32 (+ +priv-pa-base+ (* c #x1000))) tag)
                  (/= (r32 (+ rb +rec-svc13-st+)) +res-ok+)
                  (/= (r32 (+ rb +rec-shm-xor+)) 0)
                  (/= (r32 (+ rb +rec-shm-wsum+)) want-wsum))
          (setq ok nil))))
    (check "Slice 271: ASID=1..4 private VA isolation and SVC #0x13 shared memory + TLBI ASIDE1IS"
           (list ok (r32 (+ +shared+ +mb-svc13-cnt+)))
           (list t 4)))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-quser-res+)) +res-ok+)
                  (/= (r32 (+ rb +rec-quser-base+)) +shared+)
                  (/= (r32 (+ rb +rec-quser-size+)) #x1000)
                  (/= (r32 (+ rb +rec-quser-perm+)) 3)
                  (/= (r32 (+ rb +rec-qkern-res+)) +res-ok+)
                  (/= (r32 (+ rb +rec-qkern-base+)) +kdata+)
                  (/= (r32 (+ rb +rec-qkern-size+)) #x1000)
                  (/= (r32 (+ rb +rec-qkern-perm+)) 0)
                  (/= (r32 (+ rb +rec-iters+)) +iters+)
                  (/= (r32 (+ rb +rec-t-mono+)) 1))
          (setq ok nil))))
    (check "Slice 274: QueryMemory (perm=3/0), contended mutex (cnt=32, sum=80), and CNTPCT_EL0 (t1>t0)"
           (list ok
                 (r32 (+ +shared+ +mb-qmem-cnt+))
                 (r32 (+ +shared+ +mb-crit-cnt+))
                 (r32 (+ +shared+ +mb-crit-sum+))
                 (r32 (+ +shared+ +mb-mutex+)))
           (list t 8 32 80 0)))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-timeout-res+)) +res-timed-out+)
                  (< (r32 (+ rb +rec-cntv-irqs+)) 1)
                  (/= (r32 (+ rb +rec-wait-res+)) +res-ok+)
                  (/= (r32 (+ rb +rec-payload1+)) +payload-1+)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))))
    (check "Slice 273: CNTV PPI 27 timeout (#xEA01) and cross-core SGI #4 SignalEvent (#xE275CAFE)"
           ok t))

  (check "4-core SVC #0x07 ExitProcess, PMC_SCRATCH3/4, zero unexpected faults"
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
    (format t "nx_coldboot_smp4_horizon_kernel_grand_milestone_slice275: all passed~%")))

(run-test)
