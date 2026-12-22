;;;; coldboot_smp4_horizon_mutex_querymem_tick_slice274.lisp - Slice 274:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon Kernel SVC #0x1A ArbitrateLock /
;;;;   SVC #0x1B ArbitrateUnlock Contended Mutex + SVC #0x06 QueryMemory
;;;;   (Stage-1 L3 Page-Table Walk) + CNTPCT_EL0 Monotonic System Tick
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2740004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR) -> NS EL2h -> EL1h with
;;;;      Stage-1 4 KiB MMU enabled (+shared+/+tls-base+ AP=01, +kdata+ AP=00)
;;;;      and CNTKCTL_EL1.EL0PCTEN = 1 for EL0t CNTPCT_EL0 reads.
;;;;   3) Horizon EL1 VBAR_EL1 + #x400 dispatches SVCs:
;;;;      - SVC #0x06 QueryMemory(va) -> walks TTBR0_EL1 Stage-1 L3 page table,
;;;;        returns X0=0, X1=page-aligned base_va, X2=#x1000, X3=perm (3=EL0 RW, 0=EL1-only/unmapped)
;;;;      - SVC #0x1A ArbitrateLock(owner_tag, mutex_addr, self_tag) -> LDAXR/STLXR +
;;;;        waiter bit (#x40000000) + DSB ISH + WFE spin until acquired with self_tag
;;;;      - SVC #0x1B ArbitrateUnlock(mutex_addr) -> atomic clear to 0, DSB ISH, SEV
;;;;      - SVC #0x07 ExitProcess -> marks core exited, increments PMC_SCRATCH3 to 4
;;;;   4) All 4 cores in EL0t (no MPIDR_EL1 read in EL0t; core_id passed in X0):
;;;;      - QueryMemory on +shared+ + #x120 (expects X0=0, X1=+shared+, X2=#x1000, X3=3)
;;;;      - QueryMemory on +kdata+ + #x40 (expects X0=0, X1=+kdata+, X2=#x1000, X3=0)
;;;;      - Read CNTPCT_EL0 (t0), run 8 contended iterations of a non-atomic critical
;;;;        section (crit_counter += 1 -> 32, crit_sum += core_id + 1 -> 80) guarded
;;;;        by fast-path LDAXR/STLXR + SVC #0x1A/#0x1B fallback (and direct SVC #0x1A/#0x1B
;;;;        on odd iterations), read CNTPCT_EL0 (t1) and verify t1 > t0.
;;;;   5) All 4 cores write per-core records to +shared+ + #x400 + core_id * #x100,
;;;;      exit via SVC #0x07, atomically increment PMC_SCRATCH3 to 4, write
;;;;      PMC_SCRATCH4 = #xD2740000, zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-mutex-querymem-tick-slice274
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-mutex-querymem-tick-slice274)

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

(defconstant +isenabler0+    #x08000010) ; PPI 27 (CNTV) | SGI #4
(defconstant +iprio-r1+      #x00000020) ; ID 4 (SGI #4) = #x20
(defconstant +iprio-r6+      #x20000000) ; ID 27 (CNTV) = #x20

(defconstant +boot-seed+     #xB2740004)
(defconstant +done-mark+     #xD2740000)
(defconstant +done-magic+    #x4D545800) ; "MTX\0"
(defconstant +waiter-bit+    #x40000000)
(defconstant +iters+         8)
(defconstant +res-ok+        #x0000)

;; Horizon SVCs
(defconstant +svc-query-mem+ #x06)
(defconstant +svc-exit+      #x07)
(defconstant +svc-arb-lock+  #x1A)
(defconstant +svc-arb-unlk+  #x1B)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+       #x000) ; 4 words
(defconstant +mb-el2-cur+       #x010) ; 4 words
(defconstant +mb-el1-cur+       #x020) ; 4 words
(defconstant +mb-mutex+         #x040) ; scalar: mutex word (tag | waiter_bit)
(defconstant +mb-crit-cnt+      #x044) ; scalar: non-atomic counter (expect 4 * 8 = 32)
(defconstant +mb-crit-sum+      #x048) ; scalar: non-atomic sum (expect 8 * (1+2+3+4) = 80)
(defconstant +mb-svc-lock-cnt+  #x04C) ; scalar: SVC #0x1A calls
(defconstant +mb-svc-unlk-cnt+  #x050) ; scalar: SVC #0x1B calls
(defconstant +mb-qmem-cnt+      #x054) ; scalar: SVC #0x06 calls
(defconstant +mb-svc-done-cnt+  #x060) ; scalar
(defconstant +mb-done-flag+     #x064) ; scalar
(defconstant +mb-unexp-cnt+     #x068) ; scalar
(defconstant +mb-unexp-esr+     #x06C) ; scalar
(defconstant +mb-unexp-el+      #x070) ; scalar
(defconstant +mb-bar-init+      #x0F8) ; scalar
(defconstant +mb-bar-done+      #x0FC) ; scalar

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-quser-res+    #x00)
(defconstant +rec-quser-base+   #x04)
(defconstant +rec-quser-size+   #x08)
(defconstant +rec-quser-perm+   #x0C)
(defconstant +rec-qkern-res+    #x10)
(defconstant +rec-qkern-base+   #x14)
(defconstant +rec-qkern-size+   #x18)
(defconstant +rec-qkern-perm+   #x1C)
(defconstant +rec-t0-lo+        #x20)
(defconstant +rec-t0-hi+        #x24)
(defconstant +rec-t1-lo+        #x28)
(defconstant +rec-t1-hi+        #x2C)
(defconstant +rec-t-mono+       #x30)
(defconstant +rec-iters+        #x34)
(defconstant +rec-magic+        #x38)
(defconstant +rec-core-id+      #x3C)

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
(defun a64-b-ls (off-words)       (logior #x54000009 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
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
;; Preserves: X19=core_id, X20=+shared+, X21=&res[core_id], X22=&mutex, X23=iter
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]
  (emit-imm32 22 (+ +shared+ +mb-mutex+))               ; X22 = &mutex

  ;; 1) QueryMemory on mapped user page (+shared+ + #x120 -> base=+shared+, size=#x1000, perm=3)
  (emit-imm32 0 (+ +shared+ #x120))
  (emit (a64-svc +svc-query-mem+))
  (emit (a64-strw 0 21 +rec-quser-res+))
  (emit (a64-strw 1 21 +rec-quser-base+))
  (emit (a64-strw 2 21 +rec-quser-size+))
  (emit (a64-strw 3 21 +rec-quser-perm+))

  ;; 2) QueryMemory on EL1-only kernel page (+kdata+ + #x40 -> base=+kdata+, size=#x1000, perm=0)
  (emit-imm32 0 (+ +kdata+ #x40))
  (emit (a64-svc +svc-query-mem+))
  (emit (a64-strw 0 21 +rec-qkern-res+))
  (emit (a64-strw 1 21 +rec-qkern-base+))
  (emit (a64-strw 2 21 +rec-qkern-size+))
  (emit (a64-strw 3 21 +rec-qkern-perm+))

  (emit-barrier +mb-bar-init+)

  ;; 3) Read CNTPCT_EL0 (t0) in EL0t (enabled via CNTKCTL_EL1.EL0PCTEN=1)
  (emit (a64-mrs 3 3 14 0 1 9))                         ; X9 = t0
  (emit (a64-strx 9 21 +rec-t0-lo+))

  ;; 4) Run 8 contended iterations of non-atomic critical section
  ;;    Even iterations: userland fast-path LDAXR/STLXR + SVC #0x1A/#0x1B fallback
  ;;    Odd iterations:  direct kernel SVC #0x1A ArbitrateLock / SVC #0x1B ArbitrateUnlock
  (emit-imm32 23 0)                                     ; X23 = iter (0..7)
  (let ((iter-loop *emit-pc*))
    (emit (a64-tbnz 23 0 0))
    (let ((b-odd-acq (- *emit-pc* 4)))
      ;; Fast-path acquire
      (let ((fp-acq *emit-pc*))
        (emit (a64-ldaxr-w 9 22))
        (emit (a64-cbnz-w 9 0))
        (let ((b-contend (- *emit-pc* 4)))
          (emit (a64-add-w-imm 10 19 1))                ; W10 = self_tag = core_id + 1
          (emit (a64-stlxr-w 11 10 22))
          (emit (a64-cbnz-w 11 (ash (- fp-acq *emit-pc*) -2)))
          (let ((b-got-lock *emit-pc*)) (emit 0)
            ;; Slow-path acquire: SVC #0x1A(owner_tag=X0, mutex_addr=X1, self_tag=X2)
            (patch32 b-odd-acq (a64-tbnz 23 0 (ash (- *emit-pc* b-odd-acq) -2)))
            (patch32 b-contend (a64-cbnz-w 9 (ash (- *emit-pc* b-contend) -2)))
            (emit (a64-add-x-imm 0 9 0))                ; X0 = owner_tag
            (emit (a64-add-x-imm 1 22 0))               ; X1 = &mutex
            (emit (a64-add-w-imm 2 19 1))               ; W2 = self_tag
            (emit (a64-svc +svc-arb-lock+))
            (patch32 b-got-lock (a64-b (ash (- *emit-pc* b-got-lock) -2))))))

      ;; Critical section: PLAIN non-atomic LDR / delay / ADD / STR on crit_cnt & crit_sum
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

      ;; Release: odd -> direct SVC #0x1B; even -> fast-path LDAXR/STLXR (fallback if waiter bit set)
      (emit (a64-tbnz 23 0 0))
      (let ((b-odd-rel (- *emit-pc* 4)))
        (let ((fp-rel *emit-pc*))
          (emit (a64-ldaxr-w 9 22))
          (emit (a64-tbnz 9 30 0))                      ; waiter bit (#x40000000) set -> SVC #0x1B
          (let ((b-waiters (- *emit-pc* 4)))
            (emit (a64-stlxr-w 11 31 22))               ; WZR = 31
            (emit (a64-cbnz-w 11 (ash (- fp-rel *emit-pc*) -2)))
            (let ((b-released *emit-pc*)) (emit 0)
              (patch32 b-odd-rel (a64-tbnz 23 0 (ash (- *emit-pc* b-odd-rel) -2)))
              (patch32 b-waiters (a64-tbnz 9 30 (ash (- *emit-pc* b-waiters) -2)))
              (emit (a64-add-x-imm 0 22 0))             ; X0 = &mutex
              (emit (a64-svc +svc-arb-unlk+))
              (patch32 b-released (a64-b (ash (- *emit-pc* b-released) -2)))))))

      (emit (a64-add-w-imm 23 23 1))
      (emit (a64-cmp-w-imm 23 +iters+))
      (emit (a64-b-ne (ash (- iter-loop *emit-pc*) -2)))))

  ;; 5) Read CNTPCT_EL0 (t1) and verify t1 > t0
  (emit (a64-mrs 3 3 14 0 1 9))                         ; X9 = t1
  (emit (a64-strx 9 21 +rec-t1-lo+))
  (emit (a64-ldrx 10 21 +rec-t0-lo+))                   ; X10 = t0
  (emit-imm32 11 0)
  (emit (a64-cmp-x 9 10))
  (let ((b-le *emit-pc*)) (emit 0)
    (emit-imm32 11 1)
    (patch32 b-le (a64-b-ls (ash (- *emit-pc* b-le) -2))))
  (emit (a64-strw 11 21 +rec-t-mono+))
  (emit (a64-strw 23 21 +rec-iters+))

  (emit-barrier +mb-bar-done+)

  ;; Record magic, core_id, and exit via SVC #0x07
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + CNTKCTL_EL1 + QueryMemory/Mutex/Exit SVCs)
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
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400): QueryMemory, ArbitrateLock/Unlock, Exit
  ;; Uses X9..X15 only; preserves X19..X23 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x06: QueryMemory(va=X0) -> X0=0, X1=base_va, X2=#x1000, X3=perm
    (emit (a64-cmp-w-imm 15 +svc-query-mem+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-qmem-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Page-aligned base_va and size
      (emit (a64-lsr-x-imm 1 0 12))
      (emit (a64-lsl-x-imm 1 1 12))
      (emit-imm32 2 #x1000)
      ;; Walk TTBR0_EL1 -> L1 -> L2 -> L3
      (emit (a64-mrs 3 0 2 0 0 11))                     ; X11 = TTBR0_EL1
      (emit (a64-ubfx-x 11 11 12 36))
      (emit (a64-lsl-x-imm 11 11 12))
      ;; L1 entry
      (emit (a64-ubfx-x 12 0 30 9))
      (emit (a64-add-x-lsl 11 11 12 3))
      (emit (a64-ldrx 11 11 0))
      (let ((b-l1-v *emit-pc*)) (emit 0)
        (let ((b-l1-t *emit-pc*)) (emit 0)
          (emit (a64-ubfx-x 11 11 12 36))
          (emit (a64-lsl-x-imm 11 11 12))
          ;; L2 entry
          (emit (a64-ubfx-x 12 0 21 9))
          (emit (a64-add-x-lsl 11 11 12 3))
          (emit (a64-ldrx 11 11 0))
          (let ((b-l2-v *emit-pc*)) (emit 0)
            (let ((b-l2-t *emit-pc*)) (emit 0)
              (emit (a64-ubfx-x 11 11 12 36))
              (emit (a64-lsl-x-imm 11 11 12))
              ;; L3 entry
              (emit (a64-ubfx-x 12 0 12 9))
              (emit (a64-add-x-lsl 11 11 12 3))
              (emit (a64-ldrx 11 11 0))
              (let ((b-l3-v *emit-pc*)) (emit 0)
                ;; AP[2:1] = bits [7:6]
                (emit (a64-ubfx-x 12 11 6 2))
                (emit (a64-cmp-w-imm 12 1))             ; 0b01 = EL1/EL0 RW
                (let ((b-not-rw *emit-pc*)) (emit 0)
                  (emit-imm32 3 3)                      ; perm = RW (3)
                  (emit-imm32 0 +res-ok+)
                  (emit (a64-eret))
                  (patch32 b-not-rw (a64-b-ne (ash (- *emit-pc* b-not-rw) -2))))
                (emit (a64-cmp-w-imm 12 3))             ; 0b11 = EL1/EL0 RO
                (let ((b-not-ro *emit-pc*)) (emit 0)
                  (emit-imm32 3 1)                      ; perm = R (1)
                  (emit-imm32 0 +res-ok+)
                  (emit (a64-eret))
                  (patch32 b-not-ro (a64-b-ne (ash (- *emit-pc* b-not-ro) -2))))
                ;; perm_zero: unmapped or EL1-only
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
        (emit (a64-ldaxr-w 12 1))                       ; W12 = *mutex_addr
        (emit (a64-cbz-w 12 0))
        (let ((b-try (- *emit-pc* 4)))
          (emit (a64-tbnz 12 30 0))                     ; waiter bit already set?
          (let ((b-wfe (- *emit-pc* 4)))
            (emit (a64-orr-w 12 12 13))
            (emit (a64-stlxr-w 14 12 1))
            (emit (a64-cbnz-w 14 (ash (- lock-loop *emit-pc*) -2)))
            (patch32 b-wfe (a64-tbnz 12 30 (ash (- *emit-pc* b-wfe) -2)))
            (emit (a64-dsb-ish))
            (emit (a64-wfe))
            (emit (a64-b (ash (- lock-loop *emit-pc*) -2)))
            (patch32 b-try (a64-cbz-w 12 (ash (- *emit-pc* b-try) -2)))
            (emit (a64-stlxr-w 14 2 1))                 ; acquire with self_tag (W2)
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
        (emit (a64-stlxr-w 14 31 0))                    ; WZR = 31
        (emit (a64-cbnz-w 14 (ash (- unlk-loop *emit-pc*) -2))))
      (emit (a64-dsb-ish))
      (emit (a64-sev))
      (emit-imm32 0 +res-ok+)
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
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2740000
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
        (when (or (/= (r32 (+ rb +rec-quser-res+)) +res-ok+)
                  (/= (r32 (+ rb +rec-quser-base+)) +shared+)
                  (/= (r32 (+ rb +rec-quser-size+)) #x1000)
                  (/= (r32 (+ rb +rec-quser-perm+)) 3)
                  (/= (r32 (+ rb +rec-qkern-res+)) +res-ok+)
                  (/= (r32 (+ rb +rec-qkern-base+)) +kdata+)
                  (/= (r32 (+ rb +rec-qkern-size+)) #x1000)
                  (/= (r32 (+ rb +rec-qkern-perm+)) 0))
          (setq ok nil))))
    (check "QueryMemory (SVC #0x06) L3 walk: user RW (perm=3) and EL1-only (perm=0) on all 4 cores"
           (list ok (r32 (+ +shared+ +mb-qmem-cnt+)))
           (list t 8)))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-iters+)) +iters+)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))))
    (check "Contended 4-core mutex (SVC #0x1A/#0x1B): crit_cnt=32, crit_sum=80, mutex=0"
           (list ok
                 (r32 (+ +shared+ +mb-crit-cnt+))
                 (r32 (+ +shared+ +mb-crit-sum+))
                 (r32 (+ +shared+ +mb-mutex+))
                 (>= (r32 (+ +shared+ +mb-svc-lock-cnt+)) 16)
                 (>= (r32 (+ +shared+ +mb-svc-unlk-cnt+)) 16))
           (list t 32 80 0 t t)))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (/= (r32 (+ rb +rec-t-mono+)) 1)
          (setq ok nil))))
    (check "CNTPCT_EL0 monotonic tick (t1 > t0) verified in EL0t on all 4 cores"
           ok t))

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
    (format t "nx_coldboot_smp4_horizon_mutex_querymem_tick_slice274: all passed~%")))

(run-test)
