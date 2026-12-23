;;;; coldboot_smp4_horizon_heap_mapmem_procnum_reset_slice292.lisp - Slice 292:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Heap, Alias MapMemory,
;;;;   GetCurrentProcessorNumber, and ClearEvent/ResetSignal SVCs
;;;;   (SVC #0x01 SetHeapSize + SVC #0x05 MapMemory + SVC #0x06 UnmapMemory +
;;;;    SVC #0x10 GetCurrentProcessorNumber + SVC #0x12 ClearEvent +
;;;;    SVC #0x14 ResetSignal + SVC #0x17 CreateEvent + SVC #0x18 WaitSynchronization +
;;;;    SVC #0x19 SignalEvent + SVC #0x07 ExitProcess)
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2920004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR + SGI #7) -> NS EL2h (distinct
;;;;      per-core CNTVOFF_EL2 = (core_id + 1) * #x1000) -> EL1h with Stage-1 4 KiB MMU
;;;;      enabled (+shared+/+tls-base+ AP=01, +kdata+ AP=00, +heap-va+/+alias-va+ unmapped).
;;;;   3) All 4 cores drop to EL0t and call SVC #0x10 GetCurrentProcessorNumber, verifying
;;;;      exact returned core IDs 0..3 without reading MPIDR_EL1 in EL0t.
;;;;   4) Core 0 tests negative unaligned SetHeapSize(#x1234) -> #xE001, then calls
;;;;      SVC #0x01 SetHeapSize(#x2000) -> EL1 maps L3[#x30]/[#x31] (+heap-va+ -> +heap-pa+)
;;;;      + TLBI VAE1IS, returning (0, +heap-va+). Core 0 writes both pages in EL0t.
;;;;   5) Core 0 calls SVC #0x05 MapMemory(dst=#x80034000, src=#x80030000, size=#x1000) ->
;;;;      EL1 mirrors L3[#x30] into L3[#x34] (same PA #x80050000) + TLBI VAE1IS.
;;;;      Core 0 writes #xA11A5920 via alias #x80034000; Cores 1..3 read it back via
;;;;      #x80030000, proving live cross-core shared-PA alias visibility.
;;;;      Core 0 calls SVC #0x06 UnmapMemory -> EL1 clears L3[#x34]=0 + TLBI VAE1IS.
;;;;   6) Core 0 creates Event #x00030001 (SVC #0x17), signals (SVC #0x19), checks immediate
;;;;      WaitSync (SVC #0x18) -> 0, clears (SVC #0x12), checks non-blocking WaitSync -> #xEA01,
;;;;      re-signals (SVC #0x19), resets (SVC #0x14), checks non-blocking WaitSync -> #xEA01,
;;;;      then signals final completion waking Cores 1..3 via SGI #7.
;;;;   7) All 4 cores exit via SVC #0x07 ExitProcess. PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2920000,
;;;;      zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-heap-mapmem-procnum-reset-slice292
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-heap-mapmem-procnum-reset-slice292)

(defvar *s292-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s292-fails*)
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
(defconstant +el1-unexp+     #x80016F00)
(defconstant +sp1-base+      #x80019000)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200

;; Shared Stage-1 4 KiB page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

;; Dynamic heap / alias VAs (initially unmapped in L3 d0) & backing PA
(defconstant +heap-va+       #x80030000) ; L3[#x30], L3[#x31]
(defconstant +heap-l3-idx+   #x30)
(defconstant +alias-va+      #x80034000) ; L3[#x34]
(defconstant +alias-l3-idx+  #x34)
(defconstant +kdata+         #x80040000) ; L3[#x40] AP=00 (EL1-only RW)
(defconstant +heap-pa+       #x80050000) ; 2 x 4 KiB pages: #x80050000, #x80051000

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 / EL0 layout (kept disjoint from +heap-pa+ at #x80050000..#x80051FFF)
(defconstant +vbar-el2+      #x80060000)
(defconstant +el2-unexp+     #x80060A00)
(defconstant +el2-entry+     #x80062000)
(defconstant +sp2-base+      #x80064800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core

;; Control register & GIC constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

(defconstant +sgi-evt-sig+   7)
(defconstant +isenabler0+    #x00000080) ; SGI #7
(defconstant +iprio-r1+      #x20000000) ; ID 7 (SGI #7) = #x20
(defconstant +sgir-sec-7+    #x000E8007) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=7

(defconstant +boot-seed+     #xB2920004)
(defconstant +done-mark+     #xD2920000)
(defconstant +done-magic+    #x4D415000) ; "MAP\0"
(defconstant +res-ok+        #x0000)
(defconstant +res-inv-arg+   #xE001)
(defconstant +res-inv-hdl+   #xE401)
(defconstant +res-timed-out+ #xEA01)

;; Test patterns & handles
(defconstant +evt-handle+    #x00030001)
(defconstant +heap-pat0+     #xCAFE1001)
(defconstant +heap-pat1+     #xCAFE2002)
(defconstant +alias-pat+     #xA11A5920)
(defconstant +heap-size+     #x2000)
(defconstant +heap-bad-size+ #x1234)
(defconstant +page-size+     #x1000)

;; Horizon SVCs
(defconstant +svc-set-heap+   #x01)
(defconstant +svc-map-mem+    #x05)
(defconstant +svc-unmap-mem+  #x06)
(defconstant +svc-exit+       #x07)
(defconstant +svc-procnum+    #x10)
(defconstant +svc-clear-evt+  #x12)
(defconstant +svc-reset-sig+  #x14)
(defconstant +svc-create-evt+ #x17)
(defconstant +svc-wait-sync+  #x18)
(defconstant +svc-signal-evt+ #x19)

;; EL1-only kernel data offsets (+kdata+)
(defconstant +k-heap-mapped+ #x000)
(defconstant +k-evt-handle+  #x010)
(defconstant +k-evt-open+    #x014)
(defconstant +k-evt-sig+     #x018)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el1-tls+        #x030) ; 4 words
(defconstant +mb-cntvoff-exp+    #x040) ; 4 words
(defconstant +mb-procnum-cnt+    #x050) ; scalar (expect 4)
(defconstant +mb-set-heap-cnt+   #x054) ; scalar (expect 2: 1 neg + 1 valid)
(defconstant +mb-map-mem-cnt+    #x058) ; scalar (expect 1)
(defconstant +mb-unmap-mem-cnt+  #x05C) ; scalar (expect 1)
(defconstant +mb-clear-evt-cnt+  #x060) ; scalar (expect 1)
(defconstant +mb-reset-sig-cnt+  #x064) ; scalar (expect 1)
(defconstant +mb-timeout-cnt+    #x068) ; scalar (expect 2)
(defconstant +mb-alias-ready+    #x06C) ; scalar (Core 0 sets 1 after alias write)
(defconstant +mb-alias-readers+  #x070) ; scalar (Cores 1..3 inc after reading #x80030000)
(defconstant +mb-final-done+     #x074) ; scalar (Core 0 sets 1 before final SignalEvent)
(defconstant +mb-svc-done-cnt+   #x078) ; scalar (expect 4)
(defconstant +mb-done-flag+      #x07C) ; scalar (expect 1)
(defconstant +mb-sgi7-cnt+       #x080) ; scalar (expect >= 1)
(defconstant +mb-sgi7-last-iar+  #x084) ; scalar
(defconstant +mb-unexp-cnt+      #x088) ; scalar (expect 0)
(defconstant +mb-unexp-esr+      #x08C) ; scalar (expect 0)
(defconstant +mb-unexp-el+       #x090) ; scalar (expect 0)
(defconstant +mb-heap-pte0+      #x094) ; L3[#x30] low word after SetHeapSize
(defconstant +mb-heap-pte1+      #x098) ; L3[#x31] low word after SetHeapSize
(defconstant +mb-alias-map-pte+  #x09C) ; L3[#x34] low word after MapMemory
(defconstant +mb-alias-unmap-pte+ #x0A0) ; L3[#x34] OR(lo, hi) after UnmapMemory (expect 0)
(defconstant +mb-evt-ready+      #x0A4) ; scalar (Core 0 sets 1 after CreateEvent)

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-core-id+       #x00)
(defconstant +rec-magic+         #x04)
(defconstant +rec-procnum+       #x08)
(defconstant +rec-procnum-ok+    #x0C)
(defconstant +rec-alias-read+    #x10) ; Cores 1..3 readback from #x80030000
;; Core 0 fields:
(defconstant +rec-c0-heap-bad+   #x14)
(defconstant +rec-c0-heap-res+   #x18)
(defconstant +rec-c0-heap-addr+  #x1C)
(defconstant +rec-c0-heap-r0+    #x20)
(defconstant +rec-c0-heap-r1+    #x24)
(defconstant +rec-c0-map-res+    #x28)
(defconstant +rec-c0-unmap-res+  #x2C)
(defconstant +rec-c0-ce-res+     #x30)
(defconstant +rec-c0-ce-hdl+     #x34)
(defconstant +rec-c0-sig1-res+   #x38)
(defconstant +rec-c0-ws1-res+    #x3C)
(defconstant +rec-c0-clr-res+    #x40)
(defconstant +rec-c0-ws2-res+    #x44)
(defconstant +rec-c0-sig2-res+   #x48)
(defconstant +rec-c0-rst-res+    #x4C)
(defconstant +rec-c0-ws3-res+    #x50)
(defconstant +rec-c0-sig3-res+   #x54)
;; Cores 1..3 fields:
(defconstant +rec-w-ws-res+      #x14)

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
(defun a64-tlbi-vae1is (rt)       (logior #xD5088320 (logand rt 31)))
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-sub-x (rd rn rm)       (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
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
(defvar *s292-emit-pc* 0)
(defun emit-at (addr) (setq *s292-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s292-emit-pc* insn)
  (incf *s292-emit-pc* 4))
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
  (let ((loop *s292-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s292-emit-pc*) -2)))))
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
  ;; User RW pages in d0: +shared+ and +tls-base+ (+kdata+ at #x40 stays EL1-only AP=00!)
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
  ;; Dynamic heap (#x80030000, #x80031000) and alias (#x80034000) start unmapped!
  (w64 (+ +pt-l3-d0+ (* #x30 8)) 0)
  (w64 (+ +pt-l3-d0+ (* #x31 8)) 0)
  (w64 (+ +pt-l3-d0+ (* #x34 8)) 0))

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

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + SGI #7 + release Cores 1..3 -> NS EL2h)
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
  (let ((b-sec *s292-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s292-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #7 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = SGI #7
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

;; Stage 3: 4-Core EL0t Program (NO MPIDR_EL1 read in EL0t!)
;; Uses X19..X23 ONLY (X25..X28 reserved for IRQ handler).
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  ;; 1) All 4 cores call SVC #0x10 GetCurrentProcessorNumber
  (emit (a64-svc +svc-procnum+))
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id from SVC #0x10
  ;; Verify against TPIDRRO_EL0 (programmed by EL1 as +tls-base+ + core_id * #x200)
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit-imm32 10 +tls-base+)
  (emit (a64-sub-x 9 9 10))
  (emit (a64-lsr-x-imm 9 9 9))                          ; W9 = expected core_id (0..3)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]
  (emit (a64-strw 19 21 +rec-procnum+))
  (emit (a64-cmp-w 19 9))
  (let ((b-bad *s292-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-procnum-ok+))
    (patch32 b-bad (a64-b-ne (ash (- *s292-emit-pc* b-bad) -2))))

  ;; Split Core 0 vs Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s292-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: SetHeapSize, MapMemory/UnmapMemory, Event Clear/Reset
    ;; ------------------------------------------------------------
    ;; 2a) Negative unaligned SetHeapSize(#x1234) -> #xE001
    (emit-imm32 0 +heap-bad-size+)
    (emit (a64-svc +svc-set-heap+))
    (emit (a64-strw 0 21 +rec-c0-heap-bad+))

    ;; 2b) Valid SetHeapSize(#x2000) -> (0, #x80030000)
    (emit-imm32 0 +heap-size+)
    (emit (a64-svc +svc-set-heap+))
    (emit (a64-strw 0 21 +rec-c0-heap-res+))
    (emit (a64-strw 1 21 +rec-c0-heap-addr+))

    ;; Write and read back both heap pages in EL0t
    (emit-imm32 9 +heap-va+)
    (emit-imm32 10 +heap-pat0+)
    (emit (a64-strw 10 9 0))
    (emit-imm32 10 +heap-pat1+)
    (emit (a64-strw 10 9 #x1000))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-c0-heap-r0+))
    (emit (a64-ldrw 10 9 #x1000))
    (emit (a64-strw 10 21 +rec-c0-heap-r1+))

    ;; 3a) MapMemory(dst=#x80034000, src=#x80030000, size=#x1000) -> 0
    (emit-imm32 0 +alias-va+)
    (emit-imm32 1 +heap-va+)
    (emit-imm32 2 +page-size+)
    (emit (a64-svc +svc-map-mem+))
    (emit (a64-strw 0 21 +rec-c0-map-res+))

    ;; Write new pattern via alias #x80034000 and publish +mb-alias-ready+ = 1
    (emit-imm32 9 +alias-va+)
    (emit-imm32 10 +alias-pat+)
    (emit (a64-strw 10 9 0))
    (emit (a64-dsb-ish))
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-alias-ready+))
    (emit (a64-dsb-ish))

    ;; Wait until all 3 secondary cores have read #x80030000
    (let ((wait-rd *s292-emit-pc*))
      (emit (a64-ldrw 10 20 +mb-alias-readers+))
      (emit (a64-cmp-w-imm 10 3))
      (emit (a64-b-ne (ash (- wait-rd *s292-emit-pc*) -2))))

    ;; 3b) UnmapMemory(dst=#x80034000, src=#x80030000, size=#x1000) -> 0
    (emit-imm32 0 +alias-va+)
    (emit-imm32 1 +heap-va+)
    (emit-imm32 2 +page-size+)
    (emit (a64-svc +svc-unmap-mem+))
    (emit (a64-strw 0 21 +rec-c0-unmap-res+))

    ;; 4) CreateEvent #x00030001 + Signal + WaitSync + ClearEvent + ResetSignal
    (emit (a64-svc +svc-create-evt+))
    (emit (a64-strw 0 21 +rec-c0-ce-res+))
    (emit (a64-strw 1 21 +rec-c0-ce-hdl+))
    (emit (a64-add-x-imm 23 1 0))                       ; X23 = event handle (#x00030001)
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-evt-ready+))
    (emit (a64-dsb-ish))

    ;; Signal #1 -> immediate WaitSync (timeout=0) -> 0
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-signal-evt+))
    (emit (a64-strw 0 21 +rec-c0-sig1-res+))

    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 0)                                    ; timeout=0 (non-blocking)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-c0-ws1-res+))

    ;; ClearEvent -> non-blocking WaitSync (timeout=0) -> #xEA01
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-clear-evt+))
    (emit (a64-strw 0 21 +rec-c0-clr-res+))

    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 0)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-c0-ws2-res+))

    ;; Re-signal #2 -> ResetSignal -> non-blocking WaitSync (timeout=0) -> #xEA01
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-signal-evt+))
    (emit (a64-strw 0 21 +rec-c0-sig2-res+))

    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-reset-sig+))
    (emit (a64-strw 0 21 +rec-c0-rst-res+))

    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 0)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-c0-ws3-res+))

    ;; Signal final completion (wakes Cores 1..3 via SGI #7)
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-final-done+))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-signal-evt+))
    (emit (a64-strw 0 21 +rec-c0-sig3-res+))

    ;; Core 0 record & exit
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-magic+))
    (emit (a64-strw 19 21 +rec-core-id+))
    (emit (a64-dsb-ish))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORES 1..3: Wait alias ready, read #x80030000, wait SGI #7
    ;; ------------------------------------------------------------
    (patch32 b-sec (a64-b-ne (ash (- *s292-emit-pc* b-sec) -2))))

  ;; Wait for Core 0 to finish writing alias #x80034000
  (let ((wait-al *s292-emit-pc*))
    (emit (a64-ldrw 10 20 +mb-alias-ready+))
    (emit (a64-cbz-w 10 (ash (- wait-al *s292-emit-pc*) -2))))
  ;; Read back via #x80030000 (shared PA with alias #x80034000)
  (emit-imm32 9 +heap-va+)
  (emit (a64-ldrw 10 9 0))
  (emit (a64-strw 10 21 +rec-alias-read+))
  (emit (a64-dsb-ish))
  (emit-imm32 11 (+ +shared+ +mb-alias-readers+))
  (emit-atomic-inc 11 12 13)

  ;; Wait for Event #x00030001 to be created before blocking WaitSync
  (let ((wait-ev *s292-emit-pc*))
    (emit (a64-ldrw 10 20 +mb-evt-ready+))
    (emit (a64-cbz-w 10 (ash (- wait-ev *s292-emit-pc*) -2))))

  ;; Blocking WaitSync (timeout=1 -> wait for final_done & SGI #7)
  (emit-imm32 0 +evt-handle+)
  (emit-imm32 1 1)
  (emit (a64-svc +svc-wait-sync+))
  (emit (a64-strw 0 21 +rec-w-ws-res+))

  ;; Record magic & core_id, then ExitProcess
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-dsb-ish))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel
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
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1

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

  ;; NS GICv2 per-core interface + SGI #7 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #7 = #x20

  ;; Per-core TPIDRRO_EL0 & SP_EL0
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))

  ;; Drop EL1h -> EL0t (all 4 cores)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t, DAIF unmasked
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))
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
  ;; Uses X25..X28 ONLY so EL0t / EL1 SVC registers are untouched!
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-spx+)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID

  ;; SGI #7 (Event signal wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-evt-sig+))
  (let ((b-not7 *s292-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s292-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s292-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 only; preserves EL0t X19..X23 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *s292-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s292-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))                      ; MPIDR_EL1
      (emit (a64-and-w-3 0 0))                          ; core_id = 0..3
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s292-emit-pc* b-next) -2))))

    ;; SVC #0x01: SetHeapSize(size=W0) -> X0=res, X1=heap_addr
    (emit (a64-cmp-w-imm 15 +svc-set-heap+))
    (let ((b-next *s292-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-set-heap-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Require size == #x2000 (page-aligned 2 pages)
      (emit-imm32 12 +heap-size+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s292-emit-pc*)) (emit 0)
        ;; Map L3[#x30] = +heap-pa+ | +pte-el0-rw+
        ;; Map L3[#x31] = (+heap-pa+ + #x1000) | +pte-el0-rw+
        (emit-imm32 10 (+ +pt-l3-d0+ (* +heap-l3-idx+ 8)))
        (emit-imm32 11 (logior +heap-pa+ +pte-el0-rw+))
        (emit (a64-strw 11 10 0))
        (emit-imm32 12 0)
        (emit (a64-strw 12 10 4))
        (emit-imm32 13 (+ +shared+ +mb-heap-pte0+))
        (emit (a64-strw 11 13 0))
        (emit-imm32 11 (logior (+ +heap-pa+ +page-size+) +pte-el0-rw+))
        (emit (a64-strw 11 10 8))
        (emit (a64-strw 12 10 12))
        (emit-imm32 13 (+ +shared+ +mb-heap-pte1+))
        (emit (a64-strw 11 13 0))
        ;; DSB ISH + TLBI VAE1IS + DSB ISH + ISB
        (emit (a64-dsb-ish))
        (emit-imm32 11 (ash +heap-va+ -12))
        (emit (a64-tlbi-vae1is 11))
        (emit-imm32 11 (ash (+ +heap-va+ +page-size+) -12))
        (emit (a64-tlbi-vae1is 11))
        (emit (a64-dsb-ish))
        (emit (a64-isb))
        (emit-imm32 10 +kdata+)
        (emit-imm32 11 1)
        (emit (a64-strw 11 10 +k-heap-mapped+))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +heap-va+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s292-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-arg+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s292-emit-pc* b-next) -2))))

    ;; SVC #0x05: MapMemory(dst=W0, src=W1, size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-map-mem+))
    (let ((b-next *s292-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-map-mem-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +alias-va+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s292-emit-pc*)) (emit 0)
        (emit-imm32 12 +heap-va+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s292-emit-pc*)) (emit 0)
          (emit-imm32 12 +page-size+)
          (emit (a64-cmp-w 2 12))
          (let ((b-bad3 *s292-emit-pc*)) (emit 0)
            ;; Mirror L3[#x30] PTE directly into L3[#x34] (same physical page +heap-pa+)
            (emit-imm32 10 (+ +pt-l3-d0+ (* +heap-l3-idx+ 8)))
            (emit (a64-ldrw 11 10 0))
            (emit (a64-ldrw 12 10 4))
            (emit-imm32 10 (+ +pt-l3-d0+ (* +alias-l3-idx+ 8)))
            (emit (a64-strw 11 10 0))
            (emit (a64-strw 12 10 4))
            (emit-imm32 13 (+ +shared+ +mb-alias-map-pte+))
            (emit (a64-strw 11 13 0))
            ;; DSB ISH + TLBI VAE1IS(#x80034) + DSB ISH + ISB
            (emit (a64-dsb-ish))
            (emit-imm32 11 (ash +alias-va+ -12))
            (emit (a64-tlbi-vae1is 11))
            (emit (a64-dsb-ish))
            (emit (a64-isb))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-bad1 (a64-b-ne (ash (- *s292-emit-pc* b-bad1) -2)))
            (patch32 b-bad2 (a64-b-ne (ash (- *s292-emit-pc* b-bad2) -2)))
            (patch32 b-bad3 (a64-b-ne (ash (- *s292-emit-pc* b-bad3) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s292-emit-pc* b-next) -2))))

    ;; SVC #0x06: UnmapMemory(dst=W0, src=W1, size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-mem+))
    (let ((b-next *s292-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-unmap-mem-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +alias-va+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s292-emit-pc*)) (emit 0)
        (emit-imm32 12 +heap-va+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s292-emit-pc*)) (emit 0)
          (emit-imm32 12 +page-size+)
          (emit (a64-cmp-w 2 12))
          (let ((b-bad3 *s292-emit-pc*)) (emit 0)
            ;; Clear L3[#x34] = 0
            (emit-imm32 10 (+ +pt-l3-d0+ (* +alias-l3-idx+ 8)))
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 0))
            (emit (a64-strw 11 10 4))
            ;; DSB ISH + TLBI VAE1IS(#x80034) + DSB ISH + ISB
            (emit (a64-dsb-ish))
            (emit-imm32 11 (ash +alias-va+ -12))
            (emit (a64-tlbi-vae1is 11))
            (emit (a64-dsb-ish))
            (emit (a64-isb))
            ;; Verify unmapped PTE == 0 in kernel check
            (emit (a64-ldrw 11 10 0))
            (emit (a64-ldrw 12 10 4))
            (emit (a64-orr-x 11 11 12))
            (emit-imm32 13 (+ +shared+ +mb-alias-unmap-pte+))
            (emit (a64-strw 11 13 0))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-bad1 (a64-b-ne (ash (- *s292-emit-pc* b-bad1) -2)))
            (patch32 b-bad2 (a64-b-ne (ash (- *s292-emit-pc* b-bad2) -2)))
            (patch32 b-bad3 (a64-b-ne (ash (- *s292-emit-pc* b-bad3) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s292-emit-pc* b-next) -2))))

    ;; SVC #0x17: CreateEvent() -> X0=res, X1=+evt-handle+
    (emit (a64-cmp-w-imm 15 +svc-create-evt+))
    (let ((b-next *s292-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit-imm32 11 +evt-handle+)
      (emit (a64-strw 11 10 +k-evt-handle+))
      (emit-imm32 11 1)
      (emit (a64-strw 11 10 +k-evt-open+))
      (emit-imm32 11 0)
      (emit (a64-strw 11 10 +k-evt-sig+))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit-imm32 1 +evt-handle+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s292-emit-pc* b-next) -2))))

    ;; SVC #0x19: SignalEvent(handle=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-signal-evt+))
    (let ((b-next *s292-emit-pc*)) (emit 0)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s292-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit-imm32 11 1)
        (emit (a64-strw 11 10 +k-evt-sig+))
        (emit (a64-dsb-ish))
        ;; Broadcast SGI #7 to Cores 1..3
        (emit-imm32 11 +gicd+)
        (emit-imm32 12 +sgir-sec-7+)
        (emit (a64-strw 12 11 #xF00))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s292-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s292-emit-pc* b-next) -2))))

    ;; SVC #0x12: ClearEvent(handle=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-clear-evt+))
    (let ((b-next *s292-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-clear-evt-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s292-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit-imm32 11 0)
        (emit (a64-strw 11 10 +k-evt-sig+))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s292-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s292-emit-pc* b-next) -2))))

    ;; SVC #0x14: ResetSignal(handle=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-reset-sig+))
    (let ((b-next *s292-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-reset-sig-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s292-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit-imm32 11 0)
        (emit (a64-strw 11 10 +k-evt-sig+))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s292-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s292-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(handle=W0, timeout=W1) -> X0=res, X1=idx
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s292-emit-pc*)) (emit 0)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s292-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        ;; Non-blocking check when timeout == 0
        (emit (a64-cbnz-w 1 0))
        (let ((b-block (- *s292-emit-pc* 4)))
          (emit (a64-ldrw 12 10 +k-evt-sig+))
          (emit (a64-cbz-w 12 0))
          (let ((b-to (- *s292-emit-pc* 4)))
            (emit-imm32 0 +res-ok+)
            (emit-imm32 1 0)
            (emit (a64-eret))
            (patch32 b-to (a64-cbz-w 12 (ash (- *s292-emit-pc* b-to) -2)))
            (emit-imm32 11 (+ +shared+ +mb-timeout-cnt+))
            (emit-atomic-inc 11 12 13)
            (emit-imm32 0 +res-timed-out+)
            (emit-imm32 1 0)
            (emit (a64-eret)))
          ;; Blocking wait (Cores 1..3 wait for both evt.signaled and final_done via SGI #7)
          (patch32 b-block (a64-cbnz-w 1 (ash (- *s292-emit-pc* b-block) -2))))
        (emit (a64-mrs 3 0 4 0 1 17))                   ; save ELR_EL1
        (emit (a64-mrs 3 0 4 0 0 18))                   ; save SPSR_EL1
        (emit (a64-daifclr-irq))
        (emit-imm32 11 +shared+)
        (let ((wait-sig *s292-emit-pc*))
          (emit (a64-ldrw 12 11 +mb-final-done+))
          (emit (a64-cbz-w 12 0))
          (let ((b-sleep1 (- *s292-emit-pc* 4)))
            (emit (a64-ldrw 12 10 +k-evt-sig+))
            (emit (a64-cbnz-w 12 0))
            (let ((b-woke (- *s292-emit-pc* 4)))
              (patch32 b-sleep1 (a64-cbz-w 12 (ash (- *s292-emit-pc* b-sleep1) -2)))
              (emit (a64-wfi))
              (emit (a64-b (ash (- wait-sig *s292-emit-pc*) -2)))
              (patch32 b-woke (a64-cbnz-w 12 (ash (- *s292-emit-pc* b-woke) -2))))))
        (emit (a64-daifset-irq))
        (emit (a64-msr 3 0 4 0 1 17))                   ; restore ELR_EL1
        (emit (a64-msr 3 0 4 0 0 18))                   ; restore SPSR_EL1
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s292-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s292-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s292-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s292-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2920000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s292-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128) (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 2048) (w32 (+ +heap-pa+ (* i 4)) 0))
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

  (let ((rb0 +res-base+)
        (rb1 (+ +res-base+ #x100))
        (rb2 (+ +res-base+ #x200))
        (rb3 (+ +res-base+ #x300)))
    (check "All 4 cores GetCurrentProcessorNumber (SVC #0x10) and cross-core SetHeapSize/MapMemory/UnmapMemory (SVC #0x01/#0x05/#0x06)"
           (list (r32 (+ rb0 +rec-procnum+)) (r32 (+ rb1 +rec-procnum+))
                 (r32 (+ rb2 +rec-procnum+)) (r32 (+ rb3 +rec-procnum+))
                 (r32 (+ rb0 +rec-procnum-ok+)) (r32 (+ rb1 +rec-procnum-ok+))
                 (r32 (+ rb2 +rec-procnum-ok+)) (r32 (+ rb3 +rec-procnum-ok+))
                 (r32 (+ rb0 +rec-c0-heap-bad+))
                 (r32 (+ rb0 +rec-c0-heap-res+))
                 (r32 (+ rb0 +rec-c0-heap-addr+))
                 (r32 (+ rb0 +rec-c0-heap-r0+))
                 (r32 (+ rb0 +rec-c0-heap-r1+))
                 (r32 (+ rb0 +rec-c0-map-res+))
                 (r32 (+ rb1 +rec-alias-read+))
                 (r32 (+ rb2 +rec-alias-read+))
                 (r32 (+ rb3 +rec-alias-read+))
                 (r32 (+ rb0 +rec-c0-unmap-res+))
                 (r32 (+ +shared+ +mb-heap-pte0+))
                 (r32 (+ +shared+ +mb-heap-pte1+))
                 (r32 (+ +shared+ +mb-alias-map-pte+))
                 (r32 (+ +shared+ +mb-alias-unmap-pte+))
                 (r32 (+ +shared+ +mb-procnum-cnt+))
                 (r32 (+ +shared+ +mb-set-heap-cnt+))
                 (r32 (+ +shared+ +mb-map-mem-cnt+))
                 (r32 (+ +shared+ +mb-unmap-mem-cnt+)))
           (list 0 1 2 3
                 1 1 1 1
                 +res-inv-arg+
                 +res-ok+ +heap-va+
                 +heap-pat0+ +heap-pat1+
                 +res-ok+
                 +alias-pat+ +alias-pat+ +alias-pat+
                 +res-ok+
                 (logior +heap-pa+ +pte-el0-rw+)
                 (logior (+ +heap-pa+ +page-size+) +pte-el0-rw+)
                 (logior +heap-pa+ +pte-el0-rw+)
                 0
                 4 2 1 1))

    (check "Event lifecycle: CreateEvent/SignalEvent/WaitSync/ClearEvent/ResetSignal (SVC #0x17/#0x19/#0x18/#0x12/#0x14), ResultTimedOut, SGI #7"
           (list (r32 (+ rb0 +rec-c0-ce-res+)) (r32 (+ rb0 +rec-c0-ce-hdl+))
                 (r32 (+ rb0 +rec-c0-sig1-res+)) (r32 (+ rb0 +rec-c0-ws1-res+))
                 (r32 (+ rb0 +rec-c0-clr-res+)) (r32 (+ rb0 +rec-c0-ws2-res+))
                 (r32 (+ rb0 +rec-c0-sig2-res+)) (r32 (+ rb0 +rec-c0-rst-res+))
                 (r32 (+ rb0 +rec-c0-ws3-res+)) (r32 (+ rb0 +rec-c0-sig3-res+))
                 (r32 (+ rb1 +rec-w-ws-res+)) (r32 (+ rb2 +rec-w-ws-res+)) (r32 (+ rb3 +rec-w-ws-res+))
                 (r32 (+ rb0 +rec-magic+)) (r32 (+ rb1 +rec-magic+))
                 (r32 (+ rb2 +rec-magic+)) (r32 (+ rb3 +rec-magic+))
                 (r32 (+ rb0 +rec-core-id+)) (r32 (+ rb1 +rec-core-id+))
                 (r32 (+ rb2 +rec-core-id+)) (r32 (+ rb3 +rec-core-id+))
                 (r32 (+ +shared+ +mb-clear-evt-cnt+))
                 (r32 (+ +shared+ +mb-reset-sig-cnt+))
                 (r32 (+ +shared+ +mb-timeout-cnt+))
                 (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1))
           (list +res-ok+ +evt-handle+
                 +res-ok+ +res-ok+
                 +res-ok+ +res-timed-out+
                 +res-ok+ +res-ok+
                 +res-timed-out+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +done-magic+ (logior +done-magic+ 1)
                 (logior +done-magic+ 2) (logior +done-magic+ 3)
                 0 1 2 3
                 1 1 2 t)))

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

  (when (zerop *s292-fails*)
    (format t "nx_coldboot_smp4_horizon_heap_mapmem_procnum_reset_slice292: all passed~%")))

(run-test)
