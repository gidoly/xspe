;;;; coldboot_smp4_horizon_physmem_shm_getinfo_slice294.lisp - Slice 294:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Physical Memory, Shared Memory,
;;;;   GetInfo Address-Space Queries, and System Tick SVCs
;;;;   (SVC #0x29 GetInfo + SVC #0x2B MapPhysicalMemory + SVC #0x2C UnmapPhysicalMemory +
;;;;    SVC #0x13 MapSharedMemory + SVC #0x14 UnmapSharedMemory + SVC #0x1E GetSystemTick +
;;;;    SVC #0x17 CreateEvent + SVC #0x18 WaitSynchronization + SVC #0x19 SignalEvent +
;;;;    SVC #0x10 GetCurrentProcessorNumber + SVC #0x07 ExitProcess)
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2940004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR + SGI #7) -> NS EL2h (distinct
;;;;      per-core CNTVOFF_EL2 = (core_id + 1) * #x1000) -> EL1h with Stage-1 4 KiB MMU
;;;;      enabled (+shared+/+tls-base+ AP=01, +kdata+ AP=00, phys/shm VAs unmapped).
;;;;   3) Core 0 queries SVC #0x29 GetInfo IDs: 2 (AliasRegionAddress), 3 (AliasRegionSize),
;;;;      4 (HeapRegionAddress), 5 (HeapRegionSize), 6 (TotalMemorySize = #x100000000),
;;;;      11 (RandomEntropy = #x5EED0294), and negative ID 99 -> #xE001 (getinfo_cnt = 7).
;;;;   4) Core 0 tests negative unaligned MapPhysicalMemory(#x80035001, #x2000) -> #xE001,
;;;;      then calls SVC #0x2B MapPhysicalMemory(#x80035000, #x2000) -> EL1 maps L3[#x35]/[#x36]
;;;;      to PA #x80052000/#x80053000 + TLBI VAE1IS. Core 0 writes #x294A0001 / #x294B0002;
;;;;      Cores 1..3 verify both words across both pages; Core 0 calls SVC #0x2C
;;;;      UnmapPhysicalMemory -> EL1 clears L3[#x35]/[#x36] to 0 + TLBI VAE1IS.
;;;;   5) Core 0 calls SVC #0x13 MapSharedMemory(handle=#x00060001, addr=#x80038000,
;;;;      size=#x2000, perm=RW=3) -> EL1 maps L3[#x38]/[#x39] to PA #x80054000/#x80055000
;;;;      + TLBI VAE1IS (also supports RO=1 with AP=11). Core 0 writes #x5A5A2940 / #x5A5A2941,
;;;;      wakes Cores 1..3 via Event + SGI #7. Cores 1..3 verify both pages and monotonic
;;;;      SVC #0x1E / CNTVCT_EL0 ticks. Core 0 unmaps via SVC #0x14 UnmapSharedMemory ->
;;;;      EL1 clears L3[#x38]/[#x39] to 0 + TLBI VAE1IS.
;;;;   6) All 4 cores exit via SVC #0x07 ExitProcess. PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2940000,
;;;;      all unmapped L3 PTEs == 0, zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-physmem-shm-getinfo-slice294
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-physmem-shm-getinfo-slice294)

(defvar *s294-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s294-fails*)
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

;; Dynamic physical memory / shared memory VAs (initially unmapped) & backing PAs
(defconstant +phys-va+       #x80035000) ; L3[#x35], L3[#x36]
(defconstant +phys-bad-va+   #x80035001) ; unaligned negative test
(defconstant +phys-l3-idx+   #x35)
(defconstant +shm-va+        #x80038000) ; L3[#x38], L3[#x39]
(defconstant +shm-l3-idx+    #x38)
(defconstant +kdata+         #x80040000) ; L3[#x40] AP=00 (EL1-only RW)
(defconstant +phys-pa+       #x80052000) ; 2 x 4 KiB pages: #x80052000, #x80053000
(defconstant +shm-pa+        #x80054000) ; 2 x 4 KiB pages: #x80054000, #x80055000

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ro+    #x7C3)      ; Normal WB, AP=11 (EL1/EL0 RO)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 / EL0 layout (kept disjoint from PA #x80050000..#x80057FFF)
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

(defconstant +boot-seed+     #xB2940004)
(defconstant +done-mark+     #xD2940000)
(defconstant +done-magic+    #x50485900) ; "PHY\0"
(defconstant +res-ok+        #x0000)
(defconstant +res-inv-arg+   #xE001)
(defconstant +res-inv-hdl+   #xE401)
(defconstant +res-timed-out+ #xEA01)

;; GetInfo expected values
(defconstant +gi-alias-addr+ 2)
(defconstant +gi-alias-size+ 3)
(defconstant +gi-heap-addr+  4)
(defconstant +gi-heap-size+  5)
(defconstant +gi-total-mem+  6)
(defconstant +gi-rand-ent+   11)
(defconstant +gi-bad-id+     99)

(defconstant +alias-region-addr+ #x80030000)
(defconstant +alias-region-size+ #x00010000)
(defconstant +heap-region-addr+  #x80030000)
(defconstant +heap-region-size+  #x00008000)
(defconstant +total-mem-size+    #x100000000)
(defconstant +rand-entropy+      #x5EED0294)

;; Test patterns & handles
(defconstant +evt-handle+    #x00030001)
(defconstant +shm-handle+    #x00060001)
(defconstant +phys-pat0+     #x294A0001)
(defconstant +phys-pat1+     #x294B0002)
(defconstant +shm-pat0+      #x5A5A2940)
(defconstant +shm-pat1+      #x5A5A2941)
(defconstant +phys-size+     #x2000)
(defconstant +shm-size+      #x2000)
(defconstant +page-size+     #x1000)
(defconstant +perm-ro+       1)
(defconstant +perm-rw+       3)

;; Horizon SVCs
(defconstant +svc-exit+       #x07)
(defconstant +svc-procnum+    #x10)
(defconstant +svc-map-shm+    #x13)
(defconstant +svc-unmap-shm+  #x14)
(defconstant +svc-create-evt+ #x17)
(defconstant +svc-wait-sync+  #x18)
(defconstant +svc-signal-evt+ #x19)
(defconstant +svc-get-tick+   #x1E)
(defconstant +svc-get-info+   #x29)
(defconstant +svc-map-phys+   #x2B)
(defconstant +svc-unmap-phys+ #x2C)

;; EL1-only kernel data offsets (+kdata+)
(defconstant +k-phys-mapped+ #x000)
(defconstant +k-shm-mapped+  #x004)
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
(defconstant +mb-getinfo-cnt+    #x054) ; scalar (expect 7)
(defconstant +mb-map-phys-cnt+   #x058) ; scalar (expect 2: 1 neg + 1 valid)
(defconstant +mb-unmap-phys-cnt+ #x05C) ; scalar (expect 1)
(defconstant +mb-map-shm-cnt+    #x060) ; scalar (expect 1)
(defconstant +mb-unmap-shm-cnt+  #x064) ; scalar (expect 1)
(defconstant +mb-tick-cnt+       #x068) ; scalar (expect >= 4)
(defconstant +mb-phys-ready+     #x06C) ; scalar (Core 0 sets 1 after phys writes)
(defconstant +mb-phys-readers+   #x070) ; scalar (Cores 1..3 inc after reading phys pages)
(defconstant +mb-shm-ready+      #x074) ; scalar (Core 0 sets 1 before SignalEvent)
(defconstant +mb-shm-readers+    #x078) ; scalar (Cores 1..3 inc after reading shm pages)
(defconstant +mb-evt-ready+      #x07C) ; scalar (Core 0 sets 1 after CreateEvent)
(defconstant +mb-svc-done-cnt+   #x080) ; scalar (expect 4)
(defconstant +mb-done-flag+      #x084) ; scalar (expect 1)
(defconstant +mb-sgi7-cnt+       #x088) ; scalar (expect >= 1)
(defconstant +mb-sgi7-last-iar+  #x08C) ; scalar
(defconstant +mb-unexp-cnt+      #x090) ; scalar (expect 0)
(defconstant +mb-unexp-esr+      #x094) ; scalar (expect 0)
(defconstant +mb-unexp-el+       #x098) ; scalar (expect 0)
(defconstant +mb-phys-pte0+      #x09C) ; L3[#x35] low word after MapPhysicalMemory
(defconstant +mb-phys-pte1+      #x0A0) ; L3[#x36] low word after MapPhysicalMemory
(defconstant +mb-phys-unmap-or+  #x0A4) ; OR of L3[#x35]/[#x36] after UnmapPhysicalMemory (0)
(defconstant +mb-shm-pte0+       #x0A8) ; L3[#x38] low word after MapSharedMemory
(defconstant +mb-shm-pte1+       #x0AC) ; L3[#x39] low word after MapSharedMemory
(defconstant +mb-shm-unmap-or+   #x0B0) ; OR of L3[#x38]/[#x39] after UnmapSharedMemory (0)

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-core-id+        #x00)
(defconstant +rec-magic+          #x04)
(defconstant +rec-procnum+        #x08)
(defconstant +rec-procnum-ok+     #x0C)
(defconstant +rec-phys-r0+        #x10)
(defconstant +rec-phys-r1+        #x14)
(defconstant +rec-shm-r0+         #x18)
(defconstant +rec-shm-r1+         #x1C)
(defconstant +rec-tick-mono+      #x20)
;; Core 0 fields:
(defconstant +rec-c0-gi2-res+     #x24)
(defconstant +rec-c0-gi2-val+     #x28)
(defconstant +rec-c0-gi3-res+     #x2C)
(defconstant +rec-c0-gi3-val+     #x30)
(defconstant +rec-c0-gi4-res+     #x34)
(defconstant +rec-c0-gi4-val+     #x38)
(defconstant +rec-c0-gi5-res+     #x3C)
(defconstant +rec-c0-gi5-val+     #x40)
(defconstant +rec-c0-gi6-res+     #x44)
(defconstant +rec-c0-gi6-lo+      #x48)
(defconstant +rec-c0-gi6-hi+      #x4C)
(defconstant +rec-c0-gi11-res+    #x50)
(defconstant +rec-c0-gi11-val+    #x54)
(defconstant +rec-c0-gi99-res+    #x58)
(defconstant +rec-c0-gi99-val+    #x5C)
(defconstant +rec-c0-phys-bad+    #x60)
(defconstant +rec-c0-phys-map+    #x64)
(defconstant +rec-c0-phys-unmap+  #x68)
(defconstant +rec-c0-shm-map+     #x6C)
(defconstant +rec-c0-shm-unmap+   #x70)
(defconstant +rec-c0-ce-res+      #x74)
(defconstant +rec-c0-ce-hdl+      #x78)
(defconstant +rec-c0-sig-res+     #x7C)
;; Cores 1..3 fields:
(defconstant +rec-w-ws-res+       #x24)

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
(defun a64-nop ()                 #xD503201F)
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
(defun a64-b-cc (off-words)       (logior #x54000003 (ash (logand off-words #x7FFFF) 5)))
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
(defvar *s294-emit-pc* 0)
(defun emit-at (addr) (setq *s294-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s294-emit-pc* insn)
  (incf *s294-emit-pc* 4))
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
  (let ((loop *s294-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s294-emit-pc*) -2)))))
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
  ;; Dynamic physical memory (#x80035000..#x80036FFF) and shared memory (#x80038000..#x80039FFF) start unmapped!
  (w64 (+ +pt-l3-d0+ (* #x35 8)) 0)
  (w64 (+ +pt-l3-d0+ (* #x36 8)) 0)
  (w64 (+ +pt-l3-d0+ (* #x38 8)) 0)
  (w64 (+ +pt-l3-d0+ (* #x39 8)) 0))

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
  (let ((b-sec *s294-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s294-emit-pc* b-sec) -2))))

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

;; Helper to emit a GetInfo SVC call from Core 0 EL0t
(defun emit-getinfo-call (id res-off val-off)
  (emit-imm32 0 id)
  (emit-imm32 1 0)
  (emit-imm32 2 0)
  (emit (a64-svc +svc-get-info+))
  (emit (a64-strw 0 21 res-off))
  (emit (a64-strw 1 21 val-off)))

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
  (let ((b-bad *s294-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-procnum-ok+))
    (patch32 b-bad (a64-b-ne (ash (- *s294-emit-pc* b-bad) -2))))

  ;; Split Core 0 vs Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s294-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: GetInfo, Map/UnmapPhysicalMemory, Map/UnmapSharedMemory
    ;; ------------------------------------------------------------
    ;; 2) SVC #0x29 GetInfo queries (IDs 2, 3, 4, 5, 6, 11, and negative 99)
    (emit-getinfo-call +gi-alias-addr+ +rec-c0-gi2-res+ +rec-c0-gi2-val+)
    (emit-getinfo-call +gi-alias-size+ +rec-c0-gi3-res+ +rec-c0-gi3-val+)
    (emit-getinfo-call +gi-heap-addr+  +rec-c0-gi4-res+ +rec-c0-gi4-val+)
    (emit-getinfo-call +gi-heap-size+  +rec-c0-gi5-res+ +rec-c0-gi5-val+)
    ;; ID 6: 64-bit TotalMemorySize (#x100000000) -> store lo and hi words
    (emit-imm32 0 +gi-total-mem+)
    (emit-imm32 1 0)
    (emit-imm32 2 0)
    (emit (a64-svc +svc-get-info+))
    (emit (a64-strw 0 21 +rec-c0-gi6-res+))
    (emit (a64-strw 1 21 +rec-c0-gi6-lo+))
    (emit (a64-lsr-x-imm 10 1 32))
    (emit (a64-strw 10 21 +rec-c0-gi6-hi+))
    (emit-getinfo-call +gi-rand-ent+ +rec-c0-gi11-res+ +rec-c0-gi11-val+)
    (emit-getinfo-call +gi-bad-id+   +rec-c0-gi99-res+ +rec-c0-gi99-val+)

    ;; 3a) Negative unaligned MapPhysicalMemory(#x80035001, #x2000) -> #xE001
    (emit-imm32 0 +phys-bad-va+)
    (emit-imm32 1 +phys-size+)
    (emit (a64-svc +svc-map-phys+))
    (emit (a64-strw 0 21 +rec-c0-phys-bad+))

    ;; 3b) Valid MapPhysicalMemory(#x80035000, #x2000) -> 0
    (emit-imm32 0 +phys-va+)
    (emit-imm32 1 +phys-size+)
    (emit (a64-svc +svc-map-phys+))
    (emit (a64-strw 0 21 +rec-c0-phys-map+))

    ;; Write both physical pages in EL0t and read back
    (emit-imm32 9 +phys-va+)
    (emit-imm32 10 +phys-pat0+)
    (emit (a64-strw 10 9 0))
    (emit-imm32 10 +phys-pat1+)
    (emit (a64-strw 10 9 #x1000))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-phys-r0+))
    (emit (a64-ldrw 10 9 #x1000))
    (emit (a64-strw 10 21 +rec-phys-r1+))
    (emit (a64-dsb-ish))

    ;; Publish +mb-phys-ready+ = 1 and wait for Cores 1..3
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-phys-ready+))
    (emit (a64-dsb-ish))
    (let ((wait-pr *s294-emit-pc*))
      (emit (a64-ldrw 10 20 +mb-phys-readers+))
      (emit (a64-cmp-w-imm 10 3))
      (emit (a64-b-ne (ash (- wait-pr *s294-emit-pc*) -2))))

    ;; 3c) UnmapPhysicalMemory(#x80035000, #x2000) -> 0
    (emit-imm32 0 +phys-va+)
    (emit-imm32 1 +phys-size+)
    (emit (a64-svc +svc-unmap-phys+))
    (emit (a64-strw 0 21 +rec-c0-phys-unmap+))

    ;; 4a) Create Event #x00030001 and publish +mb-evt-ready+ = 1
    (emit (a64-svc +svc-create-evt+))
    (emit (a64-strw 0 21 +rec-c0-ce-res+))
    (emit (a64-strw 1 21 +rec-c0-ce-hdl+))
    (emit (a64-add-x-imm 23 1 0))                       ; X23 = event handle
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-evt-ready+))
    (emit (a64-dsb-ish))

    ;; 4b) MapSharedMemory(handle=#x00060001, addr=#x80038000, size=#x2000, perm=RW=3) -> 0
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 +perm-rw+)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-c0-shm-map+))

    ;; Write both shared memory pages and read back
    (emit-imm32 9 +shm-va+)
    (emit-imm32 10 +shm-pat0+)
    (emit (a64-strw 10 9 0))
    (emit-imm32 10 +shm-pat1+)
    (emit (a64-strw 10 9 #x1000))
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-shm-r0+))
    (emit (a64-ldrw 10 9 #x1000))
    (emit (a64-strw 10 21 +rec-shm-r1+))
    (emit (a64-dsb-ish))

    ;; Monotonic tick check on Core 0 (SVC #0x1E -> NOPs -> CNTVCT_EL0)
    (emit (a64-svc +svc-get-tick+))
    (emit (a64-add-x-imm 22 0 0))                       ; X22 = t0
    (dotimes (_ 4) (emit (a64-nop)))
    (emit (a64-mrs 3 3 14 0 2 10))                      ; X10 = CNTVCT_EL0 (t1)
    (emit (a64-cmp-x 10 22))
    (let ((b-bad-t *s294-emit-pc*)) (emit 0)
      (emit-imm32 9 1)
      (emit (a64-strw 9 21 +rec-tick-mono+))
      (patch32 b-bad-t (a64-b-cc (ash (- *s294-emit-pc* b-bad-t) -2))))

    ;; Wake Cores 1..3 via Event + SGI #7
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-shm-ready+))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-signal-evt+))
    (emit (a64-strw 0 21 +rec-c0-sig-res+))

    ;; Wait until Cores 1..3 have verified both SharedMemory pages
    (let ((wait-sr *s294-emit-pc*))
      (emit (a64-ldrw 10 20 +mb-shm-readers+))
      (emit (a64-cmp-w-imm 10 3))
      (emit (a64-b-ne (ash (- wait-sr *s294-emit-pc*) -2))))

    ;; 4c) UnmapSharedMemory(handle=#x00060001, addr=#x80038000, size=#x2000) -> 0
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-c0-shm-unmap+))

    ;; Core 0 record & exit
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-magic+))
    (emit (a64-strw 19 21 +rec-core-id+))
    (emit (a64-dsb-ish))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORES 1..3: Verify phys pages, wait SGI #7, verify shm + ticks
    ;; ------------------------------------------------------------
    (patch32 b-sec (a64-b-ne (ash (- *s294-emit-pc* b-sec) -2))))

  ;; Wait for Core 0 physical memory writes
  (let ((wait-p *s294-emit-pc*))
    (emit (a64-ldrw 10 20 +mb-phys-ready+))
    (emit (a64-cbz-w 10 (ash (- wait-p *s294-emit-pc*) -2))))
  (emit-imm32 9 +phys-va+)
  (emit (a64-ldrw 10 9 0))
  (emit (a64-strw 10 21 +rec-phys-r0+))
  (emit (a64-ldrw 10 9 #x1000))
  (emit (a64-strw 10 21 +rec-phys-r1+))
  (emit (a64-dsb-ish))
  (emit-imm32 11 (+ +shared+ +mb-phys-readers+))
  (emit-atomic-inc 11 12 13)

  ;; Wait for Event #x00030001 to be created before blocking WaitSync
  (let ((wait-ev *s294-emit-pc*))
    (emit (a64-ldrw 10 20 +mb-evt-ready+))
    (emit (a64-cbz-w 10 (ash (- wait-ev *s294-emit-pc*) -2))))

  ;; Blocking WaitSync (timeout=1 -> wait for shm_ready & SGI #7)
  (emit-imm32 0 +evt-handle+)
  (emit-imm32 1 1)
  (emit (a64-svc +svc-wait-sync+))
  (emit (a64-strw 0 21 +rec-w-ws-res+))

  ;; Read both SharedMemory pages
  (emit-imm32 9 +shm-va+)
  (emit (a64-ldrw 10 9 0))
  (emit (a64-strw 10 21 +rec-shm-r0+))
  (emit (a64-ldrw 10 9 #x1000))
  (emit (a64-strw 10 21 +rec-shm-r1+))

  ;; Monotonic tick check (SVC #0x1E -> NOPs -> CNTVCT_EL0)
  (emit (a64-svc +svc-get-tick+))
  (emit (a64-add-x-imm 22 0 0))                         ; X22 = t0
  (dotimes (_ 4) (emit (a64-nop)))
  (emit (a64-mrs 3 3 14 0 2 10))                        ; X10 = CNTVCT_EL0 (t1)
  (emit (a64-cmp-x 10 22))
  (let ((b-bad-t *s294-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-tick-mono+))
    (patch32 b-bad-t (a64-b-cc (ash (- *s294-emit-pc* b-bad-t) -2))))

  (emit (a64-dsb-ish))
  (emit-imm32 11 (+ +shared+ +mb-shm-readers+))
  (emit-atomic-inc 11 12 13)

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
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 (EL0VCTEN | EL0PCTEN)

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
  (let ((b-not7 *s294-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s294-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s294-emit-pc*)) (emit 0)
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
  (let ((b-unexp *s294-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))                      ; MPIDR_EL1
      (emit (a64-and-w-3 0 0))                          ; core_id = 0..3
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x1E: GetSystemTick() -> X0 = CNTVCT_EL0
    (emit (a64-cmp-w-imm 15 +svc-get-tick+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-tick-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 3 14 0 2 0))                     ; CNTVCT_EL0
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x29: GetInfo(info_type=W0, handle=X1, sub_id=X2) -> X0=res, X1=val
    (emit (a64-cmp-w-imm 15 +svc-get-info+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-getinfo-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Case 2: AliasRegionAddress
      (emit (a64-cmp-w-imm 0 +gi-alias-addr+))
      (let ((b-c *s294-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +alias-region-addr+)
        (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s294-emit-pc* b-c) -2))))
      ;; Case 3: AliasRegionSize
      (emit (a64-cmp-w-imm 0 +gi-alias-size+))
      (let ((b-c *s294-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +alias-region-size+)
        (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s294-emit-pc* b-c) -2))))
      ;; Case 4: HeapRegionAddress
      (emit (a64-cmp-w-imm 0 +gi-heap-addr+))
      (let ((b-c *s294-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +heap-region-addr+)
        (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s294-emit-pc* b-c) -2))))
      ;; Case 5: HeapRegionSize
      (emit (a64-cmp-w-imm 0 +gi-heap-size+))
      (let ((b-c *s294-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +heap-region-size+)
        (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s294-emit-pc* b-c) -2))))
      ;; Case 6: TotalMemorySize (64-bit #x100000000)
      (emit (a64-cmp-w-imm 0 +gi-total-mem+))
      (let ((b-c *s294-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+)
        (emit-imm64 1 +total-mem-size+)
        (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s294-emit-pc* b-c) -2))))
      ;; Case 11: RandomEntropy (#x5EED0294)
      (emit (a64-cmp-w-imm 0 +gi-rand-ent+))
      (let ((b-c *s294-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +rand-entropy+)
        (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s294-emit-pc* b-c) -2))))
      ;; Default: ResultInvalidArgument
      (emit-imm32 0 +res-inv-arg+)
      (emit-imm32 1 0)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x2B: MapPhysicalMemory(va=W0, size=W1) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-map-phys+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-map-phys-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +phys-va+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s294-emit-pc*)) (emit 0)
        (emit-imm32 12 +phys-size+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s294-emit-pc*)) (emit 0)
          ;; Map L3[#x35] = #x80052000 | +pte-el0-rw+, L3[#x36] = #x80053000 | +pte-el0-rw+
          (emit-imm32 10 (+ +pt-l3-d0+ (* +phys-l3-idx+ 8)))
          (emit-imm32 11 (logior +phys-pa+ +pte-el0-rw+))
          (emit (a64-strw 11 10 0))
          (emit-imm32 12 0)
          (emit (a64-strw 12 10 4))
          (emit-imm32 13 (+ +shared+ +mb-phys-pte0+))
          (emit (a64-strw 11 13 0))
          (emit-imm32 11 (logior (+ +phys-pa+ +page-size+) +pte-el0-rw+))
          (emit (a64-strw 11 10 8))
          (emit (a64-strw 12 10 12))
          (emit-imm32 13 (+ +shared+ +mb-phys-pte1+))
          (emit (a64-strw 11 13 0))
          ;; DSB ISH + TLBI VAE1IS for both pages + DSB ISH + ISB
          (emit (a64-dsb-ish))
          (emit-imm32 11 (ash +phys-va+ -12))
          (emit (a64-tlbi-vae1is 11))
          (emit-imm32 11 (ash (+ +phys-va+ +page-size+) -12))
          (emit (a64-tlbi-vae1is 11))
          (emit (a64-dsb-ish))
          (emit (a64-isb))
          (emit-imm32 10 +kdata+)
          (emit-imm32 11 1)
          (emit (a64-strw 11 10 +k-phys-mapped+))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad1 (a64-b-ne (ash (- *s294-emit-pc* b-bad1) -2)))
          (patch32 b-bad2 (a64-b-ne (ash (- *s294-emit-pc* b-bad2) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x2C: UnmapPhysicalMemory(va=W0, size=W1) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-phys+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-unmap-phys-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +phys-va+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s294-emit-pc*)) (emit 0)
        (emit-imm32 12 +phys-size+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s294-emit-pc*)) (emit 0)
          ;; Clear L3[#x35] = 0 and L3[#x36] = 0
          (emit-imm32 10 (+ +pt-l3-d0+ (* +phys-l3-idx+ 8)))
          (emit-imm32 11 0)
          (emit (a64-strw 11 10 0))
          (emit (a64-strw 11 10 4))
          (emit (a64-strw 11 10 8))
          (emit (a64-strw 11 10 12))
          ;; DSB ISH + TLBI VAE1IS for both pages + DSB ISH + ISB
          (emit (a64-dsb-ish))
          (emit-imm32 11 (ash +phys-va+ -12))
          (emit (a64-tlbi-vae1is 11))
          (emit-imm32 11 (ash (+ +phys-va+ +page-size+) -12))
          (emit (a64-tlbi-vae1is 11))
          (emit (a64-dsb-ish))
          (emit (a64-isb))
          ;; Verify both PTEs ORed == 0
          (emit (a64-ldrw 11 10 0))
          (emit (a64-ldrw 12 10 4))
          (emit (a64-orr-x 11 11 12))
          (emit (a64-ldrw 12 10 8))
          (emit (a64-orr-x 11 11 12))
          (emit (a64-ldrw 12 10 12))
          (emit (a64-orr-x 11 11 12))
          (emit-imm32 13 (+ +shared+ +mb-phys-unmap-or+))
          (emit (a64-strw 11 13 0))
          (emit-imm32 10 +kdata+)
          (emit-imm32 11 0)
          (emit (a64-strw 11 10 +k-phys-mapped+))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad1 (a64-b-ne (ash (- *s294-emit-pc* b-bad1) -2)))
          (patch32 b-bad2 (a64-b-ne (ash (- *s294-emit-pc* b-bad2) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x13: MapSharedMemory(handle=W0, addr=W1, size=W2, perm=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-map-shm+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-map-shm-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s294-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-va+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s294-emit-pc*)) (emit 0)
          (emit-imm32 12 +shm-size+)
          (emit (a64-cmp-w 2 12))
          (let ((b-bad3 *s294-emit-pc*)) (emit 0)
            ;; Select PTE attributes: RW=3 -> +pte-el0-rw+, RO=1 -> +pte-el0-ro+
            (emit (a64-cmp-w-imm 3 +perm-rw+))
            (let ((b-not-rw *s294-emit-pc*)) (emit 0)
              (emit-imm32 16 +pte-el0-rw+)
              (let ((b-do-map *s294-emit-pc*)) (emit 0)
                (patch32 b-not-rw (a64-b-ne (ash (- *s294-emit-pc* b-not-rw) -2)))
                (emit (a64-cmp-w-imm 3 +perm-ro+))
                (let ((b-bad4 *s294-emit-pc*)) (emit 0)
                  (emit-imm32 16 +pte-el0-ro+)
                  (patch32 b-do-map (a64-b (ash (- *s294-emit-pc* b-do-map) -2)))
                  ;; Map L3[#x38] = #x80054000 | W16, L3[#x39] = #x80055000 | W16
                  (emit-imm32 10 (+ +pt-l3-d0+ (* +shm-l3-idx+ 8)))
                  (emit-imm32 11 +shm-pa+)
                  (emit (a64-orr-x 11 11 16))
                  (emit (a64-strw 11 10 0))
                  (emit-imm32 12 0)
                  (emit (a64-strw 12 10 4))
                  (emit-imm32 13 (+ +shared+ +mb-shm-pte0+))
                  (emit (a64-strw 11 13 0))
                  (emit-imm32 11 (+ +shm-pa+ +page-size+))
                  (emit (a64-orr-x 11 11 16))
                  (emit (a64-strw 11 10 8))
                  (emit (a64-strw 12 10 12))
                  (emit-imm32 13 (+ +shared+ +mb-shm-pte1+))
                  (emit (a64-strw 11 13 0))
                  ;; DSB ISH + TLBI VAE1IS for both pages + DSB ISH + ISB
                  (emit (a64-dsb-ish))
                  (emit-imm32 11 (ash +shm-va+ -12))
                  (emit (a64-tlbi-vae1is 11))
                  (emit-imm32 11 (ash (+ +shm-va+ +page-size+) -12))
                  (emit (a64-tlbi-vae1is 11))
                  (emit (a64-dsb-ish))
                  (emit (a64-isb))
                  (emit-imm32 10 +kdata+)
                  (emit-imm32 11 1)
                  (emit (a64-strw 11 10 +k-shm-mapped+))
                  (emit-imm32 0 +res-ok+)
                  (emit (a64-eret))
                  (patch32 b-bad1 (a64-b-ne (ash (- *s294-emit-pc* b-bad1) -2)))
                  (patch32 b-bad2 (a64-b-ne (ash (- *s294-emit-pc* b-bad2) -2)))
                  (patch32 b-bad3 (a64-b-ne (ash (- *s294-emit-pc* b-bad3) -2)))
                  (patch32 b-bad4 (a64-b-ne (ash (- *s294-emit-pc* b-bad4) -2)))
                  (emit-imm32 0 +res-inv-arg+)
                  (emit (a64-eret))))))))
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x14: UnmapSharedMemory(handle=W0, addr=W1, size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-shm+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-unmap-shm-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s294-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-va+)
        (emit (a64-cmp-w 1 12))
        (let ((b-bad2 *s294-emit-pc*)) (emit 0)
          (emit-imm32 12 +shm-size+)
          (emit (a64-cmp-w 2 12))
          (let ((b-bad3 *s294-emit-pc*)) (emit 0)
            ;; Clear L3[#x38] = 0 and L3[#x39] = 0
            (emit-imm32 10 (+ +pt-l3-d0+ (* +shm-l3-idx+ 8)))
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 0))
            (emit (a64-strw 11 10 4))
            (emit (a64-strw 11 10 8))
            (emit (a64-strw 11 10 12))
            ;; DSB ISH + TLBI VAE1IS for both pages + DSB ISH + ISB
            (emit (a64-dsb-ish))
            (emit-imm32 11 (ash +shm-va+ -12))
            (emit (a64-tlbi-vae1is 11))
            (emit-imm32 11 (ash (+ +shm-va+ +page-size+) -12))
            (emit (a64-tlbi-vae1is 11))
            (emit (a64-dsb-ish))
            (emit (a64-isb))
            ;; Verify both PTEs ORed == 0
            (emit (a64-ldrw 11 10 0))
            (emit (a64-ldrw 12 10 4))
            (emit (a64-orr-x 11 11 12))
            (emit (a64-ldrw 12 10 8))
            (emit (a64-orr-x 11 11 12))
            (emit (a64-ldrw 12 10 12))
            (emit (a64-orr-x 11 11 12))
            (emit-imm32 13 (+ +shared+ +mb-shm-unmap-or+))
            (emit (a64-strw 11 13 0))
            (emit-imm32 10 +kdata+)
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 +k-shm-mapped+))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-bad1 (a64-b-ne (ash (- *s294-emit-pc* b-bad1) -2)))
            (patch32 b-bad2 (a64-b-ne (ash (- *s294-emit-pc* b-bad2) -2)))
            (patch32 b-bad3 (a64-b-ne (ash (- *s294-emit-pc* b-bad3) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x17: CreateEvent() -> X0=res, X1=+evt-handle+
    (emit (a64-cmp-w-imm 15 +svc-create-evt+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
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
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x19: SignalEvent(handle=W0) -> X0=res (broadcasts SGI #7 to Cores 1..3)
    (emit (a64-cmp-w-imm 15 +svc-signal-evt+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s294-emit-pc*)) (emit 0)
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
        (patch32 b-bad (a64-b-ne (ash (- *s294-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(handle=W0, timeout=W1) -> X0=res, X1=idx
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s294-emit-pc*)) (emit 0)
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s294-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-cbnz-w 1 0))
        (let ((b-block (- *s294-emit-pc* 4)))
          (emit (a64-ldrw 12 10 +k-evt-sig+))
          (emit (a64-cbz-w 12 0))
          (let ((b-to (- *s294-emit-pc* 4)))
            (emit-imm32 0 +res-ok+)
            (emit-imm32 1 0)
            (emit (a64-eret))
            (patch32 b-to (a64-cbz-w 12 (ash (- *s294-emit-pc* b-to) -2)))
            (emit-imm32 0 +res-timed-out+)
            (emit-imm32 1 0)
            (emit (a64-eret)))
          ;; Blocking wait (Cores 1..3 wait for both evt.signaled and shm_ready via SGI #7)
          (patch32 b-block (a64-cbnz-w 1 (ash (- *s294-emit-pc* b-block) -2))))
        (emit (a64-mrs 3 0 4 0 1 17))                   ; save ELR_EL1
        (emit (a64-mrs 3 0 4 0 0 18))                   ; save SPSR_EL1
        (emit (a64-daifclr-irq))
        (emit-imm32 11 +shared+)
        (let ((wait-sig *s294-emit-pc*))
          (emit (a64-ldrw 12 11 +mb-shm-ready+))
          (emit (a64-cbz-w 12 0))
          (let ((b-sleep1 (- *s294-emit-pc* 4)))
            (emit (a64-ldrw 12 10 +k-evt-sig+))
            (emit (a64-cbnz-w 12 0))
            (let ((b-woke (- *s294-emit-pc* 4)))
              (patch32 b-sleep1 (a64-cbz-w 12 (ash (- *s294-emit-pc* b-sleep1) -2)))
              (emit (a64-wfi))
              (emit (a64-b (ash (- wait-sig *s294-emit-pc*) -2)))
              (patch32 b-woke (a64-cbnz-w 12 (ash (- *s294-emit-pc* b-woke) -2))))))
        (emit (a64-daifset-irq))
        (emit (a64-msr 3 0 4 0 1 17))                   ; restore ELR_EL1
        (emit (a64-msr 3 0 4 0 0 18))                   ; restore SPSR_EL1
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s294-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s294-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s294-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s294-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2940000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s294-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128) (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 2048) (w32 (+ +phys-pa+ (* i 4)) 0))
  (dotimes (i 2048) (w32 (+ +shm-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 500000)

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
    (check "GetInfo address-space/resource queries (SVC #0x29: IDs 2,3,4,5,6,11 and neg 99)"
           (list (r32 (+ rb0 +rec-c0-gi2-res+))  (r32 (+ rb0 +rec-c0-gi2-val+))
                 (r32 (+ rb0 +rec-c0-gi3-res+))  (r32 (+ rb0 +rec-c0-gi3-val+))
                 (r32 (+ rb0 +rec-c0-gi4-res+))  (r32 (+ rb0 +rec-c0-gi4-val+))
                 (r32 (+ rb0 +rec-c0-gi5-res+))  (r32 (+ rb0 +rec-c0-gi5-val+))
                 (r32 (+ rb0 +rec-c0-gi6-res+))  (r32 (+ rb0 +rec-c0-gi6-lo+))
                 (r32 (+ rb0 +rec-c0-gi6-hi+))
                 (r32 (+ rb0 +rec-c0-gi11-res+)) (r32 (+ rb0 +rec-c0-gi11-val+))
                 (r32 (+ rb0 +rec-c0-gi99-res+)) (r32 (+ rb0 +rec-c0-gi99-val+))
                 (r32 (+ +shared+ +mb-getinfo-cnt+)))
           (list +res-ok+ +alias-region-addr+
                 +res-ok+ +alias-region-size+
                 +res-ok+ +heap-region-addr+
                 +res-ok+ +heap-region-size+
                 +res-ok+ 0 1
                 +res-ok+ +rand-entropy+
                 +res-inv-arg+ 0
                 7))

    (check "4-core MapPhysicalMemory/UnmapPhysicalMemory (SVC #0x2B/#0x2C) with L3 PTE teardown"
           (list (r32 (+ rb0 +rec-procnum+)) (r32 (+ rb1 +rec-procnum+))
                 (r32 (+ rb2 +rec-procnum+)) (r32 (+ rb3 +rec-procnum+))
                 (r32 (+ rb0 +rec-procnum-ok+)) (r32 (+ rb1 +rec-procnum-ok+))
                 (r32 (+ rb2 +rec-procnum-ok+)) (r32 (+ rb3 +rec-procnum-ok+))
                 (r32 (+ rb0 +rec-c0-phys-bad+))
                 (r32 (+ rb0 +rec-c0-phys-map+))
                 (r32 (+ rb0 +rec-phys-r0+)) (r32 (+ rb0 +rec-phys-r1+))
                 (r32 (+ rb1 +rec-phys-r0+)) (r32 (+ rb1 +rec-phys-r1+))
                 (r32 (+ rb2 +rec-phys-r0+)) (r32 (+ rb2 +rec-phys-r1+))
                 (r32 (+ rb3 +rec-phys-r0+)) (r32 (+ rb3 +rec-phys-r1+))
                 (r32 (+ rb0 +rec-c0-phys-unmap+))
                 (r32 (+ +shared+ +mb-phys-pte0+))
                 (r32 (+ +shared+ +mb-phys-pte1+))
                 (r32 (+ +shared+ +mb-phys-unmap-or+))
                 (r32 (+ +pt-l3-d0+ (* #x35 8))) (r32 (+ +pt-l3-d0+ (* #x35 8) 4))
                 (r32 (+ +pt-l3-d0+ (* #x36 8))) (r32 (+ +pt-l3-d0+ (* #x36 8) 4))
                 (r32 (+ +shared+ +mb-procnum-cnt+))
                 (r32 (+ +shared+ +mb-map-phys-cnt+))
                 (r32 (+ +shared+ +mb-unmap-phys-cnt+)))
           (list 0 1 2 3
                 1 1 1 1
                 +res-inv-arg+
                 +res-ok+
                 +phys-pat0+ +phys-pat1+
                 +phys-pat0+ +phys-pat1+
                 +phys-pat0+ +phys-pat1+
                 +phys-pat0+ +phys-pat1+
                 +res-ok+
                 (logior +phys-pa+ +pte-el0-rw+)
                 (logior (+ +phys-pa+ +page-size+) +pte-el0-rw+)
                 0
                 0 0 0 0
                 4 2 1))

    (check "Multi-page SharedMemory Map/Unmap (SVC #0x13/#0x14), SGI #7 wakeup, monotonic ticks"
           (list (r32 (+ rb0 +rec-c0-ce-res+)) (r32 (+ rb0 +rec-c0-ce-hdl+))
                 (r32 (+ rb0 +rec-c0-shm-map+))
                 (r32 (+ rb0 +rec-shm-r0+)) (r32 (+ rb0 +rec-shm-r1+))
                 (r32 (+ rb1 +rec-shm-r0+)) (r32 (+ rb1 +rec-shm-r1+))
                 (r32 (+ rb2 +rec-shm-r0+)) (r32 (+ rb2 +rec-shm-r1+))
                 (r32 (+ rb3 +rec-shm-r0+)) (r32 (+ rb3 +rec-shm-r1+))
                 (r32 (+ rb0 +rec-c0-sig-res+))
                 (r32 (+ rb1 +rec-w-ws-res+)) (r32 (+ rb2 +rec-w-ws-res+)) (r32 (+ rb3 +rec-w-ws-res+))
                 (r32 (+ rb0 +rec-tick-mono+)) (r32 (+ rb1 +rec-tick-mono+))
                 (r32 (+ rb2 +rec-tick-mono+)) (r32 (+ rb3 +rec-tick-mono+))
                 (r32 (+ rb0 +rec-c0-shm-unmap+))
                 (r32 (+ +shared+ +mb-shm-pte0+))
                 (r32 (+ +shared+ +mb-shm-pte1+))
                 (r32 (+ +shared+ +mb-shm-unmap-or+))
                 (r32 (+ +pt-l3-d0+ (* #x38 8))) (r32 (+ +pt-l3-d0+ (* #x38 8) 4))
                 (r32 (+ +pt-l3-d0+ (* #x39 8))) (r32 (+ +pt-l3-d0+ (* #x39 8) 4))
                 (r32 (+ +shared+ +mb-map-shm-cnt+))
                 (r32 (+ +shared+ +mb-unmap-shm-cnt+))
                 (>= (r32 (+ +shared+ +mb-tick-cnt+)) 4)
                 (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1)
                 (r32 (+ rb0 +rec-magic+)) (r32 (+ rb1 +rec-magic+))
                 (r32 (+ rb2 +rec-magic+)) (r32 (+ rb3 +rec-magic+))
                 (r32 (+ rb0 +rec-core-id+)) (r32 (+ rb1 +rec-core-id+))
                 (r32 (+ rb2 +rec-core-id+)) (r32 (+ rb3 +rec-core-id+)))
           (list +res-ok+ +evt-handle+
                 +res-ok+
                 +shm-pat0+ +shm-pat1+
                 +shm-pat0+ +shm-pat1+
                 +shm-pat0+ +shm-pat1+
                 +shm-pat0+ +shm-pat1+
                 +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 1 1 1 1
                 +res-ok+
                 (logior +shm-pa+ +pte-el0-rw+)
                 (logior (+ +shm-pa+ +page-size+) +pte-el0-rw+)
                 0
                 0 0 0 0
                 1 1 t t
                 +done-magic+ (logior +done-magic+ 1)
                 (logior +done-magic+ 2) (logior +done-magic+ 3)
                 0 1 2 3)))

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

  (when (zerop *s294-fails*)
    (format t "nx_coldboot_smp4_horizon_physmem_shm_getinfo_slice294: all passed~%")))

(run-test)
