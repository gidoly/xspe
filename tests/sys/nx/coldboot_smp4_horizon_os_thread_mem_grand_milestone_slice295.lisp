;;;; coldboot_smp4_horizon_os_thread_mem_grand_milestone_slice295.lisp - Slice 295:
;;;;   GRAND MILESTONE: Unified Live 4-Core SMP Switch/NX LLE Horizon OS
;;;;   Thread, Memory & Introspection Suite
;;;;   (SVC #0x01 SetHeapSize + #0x05 MapMemory + #0x06 UnmapMemory + #0x07 ExitProcess +
;;;;    #0x10 GetCurrentProcessorNumber + #0x12 ClearEvent + #0x13 MapSharedMemory +
;;;;    #0x14 UnmapSharedMemory/ResetSignal + #0x17 CreateEvent + #0x18 WaitSynchronization +
;;;;    #0x19 SignalEvent + #0x27 OutputDebugString + #0x29 GetInfo + #0x2A GetSystemInfo +
;;;;    #0x2B MapPhysicalMemory + #0x2C UnmapPhysicalMemory + #0x2D SetThreadActivity +
;;;;    #0x2E GetThreadId + #0x2F GetProcessId + #0x34 GetThreadContext3)
;;;;
;;;;   Stage 1 (4-Core Boot + Introspection + Debug Log):
;;;;     - BPMP (ARM7TDMI) writes #xB2950004 to PMC_SCRATCH0, wakes Core 0, halts.
;;;;     - All 4 CCPLEX cores boot EL3 (GICv2 SGI #6/#7 + SYSCTR) -> NS EL2h (distinct
;;;;       CNTVOFF_EL2) -> EL1h (Stage-1 4 KiB MMU enabled) -> EL0t.
;;;;     - All 4 cores call GetCurrentProcessorNumber (0..3), GetThreadId (100..103),
;;;;       and GetProcessId (#x51).
;;;;     - Core 0 queries GetInfo (IDs 2, 4, 6, 11 + invalid 99 -> #xE001),
;;;;       GetSystemInfo (types 0, 1 + invalid 99 -> #xE001), and logs "NX295_GM"
;;;;       (8 bytes) via OutputDebugString (verified verbatim in +kdata+ on host).
;;;;
;;;;   Stage 2 (Dynamic Memory — Heap, Alias, Physical, Multi-Page SharedMemory):
;;;;     - Core 0 calls SetHeapSize(#x2000) (#x80030000..#x80031FFF), mirrors via
;;;;       MapMemory(#x80034000, #x80030000, #x1000), writes #x295A0001 via alias.
;;;;     - Core 0 calls MapPhysicalMemory(#x80035000, #x2000) (writes #x295B0001/#x295B0002)
;;;;       and MapSharedMemory(#x00060001, #x80038000, #x2000, RW) (writes #x5A5A2950/#x5A5A2951).
;;;;     - Cores 1..3 verify heap word via #x80030000 plus both physical and both shared pages.
;;;;     - Core 0 unmaps alias (#x06), physical (#x2C), and shared (#x14, shm handle #x00060001);
;;;;       all unmapped L3 PTEs verified == 0.
;;;;
;;;;   Stage 3 (Event Clear/Reset + Thread Pause/Resume + Live Context Inspection):
;;;;     - Core 0 exercises CreateEvent (#x17) -> SignalEvent (#x19, SGI #7) ->
;;;;       WaitSynchronization (#x18, 0 -> OK) -> ClearEvent (#x12) -> WaitSynchronization (#xEA01) ->
;;;;       SignalEvent (#x19) -> ResetSignal (#x14, evt handle #x00030001) -> WaitSynchronization (#xEA01).
;;;;     - Note: SVC #0x14 dispatches UnmapSharedMemory for handle #x00060001 (Slice 294)
;;;;       and ResetSignal for event handle #x00030001 (Slice 292) so both contracts coexist.
;;;;     - Core 1 loads X19=#x19190295, X20=#x20200295, X21=#x21210295 and spins; Core 0 pauses
;;;;       Core 1 via SetThreadActivity(Paused=1 -> SGI #6), inspects live saved regs via
;;;;       GetThreadContext3 (#x34), verifies sentinels, resumes Core 1 (Runnable=0 -> SGI #7).
;;;;     - All 4 cores verify monotonic CNTVCT_EL0 and exit via SVC #0x07 ExitProcess.
;;;;     - PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2950000, zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-os-thread-mem-grand-milestone-slice295
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-os-thread-mem-grand-milestone-slice295)

(defvar *s295-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s295-fails*)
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

;; DRAM layout (NS EL2 / EL1 / EL0) — generous headroom for unified sync handler
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80017800) ; 12 KiB headroom for EL1 sync handlers
(defconstant +sp1-base+      #x8001A000) ; 4 cores growing down (well above #x80017800)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +dbg-src-buf+   #x80020180) ; +shared+ + #x180 (8-byte "NX295_GM")
(defconstant +ctx-out-buf+   #x80020200) ; +shared+ + #x200 (5 x 8-byte GetThreadContext3 out)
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

;; Dynamic VAs (initially unmapped in L3 table) & backing PAs
(defconstant +heap-va+       #x80030000) ; L3[#x30], L3[#x31]
(defconstant +heap-l3-idx+   #x30)
(defconstant +alias-va+      #x80034000) ; L3[#x34]
(defconstant +alias-l3-idx+  #x34)
(defconstant +phys-va+       #x80035000) ; L3[#x35], L3[#x36]
(defconstant +phys-l3-idx+   #x35)
(defconstant +shm-va+        #x80038000) ; L3[#x38], L3[#x39]
(defconstant +shm-l3-idx+    #x38)

(defconstant +kdata+         #x80040000) ; L3[#x40] AP=00 (EL1-only RW)

(defconstant +heap-pa+       #x80050000) ; 2 x 4 KiB pages: #x80050000, #x80051000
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

(defconstant +sgi-pause+     6)
(defconstant +sgi-resume+    7)
(defconstant +isenabler0+    #x000000C0) ; SGI #6 and SGI #7
(defconstant +iprio-r1+      #x20200000) ; ID 6 = #x20, ID 7 = #x20
(defconstant +sgir-c1-6+     #x00028006) ; TargetList=CPU1 (0x2), NSATT=1, INTID=6
(defconstant +sgir-c1-7+     #x00028007) ; TargetList=CPU1 (0x2), NSATT=1, INTID=7
(defconstant +sgir-sec-7+    #x000E8007) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=7

(defconstant +boot-seed+     #xB2950004)
(defconstant +done-mark+     #xD2950000)
(defconstant +done-magic+    #x474D3900) ; "GM9\0"
(defconstant +res-ok+        #x0000)
(defconstant +res-inv-arg+   #xE001)
(defconstant +res-inv-hdl+   #xE401)
(defconstant +res-timed-out+ #xEA01)

;; Introspection & Debug constants
(defconstant +pid-val+       #x00000051)
(defconstant +tid-base+      100)        ; Core 0..3 -> 100..103
(defconstant +tot-mem-val+   #x100000000)
(defconstant +used-mem-val+  #x00400000)
(defconstant +alias-reg-addr+ #x80030000)
(defconstant +heap-reg-addr+  #x80030000)
(defconstant +rand-entropy+   #x5EED0295)
(defconstant +gi-alias-addr+ 2)
(defconstant +gi-heap-addr+  4)
(defconstant +gi-total-mem+  6)
(defconstant +gi-rand-ent+   11)
(defconstant +gi-bad-id+     99)
(defconstant +dbg-w0-le+     #x3932584E) ; "NX29"
(defconstant +dbg-w1-le+     #x4D475F35) ; "5_GM"
(defconstant +dbg-str+       "NX295_GM")

;; Handles, sizes & patterns
(defconstant +c1-handle+     #x00020001)
(defconstant +evt-handle+    #x00030001)
(defconstant +shm-handle+    #x00060001)
(defconstant +page-size+     #x1000)
(defconstant +heap-size+     #x2000)
(defconstant +phys-size+     #x2000)
(defconstant +shm-size+      #x2000)
(defconstant +perm-ro+       1)
(defconstant +perm-rw+       3)

(defconstant +heap-pat+      #x295A0001)
(defconstant +phys-pat0+     #x295B0001)
(defconstant +phys-pat1+     #x295B0002)
(defconstant +shm-pat0+      #x5A5A2950)
(defconstant +shm-pat1+      #x5A5A2951)
(defconstant +c1-x19-sent+   #x19190295)
(defconstant +c1-x20-sent+   #x20200295)
(defconstant +c1-x21-sent+   #x21210295)

;; Horizon SVCs
(defconstant +svc-set-heap+   #x01)
(defconstant +svc-map-mem+    #x05)
(defconstant +svc-unmap-mem+  #x06)
(defconstant +svc-exit+       #x07)
(defconstant +svc-procnum+    #x10)
(defconstant +svc-clear-evt+  #x12)
(defconstant +svc-map-shm+    #x13)
(defconstant +svc-14+         #x14) ; UnmapSharedMemory (+shm-handle+) / ResetSignal (+evt-handle+)
(defconstant +svc-create-evt+ #x17)
(defconstant +svc-wait-sync+  #x18)
(defconstant +svc-signal-evt+ #x19)
(defconstant +svc-dbg-str+    #x27)
(defconstant +svc-get-info+   #x29)
(defconstant +svc-sysinfo+    #x2A)
(defconstant +svc-map-phys+   #x2B)
(defconstant +svc-unmap-phys+ #x2C)
(defconstant +svc-set-act+    #x2D)
(defconstant +svc-get-tid+    #x2E)
(defconstant +svc-get-pid+    #x2F)
(defconstant +svc-get-ctx3+   #x34)

;; EL1-only kernel data offsets (+kdata+)
(defconstant +k-heap-mapped+  #x000)
(defconstant +k-phys-mapped+  #x004)
(defconstant +k-shm-mapped+   #x008)
(defconstant +k-evt-handle+   #x010)
(defconstant +k-evt-open+     #x014)
(defconstant +k-evt-sig+      #x018)
(defconstant +k-dbg-len+      #x020)
(defconstant +k-dbg-buf+      #x030) ; 8 bytes: "NX295_GM"
(defconstant +k-c1-pause-req+ #x040)
(defconstant +k-c1-ctx+       #x050) ; 6 x 8-byte slots: X19, X20, X21, ELR_EL1, SP_EL0, SPSR_EL1

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el1-tls+        #x030) ; 4 words
(defconstant +mb-cntvoff-exp+    #x040) ; 4 words
(defconstant +mb-procnum-cnt+    #x050) ; expect 4
(defconstant +mb-tid-cnt+        #x054) ; expect 4
(defconstant +mb-pid-cnt+        #x058) ; expect 4
(defconstant +mb-getinfo-cnt+    #x05C) ; expect 5
(defconstant +mb-sysinfo-cnt+    #x060) ; expect 3
(defconstant +mb-dbg-cnt+        #x064) ; expect 1
(defconstant +mb-dbg-len+        #x068) ; expect 8
(defconstant +mb-set-heap-cnt+   #x06C) ; expect 1
(defconstant +mb-map-mem-cnt+    #x070) ; expect 1
(defconstant +mb-unmap-mem-cnt+  #x074) ; expect 1
(defconstant +mb-map-phys-cnt+   #x078) ; expect 1
(defconstant +mb-unmap-phys-cnt+ #x07C) ; expect 1
(defconstant +mb-map-shm-cnt+    #x080) ; expect 1
(defconstant +mb-unmap-shm-cnt+  #x084) ; expect 1
(defconstant +mb-clear-evt-cnt+  #x088) ; expect 1
(defconstant +mb-reset-sig-cnt+  #x08C) ; expect 1
(defconstant +mb-timeout-cnt+    #x090) ; expect 2
(defconstant +mb-activity-cnt+   #x094) ; expect 2
(defconstant +mb-getctx-cnt+     #x098) ; expect 1
(defconstant +mb-mem-ready+      #x09C) ; Core 0 -> Cores 1..3
(defconstant +mb-mem-readers+    #x0A0) ; Cores 1..3 -> Core 0 (expect 3)
(defconstant +mb-core1-ready+    #x0A4) ; Core 1 -> Core 0
(defconstant +mb-core1-paused+   #x0A8) ; Core 1 SGI #6 -> Core 0
(defconstant +mb-core1-release+  #x0AC) ; Core 0 -> Core 1
(defconstant +mb-svc-done-cnt+   #x0B0) ; expect 4
(defconstant +mb-done-flag+      #x0B4) ; expect 1
(defconstant +mb-sgi6-cnt+       #x0B8) ; expect >= 1
(defconstant +mb-sgi7-cnt+       #x0BC) ; expect >= 1
(defconstant +mb-unexp-cnt+      #x0C0) ; expect 0
(defconstant +mb-unexp-esr+      #x0C4) ; expect 0
(defconstant +mb-unexp-el+       #x0C8) ; expect 0
(defconstant +mb-alias-unmap-or+ #x0CC) ; expect 0
(defconstant +mb-phys-unmap-or+  #x0D0) ; expect 0
(defconstant +mb-shm-unmap-or+   #x0D4) ; expect 0

;; Per-core record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-core-id+       #x00)
(defconstant +rec-magic+         #x04)
(defconstant +rec-procnum+       #x08)
(defconstant +rec-tid+           #x0C)
(defconstant +rec-pid+           #x10)
(defconstant +rec-heap-r+        #x14)
(defconstant +rec-phys-r0+       #x18)
(defconstant +rec-phys-r1+       #x1C)
(defconstant +rec-shm-r0+        #x20)
(defconstant +rec-shm-r1+        #x24)
(defconstant +rec-tick-mono+     #x28)
;; Core 0 fields
(defconstant +rec-c0-gi2-res+    #x2C)
(defconstant +rec-c0-gi2-val+    #x30)
(defconstant +rec-c0-gi4-res+    #x34)
(defconstant +rec-c0-gi4-val+    #x38)
(defconstant +rec-c0-gi6-res+    #x3C)
(defconstant +rec-c0-gi6-hi+     #x40)
(defconstant +rec-c0-gi11-res+   #x44)
(defconstant +rec-c0-gi11-val+   #x48)
(defconstant +rec-c0-gi99-res+   #x4C)
(defconstant +rec-c0-si0-res+    #x50)
(defconstant +rec-c0-si1-val+    #x54)
(defconstant +rec-c0-si99-res+   #x58)
(defconstant +rec-c0-dbg-res+    #x5C)
(defconstant +rec-c0-heap-res+   #x60)
(defconstant +rec-c0-mapm-res+   #x64)
(defconstant +rec-c0-unmapm-res+ #x68)
(defconstant +rec-c0-phym-res+   #x6C)
(defconstant +rec-c0-phym-un+    #x70)
(defconstant +rec-c0-shm-res+    #x74)
(defconstant +rec-c0-shm-un+     #x78)
(defconstant +rec-c0-evt-hdl+    #x7C)
(defconstant +rec-c0-w1-res+     #x80)
(defconstant +rec-c0-clr-res+    #x84)
(defconstant +rec-c0-w2-res+     #x88)
(defconstant +rec-c0-rst-res+    #x8C)
(defconstant +rec-c0-w3-res+     #x90)
(defconstant +rec-c0-pause-res+  #x94)
(defconstant +rec-c0-ctx-res+    #x98)
(defconstant +rec-c0-ctx-ok+     #x9C)
(defconstant +rec-c0-resum-res+  #xA0)

;; ---------------------------------------------------------------------------
;; Memory & Assembler helpers
;; ---------------------------------------------------------------------------
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))

(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

(defun a64-nop ()                 #xD503201F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfi ()                 #xD503207F)
(defun a64-daifclr-irq ()         #xD50342FF)
(defun a64-daifset-irq ()         #xD50342DF)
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
  (logior #xD3400000 (ash (logand ir 63) 16) (ash (logand is 63) 10) (ash rn 5) rd))
(defun a64-lsr-x-imm (rd rn sh)   (a64-ubfm-x rd rn sh 63))
(defun a64-lsl-x-imm (rd rn sh)   (a64-ubfm-x rd rn (logand (- sh) 63) (- 63 sh)))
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

(defvar *s295-emit-pc* 0)
(defvar *s295-bpmp-pc* 0)

(defun emit-at (addr) (setq *s295-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s295-emit-pc* insn)
  (incf *s295-emit-pc* 4))

(defun emit-imm32 (rd val)
  (let ((u (logand val #xFFFFFFFF)))
    (emit (a64-movz rd (logand u #xFFFF) 0))
    (when (not (zerop (ash u -16)))
      (emit (a64-movk rd (logand (ash u -16) #xFFFF) 1)))))

(defun emit-imm64 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (when (not (zerop h1)) (emit (a64-movk rd h1 1)))
    (when (not (zerop h2)) (emit (a64-movk rd h2 2)))
    (when (not (zerop h3)) (emit (a64-movk rd h3 3)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop-pc *s295-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop-pc *s295-emit-pc*) -2)))))

(defconstant +arm-b-self+ #xEAFFFFFE)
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

;; ---------------------------------------------------------------------------
;; Stage-1 4 KiB Page Tables (verbatim from slice294, with heap/alias/phys/shm unmapped)
;; ---------------------------------------------------------------------------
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
  ;; Dynamic heap (#x30..#x31), alias (#x34), phys (#x35..#x36), and shm (#x38..#x39) start unmapped!
  (dolist (idx '(#x30 #x31 #x34 #x35 #x36 #x38 #x39))
    (w64 (+ +pt-l3-d0+ (* idx 8)) 0)))

;; ---------------------------------------------------------------------------
;; BPMP (ARM7TDMI): write boot seed, power-gate & release Core 0, halt
;; (verbatim from slice294)
;; ---------------------------------------------------------------------------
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

;; ---------------------------------------------------------------------------
;; CCPLEX EL3 (all 4 cores): GICv2 (SGI #6 & #7) + SYSCTR + release Cores 1..3
;; (verbatim from slice294, with SGI #6 & #7 enabled in +isenabler0+)
;; ---------------------------------------------------------------------------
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
  (let ((b-sec *s295-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s295-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #6/#7 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = SGI #6/#7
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

;; ---------------------------------------------------------------------------
;; CCPLEX NS EL2h (all 4 cores): distinct CNTVOFF_EL2, drop to EL1h
;; (verbatim from slice294)
;; ---------------------------------------------------------------------------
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

;; ---------------------------------------------------------------------------
;; EL0t Helper
;; ---------------------------------------------------------------------------
(defun emit-getinfo-call (id res-off val-off)
  (emit-imm32 0 id)
  (emit-imm32 1 0)
  (emit-imm32 2 0)
  (emit (a64-svc +svc-get-info+))
  (emit (a64-strw 0 21 res-off))
  (when val-off (emit (a64-strw 1 21 val-off))))

;; ---------------------------------------------------------------------------
;; EL0t User Program (all 4 cores, ZERO MPIDR_EL1 reads in EL0t!)
;; ---------------------------------------------------------------------------
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  ;; Stage 1: GetCurrentProcessorNumber, GetThreadId, GetProcessId
  (emit (a64-svc +svc-procnum+))
  (emit (a64-add-w-imm 19 0 0))           ; X19 = core_id (0..3)
  (emit-imm32 20 +shared+)                ; X20 = +shared+
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))       ; X21 = +res-base+ + core_id * #x100
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-strw 19 21 +rec-procnum+))

  (emit-imm32 0 0)
  (emit (a64-svc +svc-get-tid+))
  (emit (a64-strw 1 21 +rec-tid+))

  (emit-imm32 0 0)
  (emit (a64-svc +svc-get-pid+))
  (emit (a64-strw 1 21 +rec-pid+))

  ;; Branch: Core 0 vs Cores 1..3
  (emit (a64-cbnz-w 19 0))
  (let ((b-sec (- *s295-emit-pc* 4)))
    ;; ====================================================================
    ;; CORE 0
    ;; ====================================================================
    ;; Stage 1: GetInfo (2, 4, 6, 11, 99), GetSystemInfo (0, 1, 99), OutputDebugString
    (emit-getinfo-call +gi-alias-addr+ +rec-c0-gi2-res+ +rec-c0-gi2-val+)
    (emit-getinfo-call +gi-heap-addr+  +rec-c0-gi4-res+ +rec-c0-gi4-val+)
    (emit-imm32 0 +gi-total-mem+) (emit-imm32 1 0) (emit-imm32 2 0)
    (emit (a64-svc +svc-get-info+))
    (emit (a64-strw 0 21 +rec-c0-gi6-res+))
    (emit (a64-lsr-x-imm 9 1 32))
    (emit (a64-strw 9 21 +rec-c0-gi6-hi+))
    (emit-getinfo-call +gi-rand-ent+   +rec-c0-gi11-res+ +rec-c0-gi11-val+)
    (emit-getinfo-call +gi-bad-id+     +rec-c0-gi99-res+ nil)

    (emit-imm32 0 0) (emit-imm32 1 0) (emit-imm32 2 0)
    (emit (a64-svc +svc-sysinfo+))
    (emit (a64-strw 0 21 +rec-c0-si0-res+))
    (emit-imm32 0 1) (emit-imm32 1 0) (emit-imm32 2 0)
    (emit (a64-svc +svc-sysinfo+))
    (emit (a64-strw 1 21 +rec-c0-si1-val+))
    (emit-imm32 0 99) (emit-imm32 1 0) (emit-imm32 2 0)
    (emit (a64-svc +svc-sysinfo+))
    (emit (a64-strw 0 21 +rec-c0-si99-res+))

    ;; Write "NX295_GM" to +dbg-src-buf+ and call OutputDebugString
    (emit-imm32 9 +dbg-src-buf+)
    (emit-imm32 10 +dbg-w0-le+)
    (emit (a64-strw 10 9 0))
    (emit-imm32 10 +dbg-w1-le+)
    (emit (a64-strw 10 9 4))
    (emit (a64-dsb-ish))
    (emit-imm32 0 +dbg-src-buf+)
    (emit-imm32 1 8)
    (emit (a64-svc +svc-dbg-str+))
    (emit (a64-strw 0 21 +rec-c0-dbg-res+))

    ;; Stage 2: SetHeapSize, MapMemory, write alias, MapPhysicalMemory, MapSharedMemory
    (emit-imm32 0 +heap-size+)
    (emit (a64-svc +svc-set-heap+))
    (emit (a64-strw 0 21 +rec-c0-heap-res+))

    (emit-imm32 0 +alias-va+)
    (emit-imm32 1 +heap-va+)
    (emit-imm32 2 +page-size+)
    (emit (a64-svc +svc-map-mem+))
    (emit (a64-strw 0 21 +rec-c0-mapm-res+))

    (emit-imm32 9 +alias-va+)
    (emit-imm32 10 +heap-pat+)
    (emit (a64-strw 10 9 0))

    (emit-imm32 0 +phys-va+)
    (emit-imm32 1 +phys-size+)
    (emit (a64-svc +svc-map-phys+))
    (emit (a64-strw 0 21 +rec-c0-phym-res+))
    (emit-imm32 9 +phys-va+)
    (emit-imm32 10 +phys-pat0+)
    (emit (a64-strw 10 9 0))
    (emit-imm32 10 +phys-pat1+)
    (emit (a64-strw 10 9 +page-size+))

    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 +perm-rw+)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-c0-shm-res+))
    (emit-imm32 9 +shm-va+)
    (emit-imm32 10 +shm-pat0+)
    (emit (a64-strw 10 9 0))
    (emit-imm32 10 +shm-pat1+)
    (emit (a64-strw 10 9 +page-size+))

    ;; Signal Cores 1..3 that all Stage 2 mappings are ready
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-mem-ready+))
    (emit (a64-dsb-ish))

    ;; Core 0 also reads back heap/phys/shm for its own record
    (emit-imm32 9 +heap-va+)
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-heap-r+))
    (emit-imm32 9 +phys-va+)
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-phys-r0+))
    (emit (a64-ldrw 10 9 +page-size+))
    (emit (a64-strw 10 21 +rec-phys-r1+))
    (emit-imm32 9 +shm-va+)
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-shm-r0+))
    (emit (a64-ldrw 10 9 +page-size+))
    (emit (a64-strw 10 21 +rec-shm-r1+))

    ;; Wait until Cores 1..3 finish reading Stage 2 memory
    (let ((w-rdrs *s295-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-mem-readers+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- w-rdrs *s295-emit-pc*) -2))))

    ;; Unmap alias (#x06), physical (#x2C), and shared (#x14 with +shm-handle+)
    (emit-imm32 0 +alias-va+)
    (emit-imm32 1 +heap-va+)
    (emit-imm32 2 +page-size+)
    (emit (a64-svc +svc-unmap-mem+))
    (emit (a64-strw 0 21 +rec-c0-unmapm-res+))

    (emit-imm32 0 +phys-va+)
    (emit-imm32 1 +phys-size+)
    (emit (a64-svc +svc-unmap-phys+))
    (emit (a64-strw 0 21 +rec-c0-phym-un+))

    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-14+))
    (emit (a64-strw 0 21 +rec-c0-shm-un+))

    ;; Stage 3a: Event Create -> Signal -> Wait(0) -> Clear -> Wait(#xEA01) -> Signal -> Reset(#x14) -> Wait(#xEA01)
    (emit (a64-svc +svc-create-evt+))
    (emit (a64-strw 1 21 +rec-c0-evt-hdl+))

    (emit-imm32 0 +evt-handle+)
    (emit (a64-svc +svc-signal-evt+))

    (emit-imm32 0 +evt-handle+)
    (emit-imm32 1 0)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-c0-w1-res+))

    (emit-imm32 0 +evt-handle+)
    (emit (a64-svc +svc-clear-evt+))
    (emit (a64-strw 0 21 +rec-c0-clr-res+))

    (emit-imm32 0 +evt-handle+)
    (emit-imm32 1 0)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-c0-w2-res+))

    (emit-imm32 0 +evt-handle+)
    (emit (a64-svc +svc-signal-evt+))

    (emit-imm32 0 +evt-handle+)
    (emit (a64-svc +svc-14+))
    (emit (a64-strw 0 21 +rec-c0-rst-res+))

    (emit-imm32 0 +evt-handle+)
    (emit-imm32 1 0)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-c0-w3-res+))

    ;; Stage 3b: Wait for Core 1 sentinel loop, Pause (SGI #6), GetThreadContext3, Resume (SGI #7)
    (let ((w-c1 *s295-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-core1-ready+))
      (emit (a64-cbz-w 9 (ash (- w-c1 *s295-emit-pc*) -2))))

    (emit-imm32 0 +c1-handle+)
    (emit-imm32 1 1) ; Paused=1
    (emit (a64-svc +svc-set-act+))
    (emit (a64-strw 0 21 +rec-c0-pause-res+))

    (let ((w-paused *s295-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-core1-paused+))
      (emit (a64-cbz-w 9 (ash (- w-paused *s295-emit-pc*) -2))))

    (emit-imm32 0 +ctx-out-buf+)
    (emit-imm32 1 +c1-handle+)
    (emit (a64-svc +svc-get-ctx3+))
    (emit (a64-strw 0 21 +rec-c0-ctx-res+))

    ;; Verify X19/X20/X21 sentinels in +ctx-out-buf+
    (emit-imm32 9 +ctx-out-buf+)
    (emit-imm32 12 0)
    (emit (a64-ldrx 10 9 0))
    (emit-imm32 11 +c1-x19-sent+)
    (emit (a64-cmp-x 10 11))
    (let ((b-bad1 *s295-emit-pc*)) (emit 0)
      (emit (a64-ldrx 10 9 8))
      (emit-imm32 11 +c1-x20-sent+)
      (emit (a64-cmp-x 10 11))
      (let ((b-bad2 *s295-emit-pc*)) (emit 0)
        (emit (a64-ldrx 10 9 16))
        (emit-imm32 11 +c1-x21-sent+)
        (emit (a64-cmp-x 10 11))
        (let ((b-bad3 *s295-emit-pc*)) (emit 0)
          (emit-imm32 12 1)
          (patch32 b-bad1 (a64-b-ne (ash (- *s295-emit-pc* b-bad1) -2)))
          (patch32 b-bad2 (a64-b-ne (ash (- *s295-emit-pc* b-bad2) -2)))
          (patch32 b-bad3 (a64-b-ne (ash (- *s295-emit-pc* b-bad3) -2))))))
    (emit (a64-strw 12 21 +rec-c0-ctx-ok+))

    ;; Release & Resume Core 1 (Runnable=0 -> SGI #7)
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-core1-release+))
    (emit (a64-dsb-ish))
    (emit-imm32 0 +c1-handle+)
    (emit-imm32 1 0)
    (emit (a64-svc +svc-set-act+))
    (emit (a64-strw 0 21 +rec-c0-resum-res+))

    ;; Monotonic CNTVCT_EL0 check + magic + exit (Core 0)
    (emit (a64-mrs 3 3 14 0 2 9))
    (dotimes (_ 4) (emit (a64-nop)))
    (emit (a64-mrs 3 3 14 0 2 10))
    (emit (a64-cmp-x 10 9))
    (emit-imm32 11 0)
    (let ((b-cc *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (patch32 b-cc (a64-b-cc (ash (- *s295-emit-pc* b-cc) -2))))
    (emit (a64-strw 11 21 +rec-tick-mono+))
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-magic+))
    (emit (a64-dsb-ish))
    (emit (a64-svc +svc-exit+))

    ;; ====================================================================
    ;; CORES 1..3
    ;; ====================================================================
    (patch32 b-sec (a64-cbnz-w 19 (ash (- *s295-emit-pc* b-sec) -2))))

  ;; Stage 2: wait for Core 0 mappings, read heap/phys/shm, inc mem_readers
  (let ((w-mem *s295-emit-pc*))
    (emit (a64-ldrw 9 20 +mb-mem-ready+))
    (emit (a64-cbz-w 9 (ash (- w-mem *s295-emit-pc*) -2))))
  (emit-imm32 9 +heap-va+)
  (emit (a64-ldrw 10 9 0))
  (emit (a64-strw 10 21 +rec-heap-r+))
  (emit-imm32 9 +phys-va+)
  (emit (a64-ldrw 10 9 0))
  (emit (a64-strw 10 21 +rec-phys-r0+))
  (emit (a64-ldrw 10 9 +page-size+))
  (emit (a64-strw 10 21 +rec-phys-r1+))
  (emit-imm32 9 +shm-va+)
  (emit (a64-ldrw 10 9 0))
  (emit (a64-strw 10 21 +rec-shm-r0+))
  (emit (a64-ldrw 10 9 +page-size+))
  (emit (a64-strw 10 21 +rec-shm-r1+))
  (emit (a64-dsb-ish))
  (emit-imm32 10 (+ +shared+ +mb-mem-readers+))
  (emit-atomic-inc 10 11 12)

  ;; Stage 3: Core 1 loads sentinel regs and spins for pause/resume
  (emit (a64-cmp-w-imm 19 1))
  (let ((b-not-c1 *s295-emit-pc*)) (emit 0)
    (emit-imm32 22 +shared+)
    (emit-imm32 23 (+ +res-base+ #x100))
    (emit-imm32 19 +c1-x19-sent+)
    (emit-imm32 20 +c1-x20-sent+)
    (emit-imm32 21 +c1-x21-sent+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 22 +mb-core1-ready+))
    (emit (a64-dsb-ish))
    (let ((spin-c1 *s295-emit-pc*))
      (emit (a64-ldrw 9 22 +mb-core1-release+))
      (emit (a64-cbz-w 9 (ash (- spin-c1 *s295-emit-pc*) -2))))
    ;; Monotonic CNTVCT_EL0 check + magic + exit (Core 1)
    (emit (a64-mrs 3 3 14 0 2 9))
    (dotimes (_ 4) (emit (a64-nop)))
    (emit (a64-mrs 3 3 14 0 2 10))
    (emit (a64-cmp-x 10 9))
    (emit-imm32 11 0)
    (let ((b-cc *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (patch32 b-cc (a64-b-cc (ash (- *s295-emit-pc* b-cc) -2))))
    (emit (a64-strw 11 23 +rec-tick-mono+))
    (emit-imm32 9 (logior +done-magic+ 1))
    (emit (a64-strw 9 23 +rec-magic+))
    (emit (a64-dsb-ish))
    (emit (a64-svc +svc-exit+))
    (patch32 b-not-c1 (a64-b-ne (ash (- *s295-emit-pc* b-not-c1) -2))))

  ;; Cores 2..3: monotonic CNTVCT_EL0 check + magic + exit
  (emit (a64-mrs 3 3 14 0 2 9))
  (dotimes (_ 4) (emit (a64-nop)))
  (emit (a64-mrs 3 3 14 0 2 10))
  (emit (a64-cmp-x 10 9))
  (emit-imm32 11 0)
  (let ((b-cc *s295-emit-pc*)) (emit 0)
    (emit-imm32 11 1)
    (patch32 b-cc (a64-b-cc (ash (- *s295-emit-pc* b-cc) -2))))
  (emit (a64-strw 11 21 +rec-tick-mono+))
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-dsb-ish))
  (emit (a64-svc +svc-exit+)))

;; ---------------------------------------------------------------------------
;; CCPLEX EL1h (all 4 cores): MMU on, IRQ (SGI #6/#7), Unified Horizon SVCs
;; ---------------------------------------------------------------------------
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  (emit-imm32 20 +sp1-base+)
  (emit-imm32 21 0)
  (emit (a64-add-x-lsl 21 21 19 10))
  (emit (a64-sub-x 20 20 21))
  (emit (a64-mov-sp-x 20))
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))
  (emit (a64-isb))
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))
  (emit (a64-isb))
  ;; Enable Stage-1 4 KiB MMU
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm32 9 +pt-l1+)
  (emit (a64-msr 3 0 2 0 0 9))
  (emit (a64-msr 3 0 2 0 1 9))
  (emit (a64-dsb-ish))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  (emit-imm32 21 +shared+)
  (emit (a64-add-x-lsl 21 21 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))

  ;; GICD_IPRIORITYR1: SGI #6 & SGI #7 = #x20
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))

  ;; Per-core TPIDRRO_EL0 & SP_EL0
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))

  ;; Allow EL0t access to physical/virtual timers (CNTKCTL_EL1 = EL0PCTEN | EL0VCTEN = 3)
  (emit-imm32 9 3)
  (emit (a64-msr 3 0 14 1 0 9))
  (emit (a64-isb))

  ;; Drop EL1h -> EL0t (DAIF unmasked)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))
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
  ;; IRQ Handler (VBAR_EL1 + #x280 / #x480) — uses X25..X28 only
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-spx+)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))

  ;; SGI #6: Pause Core 1, save live EL0t context, WFI until SGI #7
  (emit (a64-cmp-w-imm 28 +sgi-pause+))
  (let ((b-not6 *s295-emit-pc*)) (emit 0)
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi6-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit-imm32 26 +kdata+)
    (emit (a64-strx 19 26 (+ +k-c1-ctx+ 0)))
    (emit (a64-strx 20 26 (+ +k-c1-ctx+ 8)))
    (emit (a64-strx 21 26 (+ +k-c1-ctx+ 16)))
    (emit (a64-mrs 3 0 4 0 1 27))
    (emit (a64-strx 27 26 (+ +k-c1-ctx+ 24)))
    (emit (a64-mrs 3 0 4 1 0 27))
    (emit (a64-strx 27 26 (+ +k-c1-ctx+ 32)))
    (emit (a64-mrs 3 0 4 0 0 27))
    (emit (a64-strx 27 26 (+ +k-c1-ctx+ 40)))
    (emit (a64-dsb-ish))
    (emit-imm32 27 1)
    (emit (a64-strw 27 25 +mb-core1-paused+))
    (emit (a64-dsb-ish))
    (emit (a64-daifclr-irq))
    (let ((pause-loop *s295-emit-pc*))
      (emit-imm32 26 +kdata+)
      (emit (a64-ldrw 27 26 +k-c1-pause-req+))
      (emit (a64-cbz-w 27 0))
      (let ((b-wake (- *s295-emit-pc* 4)))
        (emit (a64-wfi))
        (emit (a64-b (ash (- pause-loop *s295-emit-pc*) -2)))
        (patch32 b-wake (a64-cbz-w 27 (ash (- *s295-emit-pc* b-wake) -2)))))
    (emit (a64-daifset-irq))
    (emit-imm32 26 +kdata+)
    (emit (a64-ldrx 27 26 (+ +k-c1-ctx+ 24)))
    (emit (a64-msr 3 0 4 0 1 27))
    (emit (a64-ldrx 27 26 (+ +k-c1-ctx+ 40)))
    (emit (a64-msr 3 0 4 0 0 27))
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not6 (a64-b-ne (ash (- *s295-emit-pc* b-not6) -2))))

  ;; SGI #7: Wakeup / Resume
  (emit (a64-cmp-w-imm 28 +sgi-resume+))
  (let ((b-not7 *s295-emit-pc*)) (emit 0)
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s295-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s295-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  (when (>= *s295-emit-pc* +el1-sync-el0t+)
    (error "EL1 IRQ handler overflowed into +el1-sync-el0t+ at ~X" *s295-emit-pc*))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400) — uses X9..X18 only
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))
  (emit (a64-lsr-x-imm 15 14 26))
  (emit (a64-cmp-w-imm 15 #x15))
  (let ((b-unexp *s295-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))

    ;; SVC #0x10: GetCurrentProcessorNumber
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))
      (emit (a64-and-w-3 0 0))
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x2E: GetThreadId
    (emit (a64-cmp-w-imm 15 +svc-get-tid+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-tid-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 1))
      (emit (a64-and-w-3 1 1))
      (emit (a64-add-w-imm 1 1 +tid-base+))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x2F: GetProcessId
    (emit (a64-cmp-w-imm 15 +svc-get-pid+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-pid-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 0 +res-ok+)
      (emit-imm32 1 +pid-val+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x29: GetInfo (2, 4, 6, 11, default -> #xE001)
    (emit (a64-cmp-w-imm 15 +svc-get-info+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-getinfo-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-cmp-w-imm 0 +gi-alias-addr+))
      (let ((b-c *s295-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+) (emit-imm32 1 +alias-reg-addr+) (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s295-emit-pc* b-c) -2))))
      (emit (a64-cmp-w-imm 0 +gi-heap-addr+))
      (let ((b-c *s295-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+) (emit-imm32 1 +heap-reg-addr+) (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s295-emit-pc* b-c) -2))))
      (emit (a64-cmp-w-imm 0 +gi-total-mem+))
      (let ((b-c *s295-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+) (emit-imm64 1 +tot-mem-val+) (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s295-emit-pc* b-c) -2))))
      (emit (a64-cmp-w-imm 0 +gi-rand-ent+))
      (let ((b-c *s295-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+) (emit-imm32 1 +rand-entropy+) (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s295-emit-pc* b-c) -2))))
      (emit-imm32 0 +res-inv-arg+) (emit-imm32 1 0) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x2A: GetSystemInfo (0, 1, default -> #xE001)
    (emit (a64-cmp-w-imm 15 +svc-sysinfo+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-sysinfo-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-cmp-w-imm 0 0))
      (let ((b-c *s295-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+) (emit-imm64 1 +tot-mem-val+) (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s295-emit-pc* b-c) -2))))
      (emit (a64-cmp-w-imm 0 1))
      (let ((b-c *s295-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+) (emit-imm32 1 +used-mem-val+) (emit (a64-eret))
        (patch32 b-c (a64-b-ne (ash (- *s295-emit-pc* b-c) -2))))
      (emit-imm32 0 +res-inv-arg+) (emit-imm32 1 0) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x27: OutputDebugString(ptr=W0, len=W1)
    (emit (a64-cmp-w-imm 15 +svc-dbg-str+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-dbg-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-cmp-w-imm 1 8))
      (let ((b-bad *s295-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 0 0))
        (emit (a64-strw 12 10 (+ +k-dbg-buf+ 0)))
        (emit (a64-ldrw 12 0 4))
        (emit (a64-strw 12 10 (+ +k-dbg-buf+ 4)))
        (emit (a64-strw 1 10 +k-dbg-len+))
        (emit-imm32 11 +shared+)
        (emit (a64-strw 1 11 +mb-dbg-len+))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s295-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-arg+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x01: SetHeapSize(size=W0)
    (emit (a64-cmp-w-imm 15 +svc-set-heap+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-set-heap-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +heap-size+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s295-emit-pc*)) (emit 0)
        (emit-imm32 10 (+ +pt-l3-d0+ (* +heap-l3-idx+ 8)))
        (emit-imm32 11 (logior +heap-pa+ +pte-el0-rw+))
        (emit-imm32 12 0)
        (emit (a64-strw 11 10 0)) (emit (a64-strw 12 10 4))
        (emit-imm32 11 (logior (+ +heap-pa+ +page-size+) +pte-el0-rw+))
        (emit (a64-strw 11 10 8)) (emit (a64-strw 12 10 12))
        (emit (a64-dsb-ish))
        (emit-imm32 11 (ash +heap-va+ -12)) (emit (a64-tlbi-vae1is 11))
        (emit-imm32 11 (ash (+ +heap-va+ +page-size+) -12)) (emit (a64-tlbi-vae1is 11))
        (emit (a64-dsb-ish)) (emit (a64-isb))
        (emit-imm32 10 +kdata+) (emit-imm32 11 1)
        (emit (a64-strw 11 10 +k-heap-mapped+))
        (emit-imm32 0 +res-ok+) (emit-imm32 1 +heap-va+) (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s295-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-arg+) (emit-imm32 1 0) (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x05: MapMemory(dst=W0, src=W1, size=W2)
    (emit (a64-cmp-w-imm 15 +svc-map-mem+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-map-mem-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 (+ +pt-l3-d0+ (* +heap-l3-idx+ 8)))
      (emit (a64-ldrw 11 10 0)) (emit (a64-ldrw 12 10 4))
      (emit-imm32 10 (+ +pt-l3-d0+ (* +alias-l3-idx+ 8)))
      (emit (a64-strw 11 10 0)) (emit (a64-strw 12 10 4))
      (emit (a64-dsb-ish))
      (emit-imm32 11 (ash +alias-va+ -12)) (emit (a64-tlbi-vae1is 11))
      (emit (a64-dsb-ish)) (emit (a64-isb))
      (emit-imm32 0 +res-ok+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x06: UnmapMemory(dst=W0, src=W1, size=W2)
    (emit (a64-cmp-w-imm 15 +svc-unmap-mem+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-unmap-mem-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 (+ +pt-l3-d0+ (* +alias-l3-idx+ 8)))
      (emit-imm32 11 0)
      (emit (a64-strw 11 10 0)) (emit (a64-strw 11 10 4))
      (emit (a64-dsb-ish))
      (emit-imm32 11 (ash +alias-va+ -12)) (emit (a64-tlbi-vae1is 11))
      (emit (a64-dsb-ish)) (emit (a64-isb))
      (emit (a64-ldrw 11 10 0)) (emit (a64-ldrw 12 10 4))
      (emit (a64-orr-x 11 11 12))
      (emit-imm32 13 (+ +shared+ +mb-alias-unmap-or+))
      (emit (a64-strw 11 13 0))
      (emit-imm32 0 +res-ok+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x2B: MapPhysicalMemory(va=W0, size=W1)
    (emit (a64-cmp-w-imm 15 +svc-map-phys+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-map-phys-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 (+ +pt-l3-d0+ (* +phys-l3-idx+ 8)))
      (emit-imm32 11 (logior +phys-pa+ +pte-el0-rw+))
      (emit-imm32 12 0)
      (emit (a64-strw 11 10 0)) (emit (a64-strw 12 10 4))
      (emit-imm32 11 (logior (+ +phys-pa+ +page-size+) +pte-el0-rw+))
      (emit (a64-strw 11 10 8)) (emit (a64-strw 12 10 12))
      (emit (a64-dsb-ish))
      (emit-imm32 11 (ash +phys-va+ -12)) (emit (a64-tlbi-vae1is 11))
      (emit-imm32 11 (ash (+ +phys-va+ +page-size+) -12)) (emit (a64-tlbi-vae1is 11))
      (emit (a64-dsb-ish)) (emit (a64-isb))
      (emit-imm32 10 +kdata+) (emit-imm32 11 1)
      (emit (a64-strw 11 10 +k-phys-mapped+))
      (emit-imm32 0 +res-ok+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x2C: UnmapPhysicalMemory(va=W0, size=W1)
    (emit (a64-cmp-w-imm 15 +svc-unmap-phys+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-unmap-phys-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 (+ +pt-l3-d0+ (* +phys-l3-idx+ 8)))
      (emit-imm32 11 0)
      (emit (a64-strw 11 10 0)) (emit (a64-strw 11 10 4))
      (emit (a64-strw 11 10 8)) (emit (a64-strw 11 10 12))
      (emit (a64-dsb-ish))
      (emit-imm32 11 (ash +phys-va+ -12)) (emit (a64-tlbi-vae1is 11))
      (emit-imm32 11 (ash (+ +phys-va+ +page-size+) -12)) (emit (a64-tlbi-vae1is 11))
      (emit (a64-dsb-ish)) (emit (a64-isb))
      (emit (a64-ldrw 11 10 0)) (emit (a64-ldrw 12 10 4)) (emit (a64-orr-x 11 11 12))
      (emit (a64-ldrw 12 10 8)) (emit (a64-orr-x 11 11 12))
      (emit (a64-ldrw 12 10 12)) (emit (a64-orr-x 11 11 12))
      (emit-imm32 13 (+ +shared+ +mb-phys-unmap-or+))
      (emit (a64-strw 11 13 0))
      (emit-imm32 10 +kdata+) (emit-imm32 11 0)
      (emit (a64-strw 11 10 +k-phys-mapped+))
      (emit-imm32 0 +res-ok+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x13: MapSharedMemory(handle=W0, va=W1, size=W2, perm=W3)
    (emit (a64-cmp-w-imm 15 +svc-map-shm+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-map-shm-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 (+ +pt-l3-d0+ (* +shm-l3-idx+ 8)))
      (emit-imm32 11 (logior +shm-pa+ +pte-el0-rw+))
      (emit-imm32 12 0)
      (emit (a64-strw 11 10 0)) (emit (a64-strw 12 10 4))
      (emit-imm32 11 (logior (+ +shm-pa+ +page-size+) +pte-el0-rw+))
      (emit (a64-strw 11 10 8)) (emit (a64-strw 12 10 12))
      (emit (a64-dsb-ish))
      (emit-imm32 11 (ash +shm-va+ -12)) (emit (a64-tlbi-vae1is 11))
      (emit-imm32 11 (ash (+ +shm-va+ +page-size+) -12)) (emit (a64-tlbi-vae1is 11))
      (emit (a64-dsb-ish)) (emit (a64-isb))
      (emit-imm32 10 +kdata+) (emit-imm32 11 1)
      (emit (a64-strw 11 10 +k-shm-mapped+))
      (emit-imm32 0 +res-ok+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x14: UnmapSharedMemory (handle=+shm-handle+) or ResetSignal (handle=+evt-handle+)
    (emit (a64-cmp-w-imm 15 +svc-14+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      ;; Case A: UnmapSharedMemory
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-not-shm *s295-emit-pc*)) (emit 0)
        (emit-imm32 11 (+ +shared+ +mb-unmap-shm-cnt+))
        (emit-atomic-inc 11 12 13)
        (emit-imm32 10 (+ +pt-l3-d0+ (* +shm-l3-idx+ 8)))
        (emit-imm32 11 0)
        (emit (a64-strw 11 10 0)) (emit (a64-strw 11 10 4))
        (emit (a64-strw 11 10 8)) (emit (a64-strw 11 10 12))
        (emit (a64-dsb-ish))
        (emit-imm32 11 (ash +shm-va+ -12)) (emit (a64-tlbi-vae1is 11))
        (emit-imm32 11 (ash (+ +shm-va+ +page-size+) -12)) (emit (a64-tlbi-vae1is 11))
        (emit (a64-dsb-ish)) (emit (a64-isb))
        (emit (a64-ldrw 11 10 0)) (emit (a64-ldrw 12 10 4)) (emit (a64-orr-x 11 11 12))
        (emit (a64-ldrw 12 10 8)) (emit (a64-orr-x 11 11 12))
        (emit (a64-ldrw 12 10 12)) (emit (a64-orr-x 11 11 12))
        (emit-imm32 13 (+ +shared+ +mb-shm-unmap-or+))
        (emit (a64-strw 11 13 0))
        (emit-imm32 10 +kdata+) (emit-imm32 11 0)
        (emit (a64-strw 11 10 +k-shm-mapped+))
        (emit-imm32 0 +res-ok+) (emit (a64-eret))
        (patch32 b-not-shm (a64-b-ne (ash (- *s295-emit-pc* b-not-shm) -2))))
      ;; Case B: ResetSignal
      (emit-imm32 12 +evt-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s295-emit-pc*)) (emit 0)
        (emit-imm32 11 (+ +shared+ +mb-reset-sig-cnt+))
        (emit-atomic-inc 11 12 13)
        (emit-imm32 10 +kdata+) (emit-imm32 11 0)
        (emit (a64-strw 11 10 +k-evt-sig+))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+) (emit (a64-eret))
        (patch32 b-bad (a64-b-ne (ash (- *s295-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+) (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x17: CreateEvent
    (emit (a64-cmp-w-imm 15 +svc-create-evt+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit-imm32 11 +evt-handle+) (emit (a64-strw 11 10 +k-evt-handle+))
      (emit-imm32 11 1) (emit (a64-strw 11 10 +k-evt-open+))
      (emit-imm32 11 0) (emit (a64-strw 11 10 +k-evt-sig+))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+) (emit-imm32 1 +evt-handle+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x19: SignalEvent (broadcast SGI #7 to Cores 1..3)
    (emit (a64-cmp-w-imm 15 +svc-signal-evt+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+) (emit-imm32 11 1)
      (emit (a64-strw 11 10 +k-evt-sig+))
      (emit (a64-dsb-ish))
      (emit-imm32 11 +gicd+) (emit-imm32 12 +sgir-sec-7+)
      (emit (a64-strw 12 11 #xF00))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x12: ClearEvent
    (emit (a64-cmp-w-imm 15 +svc-clear-evt+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-clear-evt-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+) (emit-imm32 11 0)
      (emit (a64-strw 11 10 +k-evt-sig+))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization (non-blocking poll with timeout=0)
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-evt-sig+))
      (emit (a64-cbz-w 12 0))
      (let ((b-to (- *s295-emit-pc* 4)))
        (emit-imm32 0 +res-ok+) (emit-imm32 1 0) (emit (a64-eret))
        (patch32 b-to (a64-cbz-w 12 (ash (- *s295-emit-pc* b-to) -2)))
        (emit-imm32 11 (+ +shared+ +mb-timeout-cnt+))
        (emit-atomic-inc 11 12 13)
        (emit-imm32 0 +res-timed-out+) (emit-imm32 1 0) (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x2D: SetThreadActivity(handle=W0, activity=W1)
    (emit (a64-cmp-w-imm 15 +svc-set-act+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-activity-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-cmp-w-imm 1 1))
      (let ((b-not-pause *s295-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+) (emit-imm32 12 1) (emit (a64-strw 12 10 +k-c1-pause-req+))
        (emit-imm32 10 +shared+) (emit-imm32 12 0) (emit (a64-strw 12 10 +mb-core1-paused+))
        (emit (a64-dsb-ish))
        (emit-imm32 11 +gicd+) (emit-imm32 12 +sgir-c1-6+) (emit (a64-strw 12 11 #xF00))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+) (emit (a64-eret))
        (patch32 b-not-pause (a64-b-ne (ash (- *s295-emit-pc* b-not-pause) -2))))
      (emit-imm32 10 +kdata+) (emit-imm32 12 0) (emit (a64-strw 12 10 +k-c1-pause-req+))
      (emit (a64-dsb-ish))
      (emit-imm32 11 +gicd+) (emit-imm32 12 +sgir-c1-7+) (emit (a64-strw 12 11 #xF00))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x34: GetThreadContext3(out_buf=W0, handle=W1)
    (emit (a64-cmp-w-imm 15 +svc-get-ctx3+))
    (let ((b-next *s295-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-getctx-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      (dotimes (i 5)
        (let ((off (* i 8)))
          (emit (a64-ldrx 12 10 (+ +k-c1-ctx+ off)))
          (emit (a64-strx 12 0 off))))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+) (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s295-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s295-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s295-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4) (emit (a64-strw 14 13 #x05C))
        (emit-imm32 14 +done-mark+) (emit (a64-strw 14 13 #x060))
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1) (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s295-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2))))

  (when (>= *s295-emit-pc* +el1-unexp+)
    (error "EL1 sync handler overflowed into +el1-unexp+ at ~X" *s295-emit-pc*)))

(defun read-kdata-ascii (off len)
  (let ((s (make-string len)))
    (dotimes (i len s)
      (let* ((w (r32 (+ +kdata+ off (* (ash i -2) 4))))
             (b (logand (ash w (* -8 (logand i 3))) #xFF)))
        (setf (char s i) (code-char b))))))

;; ---------------------------------------------------------------------------
;; Test runner
;; ---------------------------------------------------------------------------
(defun run-test ()
  (soc-reset)
  (dotimes (i 128)  (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256)  (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512)  (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128)  (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 2048) (w32 (+ +heap-pa+ (* i 4)) 0))
  (dotimes (i 2048) (w32 (+ +phys-pa+ (* i 4)) 0))
  (dotimes (i 2048) (w32 (+ +shm-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 600000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (let ((rb0 (+ +res-base+ #x000))
        (rb1 (+ +res-base+ #x100))
        (rb2 (+ +res-base+ #x200))
        (rb3 (+ +res-base+ #x300)))
    (check "Stage 1: 4-core boot, procnum/tid/pid, GetInfo, GetSystemInfo, OutputDebugString"
           (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 12))
                 (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 12))
                 (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 12))
                 (r32 (+ +shared+ +mb-cntvoff-exp+ 0)) (r32 (+ +shared+ +mb-cntvoff-exp+ 12))
                 (r32 (+ rb0 +rec-procnum+)) (r32 (+ rb1 +rec-procnum+))
                 (r32 (+ rb2 +rec-procnum+)) (r32 (+ rb3 +rec-procnum+))
                 (r32 (+ rb0 +rec-tid+)) (r32 (+ rb1 +rec-tid+))
                 (r32 (+ rb2 +rec-tid+)) (r32 (+ rb3 +rec-tid+))
                 (r32 (+ rb0 +rec-pid+)) (r32 (+ rb1 +rec-pid+))
                 (r32 (+ rb2 +rec-pid+)) (r32 (+ rb3 +rec-pid+))
                 (r32 (+ rb0 +rec-c0-gi2-res+)) (r32 (+ rb0 +rec-c0-gi2-val+))
                 (r32 (+ rb0 +rec-c0-gi4-res+)) (r32 (+ rb0 +rec-c0-gi4-val+))
                 (r32 (+ rb0 +rec-c0-gi6-res+)) (r32 (+ rb0 +rec-c0-gi6-hi+))
                 (r32 (+ rb0 +rec-c0-gi11-res+)) (r32 (+ rb0 +rec-c0-gi11-val+))
                 (r32 (+ rb0 +rec-c0-gi99-res+))
                 (r32 (+ rb0 +rec-c0-si0-res+)) (r32 (+ rb0 +rec-c0-si1-val+))
                 (r32 (+ rb0 +rec-c0-si99-res+))
                 (r32 (+ rb0 +rec-c0-dbg-res+))
                 (r32 (+ +shared+ +mb-dbg-len+))
                 (read-kdata-ascii +k-dbg-buf+ 8)
                 (r32 (+ +shared+ +mb-procnum-cnt+))
                 (r32 (+ +shared+ +mb-tid-cnt+))
                 (r32 (+ +shared+ +mb-pid-cnt+))
                 (r32 (+ +shared+ +mb-getinfo-cnt+))
                 (r32 (+ +shared+ +mb-sysinfo-cnt+))
                 (r32 (+ +shared+ +mb-dbg-cnt+)))
           (list 12 12 8 8 4 4 #x1000 #x4000
                 0 1 2 3
                 100 101 102 103
                 +pid-val+ +pid-val+ +pid-val+ +pid-val+
                 +res-ok+ +alias-reg-addr+
                 +res-ok+ +heap-reg-addr+
                 +res-ok+ 1
                 +res-ok+ +rand-entropy+
                 +res-inv-arg+
                 +res-ok+ +used-mem-val+ +res-inv-arg+
                 +res-ok+ 8 +dbg-str+
                 4 4 4 5 3 1))

    (check "Stage 2: 4-core Heap/Alias, PhysMem, multi-page SharedMem & L3 PTE teardown"
           (list (r32 (+ rb0 +rec-c0-heap-res+)) (r32 (+ rb0 +rec-c0-mapm-res+))
                 (r32 (+ rb0 +rec-c0-phym-res+)) (r32 (+ rb0 +rec-c0-shm-res+))
                 (r32 (+ rb0 +rec-heap-r+)) (r32 (+ rb1 +rec-heap-r+))
                 (r32 (+ rb2 +rec-heap-r+)) (r32 (+ rb3 +rec-heap-r+))
                 (r32 (+ rb0 +rec-phys-r0+)) (r32 (+ rb0 +rec-phys-r1+))
                 (r32 (+ rb1 +rec-phys-r0+)) (r32 (+ rb1 +rec-phys-r1+))
                 (r32 (+ rb2 +rec-phys-r0+)) (r32 (+ rb2 +rec-phys-r1+))
                 (r32 (+ rb3 +rec-phys-r0+)) (r32 (+ rb3 +rec-phys-r1+))
                 (r32 (+ rb0 +rec-shm-r0+)) (r32 (+ rb0 +rec-shm-r1+))
                 (r32 (+ rb1 +rec-shm-r0+)) (r32 (+ rb1 +rec-shm-r1+))
                 (r32 (+ rb2 +rec-shm-r0+)) (r32 (+ rb2 +rec-shm-r1+))
                 (r32 (+ rb3 +rec-shm-r0+)) (r32 (+ rb3 +rec-shm-r1+))
                 (r32 (+ rb0 +rec-c0-unmapm-res+)) (r32 (+ rb0 +rec-c0-phym-un+))
                 (r32 (+ rb0 +rec-c0-shm-un+))
                 (r32 (+ +shared+ +mb-alias-unmap-or+))
                 (r32 (+ +shared+ +mb-phys-unmap-or+))
                 (r32 (+ +shared+ +mb-shm-unmap-or+))
                 (r32 (+ +pt-l3-d0+ (* #x34 8))) (r32 (+ +pt-l3-d0+ (* #x35 8)))
                 (r32 (+ +pt-l3-d0+ (* #x36 8))) (r32 (+ +pt-l3-d0+ (* #x38 8)))
                 (r32 (+ +pt-l3-d0+ (* #x39 8)))
                 (r32 (+ +shared+ +mb-set-heap-cnt+)) (r32 (+ +shared+ +mb-map-mem-cnt+))
                 (r32 (+ +shared+ +mb-unmap-mem-cnt+)) (r32 (+ +shared+ +mb-map-phys-cnt+))
                 (r32 (+ +shared+ +mb-unmap-phys-cnt+)) (r32 (+ +shared+ +mb-map-shm-cnt+))
                 (r32 (+ +shared+ +mb-unmap-shm-cnt+)))
           (list +res-ok+ +res-ok+ +res-ok+ +res-ok+
                 +heap-pat+ +heap-pat+ +heap-pat+ +heap-pat+
                 +phys-pat0+ +phys-pat1+ +phys-pat0+ +phys-pat1+
                 +phys-pat0+ +phys-pat1+ +phys-pat0+ +phys-pat1+
                 +shm-pat0+ +shm-pat1+ +shm-pat0+ +shm-pat1+
                 +shm-pat0+ +shm-pat1+ +shm-pat0+ +shm-pat1+
                 +res-ok+ +res-ok+ +res-ok+
                 0 0 0
                 0 0 0 0 0
                 1 1 1 1 1 1 1))

    (check "Stage 3: Event Clear/Reset, Pause/Resume (SGI #6/#7), GetThreadContext3, monotonic ticks"
           (list (r32 (+ rb0 +rec-c0-evt-hdl+))
                 (r32 (+ rb0 +rec-c0-w1-res+))
                 (r32 (+ rb0 +rec-c0-clr-res+))
                 (r32 (+ rb0 +rec-c0-w2-res+))
                 (r32 (+ rb0 +rec-c0-rst-res+))
                 (r32 (+ rb0 +rec-c0-w3-res+))
                 (r32 (+ +shared+ +mb-clear-evt-cnt+))
                 (r32 (+ +shared+ +mb-reset-sig-cnt+))
                 (r32 (+ +shared+ +mb-timeout-cnt+))
                 (r32 (+ rb0 +rec-c0-pause-res+))
                 (r32 (+ rb0 +rec-c0-ctx-res+))
                 (r32 (+ rb0 +rec-c0-ctx-ok+))
                 (r32 (+ rb0 +rec-c0-resum-res+))
                 (r32 (+ +shared+ +mb-activity-cnt+))
                 (r32 (+ +shared+ +mb-getctx-cnt+))
                 (>= (r32 (+ +shared+ +mb-sgi6-cnt+)) 1)
                 (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1)
                 (r32 (+ rb0 +rec-tick-mono+)) (r32 (+ rb1 +rec-tick-mono+))
                 (r32 (+ rb2 +rec-tick-mono+)) (r32 (+ rb3 +rec-tick-mono+))
                 (r32 (+ rb0 +rec-magic+)) (r32 (+ rb1 +rec-magic+))
                 (r32 (+ rb2 +rec-magic+)) (r32 (+ rb3 +rec-magic+)))
           (list +evt-handle+
                 +res-ok+ +res-ok+ +res-timed-out+ +res-ok+ +res-timed-out+
                 1 1 2
                 +res-ok+ +res-ok+ 1 +res-ok+
                 2 1 t t
                 1 1 1 1
                 +done-magic+ (logior +done-magic+ 1)
                 (logior +done-magic+ 2) (logior +done-magic+ 3))))

  (check "4-core ExitProcess, PMC_SCRATCH3/4, zero unexpected faults"
         (list (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 4 1 4 +done-mark+ 0 0 0))

  (when (zerop *s295-fails*)
    (format t "nx_coldboot_smp4_horizon_os_thread_mem_grand_milestone_slice295: all passed~%")))

(run-test)
