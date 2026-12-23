;;;; coldboot_smp4_horizon_cross_asid_nvdrv_host1x_fuse_ipc_slice307.lisp - Slice 307:
;;;;   4-Core Horizon Cross-ASID "nvd:" (nvdrv:) Sysmodule (ASID=1) <-> Client App
;;;;   (ASID=2) IPC Backed by Live Tegra X1 Host1x Syncpoints + TMRUS + FUSE + RTC
;;;;
;;;;   Phase 2 Switch/NX LLE (builds on Slice 306 + Slice 276 + Slice 277):
;;;;     - BPMP writes boot seed #xB3070004 to PMC_SCRATCH0, wakes CCPLEX Core 0, halts.
;;;;     - All 4 cores boot EL3 -> EL2h (per-core CNTVOFF_EL2) -> EL1h -> EL0t.
;;;;     - Strict dual-ASID Device MMIO + SharedMemory isolation:
;;;;       - Parent/"nvd:" Sysmodule (ASID=1, Core 0) maps Tegra X1 Host1x (#x50003000),
;;;;         TMRUS (#x60005000), RTC/PMC (#x7000E000), and FUSE (#x7000F000) EL1-only
;;;;         (+pte-el1-dev+).
;;;;       - Child/Client App (ASID=2, Cores 1..3) leaves Host1x (#x50003000), TMRUS
;;;;         (#x60005000), RTC/PMC (#x7000E000), and FUSE (#x7000F000) strictly UNMAPPED (0).
;;;;       - SharedMemory (#x00060001, backing PA #x80059000) is mapped at DISTINCT VAs:
;;;;         #x80038000 in ASID=1 and #x8003D000 in ASID=2, starting 0 and ending 0.
;;;;     - Cross-ASID "nvd:" IPC backed by live Tegra X1 hardware:
;;;;       - Core 0 writes seed #x5A5A0307 to #x80038000, calls StartProcess (SGI #7).
;;;;       - Cores 1..3 (ASID=2) connect to "nvd:" (SVC #0x1F) and send an IOCTL request
;;;;         via SVC #0x21 (SGI #3) with per-client syncpoint id (1, 2, 3) and increment
;;;;         count (core_id * 3 -> 3, 6, 9).
;;;;       - Core 0 ("nvd:", ASID=1) receives via SVC #0x43 ReplyAndReceive and invokes
;;;;         EL1-only SVC #0x32 NvdrvHost1xIoctl(sp_id, count, slot_va): increments live
;;;;         Host1x hardware syncpoint via HOST1X_SYNC_SYNCPT_CPU_INCR_0 (#x50003060),
;;;;         reads back HOST1X_SYNC_SYNCPT_0 + 4*sp_id (#x50003080 + 4*sp_id), reads live
;;;;         FUSE (#x7000F800), TMRUS (#x60005010), and RTC (#x7000E000), writes the result
;;;;         record into the client's SharedMemory slot, and returns "SFCO" reply.
;;;;       - Clients verify live syncpoint counter (3, 6, 9), non-zero FUSE & monotonic
;;;;         TMRUS, close sessions, barrier, unmap #x8003D000, verify monotonic CNTVCT_EL0,
;;;;         and exit via SVC #0x07; Core 0 unmaps #x80038000, closes #x000B0001, and exits.
;;;;     - SVC #0x07 switches TTBR0_EL1 to ASID=1 (+pt-l1-parent+) before the 4th core writes
;;;;       PMC_SCRATCH3/4, so #x7000E000 stays strictly unmapped (0) in ASID=2.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-smp4-horizon-cross-asid-nvdrv-host1x-fuse-ipc-slice307
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-cross-asid-nvdrv-host1x-fuse-ipc-slice307)

(defvar *s307-fails* 0)
(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn
        (incf *s307-fails*)
        (format t "FAIL ~a: got=~s want=~s~%" label got want))))

;; Hardware / memory map
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +host1x-p3+     #x50003000) ; Host1x syncpoints (ASID=1 EL1-only!)
(defconstant +tmr+           #x60005000) ; TMRUS_CNTR_1US (#x010) (ASID=1 EL1-only!)
(defconstant +rtc+           #x7000E000) ; RTC BUSY/SEC/SHADOW/MS (ASID=1 EL1-only!)
(defconstant +pmc+           #x7000E400) ; PMC (shares #x7000E000 page, ASID=1 EL1-only!)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +fuse-page+     #x7000F000) ; FUSE page (ASID=1 EL1-only!)
(defconstant +fuse+          #x7000F800) ; CTRL (#x000), SKU_INFO (#x110), ODM4 (#x1D8)
(defconstant +sysctr+        #x700F0000)

;; Secure EL3 (TZRAM)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; Non-secure EL1 & shared DRAM
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80016F00)
(defconstant +sp1-base+      #x80019000)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +pt-base+       #x80020800) ; pre-seeded 16B plaintexts (4 cores x 16B)
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200

;; Separate Stage-1 device & DRAM page tables for ASID=1 (nvdrv:) vs ASID=2 (Client)
(defconstant +pt-l1-parent+     #x80024000)
(defconstant +pt-l2-dev-parent+ #x80025000)
(defconstant +pt-l3-pmc-parent+ #x80026000) ; L3[14]=RTC/PMC, L3[15]=FUSE (ASID=1 only!)
(defconstant +pt-l2-parent+     #x80027000)
(defconstant +pt-l3d0-parent+   #x80028000)
(defconstant +pt-l3-d1+         #x80029000)
(defconstant +pt-l3-gic+        #x8002A000) ; Parent: L3[3]=Host1x, L3[65]=GICD, L3[66]=GICC
(defconstant +pt-l1-child+      #x8002B000)
(defconstant +pt-l2-child+      #x8002C000)
(defconstant +pt-l3d0-child+    #x8002D000)
(defconstant +pt-l2-dev-child+  #x8002E000)
(defconstant +pt-l3-pmc-child+  #x8002F000) ; Child: L3[14]=0 (RTC/PMC), L3[15]=0 (FUSE)
(defconstant +pt-l3-tmr-parent+ #x80030000) ; Parent: L3[5]=TMRUS (#x60005000)
(defconstant +pt-l3-tmr-child+  #x80031000) ; Child: L3[5]=0 (TMRUS UNMAPPED!)
(defconstant +pt-l3-gic-child+  #x80032000) ; Child: L3[3]=0 (Host1x UNMAPPED!), L3[65..66]=GIC

;; Cross-Process SharedMemory (DIFFERENT VAs -> SAME PA #x80059000)
(defconstant +srv-shm-l3+    #x38)
(defconstant +cli-shm-l3+    #x3D)
(defconstant +srv-shm-va+    #x80038000) ; Mapped ONLY in ASID=1 ("spl:")
(defconstant +cli-shm-va+    #x8003D000) ; Mapped ONLY in ASID=2 (Client)
(defconstant +shm-pa+        #x80059000) ; Backing physical page

;; Per-client SharedMemory slot offsets (relative to shm_va + core_id * #x40)
(defconstant +slot-sp-val+     #x00) ; live Host1x syncpt counter (3, 6, 9)
(defconstant +slot-fuse-sku+   #x04) ; FUSE_SKU_INFO (#x83)
(defconstant +slot-fuse-odm4+  #x08) ; FUSE_RESERVED_ODM4 (#x204)
(defconstant +slot-fuse-ctrl+  #x0C) ; FUSE_FUSECTRL (#x00040000)
(defconstant +slot-tmrus+      #x10) ; TMRUS_CNTR_1US
(defconstant +slot-rtc-sec+    #x14) ; APBDEV_RTC_SECONDS_0
(defconstant +slot-rtc-shadow+ #x18) ; APBDEV_RTC_SHADOW_SECONDS_0
(defconstant +slot-rtc-ms+     #x1C) ; APBDEV_RTC_MILLI_SECONDS_0
(defconstant +slot-rtc-busy+   #x20) ; APBDEV_RTC_BUSY_0

;; EL1-only kernel data
(defconstant +kdata+         #x80040000) ; L3[#x40] AP=00 (EL1-only RW)

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ng-rw+ #xF43)      ; Normal WB, nG=1, AP=01 (per-ASID EL1/EL0 RW)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 & EL0
(defconstant +vbar-el2+      #x80060000)
(defconstant +el2-unexp+     #x80060A00)
(defconstant +el2-entry+     #x80062000)
(defconstant +sp2-base+      #x80064800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211000) ; stride #x2000 per core

;; System constants
(defconstant +scr-el3-ns+    #x505)              ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1 (16-bit ASID)
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005)         ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000)         ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E)         ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; GICv2 SGI #3 (IPC to Core 0) & SGI #7 (StartProcess to Cores 1..3)
(defconstant +sgi-ipc+       3)
(defconstant +sgi-start+     7)
(defconstant +isenabler0+    #x00000088) ; SGI #3 & SGI #7
(defconstant +iprio-r0+      #x20000000) ; ID 3 (SGI #3) = #x20
(defconstant +iprio-r1+      #x20000000) ; ID 7 (SGI #7) = #x20
(defconstant +sgir-core0-3+  #x00018003) ; TargetList=CPU0 (0x1), NSATT=1, INTID=3
(defconstant +sgir-sec-7+    #x000E8007) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=7

;; Test markers & Horizon constants
(defconstant +boot-seed+     #xB3070004)
(defconstant +done-mark+     #xD3070000)
(defconstant +done-magic+    #x4E564400) ; "NVD\0"
(defconstant +shm-seed-val+  #x5A5A0307)
(defconstant +port-nvd+      #x3A64766E) ; "nvd:"
(defconstant +sess-hdl-base+ #x00010000) ; atomic inc yields #x00010001..#x00010003
(defconstant +shm-handle+    #x00060001)
(defconstant +shm-size+      #x1000)
(defconstant +proc-handle+   #x000B0001)
(defconstant +sfci-magic+    #x49434653) ; "SFCI"
(defconstant +sfco-magic+    #x4F434653) ; "SFCO"

(defconstant +res-ok+        #x0000)
(defconstant +res-inv-arg+   #xE001)
(defconstant +res-inv-hdl+   #xE401)
(defconstant +res-inv-state+ #xE601)

(defconstant +parent-pid+    1)
(defconstant +child-pid+     2)
(defconstant +parent-asid+   1)
(defconstant +child-asid+    2)
(defconstant +main-prio+     44)
(defconstant +stack-size+    #x1000)
(defconstant +proc-state-created+ 0)
(defconstant +proc-state-running+ 1)

;; Expected Tegra X1 FUSE hardware values (verified in Slice 276)
(defconstant +fuse-ctrl-ok+  #x00040000)
(defconstant +fuse-sku-want+ #x83)
(defconstant +fuse-odm4-want+ #x204)

;; TLS IPC buffer offsets (relative to TPIDRRO_EL0)
(defconstant +tls-magic+     #x00)
(defconstant +tls-cmd-res+   #x04)
(defconstant +tls-arg-val+   #x08)

;; SVCs
(defconstant +svc-exit+          #x07)
(defconstant +svc-procnum+       #x10)
(defconstant +svc-map-shm+       #x13)
(defconstant +svc-unmap-shm+     #x14)
(defconstant +svc-close-hdl+     #x16)
(defconstant +svc-wait-sync+     #x18)
(defconstant +svc-connect-port+  #x1F)
(defconstant +svc-send-sync+     #x21)
(defconstant +svc-nvdrv-ioctl+   #x32) ; ASID=1 Core 0 only: live Host1x syncpt + FUSE + TMRUS + RTC
(defconstant +svc-reply-and-rcv+ #x43)
(defconstant +svc-create-proc+   #x79)
(defconstant +svc-start-proc+    #x7A)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+         #x000) ; 4 words
(defconstant +mb-el2-cur+         #x010) ; 4 words
(defconstant +mb-el1-cur+         #x020) ; 4 words
(defconstant +mb-el1-tls+         #x030) ; 4 words
(defconstant +mb-cntvoff-exp+     #x040) ; 4 words
(defconstant +mb-ring-lock+       #x050)
(defconstant +mb-ring-head+       #x054)
(defconstant +mb-ring-tail+       #x058)
(defconstant +mb-ipc-processed+   #x05C) ; expect 3
(defconstant +mb-sgi3-cnt+        #x060)
(defconstant +mb-sgi3-last-iar+   #x064)
(defconstant +mb-sgi7-cnt+        #x068)
(defconstant +mb-sgi7-last-iar+   #x06C)
(defconstant +mb-svc-done-cnt+    #x070) ; expect 4
(defconstant +mb-done-flag+       #x074)
(defconstant +mb-unexp-cnt+       #x078)
(defconstant +mb-unexp-esr+       #x07C)
(defconstant +mb-unexp-el+        #x080)
(defconstant +mb-procnum-cnt+     #x084) ; expect 4
(defconstant +mb-create-proc-cnt+ #x088) ; expect 1
(defconstant +mb-start-proc-cnt+  #x08C) ; expect 1
(defconstant +mb-map-shm-cnt+     #x090) ; expect 4
(defconstant +mb-unmap-shm-cnt+   #x094) ; expect 4
(defconstant +mb-conn-cnt+        #x098) ; expect 3
(defconstant +mb-sync-cnt+        #x09C) ; expect 3
(defconstant +mb-rr-cnt+          #x0A0) ; expect 4
(defconstant +mb-close-sess-cnt+  #x0A4) ; expect 3
(defconstant +mb-close-proc-cnt+  #x0A8) ; expect 1
(defconstant +mb-cli-done-ipc+    #x0AC) ; barrier before clients unmap #x8003D000
(defconstant +mb-parent-asid+     #x0B0) ; 4 words
(defconstant +mb-child-asid+      #x0C0) ; 4 words
(defconstant +mb-reply-ready+     #x0D0) ; 4 words
(defconstant +mb-ring-buf+        #x0E0) ; 4 words (client core_id)
(defconstant +mb-ring-hdl+        #x0F0) ; 4 words (client session handle)
(defconstant +mb-srv-pte-lo+      #x100)
(defconstant +mb-srv-pte-hi+      #x104)
(defconstant +mb-cli-pte-lo+      #x108)
(defconstant +mb-cli-pte-hi+      #x10C)
(defconstant +mb-host1x-ops-cnt+  #x110) ; expect 3
(defconstant +mb-srv-sp-val+      #x120) ; 4 words: syncpt val returned to Core 0
(defconstant +mb-srv-fuse-sku+    #x130) ; 4 words: FUSE_SKU_INFO returned to Core 0
(defconstant +mb-srv-tmrus+       #x140) ; 4 words: TMRUS_CNTR_1US returned to Core 0
(defconstant +mb-srv-rtc-sec+     #x150) ; 4 words: RTC_SECONDS returned to Core 0

;; Per-core result record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-procnum-ok+      #x00)
(defconstant +rec-done-magic+      #x04)
;; Core 0 ("nvd:" Server, ASID=1)
(defconstant +rec-c0-create-res+   #x10)
(defconstant +rec-c0-proc-hdl+     #x14)
(defconstant +rec-c0-map-res+      #x18)
(defconstant +rec-c0-start-res+    #x1C)
(defconstant +rec-c0-served+       #x20)
(defconstant +rec-c0-bad-sfci+     #x24)
(defconstant +rec-c0-final-rr-res+ #x28)
(defconstant +rec-c0-unmap-res+    #x2C)
(defconstant +rec-c0-close-res+    #x30)
(defconstant +rec-c0-ioctl-res+    #x34)
;; Cores 1..3 (Clients, ASID=2)
(defconstant +rec-sec-start-wres+  #x40)
(defconstant +rec-sec-map-res+     #x44)
(defconstant +rec-sec-seed-seen+   #x48)
(defconstant +rec-sec-conn-res+    #x4C)
(defconstant +rec-sec-sess-hdl+    #x50)
(defconstant +rec-sec-sync-res+    #x54)
(defconstant +rec-sec-sfco-magic+  #x58)
(defconstant +rec-sec-sfco-spval+  #x5C) ; tls-cmd-res = sp_val
(defconstant +rec-sec-sfco-tmrus+  #x60) ; tls-arg-val = tmrus
(defconstant +rec-sec-close-res+   #x64)
(defconstant +rec-sec-unmap-res+   #x68)
(defconstant +rec-sec-tick-ok+     #x6C)
(defconstant +rec-sec-slot-spval+  #x70) ; sp_val read from Client VA #x8003D000 + core*#x40 + #x00
(defconstant +rec-sec-slot-sku+    #x74) ; fuse_sku read from Client VA
(defconstant +rec-sec-slot-odm4+   #x78) ; fuse_odm4 read from Client VA
(defconstant +rec-sec-slot-ctrl+   #x7C) ; fuse_ctrl read from Client VA
(defconstant +rec-sec-slot-tmrus+  #x80) ; tmrus read from Client VA
(defconstant +rec-sec-slot-rtcsec+ #x84) ; rtc_sec read from Client VA

;; EL1-only kernel state (+kdata+)
(defconstant +k-proc-open+    #x000)
(defconstant +k-proc-pid+     #x004)
(defconstant +k-proc-asid+    #x008)
(defconstant +k-proc-state+   #x00C)
(defconstant +k-proc-prio+    #x010)
(defconstant +k-proc-stack+   #x014)
(defconstant +k-port-name+    #x020)
(defconstant +k-port-valid+   #x024)
(defconstant +k-next-handle+  #x028)
(defconstant +k-sess-table+   #x040) ; 4 slots x 16 bytes
(defconstant +k-h1x-lock+     #x100)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))
(defun read-words (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

;; ARM7TDMI helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun arm-ldr (rd rn off) (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off) (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 encoders
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-wfi ()                 #xD503207F)
(defun a64-wfe ()                 #xD503205F)
(defun a64-sev ()                 #xD503209F)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-tlbi-aside1is (rt)     (logior #xD5088340 (logand rt 31)))
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-cc (off-words)       (logior #x54000003 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hi (off-words)       (logior #x54000008 (ash (logand off-words #x7FFFF) 5)))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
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
(defun a64-lslv-w (rd rn rm)      (logior #x1AC02000 (ash rm 16) (ash rn 5) rd))
(defun a64-cbz-x (rt off-w)       (logior #xB4000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw-reg (rt rn rm)    (logior #xB8206800 (ash rm 16) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000
          (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000
          (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8)
          (ash (logand op2 7) 5) (logand rt 31)))

;; Emitter
(defvar *s307-emit-pc* 0)
(defun emit-at (addr) (setq *s307-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s307-emit-pc* insn)
  (incf *s307-emit-pc* 4))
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
(defun emit-copy-words (dst-reg src-reg n tmp-reg)
  (dotimes (i n)
    (let ((off (* i 4)))
      (emit (a64-ldrw tmp-reg src-reg off))
      (emit (a64-strw tmp-reg dst-reg off)))))
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop *s307-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s307-emit-pc*) -2)))))
(defun emit-lock-acquire (addr-reg val-reg status-reg)
  (let ((loop *s307-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-cbnz-w val-reg (ash (- loop *s307-emit-pc*) -2)))
    (emit-imm32 val-reg 1)
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s307-emit-pc*) -2)))))
(defun emit-spin-lock (lock-addr-reg tmp-reg status-reg)
  (let ((acq *s307-emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-reg 0))
    (let ((b-wait (- *s307-emit-pc* 4)))
      (emit-imm32 tmp-reg 1)
      (emit (a64-stlxr-w status-reg tmp-reg lock-addr-reg))
      (emit (a64-cbnz-w status-reg (ash (- acq *s307-emit-pc*) -2)))
      (let ((b-done *s307-emit-pc*)) (emit 0)
        (patch32 b-wait (a64-cbnz-w tmp-reg (ash (- *s307-emit-pc* b-wait) -2)))
        (emit (a64-wfe))
        (emit (a64-b (ash (- acq *s307-emit-pc*) -2)))
        (patch32 b-done (a64-b (ash (- *s307-emit-pc* b-done) -2)))))))
(defun emit-spin-unlock (lock-addr-reg tmp-reg status-reg)
  (let ((rel *s307-emit-pc*))
    (emit (a64-ldaxr-w tmp-reg lock-addr-reg))
    (emit (a64-stlxr-w status-reg 31 lock-addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- rel *s307-emit-pc*) -2))))
  (emit (a64-dsb-ish))
  (emit (a64-sev)))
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

;; Build distinct Parent (ASID=1, "nvd:" WITH Host1x, TMRUS, RTC/PMC, FUSE) and
;; Child (ASID=2, Client App WITHOUT Host1x, TMRUS, RTC/PMC, FUSE) Stage-1 4 KiB page tables.
(defun build-page-tables ()
  (dolist (pg (list +pt-l1-parent+ +pt-l2-dev-parent+ +pt-l3-pmc-parent+
                    +pt-l2-parent+ +pt-l3d0-parent+
                    +pt-l3-d1+ +pt-l3-gic+ +pt-l3-tmr-parent+
                    +pt-l1-child+ +pt-l2-dev-child+ +pt-l3-pmc-child+
                    +pt-l2-child+ +pt-l3d0-child+
                    +pt-l3-tmr-child+ +pt-l3-gic-child+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  ;; Parent (ASID=1) Device MMIO: Host1x (#x50003000), GIC, TMRUS (#x60005000),
  ;; RTC/PMC (#x7000E000), AND FUSE (#x7000F000) — all EL1-only (+pte-el1-dev+)
  (w64 (+ +pt-l2-dev-parent+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+        (* 3 8))   (logior +host1x-p3+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+        (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+        (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  (w64 (+ +pt-l2-dev-parent+ (* 256 8)) (logior +pt-l3-tmr-parent+ +pte-table+))
  (w64 (+ +pt-l3-tmr-parent+ (* 5 8))   (logior +tmr+ +pte-el1-dev+))
  (w64 (+ +pt-l2-dev-parent+ (* 384 8)) (logior +pt-l3-pmc-parent+ +pte-table+))
  (w64 (+ +pt-l3-pmc-parent+ (* 14 8))  (logior +rtc+ +pte-el1-dev+))
  (w64 (+ +pt-l3-pmc-parent+ (* 15 8))  (logior +fuse-page+ +pte-el1-dev+))
  ;; Child (ASID=2) Device MMIO: GICD & GICC ONLY
  ;; Host1x (L3[3]), TMRUS (L3[5]), RTC/PMC (L3[14]), and FUSE (L3[15]) are strictly 0!
  (w64 (+ +pt-l2-dev-child+ (* 128 8)) (logior +pt-l3-gic-child+ +pte-table+))
  (w64 (+ +pt-l3-gic-child+ (* 3 8))   0)
  (w64 (+ +pt-l3-gic-child+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic-child+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  (w64 (+ +pt-l2-dev-child+ (* 256 8)) (logior +pt-l3-tmr-child+ +pte-table+))
  (w64 (+ +pt-l3-tmr-child+ (* 5 8))   0)
  (w64 (+ +pt-l2-dev-child+ (* 384 8)) (logior +pt-l3-pmc-child+ +pte-table+))
  (w64 (+ +pt-l3-pmc-child+ (* 14 8))  0)
  (w64 (+ +pt-l3-pmc-child+ (* 15 8))  0)
  ;; L3 d1: AP=01 (#x743) everywhere for EL0 code and stacks
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; Populate both Parent and Child L1/L2/L3-d0 tables
  (dolist (tbl (list (list +pt-l1-parent+ +pt-l2-dev-parent+ +pt-l2-parent+ +pt-l3d0-parent+)
                     (list +pt-l1-child+  +pt-l2-dev-child+  +pt-l2-child+  +pt-l3d0-child+)))
    (let ((l1     (first tbl))
          (l2dev  (second tbl))
          (l2d    (third tbl))
          (l3d0   (fourth tbl)))
      (w64 (+ l1 (* 1 8)) (logior l2dev +pte-table+))
      (w64 (+ l1 (* 2 8)) (logior l2d +pte-table+))
      (w64 (+ l2d (* 0 8)) (logior l3d0 +pte-table+))
      (w64 (+ l2d (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
      (dotimes (i 512)
        (w64 (+ l3d0 (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
      ;; Shared mailbox & TLS pages (EL0 RW)
      (w64 (+ l3d0 (* #x20 8)) (logior +shared+ +pte-el0-rw+))
      (w64 (+ l3d0 (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
      ;; Cross-ASID SharedMemory slots start strictly UNMAPPED (0) in both address spaces
      (w64 (+ l3d0 (* +srv-shm-l3+ 8)) 0)
      (w64 (+ l3d0 (* +cli-shm-l3+ 8)) 0))))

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

;; Stage 2a: 4-Core EL3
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
  (let ((b-sec *s307-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s307-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #3 & #7 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = #x88 (SGI #3 & #7)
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
;; Preserves X19..X24 across SVCs (X25..X28 reserved for IRQ handler).
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-svc +svc-procnum+))
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]
  (emit (a64-mrs 3 3 13 0 3 22))                        ; X22 = TPIDRRO_EL0
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +rec-procnum-ok+))

  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s307-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: "nvd:" (nvdrv:) Sysmodule (PID=1, ASID=1, VA #x80038000, Host1x/TMRUS/FUSE/RTC mapped)
    ;; ------------------------------------------------------------
    ;; 1. CreateProcess(pid=2, asid=2) -> X0=res, X1=proc_handle
    (emit-imm32 0 +child-pid+)
    (emit-imm32 1 +child-asid+)
    (emit (a64-svc +svc-create-proc+))
    (emit (a64-strw 0 21 +rec-c0-create-res+))
    (emit (a64-strw 1 21 +rec-c0-proc-hdl+))
    (emit (a64-add-x-imm 23 1 0))

    ;; 2. MapSharedMemory(#x00060001, #x80038000, #x1000, RW=3) in ASID=1
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +srv-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 3)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-c0-map-res+))

    ;; 3. Write #x5A5A0306 to Server VA #x80038000 (PA #x80059000)
    (emit-imm32 24 +srv-shm-va+)
    (emit-imm32 9 +shm-seed-val+)
    (emit (a64-strw 9 24 0))
    (emit (a64-dsb-ish))

    ;; 4. StartProcess(proc_handle, main_prio=44, stack_size=#x1000) -> wakes Cores 1..3 (SGI #7)
    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 +main-prio+)
    (emit-imm32 2 +stack-size+)
    (emit (a64-svc +svc-start-proc+))
    (emit (a64-strw 0 21 +rec-c0-start-res+))

    ;; Reuse X23 as reply_target_handle
    (emit-imm32 23 0)

    ;; 5. "nvd:" IPC Server Loop via SVC #0x43 ReplyAndReceive + SVC #0x32 NvdrvHost1xIoctl
    (let ((srv-loop *s307-emit-pc*))
      (emit (a64-add-x-imm 0 23 0))                     ; X0 = reply_target_handle
      (emit-imm32 1 0)                                  ; X1 = no_wait (0 = block)
      (emit (a64-svc +svc-reply-and-rcv+))
      (emit (a64-add-x-imm 23 1 0))                     ; X23 = client session handle
      ;; Read "SFCI" request from Core 0's own TPIDRRO_EL0 TLS
      (emit (a64-ldrw 9 22 +tls-magic+))
      (emit (a64-ldrw 10 22 +tls-cmd-res+))             ; W10 = sp_id (client core_id = 1..3)
      (emit (a64-ldrw 13 22 +tls-arg-val+))             ; W13 = count (client core_id * 3 = 3, 6, 9)
      (emit-imm32 11 +sfci-magic+)
      (emit (a64-cmp-w 9 11))
      (let ((b-sfci-ok *s307-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 21 +rec-c0-bad-sfci+))
        (emit (a64-add-w-imm 12 12 1))
        (emit (a64-strw 12 21 +rec-c0-bad-sfci+))
        (patch32 b-sfci-ok (a64-b-eq (ash (- *s307-emit-pc* b-sfci-ok) -2))))
      ;; Invoke live Tegra X1 Host1x + FUSE + TMRUS + RTC via SVC #0x32(sp_id, count, slot_va)
      (emit (a64-add-x-imm 0 10 0))                     ; X0 = sp_id (1..3)
      (emit (a64-add-x-imm 1 13 0))                     ; X1 = count (3, 6, 9)
      (emit (a64-add-x-lsl 2 24 10 6))                  ; X2 = #x80038000 + sp_id * #x40
      (emit (a64-svc +svc-nvdrv-ioctl+))
      ;; Record SVC result and server-side observations (X1=sp_val, X2=fuse_sku, X3=tmrus, X4=rtc_sec)
      ;; Note: save sp_id from TLS again? No, SVC preserves X10! Wait: use X10 or X24 safely:
      (emit (a64-strw 0 21 +rec-c0-ioctl-res+))
      (emit (a64-ldrw 10 22 +tls-cmd-res+))             ; reload sp_id (1..3) from TLS
      (emit (a64-lsl-x-imm 12 10 2))                    ; byte offset = sp_id * 4
      (emit (a64-add-x-imm 14 20 +mb-srv-sp-val+))
      (emit (a64-strw-reg 1 14 12))
      (emit (a64-add-x-imm 14 20 +mb-srv-fuse-sku+))
      (emit (a64-strw-reg 2 14 12))
      (emit (a64-add-x-imm 14 20 +mb-srv-tmrus+))
      (emit (a64-strw-reg 3 14 12))
      (emit (a64-add-x-imm 14 20 +mb-srv-rtc-sec+))
      (emit (a64-strw-reg 4 14 12))
      ;; Write "SFCO" reply into Core 0's own TLS: tls-cmd-res = sp_val, tls-arg-val = tmrus
      (emit-imm32 11 +sfco-magic+)
      (emit (a64-strw 11 22 +tls-magic+))
      (emit (a64-strw 1 22 +tls-cmd-res+))
      (emit (a64-strw 3 22 +tls-arg-val+))
      (emit (a64-dsb-ish))
      ;; Loop until 3 clients served
      (emit (a64-ldrw 12 21 +rec-c0-served+))
      (emit (a64-add-w-imm 12 12 1))
      (emit (a64-strw 12 21 +rec-c0-served+))
      (emit (a64-cmp-w-imm 12 3))
      (emit (a64-b-cc (ash (- srv-loop *s307-emit-pc*) -2))))

    ;; 6. Final SVC #0x43 (no_wait=1) to deliver the 3rd reply
    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 1)
    (emit (a64-svc +svc-reply-and-rcv+))
    (emit (a64-strw 0 21 +rec-c0-final-rr-res+))

    ;; 7. UnmapSharedMemory(#x00060001, #x80038000, #x1000) in ASID=1
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +srv-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-c0-unmap-res+))

    ;; 8. CloseHandle(proc_handle)
    (emit (a64-ldrw 0 21 +rec-c0-proc-hdl+))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-c0-close-res+))

    ;; 9. Done magic & ExitProcess
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORES 1..3: Client App (PID=2, ASID=2, VA #x8003D000, SE UNMAPPED)
    ;; ------------------------------------------------------------
    (patch32 b-sec (a64-b-ne (ash (- *s307-emit-pc* b-sec) -2)))

    ;; 1. Wait for StartProcess (SGI #7); EL1 switches TTBR0_EL1 to ASID=2 + TLBI ASIDE1IS
    (emit-imm32 0 0)
    (emit-imm32 1 1)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-sec-start-wres+))

    ;; 2. MapSharedMemory(#x00060001, #x8003D000, #x1000, RW=3) in ASID=2
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +cli-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 3)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-sec-map-res+))

    ;; 3. Read Server's #x5A5A0307 seed from #x8003D000
    (emit-imm32 24 +cli-shm-va+)
    (emit (a64-ldrw 9 24 0))
    (emit (a64-strw 9 21 +rec-sec-seed-seen+))
    (emit (a64-dsb-ish))

    ;; 4. ConnectToNamedPort("nvd:") -> X0=res, X1=session_handle
    (emit-imm32 0 +port-nvd+)
    (emit (a64-svc +svc-connect-port+))
    (emit (a64-strw 0 21 +rec-sec-conn-res+))
    (emit (a64-strw 1 21 +rec-sec-sess-hdl+))
    (emit (a64-add-x-imm 23 1 0))

    ;; 5. Write CMIF/"SFCI" IOCTL request: sp_id = core_id, count = core_id * 3 (3, 6, 9)
    (emit-imm32 9 +sfci-magic+)
    (emit (a64-strw 9 22 +tls-magic+))
    (emit (a64-strw 19 22 +tls-cmd-res+))              ; sp_id = 1, 2, 3
    (emit (a64-add-x-lsl 9 19 19 1))                    ; count = core_id + (core_id << 1) = core_id * 3
    (emit (a64-strw 9 22 +tls-arg-val+))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-send-sync+))
    (emit (a64-strw 0 21 +rec-sec-sync-res+))

    ;; 6. Capture Server's CMIF/"SFCO" reply (sp_val, tmrus) AND read SharedMemory slot
    (emit (a64-ldrw 9 22 +tls-magic+))
    (emit (a64-strw 9 21 +rec-sec-sfco-magic+))
    (emit (a64-ldrw 9 22 +tls-cmd-res+))
    (emit (a64-strw 9 21 +rec-sec-sfco-spval+))
    (emit (a64-ldrw 9 22 +tls-arg-val+))
    (emit (a64-strw 9 21 +rec-sec-sfco-tmrus+))
    (emit (a64-add-x-lsl 12 24 19 6))                   ; &slot[core_id]
    (emit (a64-ldrw 9 12 +slot-sp-val+))
    (emit (a64-strw 9 21 +rec-sec-slot-spval+))
    (emit (a64-ldrw 9 12 +slot-fuse-sku+))
    (emit (a64-strw 9 21 +rec-sec-slot-sku+))
    (emit (a64-ldrw 9 12 +slot-fuse-odm4+))
    (emit (a64-strw 9 21 +rec-sec-slot-odm4+))
    (emit (a64-ldrw 9 12 +slot-fuse-ctrl+))
    (emit (a64-strw 9 21 +rec-sec-slot-ctrl+))
    (emit (a64-ldrw 9 12 +slot-tmrus+))
    (emit (a64-strw 9 21 +rec-sec-slot-tmrus+))
    (emit (a64-ldrw 9 12 +slot-rtc-sec+))
    (emit (a64-strw 9 21 +rec-sec-slot-rtcsec+))

    ;; 7. CloseHandle(session_handle)
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-sec-close-res+))

    ;; 8. Synchronize all 3 clients before unmapping shared ASID=2 VA #x8003D000
    (emit-imm32 11 (+ +shared+ +mb-cli-done-ipc+))
    (emit-atomic-inc 11 12 13)
    (emit (a64-dsb-ish))
    (let ((spin-cli *s307-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-cli-done-ipc+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- spin-cli *s307-emit-pc*) -2))))

    ;; 9. UnmapSharedMemory(#x00060001, #x8003D000, #x1000) in ASID=2
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +cli-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-sec-unmap-res+))

    ;; 10. Verify monotonic CNTVCT_EL0
    (emit (a64-mrs 3 3 14 0 2 9))
    (emit (a64-isb))
    (emit (a64-mrs 3 3 14 0 2 10))
    (emit (a64-cmp-x 10 9))
    (let ((b-tbad *s307-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (emit (a64-strw 11 21 +rec-sec-tick-ok+))
      (patch32 b-tbad (a64-b-cc (ash (- *s307-emit-pc* b-tbad) -2))))

    ;; 11. Done magic & ExitProcess
    (emit-imm32 9 +done-magic+)
    (emit (a64-orr-x 9 9 19))
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))))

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
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 = 3

  ;; Enable Stage-1 MMU in Parent address space (ASID = 1, SE mapped EL1-only)
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm64 9 (logior (ash +parent-asid+ 48) +pt-l1-parent+))
  (emit (a64-msr 3 0 2 0 0 9))
  (emit (a64-tlbi-vmalle1))
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))

  ;; Record initial ASID=1 from TTBR0_EL1[63:48]
  (emit (a64-mrs 3 0 2 0 0 9))
  (emit (a64-lsr-x-imm 9 9 48))
  (emit (a64-strw 9 21 +mb-parent-asid+))

  ;; NS GICv2 per-core interface + SGI #3 & #7 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r0+)
  (emit (a64-strw 9 8 #x400))                           ; GICD_IPRIORITYR0: SGI #3 = #x20
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #7 = #x20

  ;; Core 0 initializes named port "spl:" and handle allocator in +kdata+
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s307-emit-pc*)) (emit 0)
    (emit-imm32 9 +kdata+)
    (emit-imm32 10 +port-nvd+)
    (emit (a64-strw 10 9 +k-port-name+))
    (emit-imm32 10 1)
    (emit (a64-strw 10 9 +k-port-valid+))
    (emit-imm32 10 +sess-hdl-base+)
    (emit (a64-strw 10 9 +k-next-handle+))
    (emit (a64-dsb-ish))
    (patch32 b-sec (a64-b-ne (ash (- *s307-emit-pc* b-sec) -2))))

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

  ;; Spurious-safe IRQ Handler (uses X25..X28 only)
  (emit-at +el1-irq-spx+)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID

  ;; SGI #3 (IPC wakeup to Core 0)
  (emit (a64-cmp-w-imm 28 +sgi-ipc+))
  (let ((b-not3 *s307-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi3-last-iar+))
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi3-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not3 (a64-b-ne (ash (- *s307-emit-pc* b-not3) -2))))

  ;; SGI #7 (StartProcess wakeup to Cores 1..3)
  (emit (a64-cmp-w-imm 28 +sgi-start+))
  (let ((b-not7 *s307-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s307-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s307-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 (and X0..X7 for SVC returns); preserves EL0t X19..X24!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; W15 = EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *s307-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))
      (emit (a64-and-w-3 0 0))
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x32: NvdrvHost1xIoctl(X0=sp_id, X1=count, X2=slot_va)
    ;;   -> X0=res, X1=sp_val, X2=fuse_sku, X3=tmrus, X4=rtc_sec, X5=fuse_odm4, X6=fuse_ctrl, X7=rtc_ms
    ;;   ONLY permitted in ASID=1 (Core 0, where Host1x, TMRUS, FUSE, and RTC are mapped).
    (emit (a64-cmp-w-imm 15 +svc-nvdrv-ioctl+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 0 0 5 14))
      (emit (a64-and-w-3 14 14))
      (emit (a64-cbnz-w 14 0))
      (let ((b-not-c0 (- *s307-emit-pc* 4)))
        (emit-imm32 9 (+ +kdata+ +k-h1x-lock+))
        (emit-spin-lock 9 10 11)
        ;; Save slot_va in X15 (no longer needed for SVC imm)
        (emit (a64-add-x-imm 15 2 0))
        ;; Trigger live Host1x hardware syncpoint increments: count times write (1 << sp_id)
        (emit-imm32 10 +host1x-p3+)
        (emit-imm32 11 1)
        (emit (a64-lslv-w 11 11 0))                     ; W11 = 1 << sp_id
        (emit (a64-add-x-imm 12 1 0))                   ; W12 = remaining count
        (emit (a64-cbz-w 12 0))
        (let ((b-skip-inc (- *s307-emit-pc* 4))
              (inc-loop *s307-emit-pc*))
          (emit (a64-strw 11 10 #x060))                 ; HOST1X_SYNC_SYNCPT_CPU_INCR_0
          (emit (logior #x51000400 (ash 12 5) 12))       ; SUB W12, W12, #1
          (emit (a64-cbnz-w 12 (ash (- inc-loop *s307-emit-pc*) -2)))
          (patch32 b-skip-inc (a64-cbz-w 12 (ash (- *s307-emit-pc* b-skip-inc) -2))))
        ;; Read back live Host1x syncpoint counter: HOST1X_SYNC_SYNCPT_0 + 4 * sp_id
        (emit (a64-add-x-lsl 12 10 0 2))
        (emit (a64-ldrw 1 12 #x080))                    ; W1 = live sp_val (3, 6, 9)
        ;; Read live FUSE registers
        (emit-imm32 10 +fuse+)
        (emit (a64-ldrw 2 10 #x110))                    ; W2 = FUSE_SKU_INFO (#x83)
        (emit (a64-ldrw 5 10 #x1D8))                    ; W5 = FUSE_RESERVED_ODM4 (#x204)
        (emit (a64-ldrw 6 10 #x000))                    ; W6 = FUSE_FUSECTRL (#x00040000)
        ;; Read live TMRUS monotonic microsecond counter
        (emit-imm32 10 +tmr+)
        (emit (a64-ldrw 3 10 #x010))                    ; W3 = TMRUS_CNTR_1US
        ;; Read live RTC registers (latch shadow via MILLI_SECONDS read)
        (emit-imm32 10 +rtc+)
        (emit (a64-ldrw 14 10 #x004))                   ; W14 = APBDEV_RTC_BUSY_0
        (emit (a64-ldrw 7 10 #x010))                    ; W7 = APBDEV_RTC_MILLI_SECONDS_0
        (emit (a64-ldrw 13 10 #x00C))                   ; W13 = APBDEV_RTC_SHADOW_SECONDS_0
        (emit (a64-ldrw 4 10 #x008))                    ; W4 = APBDEV_RTC_SECONDS_0
        ;; Write results into client SharedMemory slot [slot_va + #x00 .. #x20]
        (emit (a64-strw 1 15 +slot-sp-val+))
        (emit (a64-strw 2 15 +slot-fuse-sku+))
        (emit (a64-strw 5 15 +slot-fuse-odm4+))
        (emit (a64-strw 6 15 +slot-fuse-ctrl+))
        (emit (a64-strw 3 15 +slot-tmrus+))
        (emit (a64-strw 4 15 +slot-rtc-sec+))
        (emit (a64-strw 13 15 +slot-rtc-shadow+))
        (emit (a64-strw 7 15 +slot-rtc-ms+))
        (emit (a64-strw 14 15 +slot-rtc-busy+))
        (emit (a64-dsb-ish))
        (emit-imm32 13 (+ +shared+ +mb-host1x-ops-cnt+))
        (emit-atomic-inc 13 14 15)
        (emit-spin-unlock 9 10 11)
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-not-c0 (a64-cbnz-w 14 (ash (- *s307-emit-pc* b-not-c0) -2)))
        (emit-imm32 0 +res-inv-state+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x79: CreateProcess(pid=W0, asid=W1) -> X0=res, X1=handle
    (emit (a64-cmp-w-imm 15 +svc-create-proc+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-proc-open+))
      (emit (a64-cbnz-w 12 0))
      (let ((b-busy (- *s307-emit-pc* 4)))
        (emit-imm32 11 1)
        (emit (a64-strw 11 10 +k-proc-open+))
        (emit (a64-strw 0 10 +k-proc-pid+))
        (emit (a64-strw 1 10 +k-proc-asid+))
        (emit-imm32 11 +proc-state-created+)
        (emit (a64-strw 11 10 +k-proc-state+))
        (emit (a64-dsb-ish))
        (emit-imm32 11 (+ +shared+ +mb-create-proc-cnt+))
        (emit-atomic-inc 11 12 13)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +proc-handle+)
        (emit (a64-eret))
        (patch32 b-busy (a64-cbnz-w 12 (ash (- *s307-emit-pc* b-busy) -2)))
        (emit-imm32 0 +res-inv-state+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x7A: StartProcess(hdl=W0, main_prio=W1, stack_size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-start-proc+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s307-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-state+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-state (- *s307-emit-pc* 4)))
          (emit (a64-strw 1 10 +k-proc-prio+))
          (emit (a64-strw 2 10 +k-proc-stack+))
          (emit-imm32 11 +proc-state-running+)
          (emit (a64-strw 11 10 +k-proc-state+))
          (emit (a64-dsb-ish))
          (emit-imm32 11 (+ +shared+ +mb-start-proc-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-sec-7+)
          (emit (a64-strw 12 11 #xF00))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-state (a64-cbnz-w 12 (ash (- *s307-emit-pc* b-state) -2)))
          (emit-imm32 0 +res-inv-state+)
          (emit (a64-eret)))
        (patch32 b-bad (a64-b-ne (ash (- *s307-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x13: MapSharedMemory(hdl=W0, va=X1, size=X2, perm=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-map-shm+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s307-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s307-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s307-emit-pc* 4)))
            ;; Server (ASID=1): va must be #x80038000
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-s *s307-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8)))
              (emit-imm64 12 (logior +shm-pa+ +pte-el0-ng-rw+))
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +parent-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 10 +shared+)
              (emit (a64-strw 12 10 +mb-srv-pte-lo+))
              (emit (a64-lsr-x-imm 13 12 32))
              (emit (a64-strw 13 10 +mb-srv-pte-hi+))
              (emit-imm32 11 (+ +shared+ +mb-map-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-s (a64-b-ne (ash (- *s307-emit-pc* b-bad-s) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            ;; Client (ASID=2): va must be #x8003D000
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s307-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-c *s307-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-child+ (* +cli-shm-l3+ 8)))
              (emit-imm64 12 (logior +shm-pa+ +pte-el0-ng-rw+))
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +child-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 10 +shared+)
              (emit (a64-strw 12 10 +mb-cli-pte-lo+))
              (emit (a64-lsr-x-imm 13 12 32))
              (emit (a64-strw 13 10 +mb-cli-pte-hi+))
              (emit-imm32 11 (+ +shared+ +mb-map-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-c (a64-b-ne (ash (- *s307-emit-pc* b-bad-c) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s307-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s307-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x14: UnmapSharedMemory(hdl=W0, va=X1, size=X2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-shm+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s307-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s307-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s307-emit-pc* 4)))
            ;; Server (ASID=1): unmap L3[#x38]
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-s *s307-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8)))
              (emit-imm32 12 0)
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +parent-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 11 (+ +shared+ +mb-unmap-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-s (a64-b-ne (ash (- *s307-emit-pc* b-bad-s) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            ;; Client (ASID=2): unmap L3[#x3D]
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s307-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-c *s307-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-child+ (* +cli-shm-l3+ 8)))
              (emit-imm32 12 0)
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +child-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              (emit-imm32 11 (+ +shared+ +mb-unmap-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-c (a64-b-ne (ash (- *s307-emit-pc* b-bad-c) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s307-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s307-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x1F: ConnectToNamedPort(name_u32 = W0) -> X0=res, X1=session_handle
    (emit (a64-cmp-w-imm 15 +svc-connect-port+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-conn-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-port-valid+))
      (emit (a64-cbz-w 12 0))
      (let ((b-inv1 (- *s307-emit-pc* 4)))
        (emit (a64-ldrw 12 10 +k-port-name+))
        (emit (a64-cmp-w 0 12))
        (let ((b-inv2 *s307-emit-pc*)) (emit 0)
          (emit-imm32 11 (+ +kdata+ +k-next-handle+))
          (emit-atomic-inc 11 12 13)
          (emit (a64-and-w-3 13 12))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-strw 12 10 #x00))
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-strw 14 10 #x04))
          (emit-imm32 14 1)
          (emit (a64-strw 14 10 #x08))
          (emit-imm32 14 0)
          (emit (a64-strw 14 10 #x0C))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-add-x-imm 1 12 0))
          (emit (a64-eret))
          (patch32 b-inv1 (a64-cbz-w 12 (ash (- *s307-emit-pc* b-inv1) -2)))
          (patch32 b-inv2 (a64-b-ne (ash (- *s307-emit-pc* b-inv2) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit-imm32 1 0)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x21: SendSyncRequest(handle = W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-send-sync+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-sync-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 (+ +sess-hdl-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s307-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +sess-hdl-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s307-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s307-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s307-emit-pc* 4)))
              (emit (a64-ldrw 12 10 #x0C))
              (emit (a64-add-w-imm 12 12 1))
              (emit (a64-strw 12 10 #x0C))
              ;; Enqueue (core_id, handle) under ring lock & fire SGI #3 to Core 0
              (emit (a64-mrs 3 0 0 0 5 14))
              (emit (a64-and-w-3 14 14))
              (emit-imm32 11 (+ +shared+ +mb-ring-lock+))
              (emit-lock-acquire 11 12 13)
              (emit-imm32 10 +shared+)
              (emit (a64-ldrw 12 10 +mb-ring-head+))
              (emit (a64-add-x-imm 13 10 +mb-ring-buf+))
              (emit (a64-add-x-lsl 13 13 12 2))
              (emit (a64-strw 14 13 0))
              (emit (a64-add-x-imm 13 10 +mb-ring-hdl+))
              (emit (a64-add-x-lsl 13 13 12 2))
              (emit (a64-strw 0 13 0))
              (emit (a64-add-w-imm 12 12 1))
              (emit (a64-strw 12 10 +mb-ring-head+))
              (emit (a64-dsb-ish))
              (emit-imm32 12 0)
              (emit (a64-strw 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm32 11 +gicd+)
              (emit-imm32 12 +sgir-core0-3+)
              (emit (a64-strw 12 11 #xF00))
              (emit (a64-dsb-ish))
              ;; Wait for reply_ready[core_id] == 1
              (emit (a64-add-x-lsl 13 10 14 2))
              (let ((wait-rep *s307-emit-pc*))
                (emit (a64-ldrw 12 13 +mb-reply-ready+))
                (emit (a64-cbz-w 12 (ash (- wait-rep *s307-emit-pc*) -2))))
              (emit (a64-dsb-ish))
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-cc (ash (- *s307-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-hi (ash (- *s307-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s307-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s307-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-hdl+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x43: ReplyAndReceive(reply_target_handle = W0, no_wait = W1) -> X0=res, X1=client_hdl
    (emit (a64-cmp-w-imm 15 +svc-reply-and-rcv+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-rr-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; 1) Reply stage: if W0 != 0, copy Core 0 TLS -> client TLS
      (emit (a64-cbz-w 0 0))
      (let ((b-no-reply (- *s307-emit-pc* 4)))
        (emit-imm32 12 (+ +sess-hdl-base+ 1))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad1 *s307-emit-pc*)) (emit 0)
          (emit-imm32 12 (+ +sess-hdl-base+ 3))
          (emit (a64-cmp-w 0 12))
          (let ((b-bad2 *s307-emit-pc*)) (emit 0)
            (emit (a64-and-w-3 13 0))
            (emit-imm32 10 (+ +kdata+ +k-sess-table+))
            (emit (a64-add-x-lsl 10 10 13 4))
            (emit (a64-ldrw 12 10 #x00))
            (emit (a64-cmp-w 12 0))
            (let ((b-bad3 *s307-emit-pc*)) (emit 0)
              (emit (a64-ldrw 14 10 #x04))
              (emit-imm32 11 +tls-base+)
              (emit (a64-add-x-lsl 12 11 14 9))
              (emit (a64-ldrw 13 11 +tls-magic+))
              (emit (a64-strw 13 12 +tls-magic+))
              (emit (a64-ldrw 13 11 +tls-cmd-res+))
              (emit (a64-strw 13 12 +tls-cmd-res+))
              (emit (a64-ldrw 13 11 +tls-arg-val+))
              (emit (a64-strw 13 12 +tls-arg-val+))
              (emit-imm32 10 +shared+)
              (emit (a64-add-x-lsl 15 10 14 2))
              (emit (a64-dsb-ish))
              (emit-imm32 13 1)
              (emit (a64-strw 13 15 +mb-reply-ready+))
              (emit (a64-ldrw 13 10 +mb-ipc-processed+))
              (emit (a64-add-w-imm 13 13 1))
              (emit (a64-strw 13 10 +mb-ipc-processed+))
              (emit (a64-dsb-ish))
              (let ((b-after-reply *s307-emit-pc*)) (emit 0)
                (patch32 b-bad1 (a64-b-cc (ash (- *s307-emit-pc* b-bad1) -2)))
                (patch32 b-bad2 (a64-b-hi (ash (- *s307-emit-pc* b-bad2) -2)))
                (patch32 b-bad3 (a64-b-ne (ash (- *s307-emit-pc* b-bad3) -2)))
                (emit-imm32 0 +res-inv-hdl+)
                (emit-imm32 1 0)
                (emit (a64-eret))
                (patch32 b-after-reply (a64-b (ash (- *s307-emit-pc* b-after-reply) -2)))))))
        (patch32 b-no-reply (a64-cbz-w 0 (ash (- *s307-emit-pc* b-no-reply) -2))))
      ;; 2) If no_wait != 0, return immediately
      (emit (a64-cbz-w 1 0))
      (let ((b-do-rcv (- *s307-emit-pc* 4)))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-do-rcv (a64-cbz-w 1 (ash (- *s307-emit-pc* b-do-rcv) -2))))
      ;; 3) Receive stage: save/restore ELR_EL1 & SPSR_EL1 around DAIFClr #2 / WFI
      (emit-imm32 10 +shared+)
      (emit (a64-mrs 3 0 4 0 1 17))
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-daifclr-irq))
      (let ((wait-req *s307-emit-pc*))
        (emit (a64-ldrw 12 10 +mb-ring-head+))
        (emit (a64-ldrw 13 10 +mb-ring-tail+))
        (emit (a64-cmp-w 13 12))
        (let ((b-have-req *s307-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait-req *s307-emit-pc*) -2)))
          (patch32 b-have-req (a64-b-cc (ash (- *s307-emit-pc* b-have-req) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))
      (emit (a64-msr 3 0 4 0 0 18))
      ;; Pop (req_core, req_handle) and copy client TLS -> Core 0 TLS
      (emit (a64-ldrw 13 10 +mb-ring-tail+))
      (emit (a64-add-x-imm 14 10 +mb-ring-buf+))
      (emit (a64-add-x-lsl 14 14 13 2))
      (emit (a64-ldrw 14 14 0))
      (emit (a64-add-x-imm 15 10 +mb-ring-hdl+))
      (emit (a64-add-x-lsl 15 15 13 2))
      (emit (a64-ldrw 1 15 0))
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 10 +mb-ring-tail+))
      (emit-imm32 11 +tls-base+)
      (emit (a64-add-x-lsl 12 11 14 9))
      (emit (a64-ldrw 13 12 +tls-magic+))
      (emit (a64-strw 13 11 +tls-magic+))
      (emit (a64-ldrw 13 12 +tls-cmd-res+))
      (emit (a64-strw 13 11 +tls-cmd-res+))
      (emit (a64-ldrw 13 12 +tls-arg-val+))
      (emit (a64-strw 13 11 +tls-arg-val+))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(hdl=W0) -> handles proc_handle AND session handles
    (emit (a64-cmp-w-imm 15 +svc-close-hdl+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-not-proc *s307-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-pclosed (- *s307-emit-pc* 4)))
          (emit-imm32 11 0)
          (emit (a64-strw 11 10 +k-proc-open+))
          (emit-imm32 11 (+ +shared+ +mb-close-proc-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-pclosed (a64-cbz-w 12 (ash (- *s307-emit-pc* b-pclosed) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit (a64-eret)))
        (patch32 b-not-proc (a64-b-ne (ash (- *s307-emit-pc* b-not-proc) -2))))
      (emit-imm32 12 (+ +sess-hdl-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s307-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +sess-hdl-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s307-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s307-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s307-emit-pc* 4)))
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 #x08))
              (emit-imm32 11 (+ +shared+ +mb-close-sess-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-cc (ash (- *s307-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-hi (ash (- *s307-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s307-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s307-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-hdl+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(mode=0: StartProcess via SGI #7 -> switch TTBR0_EL1 to ASID=2)
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s307-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-mrs 3 0 4 0 1 17))
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-daifclr-irq))
      (let ((wait0 *s307-emit-pc*))
        (emit (a64-ldrw 12 10 +k-proc-state+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-woke0 (- *s307-emit-pc* 4)))
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait0 *s307-emit-pc*) -2)))
          (patch32 b-woke0 (a64-cbnz-w 12 (ash (- *s307-emit-pc* b-woke0) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))
      (emit (a64-msr 3 0 4 0 0 18))
      ;; Switch this core's TTBR0_EL1 to Child (ASID=2, SE UNMAPPED) + TLBI ASIDE1IS
      (emit-imm64 11 (logior (ash +child-asid+ 48) +pt-l1-child+))
      (emit (a64-msr 3 0 2 0 0 11))
      (emit (a64-dsb-ish))
      (emit-imm64 11 (ash +child-asid+ 48))
      (emit (a64-tlbi-aside1is 11))
      (emit (a64-dsb-ish))
      (emit (a64-isb))
      ;; Record confirmed ASID=2 from TTBR0_EL1[63:48]
      (emit (a64-mrs 3 0 2 0 0 11))
      (emit (a64-lsr-x-imm 11 11 48))
      (emit (a64-mrs 3 0 0 0 5 12))
      (emit (a64-and-w-3 12 12))
      (emit-imm32 13 +shared+)
      (emit (a64-add-x-lsl 13 13 12 2))
      (emit (a64-strw 11 13 +mb-child-asid+))
      (emit-imm32 0 +res-ok+)
      (emit-imm32 1 0)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s307-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s307-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s307-emit-pc*)) (emit 0)
        ;; Switch TTBR0_EL1 to ASID=1 (+pt-l1-parent+) so PMC (#x7000E400) is always mapped
        ;; even when a client core in ASID=2 (#x7000E000 strictly 0) is the 4th core to exit.
        (emit-imm64 11 (logior (ash +parent-asid+ 48) +pt-l1-parent+))
        (emit (a64-msr 3 0 2 0 0 11))
        (emit (a64-dsb-ish))
        (emit (a64-tlbi-vmalle1))
        (emit (a64-dsb-ish))
        (emit (a64-isb))
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD3070000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s307-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 160)  (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256)  (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512)  (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 160)  (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +shm-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 1200000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h (CNTVOFF_EL2) -> EL1h with ASID=1/2 and distinct TPIDRRO_EL0"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-parent-asid+ 0)) (r32 (+ +shared+ +mb-parent-asid+ 4))
               (r32 (+ +shared+ +mb-parent-asid+ 8)) (r32 (+ +shared+ +mb-parent-asid+ 12))
               (r32 (+ +shared+ +mb-child-asid+ 4))
               (r32 (+ +shared+ +mb-child-asid+ 8))
               (r32 (+ +shared+ +mb-child-asid+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 0)) (r32 (+ +shared+ +mb-cntvoff-exp+ 4))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 8)) (r32 (+ +shared+ +mb-cntvoff-exp+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 1 1 1
               2 2 2
               +tls-base+ (+ +tls-base+ #x200) (+ +tls-base+ #x400) (+ +tls-base+ #x600)
               #x1000 #x2000 #x3000 #x4000))

  (let ((r0 +res-base+)
        (r1 (+ +res-base+ #x100))
        (r2 (+ +res-base+ #x200))
        (r3 (+ +res-base+ #x300))
        (want-pte (logior +shm-pa+ +pte-el0-ng-rw+))
        (want-h1x-pte (logior +host1x-p3+ +pte-el1-dev+))
        (want-tmr-pte (logior +tmr+ +pte-el1-dev+))
        (want-rtc-pte (logior +rtc+ +pte-el1-dev+))
        (want-fuse-pte (logior +fuse-page+ +pte-el1-dev+)))
    (check "ASID=1 Host1x/TMRUS/RTC/FUSE mapped, ASID=2 unmapped, cross-ASID SharedMemory lifecycle clean"
           (list (r32 (+ +pt-l3-gic+        (* 3 8)))  (r32 (+ +pt-l3-gic+        (* 3 8) 4))
                 (r32 (+ +pt-l3-gic-child+  (* 3 8)))  (r32 (+ +pt-l3-gic-child+  (* 3 8) 4))
                 (r32 (+ +pt-l3-tmr-parent+ (* 5 8)))  (r32 (+ +pt-l3-tmr-parent+ (* 5 8) 4))
                 (r32 (+ +pt-l3-tmr-child+  (* 5 8)))  (r32 (+ +pt-l3-tmr-child+  (* 5 8) 4))
                 (r32 (+ +pt-l3-pmc-parent+ (* 14 8))) (r32 (+ +pt-l3-pmc-parent+ (* 14 8) 4))
                 (r32 (+ +pt-l3-pmc-child+  (* 14 8))) (r32 (+ +pt-l3-pmc-child+  (* 14 8) 4))
                 (r32 (+ +pt-l3-pmc-parent+ (* 15 8))) (r32 (+ +pt-l3-pmc-parent+ (* 15 8) 4))
                 (r32 (+ +pt-l3-pmc-child+  (* 15 8))) (r32 (+ +pt-l3-pmc-child+  (* 15 8) 4))
                 (r32 (+ r0 +rec-c0-create-res+))
                 (r32 (+ r0 +rec-c0-proc-hdl+))
                 (r32 (+ r0 +rec-c0-map-res+))
                 (r32 (+ r0 +rec-c0-start-res+))
                 (r32 (+ r0 +rec-c0-unmap-res+))
                 (r32 (+ r0 +rec-c0-close-res+))
                 (r32 (+ r1 +rec-sec-start-wres+)) (r32 (+ r2 +rec-sec-start-wres+)) (r32 (+ r3 +rec-sec-start-wres+))
                 (r32 (+ r1 +rec-sec-map-res+))    (r32 (+ r2 +rec-sec-map-res+))    (r32 (+ r3 +rec-sec-map-res+))
                 (r32 (+ r1 +rec-sec-seed-seen+))  (r32 (+ r2 +rec-sec-seed-seen+))  (r32 (+ r3 +rec-sec-seed-seen+))
                 (r32 (+ r1 +rec-sec-unmap-res+))  (r32 (+ r2 +rec-sec-unmap-res+))  (r32 (+ r3 +rec-sec-unmap-res+))
                 (r32 (+ +shared+ +mb-srv-pte-lo+)) (r32 (+ +shared+ +mb-srv-pte-hi+))
                 (r32 (+ +shared+ +mb-cli-pte-lo+)) (r32 (+ +shared+ +mb-cli-pte-hi+))
                 (r32 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8))) (r32 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8) 4))
                 (r32 (+ +pt-l3d0-parent+ (* +cli-shm-l3+ 8))) (r32 (+ +pt-l3d0-parent+ (* +cli-shm-l3+ 8) 4))
                 (r32 (+ +pt-l3d0-child+  (* +srv-shm-l3+ 8))) (r32 (+ +pt-l3d0-child+  (* +srv-shm-l3+ 8) 4))
                 (r32 (+ +pt-l3d0-child+  (* +cli-shm-l3+ 8))) (r32 (+ +pt-l3d0-child+  (* +cli-shm-l3+ 8) 4))
                 (r32 +shm-pa+)
                 (r32 (+ +shared+ +mb-map-shm-cnt+))
                 (r32 (+ +shared+ +mb-unmap-shm-cnt+)))
           (list (logand want-h1x-pte #xFFFFFFFF) 0
                 0 0
                 (logand want-tmr-pte #xFFFFFFFF) 0
                 0 0
                 (logand want-rtc-pte #xFFFFFFFF) 0
                 0 0
                 (logand want-fuse-pte #xFFFFFFFF) 0
                 0 0
                 +res-ok+ +proc-handle+ +res-ok+ +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +shm-seed-val+ +shm-seed-val+ +shm-seed-val+
                 +res-ok+ +res-ok+ +res-ok+
                 (logand want-pte #xFFFFFFFF) 0
                 (logand want-pte #xFFFFFFFF) 0
                 0 0
                 0 0
                 0 0
                 0 0
                 +shm-seed-val+
                 4 4))

    (let ((hw-ok t))
      (dolist (c '(1 2 3))
        (let* ((want-sp (* c 3))
               (slot (+ +shm-pa+ (* c #x40)))
               (rc (+ +res-base+ (* c #x100)))
               (slot-sp   (r32 (+ slot +slot-sp-val+)))
               (slot-sku  (r32 (+ slot +slot-fuse-sku+)))
               (slot-odm4 (r32 (+ slot +slot-fuse-odm4+)))
               (slot-ctrl (r32 (+ slot +slot-fuse-ctrl+)))
               (slot-tmr  (r32 (+ slot +slot-tmrus+)))
               (srv-sp    (r32 (+ +shared+ +mb-srv-sp-val+ (* c 4))))
               (srv-sku   (r32 (+ +shared+ +mb-srv-fuse-sku+ (* c 4))))
               (srv-tmr   (r32 (+ +shared+ +mb-srv-tmrus+ (* c 4))))
               (hw-sp     (r32 (+ +host1x-p3+ #x080 (* c 4)))))
          (when (or (/= hw-sp want-sp)
                    (/= slot-sp want-sp)
                    (/= srv-sp want-sp)
                    (/= (r32 (+ rc +rec-sec-sfco-magic+)) +sfco-magic+)
                    (/= (r32 (+ rc +rec-sec-sfco-spval+)) want-sp)
                    (/= (r32 (+ rc +rec-sec-slot-spval+)) want-sp)
                    (/= slot-sku +fuse-sku-want+)
                    (/= srv-sku +fuse-sku-want+)
                    (/= (r32 (+ rc +rec-sec-slot-sku+)) +fuse-sku-want+)
                    (/= slot-odm4 +fuse-odm4-want+)
                    (/= (r32 (+ rc +rec-sec-slot-odm4+)) +fuse-odm4-want+)
                    (/= slot-ctrl +fuse-ctrl-ok+)
                    (/= (r32 (+ rc +rec-sec-slot-ctrl+)) +fuse-ctrl-ok+)
                    (= slot-tmr 0)
                    (/= srv-tmr slot-tmr)
                    (/= (r32 (+ rc +rec-sec-sfco-tmrus+)) slot-tmr)
                    (/= (r32 (+ rc +rec-sec-slot-tmrus+)) slot-tmr))
            (setq hw-ok nil))))
      (check "Cross-ASID nvd: IPC + live Host1x syncpts (3,6,9), FUSE, TMRUS & RTC verified"
             (list hw-ok
                   (r32 (+ +host1x-p3+ #x080 4))
                   (r32 (+ +host1x-p3+ #x080 8))
                   (r32 (+ +host1x-p3+ #x080 12))
                   (r32 (+ r0 +rec-c0-served+))
                   (r32 (+ r0 +rec-c0-bad-sfci+))
                   (r32 (+ r0 +rec-c0-ioctl-res+))
                   (r32 (+ r0 +rec-c0-final-rr-res+))
                   (r32 (+ +shared+ +mb-ipc-processed+))
                   (r32 (+ +shared+ +mb-host1x-ops-cnt+))
                   (r32 (+ +shared+ +mb-conn-cnt+))
                   (r32 (+ +shared+ +mb-sync-cnt+))
                   (r32 (+ +shared+ +mb-rr-cnt+))
                   (r32 (+ +shared+ +mb-close-sess-cnt+))
                   (r32 (+ +shared+ +mb-close-proc-cnt+))
                   (r32 (+ r1 +rec-sec-conn-res+))  (r32 (+ r2 +rec-sec-conn-res+))  (r32 (+ r3 +rec-sec-conn-res+))
                   (r32 (+ r1 +rec-sec-sync-res+))  (r32 (+ r2 +rec-sec-sync-res+))  (r32 (+ r3 +rec-sec-sync-res+))
                   (r32 (+ r1 +rec-sec-close-res+)) (r32 (+ r2 +rec-sec-close-res+)) (r32 (+ r3 +rec-sec-close-res+))
                   (r32 (+ r1 +rec-sec-tick-ok+))   (r32 (+ r2 +rec-sec-tick-ok+))   (r32 (+ r3 +rec-sec-tick-ok+))
                   (>= (r32 (+ +shared+ +mb-sgi3-cnt+)) 1)
                   (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1)
                   (r32 (+ r0 +rec-procnum-ok+)) (r32 (+ r1 +rec-procnum-ok+))
                   (r32 (+ r2 +rec-procnum-ok+)) (r32 (+ r3 +rec-procnum-ok+))
                   (r32 (+ r0 +rec-done-magic+)) (r32 (+ r1 +rec-done-magic+))
                   (r32 (+ r2 +rec-done-magic+)) (r32 (+ r3 +rec-done-magic+)))
             (list t 3 6 9
                   3 0 +res-ok+ +res-ok+
                   3 3 3 3 4 3 1
                   +res-ok+ +res-ok+ +res-ok+
                   +res-ok+ +res-ok+ +res-ok+
                   +res-ok+ +res-ok+ +res-ok+
                   1 1 1
                   t t
                   1 1 1 1
                   +done-magic+ (logior +done-magic+ 1)
                   (logior +done-magic+ 2) (logior +done-magic+ 3)))))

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

  (when (zerop *s307-fails*)
    (format t "nx_coldboot_smp4_horizon_cross_asid_nvdrv_host1x_fuse_ipc_slice307: all passed~%")))

(run-test)
