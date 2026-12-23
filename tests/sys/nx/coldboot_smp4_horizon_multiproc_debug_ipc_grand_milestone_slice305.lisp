;;;; coldboot_smp4_horizon_multiproc_debug_ipc_grand_milestone_slice305.lisp - Slice 305:
;;;;   Grand Milestone Unified 4-Core SMP Switch/NX LLE Horizon Test:
;;;;   Multi-Process ASID=1/ASID=2 Isolation + Cross-VA SharedMemory
;;;;   + Cross-ASID Debugger (Attach/Break/Query/RW/GetCtx/SetCtx/Continue/Terminate)
;;;;   + Cross-ASID Userland IPC ("gm35") & Clean Teardown
;;;;
;;;; Unifies Slices 301, 302, 303, and 304 in one live 4-core run:
;;;;   Stage 1 (Multi-Process ASID=1/ASID=2 Isolation + Cross-VA SharedMemory):
;;;;     - Core 0 (Parent/Debugger/Server, PID=1, ASID=1) writes #x11110305 to
;;;;       Parent private VA #x8003E000 (PA #x80057000), creates Child (PID=2,
;;;;       ASID=2, #x000B0001) via SVC #0x79, verifies SVC #0x7C GetProcessInfo
;;;;       state=0 (Created), maps SharedMemory #x00060001 (PA #x80059000) at
;;;;       Server VA #x80038000 (SVC #0x13), writes #x5A5A0305, and starts Child
;;;;       via SVC #0x7A (SGI #7).
;;;;     - Cores 1..3 switch TTBR0_EL1 to ASID=2 (+pt-l1-child+) with TLBI ASIDE1IS,
;;;;       write #xC0DE0305 to Child private VA #x8003E000 (PA #x80058000), map
;;;;       #x00060001 at Client VA #x8003D000, verify #x5A5A0305, and write
;;;;       #x305C0001..#x305C0003 into #x8003D000 + core*4.
;;;;   Stage 2 (Cross-ASID Debugger):
;;;;     - Core 1 loads X19=#x19190305, X20=#x20200305, signals ready, and waits
;;;;       in SVC #0x18 mode=1.
;;;;     - Core 0 attaches (SVC #0x60 -> #x000C0001), calls SVC #0x61
;;;;       BreakDebugProcess (SGI #6), pops DebugEvents (type=0 AttachProcess,
;;;;       type=4 Exception, then #x8C01), calls SVC #0x69 QueryDebugProcessMemory
;;;;       (#x8003E000 -> state=5, perm=3), calls SVC #0x6A ReadDebugProcessMemory
;;;;       (#xC0DE0305) + SVC #0x6B WriteDebugProcessMemory (#x7A7C0305) while
;;;;       Parent VA #x8003E000 stays #x11110305, calls SVC #0x67
;;;;       GetDebugThreadContext (X19=#x19190305, X20=#x20200305) + SVC #0x68
;;;;       SetDebugThreadContext (X20=#x7A7C0305), and calls SVC #0x64
;;;;       ContinueDebugEvent (SGI #6).
;;;;     - Core 1 wakes, verifies live X19==#x19190305, X20==#x7A7C0305, and Child
;;;;       VA #x8003E000==#x7A7C0305.
;;;;   Stage 3 (Cross-ASID Userland IPC "gm35" + Teardown + TerminateDebugProcess):
;;;;     - Cores 1..3 connect to "gm35" (SVC #0x1F) and send "SFCI" (SVC #0x21,
;;;;       SGI #3); Core 0 serves all 3 via SVC #0x43 ReplyAndReceive, reading
;;;;       #x80038000 + core*4 and replying slot ^ #x474D3335 ("GM35").
;;;;     - Clients verify "SFCO", close sessions, unmap #x8003D000 (SVC #0x14),
;;;;       wait for SVC #0x62 TerminateDebugProcess (SGI #6), check monotonic
;;;;       CNTVCT_EL0, and exit via SVC #0x07.
;;;;     - Core 0 unmaps #x80038000 (SVC #0x14), calls SVC #0x62
;;;;       TerminateDebugProcess, closes #x000C0001 and #x000B0001 (SVC #0x16),
;;;;       verifies both cross-ASID L3 PTEs == 0, and exits via SVC #0x07.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-smp4-horizon-multiproc-debug-ipc-grand-milestone-slice305
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-multiproc-debug-ipc-grand-milestone-slice305)

(defvar *s305-fails* 0)
(defun check (label got want)
  (cond ((equal got want)
         (format t "ok ~A~%" label))
        (t
         (incf *s305-fails*)
         (format t "FAIL ~A: got=~S want=~S~%" label got want))))

;; Hardware addresses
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

;; TZRAM (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; EL1 (ample headroom for unified Grand Milestone SVC dispatch!)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 / #x480
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80018800) ; 16 KB headroom above +el1-sync-el0t+
(defconstant +sp1-base+      #x8001B000) ; 4 cores x #x1000 = #x8001B000..#x8001F000

;; Shared mailbox & TLS
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200

;; Shared page tables
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

;; Per-process page tables (distinct ASID=1 Parent vs ASID=2 Child)
(defconstant +pt-l1-parent+   #x80024000)
(defconstant +pt-l2-parent+   #x80027000)
(defconstant +pt-l3d0-parent+ #x80028000)
(defconstant +pt-l1-child+    #x8002B000)
(defconstant +pt-l2-child+    #x8002C000)
(defconstant +pt-l3d0-child+  #x8002D000)

;; Cross-ASID SharedMemory slots (different VAs -> same PA #x80059000)
(defconstant +srv-shm-l3+    #x38)
(defconstant +cli-shm-l3+    #x3D)
(defconstant +srv-shm-va+    #x80038000) ; Mapped ONLY in ASID=1 (Parent)
(defconstant +cli-shm-va+    #x8003D000) ; Mapped ONLY in ASID=2 (Child)
(defconstant +shm-pa+        #x80059000) ; Backing physical page

;; Private VA mapped to distinct PAs across ASID=1 / ASID=2
(defconstant +priv-l3-idx+    #x3E)
(defconstant +proc-priv-va+   #x8003E000) ; L3[#x3E] nG=1, AP=01 (EL1/EL0 RW)
(defconstant +parent-priv-pa+ #x80057000)
(defconstant +child-priv-pa+  #x80058000)

;; EL1-only kernel data
(defconstant +kdata+         #x80040000) ; L3[#x40] AP=00 (EL1-only RW)

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el0-ng-rw+ #xF43)      ; Normal WB, nG=1, AP=01 (per-ASID EL1/EL0 RW)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00
(defconstant +pte-pa-mask+   #x0000FFFFFFFFF000)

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

;; GICv2 SGI #3 (IPC), SGI #6 (Debug break/continue/terminate), & SGI #7 (StartProcess)
(defconstant +sgi-ipc+       3)
(defconstant +sgi-dbg+       6)
(defconstant +sgi-start+     7)
(defconstant +isenabler0+    #x000000C8) ; SGI #3, #6, AND #7
(defconstant +iprio-r0+      #x20000000) ; ID 3 (SGI #3) = #x20
(defconstant +iprio-r1+      #x20200000) ; ID 6 = #x20, ID 7 = #x20
(defconstant +sgir-core0-3+  #x00018003) ; TargetList=CPU0 (0x1), NSATT=1, INTID=3
(defconstant +sgir-sec-6+    #x000E8006) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=6
(defconstant +sgir-sec-7+    #x000E8007) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=7

;; Test markers & Horizon constants
(defconstant +boot-seed+         #xB3050004)
(defconstant +done-mark+         #xD3050000)
(defconstant +done-magic+        #x474D3335) ; "GM35"
(defconstant +parent-priv-val+   #x11110305)
(defconstant +child-priv-val+    #xC0DE0305)
(defconstant +shm-seed-val+      #x5A5A0305)
(defconstant +cli-slot-base+     #x305C0000) ; | core_id -> #x305C0001..#x305C0003
(defconstant +ipc-xor-key+       #x474D3335) ; "GM35"
(defconstant +port-gm35+         #x35336D67) ; "gm35"
(defconstant +c1-x19-sentinel+   #x19190305)
(defconstant +c1-x20-sentinel+   #x20200305)
(defconstant +c1-x20-mutated+    #x7A7C0305)
(defconstant +child-mem-patched+ #x7A7C0305)
(defconstant +c1-tid+            101)
(defconstant +sess-hdl-base+     #x00010000) ; atomic inc yields #x00010001..#x00010003
(defconstant +shm-handle+        #x00060001)
(defconstant +shm-size+          #x1000)
(defconstant +proc-handle+       #x000B0001)
(defconstant +dbg-handle+        #x000C0001)
(defconstant +sfci-magic+        #x49434653) ; "SFCI"
(defconstant +sfco-magic+        #x4F434653) ; "SFCO"

(defconstant +res-ok+            #x0000)
(defconstant +res-no-more-evts+  #x8C01) ; ERR_NO_MORE_EVENTS
(defconstant +res-inv-arg+       #xE001)
(defconstant +res-inv-hdl+       #xE401)
(defconstant +res-inv-state+     #xE601)

(defconstant +parent-pid+    1)
(defconstant +child-pid+     2)
(defconstant +parent-asid+   1)
(defconstant +child-asid+    2)
(defconstant +main-prio+     44)
(defconstant +stack-size+    #x1000)

(defconstant +proc-state-created+    0)
(defconstant +proc-state-running+    1)
(defconstant +proc-state-terminated+ 2)
(defconstant +dbg-evt-attach+        0) ; AttachProcess
(defconstant +dbg-evt-exception+     4) ; Exception(UserBreak)
(defconstant +mem-state-normal+      5)
(defconstant +mem-perm-rw+           3)

;; TLS offsets (within each core's #x200-byte TLS page)
(defconstant +tls-magic+     #x00)
(defconstant +tls-cmd-res+   #x04)
(defconstant +tls-arg-val+   #x08)

;; SVCs
(defconstant +svc-exit+             #x07)
(defconstant +svc-procnum+          #x10)
(defconstant +svc-map-shm+          #x13)
(defconstant +svc-unmap-shm+        #x14)
(defconstant +svc-close-hdl+        #x16)
(defconstant +svc-wait-sync+        #x18)
(defconstant +svc-connect-port+     #x1F)
(defconstant +svc-send-sync+        #x21)
(defconstant +svc-reply-and-rcv+    #x43)
(defconstant +svc-dbg-active-proc+  #x60)
(defconstant +svc-break-dbg-proc+   #x61)
(defconstant +svc-term-dbg-proc+    #x62)
(defconstant +svc-get-dbg-evt+      #x63)
(defconstant +svc-cont-dbg-evt+     #x64)
(defconstant +svc-get-dbg-thr-ctx+  #x67)
(defconstant +svc-set-dbg-thr-ctx+  #x68)
(defconstant +svc-query-dbg-mem+    #x69)
(defconstant +svc-read-dbg-mem+     #x6A)
(defconstant +svc-write-dbg-mem+    #x6B)
(defconstant +svc-create-proc+      #x79)
(defconstant +svc-start-proc+       #x7A)
(defconstant +svc-proc-info+        #x7C)

;; Shared mailbox offsets (+shared+ = #x80020000, strictly < #x400)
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
(defconstant +mb-sgi6-cnt+        #x068)
(defconstant +mb-sgi6-last-iar+   #x06C)
(defconstant +mb-sgi7-cnt+        #x070)
(defconstant +mb-sgi7-last-iar+   #x074)
(defconstant +mb-svc-done-cnt+    #x078) ; expect 4
(defconstant +mb-done-flag+       #x07C)
(defconstant +mb-unexp-cnt+       #x080)
(defconstant +mb-unexp-esr+       #x084)
(defconstant +mb-unexp-el+        #x088)
(defconstant +mb-procnum-cnt+     #x08C) ; expect 4
(defconstant +mb-create-proc-cnt+ #x090) ; expect 1
(defconstant +mb-start-proc-cnt+  #x094) ; expect 1
(defconstant +mb-proc-info-cnt+   #x098) ; expect 1
(defconstant +mb-map-shm-cnt+     #x09C) ; expect 4
(defconstant +mb-unmap-shm-cnt+   #x0A0) ; expect 4
(defconstant +mb-conn-cnt+        #x0A4) ; expect 3
(defconstant +mb-sync-cnt+        #x0A8) ; expect 3
(defconstant +mb-rr-cnt+          #x0AC) ; expect 4
(defconstant +mb-close-sess-cnt+  #x0B0) ; expect 3
(defconstant +mb-close-proc-cnt+  #x0B4) ; expect 1
(defconstant +mb-close-hdl-cnt+   #x0B8) ; expect 2 (dbg + proc)
(defconstant +mb-cli-done-ipc+    #x0BC) ; barrier before clients unmap
(defconstant +mb-child-ready-cnt+ #x0C0) ; expect 3
(defconstant +mb-dbg-attach-cnt+  #x0C4) ; expect 1
(defconstant +mb-dbg-evt-cnt+     #x0C8) ; expect 2
(defconstant +mb-dbg-break-cnt+   #x0CC) ; expect 1
(defconstant +mb-dbg-qmem-cnt+    #x0D0) ; expect 1
(defconstant +mb-dbg-read-cnt+    #x0D4) ; expect 1
(defconstant +mb-dbg-write-cnt+   #x0D8) ; expect 1
(defconstant +mb-dbg-getctx-cnt+  #x0DC) ; expect 1
(defconstant +mb-dbg-setctx-cnt+  #x0E0) ; expect 1
(defconstant +mb-dbg-cont-cnt+    #x0E4) ; expect 1
(defconstant +mb-dbg-term-cnt+    #x0E8) ; expect 1
(defconstant +mb-ctx-saved+       #x0EC) ; expect 1
(defconstant +mb-c1-verified+     #x0F0) ; expect 1
(defconstant +mb-parent-asid+     #x100) ; 4 words
(defconstant +mb-child-asid+      #x110) ; 4 words
(defconstant +mb-reply-ready+     #x120) ; 4 words
(defconstant +mb-ring-buf+        #x130) ; 4 words
(defconstant +mb-ring-hdl+        #x140) ; 4 words
(defconstant +mb-srv-pte-lo+      #x150)
(defconstant +mb-srv-pte-hi+      #x154)
(defconstant +mb-cli-pte-lo+      #x158)
(defconstant +mb-cli-pte-hi+      #x15C)
(defconstant +mb-srv-slots+       #x160) ; 4 words
(defconstant +mb-srv-replies+     #x170) ; 4 words

;; User buffers in +shared+ (after +res-base+ ends at #x80020800 -> offsets >= #x800)
(defconstant +dbg-evt-buf+        (+ +shared+ #x800)) ; +0=type, +4=pid
(defconstant +dbg-meminfo-buf+    (+ +shared+ #x810)) ; +0=base, +4=size, +8=state, +12=perm
(defconstant +dbg-ctx-buf+        (+ +shared+ #x840)) ; +0=x19(u64), +8=x20(u64), +16=elr(u64)
(defconstant +dbg-rw-buf+         (+ +shared+ #x880)) ; +0=rd_val, +4=wr_val

;; Per-core result offsets (+res-base+ + core_id * #x100)
(defconstant +rec-procnum-ok+       #x00)
(defconstant +rec-done-magic+       #x04)
;; Core 0
(defconstant +rec-c0-create-res+    #x10)
(defconstant +rec-c0-proc-hdl+      #x14)
(defconstant +rec-c0-pinfo-res+     #x18)
(defconstant +rec-c0-pinfo-state+   #x1C)
(defconstant +rec-c0-map-res+       #x20)
(defconstant +rec-c0-start-res+     #x24)
(defconstant +rec-c0-attach-res+    #x28)
(defconstant +rec-c0-dbg-hdl+       #x2C)
(defconstant +rec-c0-break-res+     #x30)
(defconstant +rec-c0-evt0-res+      #x34)
(defconstant +rec-c0-evt0-type+     #x38)
(defconstant +rec-c0-evt0-pid+      #x3C)
(defconstant +rec-c0-evt1-res+      #x40)
(defconstant +rec-c0-evt1-type+     #x44)
(defconstant +rec-c0-evt1-pid+      #x48)
(defconstant +rec-c0-evt2-res+      #x4C)
(defconstant +rec-c0-qmem-res+      #x50)
(defconstant +rec-c0-qmem-base+     #x54)
(defconstant +rec-c0-qmem-size+     #x58)
(defconstant +rec-c0-qmem-state+    #x5C)
(defconstant +rec-c0-qmem-perm+     #x60)
(defconstant +rec-c0-read-res+      #x64)
(defconstant +rec-c0-read-val+      #x68)
(defconstant +rec-c0-write-res+     #x6C)
(defconstant +rec-c0-parent-priv+   #x70)
(defconstant +rec-c0-getctx-res+    #x74)
(defconstant +rec-c0-get-x19+       #x78)
(defconstant +rec-c0-get-x20+       #x7C)
(defconstant +rec-c0-get-elr-nz+    #x80)
(defconstant +rec-c0-setctx-res+    #x84)
(defconstant +rec-c0-cont-res+      #x88)
(defconstant +rec-c0-served+        #x8C)
(defconstant +rec-c0-bad-sfci+      #x90)
(defconstant +rec-c0-final-rr-res+  #x94)
(defconstant +rec-c0-unmap-res+     #x98)
(defconstant +rec-c0-term-res+      #x9C)
(defconstant +rec-c0-close-dbg+     #xA0)
(defconstant +rec-c0-close-proc+    #xA4)
;; Cores 1..3
(defconstant +rec-sec-start-wres+   #x10)
(defconstant +rec-sec-map-res+      #x14)
(defconstant +rec-sec-seed-seen+    #x18)
(defconstant +rec-sec-cont-wres+    #x1C)
(defconstant +rec-sec-conn-res+     #x20)
(defconstant +rec-sec-sess-hdl+     #x24)
(defconstant +rec-sec-sync-res+     #x28)
(defconstant +rec-sec-sfco-magic+   #x2C)
(defconstant +rec-sec-sfco-res+     #x30)
(defconstant +rec-sec-sfco-val+     #x34)
(defconstant +rec-sec-close-res+    #x38)
(defconstant +rec-sec-unmap-res+    #x3C)
(defconstant +rec-sec-term-wres+    #x40)
(defconstant +rec-sec-tick-ok+      #x44)
(defconstant +rec-c1-x19+           #x48)
(defconstant +rec-c1-x20+           #x4C)
(defconstant +rec-c1-mem-patched+   #x50)
(defconstant +rec-c1-verify-ok+     #x54)

;; EL1-only kernel state (+kdata+)
(defconstant +k-proc-open+       #x000)
(defconstant +k-proc-pid+        #x004)
(defconstant +k-proc-asid+       #x008)
(defconstant +k-proc-state+      #x00C) ; 0=Created, 1=Running, 2=Terminated
(defconstant +k-proc-prio+       #x010)
(defconstant +k-proc-stack+      #x014)
(defconstant +k-dbg-open+        #x018)
(defconstant +k-dbg-pid+         #x01C)
(defconstant +k-dbg-evt-head+    #x020)
(defconstant +k-dbg-evt-tail+    #x024)
(defconstant +k-dbg-evt-cnt+     #x028)
(defconstant +k-dbg-break+       #x02C)
(defconstant +k-dbg-cont+        #x030)
(defconstant +k-dbg-term+        #x034)
(defconstant +k-dbg-ctx-saved+   #x038)
(defconstant +k-dbg-ctx-dirty+   #x03C)
(defconstant +k-dbg-ctx-x19+     #x040) ; u64
(defconstant +k-dbg-ctx-x20+     #x048) ; u64
(defconstant +k-dbg-ctx-elr+     #x050) ; u64
(defconstant +k-dbg-evt-q+       #x080) ; 4 entries x 8 bytes
(defconstant +k-port-name+       #x0C0)
(defconstant +k-port-valid+      #x0C4)
(defconstant +k-next-handle+     #x0C8)
(defconstant +k-sess-table+      #x100) ; 4 slots x 16 bytes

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
(defun a64-cbz-x (rt off-w)       (logior #xB4000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x (rd rn rm)       (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-x (rd rn rm)       (logior #xCA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w (rn rm)          (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir 63) 16) (ash (logand is 63) 10) (ash rn 5) rd))
(defun a64-lsr-x-imm (rd rn sh)   (a64-ubfm-x rd rn sh 63))
(defun a64-lsl-x-imm (rd rn sh)   (a64-ubfm-x rd rn (logand (- sh) 63) (- 63 sh)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrw-reg (rt rn rm)    (logior #xB8606800 (ash rm 16) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw-reg (rt rn rm)    (logior #xB8206800 (ash rm 16) (ash rn 5) rt))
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
(defvar *s305-emit-pc* 0)
(defun emit-at (addr) (setq *s305-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s305-emit-pc* insn)
  (incf *s305-emit-pc* 4))
(defun emit-imm32 (rd val)
  (let ((u (logand val #xFFFFFFFF)))
    (emit (a64-movz rd (logand u #xFFFF) 0))
    (when (not (zerop (ash u -16)))
      (emit (a64-movk rd (logand (ash u -16) #xFFFF) 1)))))
(defun emit-imm64 (rd val)
  (let ((u (logand val #xFFFFFFFFFFFFFFFF)))
    (emit (a64-movz rd (logand u #xFFFF) 0))
    (when (not (zerop (logand (ash u -16) #xFFFF)))
      (emit (a64-movk rd (logand (ash u -16) #xFFFF) 1)))
    (when (not (zerop (logand (ash u -32) #xFFFF)))
      (emit (a64-movk rd (logand (ash u -32) #xFFFF) 2)))
    (when (not (zerop (logand (ash u -48) #xFFFF)))
      (emit (a64-movk rd (logand (ash u -48) #xFFFF) 3)))))
(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (let ((loop-pc *s305-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop-pc *s305-emit-pc*) -2)))))
(defun emit-lock-acquire (addr-reg val-reg status-reg)
  (let ((loop-pc *s305-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-cbnz-w val-reg (ash (- loop-pc *s305-emit-pc*) -2)))
    (emit-imm32 val-reg 1)
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop-pc *s305-emit-pc*) -2)))))
(defun emit-bpmp-store-lit (addr-idx val-idx)
  (emit (arm-ldr 1 0 (* addr-idx 4)))
  (emit (arm-ldr 2 0 (* val-idx 4)))
  (emit (arm-str 2 1 0)))
(defun put-bpmp-lits (vals)
  (let ((a +iram-lit+))
    (dolist (v vals)
      (w32 a v)
      (incf a 4))))
(defun emit-vec-branch (base off target)
  (emit-at (+ base off))
  (emit (a64-b (ash (- target (+ base off)) -2))))
(defun emit-unexp-handler (addr el-tag)
  (emit-at addr)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +mb-unexp-cnt+)
  (emit (a64-add-x 26 25 26))
  (emit-atomic-inc 26 27 28)
  (cond ((= el-tag 6) (emit (a64-mrs 3 6 5 2 0 27)))
        ((= el-tag 4) (emit (a64-mrs 3 4 5 2 0 27)))
        (t             (emit (a64-mrs 3 0 5 2 0 27))))
  (emit (a64-strw 27 25 +mb-unexp-esr+))
  (emit-imm32 27 el-tag)
  (emit (a64-strw 27 25 +mb-unexp-el+))
  (emit (a64-dsb-ish))
  (let ((hang *s305-emit-pc*))
    (emit (a64-wfi))
    (emit (a64-b (ash (- hang *s305-emit-pc*) -2)))))

;; Walk Child's 3-level Stage-1 page table (+pt-l1-child+) for VA in X2.
;; Output: PA in X11. Clobbers X11, X12, X13, X16. Returns fail branches to patch.
(defun emit-walk-child-va ()
  (let ((fail-patches nil))
    (emit-imm32 11 +pt-l1-child+)
    (emit-imm64 16 +pte-pa-mask+)
    ;; L1: idx = (va >> 30) & #x1FF
    (emit (a64-lsr-x-imm 12 2 30))
    (emit-imm32 13 #x1FF)
    (emit (a64-and-x 12 12 13))
    (emit (a64-add-x-lsl 11 11 12 3))
    (emit (a64-ldrx 11 11 0))
    (emit-imm32 13 1)
    (emit (a64-and-x 13 11 13))
    (push *s305-emit-pc* fail-patches)
    (emit 0)
    (emit (a64-and-x 11 11 16))
    ;; L2: idx = (va >> 21) & #x1FF
    (emit (a64-lsr-x-imm 12 2 21))
    (emit-imm32 13 #x1FF)
    (emit (a64-and-x 12 12 13))
    (emit (a64-add-x-lsl 11 11 12 3))
    (emit (a64-ldrx 11 11 0))
    (emit-imm32 13 1)
    (emit (a64-and-x 13 11 13))
    (push *s305-emit-pc* fail-patches)
    (emit 0)
    (emit (a64-and-x 11 11 16))
    ;; L3: idx = (va >> 12) & #x1FF
    (emit (a64-lsr-x-imm 12 2 12))
    (emit-imm32 13 #x1FF)
    (emit (a64-and-x 12 12 13))
    (emit (a64-add-x-lsl 11 11 12 3))
    (emit (a64-ldrx 11 11 0))
    (emit-imm32 13 1)
    (emit (a64-and-x 13 11 13))
    (push *s305-emit-pc* fail-patches)
    (emit 0)
    (emit (a64-and-x 11 11 16))
    ;; Add page offset: va & #xFFF
    (emit-imm32 13 #xFFF)
    (emit (a64-and-x 12 2 13))
    (emit (a64-add-x 11 11 12))
    fail-patches))

;; Build distinct Parent (ASID=1) and Child (ASID=2) Stage-1 4 KiB page tables

;; Expects X10 = +kdata+. Clobbers X11, X12, X13.
(defun emit-dbg-evt-push (evt-type pid-reg)
  (emit (a64-ldrw 11 10 +k-dbg-evt-tail+))
  (emit (a64-add-x-imm 12 10 +k-dbg-evt-q+))
  (emit (a64-add-x-lsl 12 12 11 3))
  (emit-imm32 13 evt-type)
  (emit (a64-strw 13 12 0))
  (emit (a64-strw pid-reg 12 4))
  (emit (a64-add-w-imm 11 11 1))
  (emit (a64-and-w-3 11 11))
  (emit (a64-strw 11 10 +k-dbg-evt-tail+))
  (emit (a64-ldrw 11 10 +k-dbg-evt-cnt+))
  (emit (a64-add-w-imm 11 11 1))
  (emit (a64-strw 11 10 +k-dbg-evt-cnt+)))

;; Walk Child's 3-level Stage-1 page table (+pt-l1-child+) for VA in X2.
;; Output: raw L3 PTE in X11. Clobbers X11, X12, X13, X16.
;; Returns list of fail branch addresses to patch with cbz x13.
(defun emit-walk-child-pte ()
  (let ((fail-patches nil))
    (emit-imm32 11 +pt-l1-child+)
    (emit-imm64 16 +pte-pa-mask+)
    ;; L1: idx = (va >> 30) & #x1FF
    (emit (a64-lsr-x-imm 12 2 30))
    (emit-imm32 13 #x1FF)
    (emit (a64-and-x 12 12 13))
    (emit (a64-add-x-lsl 11 11 12 3))
    (emit (a64-ldrx 11 11 0))
    (emit-imm32 13 1)
    (emit (a64-and-x 13 11 13))
    (push *s305-emit-pc* fail-patches)
    (emit 0)
    (emit (a64-and-x 11 11 16))
    ;; L2: idx = (va >> 21) & #x1FF
    (emit (a64-lsr-x-imm 12 2 21))
    (emit-imm32 13 #x1FF)
    (emit (a64-and-x 12 12 13))
    (emit (a64-add-x-lsl 11 11 12 3))
    (emit (a64-ldrx 11 11 0))
    (emit-imm32 13 1)
    (emit (a64-and-x 13 11 13))
    (push *s305-emit-pc* fail-patches)
    (emit 0)
    (emit (a64-and-x 11 11 16))
    ;; L3: idx = (va >> 12) & #x1FF
    (emit (a64-lsr-x-imm 12 2 12))
    (emit-imm32 13 #x1FF)
    (emit (a64-and-x 12 12 13))
    (emit (a64-add-x-lsl 11 11 12 3))
    (emit (a64-ldrx 11 11 0))
    (emit-imm32 13 1)
    (emit (a64-and-x 13 11 13))
    (push *s305-emit-pc* fail-patches)
    (emit 0)
    fail-patches))

;; Stage-1 Page Tables for both Parent (ASID=1) and Child (ASID=2)
(defun build-page-tables ()
  (dolist (pg (list +pt-l2-dev+ +pt-l3-pmc+ +pt-l3-d1+ +pt-l3-gic+
                    +pt-l1-parent+ +pt-l2-parent+ +pt-l3d0-parent+
                    +pt-l1-child+  +pt-l2-child+  +pt-l3d0-child+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  ;; Device: GICD (#x50041000) & GICC (#x50042000)
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000)
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  ;; L3 d1: AP=01 (#x743) everywhere for EL0 code and stacks
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+)))
  ;; Populate both Parent and Child L1/L2/L3-d0 tables
  (dolist (tbl (list (list +pt-l1-parent+ +pt-l2-parent+ +pt-l3d0-parent+)
                     (list +pt-l1-child+  +pt-l2-child+  +pt-l3d0-child+)))
    (let ((l1   (first tbl))
          (l2d  (second tbl))
          (l3d0 (third tbl)))
      (w64 (+ l1 (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
      (w64 (+ l1 (* 2 8)) (logior l2d +pte-table+))
      (w64 (+ l2d (* 0 8)) (logior l3d0 +pte-table+))
      (w64 (+ l2d (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
      (dotimes (i 512)
        (w64 (+ l3d0 (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
      ;; Shared mailbox & TLS pages (EL0 RW)
      (w64 (+ l3d0 (* #x20 8)) (logior +shared+ +pte-el0-rw+))
      (w64 (+ l3d0 (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
      ;; Cross-ASID SharedMemory slots start UNMAPPED (0)
      (w64 (+ l3d0 (* +srv-shm-l3+ 8)) 0)
      (w64 (+ l3d0 (* +cli-shm-l3+ 8)) 0)))
  ;; Parent's private VA #x8003E000 -> +parent-priv-pa+ (nG=1, AP=01 EL0 RW)
  (w64 (+ +pt-l3d0-parent+ (* +priv-l3-idx+ 8)) (logior +parent-priv-pa+ +pte-el0-ng-rw+))
  ;; Child's private VA #x8003E000 starts UNMAPPED (0); mapped by SVC #0x79 CreateProcess!
  (w64 (+ +pt-l3d0-child+  (* +priv-l3-idx+ 8)) 0))

;; Stage 1: BPMP ARM7TDMI wakes CCPLEX Core 0 and halts (verbatim from slice303/304)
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

;; Stage 2a: 4-Core EL3 (+isenabler0+ = #xC8 for SGI #3, #6, AND #7!)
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
  (let ((b-sec *s305-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s305-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #3, #6, #7 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = #xC8 (SGI #3, #6, #7)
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

;; Stage 2b: 4-Core NS EL2 -> NS EL1h (verbatim from slice303/304)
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

;; Stage 3: 4-Core EL0t Grand Milestone Program (NO MPIDR_EL1 read in EL0t!)
;; Preserves X19..X24 across SVCs (X25..X28 reserved for IRQ handler).
;;   X19 = core_id (0..3)   [temporarily holds #x19190305 on Core 1 in Stage 2]
;;   X20 = +shared+         [temporarily holds #x20200305 -> #x7A7C0305 on Core 1 in Stage 2]
;;   X21 = +res-base+ + core_id * #x100
;;   X22 = TPIDRRO_EL0
;;   X23 = child proc handle / session handle / reply_target
;;   X24 = mapped SharedMemory VA (#x80038000 Core 0 / #x8003D000 Cores 1..3)
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-svc +svc-procnum+))                        ; X0 = core_id (0..3)
  (emit (a64-add-x-imm 19 0 0))
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))
  (emit (a64-mrs 3 3 13 0 3 22))                        ; X22 = TPIDRRO_EL0
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +rec-procnum-ok+))

  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s305-emit-pc*))
    (emit 0)

    ;; ==================================================================
    ;; CORE 0: Parent / Debugger / Server (PID=1, ASID=1)
    ;; ==================================================================
    ;; --- Stage 1: Multi-Process ASID=1 + Cross-VA SharedMemory ---
    ;; Write Parent private sentinel to #x8003E000 (PA #x80057000)
    (emit-imm32 9 +proc-priv-va+)
    (emit-imm32 10 +parent-priv-val+)
    (emit (a64-strw 10 9 0))
    (emit (a64-dsb-ish))

    ;; SVC #0x79 CreateProcess(pid=2, asid=2) -> X0=res, X1=proc_hdl
    (emit-imm32 0 +child-pid+)
    (emit-imm32 1 +child-asid+)
    (emit (a64-svc +svc-create-proc+))
    (emit (a64-strw 0 21 +rec-c0-create-res+))
    (emit (a64-strw 1 21 +rec-c0-proc-hdl+))
    (emit (a64-add-x-imm 23 1 0))

    ;; SVC #0x7C GetProcessInfo(#x000B0001, 0) -> state=0 (Created)
    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 0)
    (emit (a64-svc +svc-proc-info+))
    (emit (a64-strw 0 21 +rec-c0-pinfo-res+))
    (emit (a64-strw 1 21 +rec-c0-pinfo-state+))

    ;; SVC #0x13 MapSharedMemory(#x00060001, #x80038000, #x1000, 3)
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +srv-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 3)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-c0-map-res+))
    (emit-imm32 24 +srv-shm-va+)

    ;; Write seed value #x5A5A0305 into Server VA #x80038000
    (emit-imm32 9 +shm-seed-val+)
    (emit (a64-strw 9 24 0))
    (emit (a64-dsb-ish))

    ;; SVC #0x7A StartProcess(#x000B0001, main_prio=44, stack_size=#x1000) (SGI #7)
    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 +main-prio+)
    (emit-imm32 2 +stack-size+)
    (emit (a64-svc +svc-start-proc+))
    (emit (a64-strw 0 21 +rec-c0-start-res+))

    ;; --- Stage 2: Cross-ASID Debugger ---
    ;; Wait until all 3 child cores are ready
    (let ((wait-rdy *s305-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-child-ready-cnt+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- wait-rdy *s305-emit-pc*) -2))))

    ;; SVC #0x60 DebugActiveProcess(pid=2) -> X0=res, X1=dbg_hdl (#x000C0001)
    (emit-imm32 0 +child-pid+)
    (emit (a64-svc +svc-dbg-active-proc+))
    (emit (a64-strw 0 21 +rec-c0-attach-res+))
    (emit (a64-strw 1 21 +rec-c0-dbg-hdl+))

    ;; SVC #0x61 BreakDebugProcess(#x000C0001) -> broadcasts SGI #6
    (emit-imm32 0 +dbg-handle+)
    (emit (a64-svc +svc-break-dbg-proc+))
    (emit (a64-strw 0 21 +rec-c0-break-res+))

    ;; Wait until Core 1's SGI #6 handler has saved live X19/X20/ELR_EL1
    (let ((wait-ctx *s305-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-ctx-saved+))
      (emit (a64-cbz-w 9 (ash (- wait-ctx *s305-emit-pc*) -2))))

    ;; Pop DebugEvent #0: AttachProcess (type=0, pid=2)
    (emit-imm32 0 +dbg-evt-buf+)
    (emit-imm32 1 +dbg-handle+)
    (emit (a64-svc +svc-get-dbg-evt+))
    (emit (a64-strw 0 21 +rec-c0-evt0-res+))
    (emit-imm32 9 +dbg-evt-buf+)
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-c0-evt0-type+))
    (emit (a64-ldrw 10 9 4))
    (emit (a64-strw 10 21 +rec-c0-evt0-pid+))

    ;; Pop DebugEvent #1: Exception(UserBreak) (type=4, pid=2)
    (emit-imm32 0 +dbg-evt-buf+)
    (emit-imm32 1 +dbg-handle+)
    (emit (a64-svc +svc-get-dbg-evt+))
    (emit (a64-strw 0 21 +rec-c0-evt1-res+))
    (emit-imm32 9 +dbg-evt-buf+)
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-c0-evt1-type+))
    (emit (a64-ldrw 10 9 4))
    (emit (a64-strw 10 21 +rec-c0-evt1-pid+))

    ;; Pop DebugEvent #2: ERR_NO_MORE_EVENTS (#x8C01)
    (emit-imm32 0 +dbg-evt-buf+)
    (emit-imm32 1 +dbg-handle+)
    (emit (a64-svc +svc-get-dbg-evt+))
    (emit (a64-strw 0 21 +rec-c0-evt2-res+))

    ;; SVC #0x69 QueryDebugProcessMemory(out_meminfo, #x000C0001, #x8003E000)
    (emit-imm32 0 +dbg-meminfo-buf+)
    (emit-imm32 1 +dbg-handle+)
    (emit-imm32 2 +proc-priv-va+)
    (emit (a64-svc +svc-query-dbg-mem+))
    (emit (a64-strw 0 21 +rec-c0-qmem-res+))
    (emit-imm32 9 +dbg-meminfo-buf+)
    (emit (a64-ldrw 10 9 0))  (emit (a64-strw 10 21 +rec-c0-qmem-base+))
    (emit (a64-ldrw 10 9 4))  (emit (a64-strw 10 21 +rec-c0-qmem-size+))
    (emit (a64-ldrw 10 9 8))  (emit (a64-strw 10 21 +rec-c0-qmem-state+))
    (emit (a64-ldrw 10 9 12)) (emit (a64-strw 10 21 +rec-c0-qmem-perm+))

    ;; SVC #0x6A ReadDebugProcessMemory(dst, #x000C0001, #x8003E000, 4) -> #xC0DE0305
    (emit-imm32 0 +dbg-rw-buf+)
    (emit-imm32 1 +dbg-handle+)
    (emit-imm32 2 +proc-priv-va+)
    (emit-imm32 3 4)
    (emit (a64-svc +svc-read-dbg-mem+))
    (emit (a64-strw 0 21 +rec-c0-read-res+))
    (emit-imm32 9 +dbg-rw-buf+)
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-c0-read-val+))

    ;; SVC #0x6B WriteDebugProcessMemory(#x000C0001, src, #x8003E000, 4) -> #x7A7C0305
    (emit-imm32 9 +dbg-rw-buf+)
    (emit-imm32 10 +child-mem-patched+)
    (emit (a64-strw 10 9 4))
    (emit-imm32 0 +dbg-handle+)
    (emit-imm32 1 (+ +dbg-rw-buf+ 4))
    (emit-imm32 2 +proc-priv-va+)
    (emit-imm32 3 4)
    (emit (a64-svc +svc-write-dbg-mem+))
    (emit (a64-strw 0 21 +rec-c0-write-res+))

    ;; Verify Parent private VA #x8003E000 is untouched (#x11110305)!
    (emit-imm32 9 +proc-priv-va+)
    (emit (a64-ldrw 10 9 0))
    (emit (a64-strw 10 21 +rec-c0-parent-priv+))

    ;; SVC #0x67 GetDebugThreadContext(out_ctx, #x000C0001, tid=101)
    (emit-imm32 0 +dbg-ctx-buf+)
    (emit-imm32 1 +dbg-handle+)
    (emit-imm32 2 +c1-tid+)
    (emit (a64-svc +svc-get-dbg-thr-ctx+))
    (emit (a64-strw 0 21 +rec-c0-getctx-res+))
    (emit-imm32 9 +dbg-ctx-buf+)
    (emit (a64-ldrw 10 9 0))  (emit (a64-strw 10 21 +rec-c0-get-x19+))
    (emit (a64-ldrw 10 9 8))  (emit (a64-strw 10 21 +rec-c0-get-x20+))
    (emit (a64-ldrw 10 9 16))
    (emit (a64-cmp-w-imm 10 0))
    (let ((b-elr-z *s305-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (let ((b-elr-done *s305-emit-pc*)) (emit 0)
        (patch32 b-elr-z (a64-b-eq (ash (- *s305-emit-pc* b-elr-z) -2)))
        (emit-imm32 11 0)
        (patch32 b-elr-done (a64-b (ash (- *s305-emit-pc* b-elr-done) -2)))))
    (emit (a64-strw 11 21 +rec-c0-get-elr-nz+))

    ;; Mutate out_ctx.X20 = #x7A7C0305 & call SVC #0x68 SetDebugThreadContext
    (emit-imm32 9 +dbg-ctx-buf+)
    (emit-imm32 10 +c1-x20-mutated+)
    (emit (a64-strx 10 9 8))
    (emit (a64-dsb-ish))
    (emit-imm32 0 +dbg-handle+)
    (emit-imm32 1 +c1-tid+)
    (emit-imm32 2 +dbg-ctx-buf+)
    (emit (a64-svc +svc-set-dbg-thr-ctx+))
    (emit (a64-strw 0 21 +rec-c0-setctx-res+))

    ;; SVC #0x64 ContinueDebugEvent(#x000C0001) -> wakes Cores 1..3 (SGI #6)
    (emit-imm32 0 +dbg-handle+)
    (emit (a64-svc +svc-cont-dbg-evt+))
    (emit (a64-strw 0 21 +rec-c0-cont-res+))

    ;; Wait until Core 1 verifies live mutated X20, X19, and Child VA #x8003E000
    (let ((wait-ver *s305-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-c1-verified+))
      (emit (a64-cbz-w 9 (ash (- wait-ver *s305-emit-pc*) -2))))

    ;; --- Stage 3: Cross-ASID Userland IPC Server ("gm35") ---
    (emit-imm32 23 0)                                   ; reply_target = 0 initially
    (let ((loop-ipc *s305-emit-pc*))
      (emit (a64-add-x-imm 0 23 0))
      (emit-imm32 1 0)                                  ; no_wait = 0
      (emit (a64-svc +svc-reply-and-rcv+))              ; X0=res, X1=client_hdl
      (emit (a64-add-x-imm 23 1 0))
      (emit (a64-ldrw 9 22 +tls-magic+))
      (emit-imm32 10 +sfci-magic+)
      (emit (a64-cmp-w 9 10))
      (let ((b-bad-ok *s305-emit-pc*))
        (emit 0)
        (emit-imm32 9 1)
        (emit (a64-strw 9 21 +rec-c0-bad-sfci+))
        (patch32 b-bad-ok (a64-b-eq (ash (- *s305-emit-pc* b-bad-ok) -2))))
      ;; Read client core_id from TLS, read slot from Server VA #x80038000 + core*4
      (emit (a64-ldrw 9 22 +tls-arg-val+))
      (emit (a64-and-w-3 9 9))
      (emit (a64-lsl-x-imm 10 9 2))                     ; offset = core_id * 4
      (emit (a64-ldrw-reg 11 24 10))                    ; W11 = slot from #x80038000 + core*4
      (emit (a64-add-x-imm 12 20 +mb-srv-slots+))
      (emit (a64-strw-reg 11 12 10))
      (emit-imm32 13 +ipc-xor-key+)
      (emit (a64-eor-x 11 11 13))                       ; reply = slot ^ "GM35"
      (emit (a64-add-x-imm 12 20 +mb-srv-replies+))
      (emit (a64-strw-reg 11 12 10))
      ;; Write SFCO response into Core 0 TLS
      (emit-imm32 13 +sfco-magic+)
      (emit (a64-strw 13 22 +tls-magic+))
      (emit-imm32 13 +res-ok+)
      (emit (a64-strw 13 22 +tls-cmd-res+))
      (emit (a64-strw 11 22 +tls-arg-val+))
      (emit (a64-dsb-ish))
      ;; Count served requests
      (emit (a64-ldrw 9 21 +rec-c0-served+))
      (emit (a64-add-w-imm 9 9 1))
      (emit (a64-strw 9 21 +rec-c0-served+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- loop-ipc *s305-emit-pc*) -2))))

    ;; Final reply-only ReplyAndReceive(last_hdl, no_wait=1)
    (emit (a64-add-x-imm 0 23 0))
    (emit-imm32 1 1)
    (emit (a64-svc +svc-reply-and-rcv+))
    (emit (a64-strw 0 21 +rec-c0-final-rr-res+))

    ;; Wait until all 3 clients finish IPC and close sessions
    (let ((wait-cli *s305-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-cli-done-ipc+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- wait-cli *s305-emit-pc*) -2))))

    ;; Unmap Server VA #x80038000 (SVC #0x14)
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +srv-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-c0-unmap-res+))

    ;; SVC #0x62 TerminateDebugProcess(#x000C0001) -> releases Cores 1..3 (SGI #6)
    (emit-imm32 0 +dbg-handle+)
    (emit (a64-svc +svc-term-dbg-proc+))
    (emit (a64-strw 0 21 +rec-c0-term-res+))

    ;; Close Debug (#x000C0001) and Process (#x000B0001) handles
    (emit-imm32 0 +dbg-handle+)
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-c0-close-dbg+))
    (emit-imm32 0 +proc-handle+)
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-c0-close-proc+))

    ;; Done magic & ExitProcess
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-dsb-ish))
    (emit (a64-svc +svc-exit+))

    ;; ==================================================================
    ;; CORES 1..3: Child / Debuggee / IPC Client Process (PID=2, ASID=2)
    ;; ==================================================================
    (patch32 b-sec (a64-b-ne (ash (- *s305-emit-pc* b-sec) -2)))

    ;; --- Stage 1: StartProcess (SGI #7) -> switch to ASID=2 + Cross-VA SharedMemory ---
    (emit-imm32 0 0)                                    ; mode 0: StartProcess
    (emit-imm32 1 0)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-sec-start-wres+))

    ;; Write Child private sentinel #xC0DE0305 to Child VA #x8003E000 (PA #x80058000)
    (emit-imm32 9 +proc-priv-va+)
    (emit-imm32 10 +child-priv-val+)
    (emit (a64-strw 10 9 0))
    (emit (a64-dsb-ish))

    ;; Map SharedMemory #x00060001 at Client VA #x8003D000
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +cli-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 3)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-sec-map-res+))
    (emit-imm32 24 +cli-shm-va+)

    ;; Read Server seed #x5A5A0305 from #x8003D000 & write per-core slot
    (emit (a64-ldrw 9 24 0))
    (emit (a64-strw 9 21 +rec-sec-seed-seen+))
    (emit-imm32 9 +cli-slot-base+)
    (emit (a64-orr-x 9 9 19))                           ; #x305C0001..#x305C0003
    (emit (a64-lsl-x-imm 10 19 2))
    (emit (a64-strw-reg 9 24 10))
    (emit (a64-dsb-ish))

    ;; --- Stage 2: Debug Break / Context Inspect & Mutate / Continue ---
    (emit (a64-cmp-w-imm 19 1))
    (let ((b-not-c1 *s305-emit-pc*)) (emit 0)
      ;; Core 1 ONLY: load sentinels into X19/X20, signal ready, wait in mode=1
      (emit-imm32 19 +c1-x19-sentinel+)
      (emit-imm32 20 +c1-x20-sentinel+)
      (emit-imm32 9 (+ +shared+ +mb-child-ready-cnt+))
      (emit-atomic-inc 9 10 11)
      (emit-imm32 0 1)                                  ; mode 1: ContinueDebugEvent
      (emit-imm32 1 0)
      (emit (a64-svc +svc-wait-sync+))
      (emit (a64-strw 0 21 +rec-sec-cont-wres+))
      ;; Store live X19 and mutated X20 (BEFORE restoring X19/X20!)
      (emit (a64-strw 19 21 +rec-c1-x19+))
      (emit (a64-strw 20 21 +rec-c1-x20+))
      ;; Check live X19 == #x19190305 and live X20 == #x7A7C0305
      (emit-imm32 9 +c1-x19-sentinel+)
      (emit (a64-cmp-w 19 9))
      (let ((b-bad1 *s305-emit-pc*)) (emit 0)
        (emit-imm32 9 +c1-x20-mutated+)
        (emit (a64-cmp-w 20 9))
        (let ((b-bad2 *s305-emit-pc*)) (emit 0)
          ;; Read patched Child VA #x8003E000 == #x7A7C0305
          (emit-imm32 9 +proc-priv-va+)
          (emit (a64-ldrw 10 9 0))
          (emit (a64-strw 10 21 +rec-c1-mem-patched+))
          (emit-imm32 9 +child-mem-patched+)
          (emit (a64-cmp-w 10 9))
          (let ((b-bad3 *s305-emit-pc*)) (emit 0)
            (emit-imm32 9 1)
            (emit (a64-strw 9 21 +rec-c1-verify-ok+))
            (let ((b-ok *s305-emit-pc*)) (emit 0)
              (patch32 b-bad1 (a64-b-ne (ash (- *s305-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-ne (ash (- *s305-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s305-emit-pc* b-bad3) -2)))
              (emit-imm32 9 0)
              (emit (a64-strw 9 21 +rec-c1-verify-ok+))
              (patch32 b-ok (a64-b (ash (- *s305-emit-pc* b-ok) -2)))))))
      ;; Restore X19 = 1, X20 = +shared+ for Stage 3!
      (emit-imm32 19 1)
      (emit-imm32 20 +shared+)
      (emit-imm32 9 1)
      (emit (a64-strw 9 20 +mb-c1-verified+))
      (emit (a64-dsb-ish))
      (let ((b-c1-done *s305-emit-pc*)) (emit 0)
        (patch32 b-not-c1 (a64-b-ne (ash (- *s305-emit-pc* b-not-c1) -2)))
        ;; Cores 2 & 3: signal ready and wait for ContinueDebugEvent
        (emit-imm32 9 (+ +shared+ +mb-child-ready-cnt+))
        (emit-atomic-inc 9 10 11)
        (emit-imm32 0 1)                                ; mode 1: ContinueDebugEvent
        (emit-imm32 1 0)
        (emit (a64-svc +svc-wait-sync+))
        (emit (a64-strw 0 21 +rec-sec-cont-wres+))
        (patch32 b-c1-done (a64-b (ash (- *s305-emit-pc* b-c1-done) -2)))))

    ;; --- Stage 3: Cross-ASID Userland IPC Client ("gm35") ---
    (emit-imm32 0 +port-gm35+)
    (emit (a64-svc +svc-connect-port+))                 ; X0=res, X1=sess_hdl
    (emit (a64-strw 0 21 +rec-sec-conn-res+))
    (emit (a64-strw 1 21 +rec-sec-sess-hdl+))
    (emit (a64-add-x-imm 23 1 0))

    ;; Write "SFCI" request into client TLS and SendSyncRequest (SGI #3)
    (emit-imm32 9 +sfci-magic+)
    (emit (a64-strw 9 22 +tls-magic+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 22 +tls-cmd-res+))
    (emit (a64-strw 19 22 +tls-arg-val+))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-send-sync+))
    (emit (a64-strw 0 21 +rec-sec-sync-res+))

    ;; Read "SFCO" response from TLS
    (emit (a64-ldrw 9 22 +tls-magic+))  (emit (a64-strw 9 21 +rec-sec-sfco-magic+))
    (emit (a64-ldrw 9 22 +tls-cmd-res+)) (emit (a64-strw 9 21 +rec-sec-sfco-res+))
    (emit (a64-ldrw 9 22 +tls-arg-val+)) (emit (a64-strw 9 21 +rec-sec-sfco-val+))

    ;; Close session handle
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-sec-close-res+))

    ;; Barrier before unmapping Client VA #x8003D000
    (emit (a64-add-x-imm 9 20 +mb-cli-done-ipc+))
    (emit-atomic-inc 9 10 11)
    (let ((wait-all *s305-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-cli-done-ipc+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- wait-all *s305-emit-pc*) -2))))

    ;; Unmap Client VA #x8003D000 (SVC #0x14)
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +cli-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit (a64-svc +svc-unmap-shm+))
    (emit (a64-strw 0 21 +rec-sec-unmap-res+))

    ;; Wait for TerminateDebugProcess (mode=2, SGI #6)
    (emit-imm32 0 2)
    (emit-imm32 1 0)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-sec-term-wres+))

    ;; Monotonic CNTVCT_EL0 check
    (emit (a64-mrs 3 3 14 0 2 9))
    (emit (a64-mrs 3 3 14 0 2 10))
    (emit (a64-cmp-x 10 9))
    (let ((b-bad-tick *s305-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (let ((b-tick-done *s305-emit-pc*)) (emit 0)
        (patch32 b-bad-tick (a64-b-cc (ash (- *s305-emit-pc* b-bad-tick) -2)))
        (emit-imm32 11 0)
        (patch32 b-tick-done (a64-b (ash (- *s305-emit-pc* b-tick-done) -2)))))
    (emit (a64-strw 11 21 +rec-sec-tick-ok+))

    ;; Done magic & ExitProcess
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-dsb-ish))
    (emit (a64-svc +svc-exit+))))

;; Stage 2c: 4-Core Horizon EL1 Kernel (unified SGI #3/#6/#7 + all SVCs)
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
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))
  ;; Enable EL0 access to CNTVCT_EL0 (CNTKCTL_EL1 = 3)
  (emit-imm32 9 3)
  (emit (a64-msr 3 0 14 1 0 9))

  ;; Enable Stage-1 MMU in Parent address space (ASID = 1)
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm64 9 (logior (ash +parent-asid+ 48) +pt-l1-parent+))
  (emit (a64-msr 3 0 2 0 0 9))
  (emit (a64-dsb-ish))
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

  ;; NS GICv2 per-core interface + SGI #3, #6, #7 priority (#x20)
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r0+)
  (emit (a64-strw 9 8 #x400))                           ; IPRIORITYR0: SGI #3 = #x20
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; IPRIORITYR1: SGI #6/#7 = #x20
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 #x03)
  (emit (a64-strw 9 8 #x000))

  ;; Core 0 initializes named port "gm35" and session handle allocator
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *s305-emit-pc*)) (emit 0)
    (emit-imm32 9 +kdata+)
    (emit-imm32 10 +port-gm35+)
    (emit (a64-strw 10 9 +k-port-name+))
    (emit-imm32 10 1)
    (emit (a64-strw 10 9 +k-port-valid+))
    (emit-imm32 10 +sess-hdl-base+)
    (emit (a64-strw 10 9 +k-next-handle+))
    (emit (a64-dsb-ish))
    (patch32 b-not0 (a64-b-ne (ash (- *s305-emit-pc* b-not0) -2))))

  ;; Per-core TPIDRRO_EL0
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))

  ;; Drop EL1h -> EL0t
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 13))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = 0 (EL0t, IRQ enabled)
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1
  (emit (a64-isb))
  (emit (a64-eret))

  ;; Vector table: BOTH VBAR_EL1 + #x280 AND + #x480 route to +el1-irq-spx+
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)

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

  ;; SGI #3 (IPC wakeup to Core 0)
  (emit (a64-cmp-w-imm 28 +sgi-ipc+))
  (let ((b-not3 *s305-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi3-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR
    (emit (a64-add-x-imm 26 25 +mb-sgi3-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not3 (a64-b-ne (ash (- *s305-emit-pc* b-not3) -2))))

  ;; SGI #6 (BreakDebugProcess / ContinueDebugEvent / TerminateDebugProcess)
  (emit (a64-cmp-w-imm 28 +sgi-dbg+))
  (let ((b-not6 *s305-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi6-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR
    (emit (a64-add-x-imm 26 25 +mb-sgi6-cnt+))
    (emit-atomic-inc 26 27 28)
    ;; Save Core 1's live X19/X20/ELR_EL1 on first SGI #6 after BreakDebugProcess
    (emit (a64-mrs 3 0 0 0 5 27))
    (emit (a64-and-w-3 27 27))
    (emit (a64-cmp-w-imm 27 1))
    (let ((b-skip-save *s305-emit-pc*)) (emit 0)
      (emit-imm32 26 +kdata+)
      (emit (a64-ldrw 27 26 +k-dbg-break+))
      (emit (a64-cbz-w 27 0))
      (let ((b-no-brk (- *s305-emit-pc* 4)))
        (emit (a64-ldrw 27 26 +k-dbg-ctx-saved+))
        (emit (a64-cbnz-w 27 0))
        (let ((b-already (- *s305-emit-pc* 4)))
          (emit (a64-strx 19 26 +k-dbg-ctx-x19+))
          (emit (a64-strx 20 26 +k-dbg-ctx-x20+))
          (emit (a64-mrs 3 0 4 0 1 27))                 ; ELR_EL1
          (emit (a64-strx 27 26 +k-dbg-ctx-elr+))
          (emit-imm32 27 1)
          (emit (a64-strw 27 26 +k-dbg-ctx-saved+))
          (emit (a64-dsb-ish))
          (emit (a64-strw 27 25 +mb-ctx-saved+))
          (patch32 b-already (a64-cbnz-w 27 (ash (- *s305-emit-pc* b-already) -2))))
        (patch32 b-no-brk (a64-cbz-w 27 (ash (- *s305-emit-pc* b-no-brk) -2))))
      (patch32 b-skip-save (a64-b-ne (ash (- *s305-emit-pc* b-skip-save) -2))))
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not6 (a64-b-ne (ash (- *s305-emit-pc* b-not6) -2))))

  ;; SGI #7 (StartProcess wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-start+))
  (let ((b-not7 *s305-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s305-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s305-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 only; preserves EL0t X19..X24 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; ESR_EL1
  (emit (a64-lsr-x-imm 16 14 26))
  (emit (a64-cmp-w-imm 16 #x15))                        ; EC = SVC64
  (let ((b-unexp *s305-emit-pc*)) (emit 0)
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = SVC imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))
      (emit (a64-and-w-3 0 0))
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x79: CreateProcess(pid=W0, asid=W1) -> X0=res, X1=proc_hdl
    (emit (a64-cmp-w-imm 15 +svc-create-proc+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-proc-open+))
      (emit (a64-cbnz-w 12 0))
      (let ((b-busy (- *s305-emit-pc* 4)))
        (emit-imm32 11 1)
        (emit (a64-strw 11 10 +k-proc-open+))
        (emit (a64-strw 0 10 +k-proc-pid+))
        (emit (a64-strw 1 10 +k-proc-asid+))
        (emit-imm32 11 +proc-state-created+)
        (emit (a64-strw 11 10 +k-proc-state+))
        ;; Map Child's private L3[#x3E] -> +child-priv-pa+ (nG=1, AP=01 EL0 RW)
        (emit-imm32 11 (+ +pt-l3d0-child+ (* +priv-l3-idx+ 8)))
        (emit-imm64 12 (logior +child-priv-pa+ +pte-el0-ng-rw+))
        (emit (a64-strx 12 11 0))
        (emit (a64-dsb-ish))
        (emit-imm32 11 (+ +shared+ +mb-create-proc-cnt+))
        (emit-atomic-inc 11 12 13)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +proc-handle+)
        (emit (a64-eret))
        (patch32 b-busy (a64-cbnz-w 12 (ash (- *s305-emit-pc* b-busy) -2)))
        (emit-imm32 0 +res-inv-state+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x7C: GetProcessInfo(hdl=W0, info_type=W1) -> X0=res, X1=state
    (emit (a64-cmp-w-imm 15 +svc-proc-info+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (emit (a64-cmp-w-imm 1 0))
          (let ((b-arg *s305-emit-pc*)) (emit 0)
            (emit-imm32 11 (+ +shared+ +mb-proc-info-cnt+))
            (emit-atomic-inc 11 12 13)
            (emit (a64-ldrw 1 10 +k-proc-state+))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-arg (a64-b-ne (ash (- *s305-emit-pc* b-arg) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit-imm32 1 0)
            (emit (a64-eret)))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x7A: StartProcess(hdl=W0, main_prio=W1, stack_size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-start-proc+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-state+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-state (- *s305-emit-pc* 4)))
          (emit (a64-strw 1 10 +k-proc-prio+))
          (emit (a64-strw 2 10 +k-proc-stack+))
          (emit-imm32 11 +proc-state-running+)
          (emit (a64-strw 11 10 +k-proc-state+))
          (emit (a64-dsb-ish))
          (emit-imm32 11 (+ +shared+ +mb-start-proc-cnt+))
          (emit-atomic-inc 11 12 13)
          ;; Broadcast SGI #7 to wake Cores 1..3 into Child ASID=2
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-sec-7+)
          (emit (a64-strw 12 11 #xF00))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-state (a64-cbnz-w 12 (ash (- *s305-emit-pc* b-state) -2)))
          (emit-imm32 0 +res-inv-state+)
          (emit (a64-eret)))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x13: MapSharedMemory(hdl=W0, va=X1, size=X2, perm=W3) -> X0=res
    ;;   ASID=1 (Core 0): maps ONLY +srv-shm-va+ (#x80038000) -> +shm-pa+ (#x80059000)
    ;;   ASID=2 (Cores 1..3): maps ONLY +cli-shm-va+ (#x8003D000) -> +shm-pa+ (#x80059000)
    (emit (a64-cmp-w-imm 15 +svc-map-shm+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s305-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s305-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))                    ; W14 = core_id
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s305-emit-pc* 4)))
            ;; Server (ASID=1): va must be #x80038000
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-s *s305-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8)))
              (emit-imm64 12 (logior +shm-pa+ +pte-el0-ng-rw+))
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +parent-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              ;; Record mapped Server PTE
              (emit-imm32 10 +shared+)
              (emit (a64-strw 12 10 +mb-srv-pte-lo+))
              (emit (a64-lsr-x-imm 13 12 32))
              (emit (a64-strw 13 10 +mb-srv-pte-hi+))
              (emit-imm32 11 (+ +shared+ +mb-map-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-s (a64-b-ne (ash (- *s305-emit-pc* b-bad-s) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            ;; Client (ASID=2): va must be #x8003D000
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s305-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-c *s305-emit-pc*)) (emit 0)
              (emit-imm32 11 (+ +pt-l3d0-child+ (* +cli-shm-l3+ 8)))
              (emit-imm64 12 (logior +shm-pa+ +pte-el0-ng-rw+))
              (emit (a64-strx 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm64 11 (ash +child-asid+ 48))
              (emit (a64-tlbi-aside1is 11))
              (emit (a64-dsb-ish))
              (emit (a64-isb))
              ;; Record mapped Client PTE
              (emit-imm32 10 +shared+)
              (emit (a64-strw 12 10 +mb-cli-pte-lo+))
              (emit (a64-lsr-x-imm 13 12 32))
              (emit (a64-strw 13 10 +mb-cli-pte-hi+))
              (emit-imm32 11 (+ +shared+ +mb-map-shm-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad-c (a64-b-ne (ash (- *s305-emit-pc* b-bad-c) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s305-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s305-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x14: UnmapSharedMemory(hdl=W0, va=X1, size=X2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-shm+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s305-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s305-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s305-emit-pc* 4)))
            ;; Server (ASID=1): unmap L3[#x38]
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-s *s305-emit-pc*)) (emit 0)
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
              (patch32 b-bad-s (a64-b-ne (ash (- *s305-emit-pc* b-bad-s) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            ;; Client (ASID=2): unmap L3[#x3D]
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s305-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-c *s305-emit-pc*)) (emit 0)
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
              (patch32 b-bad-c (a64-b-ne (ash (- *s305-emit-pc* b-bad-c) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s305-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s305-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x60: DebugActiveProcess(pid=W0) -> X0=res, X1=dbg_hdl
    (emit (a64-cmp-w-imm 15 +svc-dbg-active-proc+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-proc-pid+))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-busy (- *s305-emit-pc* 4)))
          (emit-imm32 11 1)
          (emit (a64-strw 11 10 +k-dbg-open+))
          (emit (a64-strw 0 10 +k-dbg-pid+))
          (emit-dbg-evt-push +dbg-evt-attach+ 0)
          (emit (a64-dsb-ish))
          (emit-imm32 11 (+ +shared+ +mb-dbg-attach-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit-imm32 1 +dbg-handle+)
          (emit (a64-eret))
          (patch32 b-busy (a64-cbnz-w 12 (ash (- *s305-emit-pc* b-busy) -2)))
          (emit-imm32 0 +res-inv-state+)
          (emit-imm32 1 0)
          (emit (a64-eret)))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-arg+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x61: BreakDebugProcess(dbg_hdl=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-break-dbg-proc+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (emit-imm32 11 1)
          (emit (a64-strw 11 10 +k-dbg-break+))
          (emit (a64-ldrw 14 10 +k-dbg-pid+))
          (emit-dbg-evt-push +dbg-evt-exception+ 14)
          (emit (a64-dsb-ish))
          (emit-imm32 11 (+ +shared+ +mb-dbg-break-cnt+))
          (emit-atomic-inc 11 12 13)
          ;; Broadcast SGI #6 to pause Core 1 and capture its live X19/X20/ELR_EL1
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-sec-6+)
          (emit (a64-strw 12 11 #xF00))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x62: TerminateDebugProcess(dbg_hdl=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-term-dbg-proc+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (emit-imm32 11 1)
          (emit (a64-strw 11 10 +k-dbg-term+))
          (emit-imm32 11 +proc-state-terminated+)
          (emit (a64-strw 11 10 +k-proc-state+))
          (emit (a64-dsb-ish))
          (emit-imm32 11 (+ +shared+ +mb-dbg-term-cnt+))
          (emit-atomic-inc 11 12 13)
          ;; Broadcast SGI #6 to release Cores 1..3 so they exit cleanly
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-sec-6+)
          (emit (a64-strw 12 11 #xF00))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x63: GetDebugEvent(out_buf=X0, dbg_hdl=W1) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-get-dbg-evt+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 1 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (emit-imm32 11 (+ +shared+ +mb-dbg-evt-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit (a64-ldrw 12 10 +k-dbg-evt-cnt+))
          (emit (a64-cbz-w 12 0))
          (let ((b-empty (- *s305-emit-pc* 4)))
            (emit (a64-ldrw 11 10 +k-dbg-evt-head+))
            (emit (a64-add-x-imm 13 10 +k-dbg-evt-q+))
            (emit (a64-add-x-lsl 13 13 11 3))
            (emit (a64-ldrw 14 13 0))
            (emit (a64-strw 14 0 0))
            (emit (a64-ldrw 14 13 4))
            (emit (a64-strw 14 0 4))
            (emit (a64-add-w-imm 11 11 1))
            (emit (a64-and-w-3 11 11))
            (emit (a64-strw 11 10 +k-dbg-evt-head+))
            (emit (a64-sub-w-imm 12 12 1))
            (emit (a64-strw 12 10 +k-dbg-evt-cnt+))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-empty (a64-cbz-w 12 (ash (- *s305-emit-pc* b-empty) -2)))
            (emit-imm32 0 +res-no-more-evts+)
            (emit (a64-eret)))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x64: ContinueDebugEvent(dbg_hdl=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-cont-dbg-evt+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (emit-imm32 11 1)
          (emit (a64-strw 11 10 +k-dbg-cont+))
          (emit (a64-dsb-ish))
          (emit-imm32 11 (+ +shared+ +mb-dbg-cont-cnt+))
          (emit-atomic-inc 11 12 13)
          ;; Broadcast SGI #6 to wake Cores 1..3
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-sec-6+)
          (emit (a64-strw 12 11 #xF00))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x67: GetDebugThreadContext(out_ctx=X0, dbg_hdl=W1, tid=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-get-dbg-thr-ctx+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 1 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (emit-imm32 12 +c1-tid+)
          (emit (a64-cmp-w 2 12))
          (let ((b-tid *s305-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 +k-dbg-ctx-saved+))
            (emit (a64-cbz-w 12 0))
            (let ((b-nosave (- *s305-emit-pc* 4)))
              (emit (a64-ldrx 11 10 +k-dbg-ctx-x19+))
              (emit (a64-strx 11 0 0))
              (emit (a64-ldrx 11 10 +k-dbg-ctx-x20+))
              (emit (a64-strx 11 0 8))
              (emit (a64-ldrx 11 10 +k-dbg-ctx-elr+))
              (emit (a64-strx 11 0 16))
              (emit (a64-dsb-ish))
              (emit-imm32 11 (+ +shared+ +mb-dbg-getctx-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-nosave (a64-cbz-w 12 (ash (- *s305-emit-pc* b-nosave) -2))))
            (patch32 b-tid (a64-b-ne (ash (- *s305-emit-pc* b-tid) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x68: SetDebugThreadContext(dbg_hdl=W0, tid=W1, in_ctx=X2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-set-dbg-thr-ctx+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (emit-imm32 12 +c1-tid+)
          (emit (a64-cmp-w 1 12))
          (let ((b-tid *s305-emit-pc*)) (emit 0)
            (emit (a64-ldrx 11 2 0))
            (emit (a64-strx 11 10 +k-dbg-ctx-x19+))
            (emit (a64-ldrx 11 2 8))
            (emit (a64-strx 11 10 +k-dbg-ctx-x20+))
            (emit (a64-ldrx 11 2 16))
            (emit (a64-strx 11 10 +k-dbg-ctx-elr+))
            (emit-imm32 11 1)
            (emit (a64-strw 11 10 +k-dbg-ctx-dirty+))
            (emit (a64-dsb-ish))
            (emit-imm32 11 (+ +shared+ +mb-dbg-setctx-cnt+))
            (emit-atomic-inc 11 12 13)
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-tid (a64-b-ne (ash (- *s305-emit-pc* b-tid) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x69: QueryDebugProcessMemory(out_meminfo=X0, dbg_hdl=W1, child_va=X2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-query-dbg-mem+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 1 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (let ((fail-patches (emit-walk-child-pte)))
            ;; X11 = Child's raw L3 PTE (#x80058F43 for child_va=#x8003E000)
            ;; base = va & ~#xFFF
            (emit-imm64 16 +pte-pa-mask+)
            (emit (a64-and-x 12 2 16))
            (emit (a64-strw 12 0 0))                     ; out.base = #x8003E000
            (emit-imm32 12 #x1000)
            (emit (a64-strw 12 0 4))                     ; out.size = #x1000
            ;; state = 5 (Normal) when AttrIndx[4:2] == 0
            (emit (a64-lsr-x-imm 12 11 2))
            (emit-imm32 13 7)
            (emit (a64-and-x 12 12 13))
            (emit-imm32 13 0)
            (emit (a64-cbnz-w 12 0))
            (let ((b-not-norm (- *s305-emit-pc* 4)))
              (emit-imm32 13 +mem-state-normal+)
              (patch32 b-not-norm (a64-cbnz-w 12 (ash (- *s305-emit-pc* b-not-norm) -2))))
            (emit (a64-strw 13 0 8))                     ; out.state = 5
            ;; perm = 3 (RW) when AP[2:1] (bits 7:6) == 1 (EL1/EL0 RW)
            (emit (a64-lsr-x-imm 12 11 6))
            (emit (a64-and-w-3 12 12))
            (emit-imm32 13 0)
            (emit (a64-cmp-w-imm 12 1))
            (let ((b-not-rw *s305-emit-pc*)) (emit 0)
              (emit-imm32 13 +mem-perm-rw+)
              (patch32 b-not-rw (a64-b-ne (ash (- *s305-emit-pc* b-not-rw) -2))))
            (emit (a64-strw 13 0 12))                    ; out.perm = 3
            (emit (a64-dsb-ish))
            (emit-imm32 11 (+ +shared+ +mb-dbg-qmem-cnt+))
            (emit-atomic-inc 11 12 13)
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (let ((fail-pc *s305-emit-pc*))
              (dolist (p fail-patches)
                (patch32 p (a64-cbz-x 13 (ash (- fail-pc p) -2))))))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x6A: ReadDebugProcessMemory(dst=X0, dbg_hdl=W1, child_va=X2, size=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-read-dbg-mem+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 1 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (emit (a64-cmp-w-imm 3 4))
          (let ((b-size *s305-emit-pc*)) (emit 0)
            (let ((fail-patches (emit-walk-child-va)))
              ;; X11 = translated Child PA (#x80058000); copy u32 into dst (X0)
              (emit (a64-ldrw 12 11 0))
              (emit (a64-strw 12 0 0))
              (emit (a64-dsb-ish))
              (emit-imm32 11 (+ +shared+ +mb-dbg-read-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (let ((fail-pc *s305-emit-pc*))
                (dolist (p fail-patches)
                  (patch32 p (a64-cbz-x 13 (ash (- fail-pc p) -2))))))
            (patch32 b-size (a64-b-ne (ash (- *s305-emit-pc* b-size) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x6B: WriteDebugProcessMemory(dbg_hdl=W0, src=X1, child_va=X2, size=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-write-dbg-mem+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s305-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s305-emit-pc* 4)))
          (emit (a64-cmp-w-imm 3 4))
          (let ((b-size *s305-emit-pc*)) (emit 0)
            (let ((fail-patches (emit-walk-child-va)))
              ;; X11 = translated Child PA (#x80058000); copy u32 from src (X1)
              (emit (a64-ldrw 12 1 0))
              (emit (a64-strw 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm32 11 (+ +shared+ +mb-dbg-write-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (let ((fail-pc *s305-emit-pc*))
                (dolist (p fail-patches)
                  (patch32 p (a64-cbz-x 13 (ash (- fail-pc p) -2))))))
            (patch32 b-size (a64-b-ne (ash (- *s305-emit-pc* b-size) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s305-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x1F: ConnectToNamedPort(name_u32 = W0) -> X0=res, X1=session_handle
    (emit (a64-cmp-w-imm 15 +svc-connect-port+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-conn-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-port-valid+))
      (emit (a64-cbz-w 12 0))
      (let ((b-inv1 (- *s305-emit-pc* 4)))
        (emit (a64-ldrw 12 10 +k-port-name+))
        (emit (a64-cmp-w 0 12))
        (let ((b-inv2 *s305-emit-pc*)) (emit 0)
          (emit-imm32 11 (+ +kdata+ +k-next-handle+))
          (emit-atomic-inc 11 12 13)                    ; W12 = allocated handle
          (emit (a64-and-w-3 13 12))                    ; slot = handle & 3 (1..3)
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-strw 12 10 #x00))                  ; sess.handle
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-strw 14 10 #x04))                  ; sess.owner = core_id
          (emit-imm32 14 1)
          (emit (a64-strw 14 10 #x08))                  ; sess.open = 1
          (emit-imm32 14 0)
          (emit (a64-strw 14 10 #x0C))                  ; sess.req_cnt = 0
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-add-x-imm 1 12 0))
          (emit (a64-eret))
          (patch32 b-inv1 (a64-cbz-w 12 (ash (- *s305-emit-pc* b-inv1) -2)))
          (patch32 b-inv2 (a64-b-ne (ash (- *s305-emit-pc* b-inv2) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit-imm32 1 0)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x21: SendSyncRequest(handle = W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-send-sync+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-sync-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 (+ +sess-hdl-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s305-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +sess-hdl-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s305-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s305-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s305-emit-pc* 4)))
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
              (let ((wait-rep *s305-emit-pc*))
                (emit (a64-ldrw 12 13 +mb-reply-ready+))
                (emit (a64-cbz-w 12 (ash (- wait-rep *s305-emit-pc*) -2))))
              (emit (a64-dsb-ish))
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-cc (ash (- *s305-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-hi (ash (- *s305-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s305-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s305-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-hdl+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x43: ReplyAndReceive(reply_target_handle = W0, no_wait = W1) -> X0=res, X1=client_hdl
    (emit (a64-cmp-w-imm 15 +svc-reply-and-rcv+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-rr-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; 1) Reply stage: if W0 != 0, copy Core 0 TLS -> client TLS
      (emit (a64-cbz-w 0 0))
      (let ((b-no-reply (- *s305-emit-pc* 4)))
        (emit-imm32 12 (+ +sess-hdl-base+ 1))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad1 *s305-emit-pc*)) (emit 0)
          (emit-imm32 12 (+ +sess-hdl-base+ 3))
          (emit (a64-cmp-w 0 12))
          (let ((b-bad2 *s305-emit-pc*)) (emit 0)
            (emit (a64-and-w-3 13 0))
            (emit-imm32 10 (+ +kdata+ +k-sess-table+))
            (emit (a64-add-x-lsl 10 10 13 4))
            (emit (a64-ldrw 12 10 #x00))
            (emit (a64-cmp-w 12 0))
            (let ((b-bad3 *s305-emit-pc*)) (emit 0)
              (emit (a64-ldrw 14 10 #x04))              ; W14 = client core_id
              (emit-imm32 11 +tls-base+)
              (emit (a64-add-x-lsl 12 11 14 9))         ; client TLS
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
              (let ((b-after-reply *s305-emit-pc*)) (emit 0)
                (patch32 b-bad1 (a64-b-cc (ash (- *s305-emit-pc* b-bad1) -2)))
                (patch32 b-bad2 (a64-b-hi (ash (- *s305-emit-pc* b-bad2) -2)))
                (patch32 b-bad3 (a64-b-ne (ash (- *s305-emit-pc* b-bad3) -2)))
                (emit-imm32 0 +res-inv-hdl+)
                (emit-imm32 1 0)
                (emit (a64-eret))
                (patch32 b-after-reply (a64-b (ash (- *s305-emit-pc* b-after-reply) -2)))))))
        (patch32 b-no-reply (a64-cbz-w 0 (ash (- *s305-emit-pc* b-no-reply) -2))))
      ;; 2) If no_wait != 0, return immediately
      (emit (a64-cbz-w 1 0))
      (let ((b-do-rcv (- *s305-emit-pc* 4)))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-do-rcv (a64-cbz-w 1 (ash (- *s305-emit-pc* b-do-rcv) -2))))
      ;; 3) Receive stage: save/restore ELR_EL1 & SPSR_EL1 around DAIFClr #2 / WFI
      (emit-imm32 10 +shared+)
      (emit (a64-mrs 3 0 4 0 1 17))
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-daifclr-irq))
      (let ((wait-req *s305-emit-pc*))
        (emit (a64-ldrw 12 10 +mb-ring-head+))
        (emit (a64-ldrw 13 10 +mb-ring-tail+))
        (emit (a64-cmp-w 13 12))
        (let ((b-have-req *s305-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait-req *s305-emit-pc*) -2)))
          (patch32 b-have-req (a64-b-cc (ash (- *s305-emit-pc* b-have-req) -2)))))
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
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(hdl=W0) -> dbg_handle, proc_handle, AND session handles
    (emit (a64-cmp-w-imm 15 +svc-close-hdl+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      ;; Debug handle?
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-not-dbg *s305-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-dclosed (- *s305-emit-pc* 4)))
          (emit-imm32 11 0)
          (emit (a64-strw 11 10 +k-dbg-open+))
          (emit-imm32 11 (+ +shared+ +mb-close-hdl-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-dclosed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-dclosed) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit (a64-eret)))
        (patch32 b-not-dbg (a64-b-ne (ash (- *s305-emit-pc* b-not-dbg) -2))))
      ;; Process handle?
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-not-proc *s305-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 10 +k-proc-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-pclosed (- *s305-emit-pc* 4)))
          (emit-imm32 11 0)
          (emit (a64-strw 11 10 +k-proc-open+))
          (emit-imm32 11 (+ +shared+ +mb-close-proc-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 11 (+ +shared+ +mb-close-hdl-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-pclosed (a64-cbz-w 12 (ash (- *s305-emit-pc* b-pclosed) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit (a64-eret)))
        (patch32 b-not-proc (a64-b-ne (ash (- *s305-emit-pc* b-not-proc) -2))))
      ;; Session handle (#x00010001..#x00010003)?
      (emit-imm32 12 (+ +sess-hdl-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s305-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +sess-hdl-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s305-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s305-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s305-emit-pc* 4)))
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 #x08))
              (emit-imm32 11 (+ +shared+ +mb-close-sess-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-cc (ash (- *s305-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-hi (ash (- *s305-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s305-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s305-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-hdl+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(mode=W0, timeout=W1) -> X0=res, X1=idx
    ;; mode 0: wait for StartProcess (SGI #7), switch TTBR0_EL1 to ASID=2
    ;; mode 1: wait for ContinueDebugEvent (SGI #6); restore Core 1 X19/X20 if dirty
    ;; mode 2: wait for TerminateDebugProcess (SGI #6)
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s305-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-mrs 3 0 4 0 1 17))                     ; save ELR_EL1
      (emit (a64-mrs 3 0 4 0 0 18))                     ; save SPSR_EL1
      (emit (a64-daifclr-irq))
      (emit (a64-cbnz-w 0 0))
      (let ((b-not0 (- *s305-emit-pc* 4)))
        ;; mode 0: wait until k_proc_state != 0
        (let ((wait0 *s305-emit-pc*))
          (emit (a64-ldrw 12 10 +k-proc-state+))
          (emit (a64-cbnz-w 12 0))
          (let ((b-woke0 (- *s305-emit-pc* 4)))
            (emit (a64-wfi))
            (emit (a64-b (ash (- wait0 *s305-emit-pc*) -2)))
            (patch32 b-woke0 (a64-cbnz-w 12 (ash (- *s305-emit-pc* b-woke0) -2)))))
        (emit (a64-daifset-irq))
        (emit (a64-msr 3 0 4 0 1 17))
        (emit (a64-msr 3 0 4 0 0 18))
        ;; Switch TTBR0_EL1 to Child (ASID=2) + TLBI ASIDE1IS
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
        (patch32 b-not0 (a64-cbnz-w 0 (ash (- *s305-emit-pc* b-not0) -2))))

      (emit (a64-cmp-w-imm 0 1))
      (let ((b-mode2 *s305-emit-pc*)) (emit 0)
        ;; mode 1: wait until k_dbg_cont != 0
        (let ((wait1 *s305-emit-pc*))
          (emit (a64-ldrw 12 10 +k-dbg-cont+))
          (emit (a64-cbnz-w 12 0))
          (let ((b-woke1 (- *s305-emit-pc* 4)))
            (emit (a64-wfi))
            (emit (a64-b (ash (- wait1 *s305-emit-pc*) -2)))
            (patch32 b-woke1 (a64-cbnz-w 12 (ash (- *s305-emit-pc* b-woke1) -2)))))
        (emit (a64-daifset-irq))
        (emit (a64-msr 3 0 4 0 1 17))
        (emit (a64-msr 3 0 4 0 0 18))
        ;; Restore mutated X19/X20 for Core 1 if dirty
        (emit (a64-mrs 3 0 0 0 5 12))
        (emit (a64-and-w-3 12 12))
        (emit (a64-cmp-w-imm 12 1))
        (let ((b-no-rest *s305-emit-pc*)) (emit 0)
          (emit (a64-ldrw 12 10 +k-dbg-ctx-dirty+))
          (emit (a64-cbz-w 12 0))
          (let ((b-clean (- *s305-emit-pc* 4)))
            (emit (a64-ldrx 19 10 +k-dbg-ctx-x19+))
            (emit (a64-ldrx 20 10 +k-dbg-ctx-x20+))
            (patch32 b-clean (a64-cbz-w 12 (ash (- *s305-emit-pc* b-clean) -2))))
          (patch32 b-no-rest (a64-b-ne (ash (- *s305-emit-pc* b-no-rest) -2))))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-mode2 (a64-b-ne (ash (- *s305-emit-pc* b-mode2) -2))))

      ;; mode 2: wait until k_dbg_term != 0
      (let ((wait2 *s305-emit-pc*))
        (emit (a64-ldrw 12 10 +k-dbg-term+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-woke2 (- *s305-emit-pc* 4)))
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait2 *s305-emit-pc*) -2)))
          (patch32 b-woke2 (a64-cbnz-w 12 (ash (- *s305-emit-pc* b-woke2) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))
      (emit (a64-msr 3 0 4 0 0 18))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit-imm32 1 0)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s305-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s305-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s305-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD3050000
        (emit-imm32 13 (+ +shared+ +mb-done-flag+))
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 0))
        (emit (a64-dsb-ish))
        (patch32 b-not4 (a64-b-ne (ash (- *s305-emit-pc* b-not4) -2))))
      (let ((hang *s305-emit-pc*))
        (emit (a64-wfi))
        (emit (a64-b (ash (- hang *s305-emit-pc*) -2))))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2)))))

  ;; Explicit EL1 sync handler overflow guard
  (assert (< *s305-emit-pc* +el1-unexp+)
          nil
          "EL1 sync handler overflowed into +el1-unexp+ (#x~X >= #x~X)"
          *s305-emit-pc* +el1-unexp+)

  (emit-unexp-handler +el1-unexp+ 1))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128)  (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256)  (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 64)   (w32 (+ +dbg-evt-buf+ (* i 4)) 0))
  (dotimes (i 512)  (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128)  (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +parent-priv-pa+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +child-priv-pa+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +shm-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 1500000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h (CNTVOFF_EL2) -> EL1h with ASID=1 and distinct TPIDRRO_EL0"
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
        (srv-pte-expected (logior +shm-pa+ +pte-el0-ng-rw+))
        (srv-pte-after (logior (r32 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8)))
                               (ash (r32 (+ +pt-l3d0-parent+ (* +srv-shm-l3+ 8) 4)) 32)))
        (cli-pte-after (logior (r32 (+ +pt-l3d0-child+ (* +cli-shm-l3+ 8)))
                               (ash (r32 (+ +pt-l3d0-child+ (* +cli-shm-l3+ 8) 4)) 32))))
    ;; Stage 1 check
    (check "Stage 1: Multi-process ASID=1/ASID=2 isolation, GetProcessInfo & cross-VA SharedMemory"
           (list (r32 (+ r0 +rec-c0-create-res+)) (r32 (+ r0 +rec-c0-proc-hdl+))
                 (r32 (+ r0 +rec-c0-pinfo-res+))  (r32 (+ r0 +rec-c0-pinfo-state+))
                 (r32 (+ r0 +rec-c0-map-res+))    (r32 (+ r0 +rec-c0-start-res+))
                 (r32 (+ r1 +rec-sec-start-wres+)) (r32 (+ r2 +rec-sec-start-wres+)) (r32 (+ r3 +rec-sec-start-wres+))
                 (r32 (+ r1 +rec-sec-map-res+))    (r32 (+ r2 +rec-sec-map-res+))    (r32 (+ r3 +rec-sec-map-res+))
                 (r32 (+ r1 +rec-sec-seed-seen+))  (r32 (+ r2 +rec-sec-seed-seen+))  (r32 (+ r3 +rec-sec-seed-seen+))
                 (r32 (+ +shared+ +mb-srv-pte-lo+)) (r32 (+ +shared+ +mb-cli-pte-lo+))
                 (r32 (+ +shared+ +mb-create-proc-cnt+))
                 (r32 (+ +shared+ +mb-proc-info-cnt+))
                 (r32 (+ +shared+ +mb-start-proc-cnt+)))
           (list +res-ok+ +proc-handle+
                 +res-ok+ +proc-state-created+
                 +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +shm-seed-val+ +shm-seed-val+ +shm-seed-val+
                 srv-pte-expected srv-pte-expected
                 1 1 1))

    ;; Stage 2 check
    (check "Stage 2: Cross-ASID debugger Attach/Break/Query/RW/GetCtx/SetCtx/Continue & isolation"
           (list (r32 (+ r0 +rec-c0-attach-res+)) (r32 (+ r0 +rec-c0-dbg-hdl+))
                 (r32 (+ r0 +rec-c0-break-res+))
                 (r32 (+ r0 +rec-c0-evt0-res+)) (r32 (+ r0 +rec-c0-evt0-type+)) (r32 (+ r0 +rec-c0-evt0-pid+))
                 (r32 (+ r0 +rec-c0-evt1-res+)) (r32 (+ r0 +rec-c0-evt1-type+)) (r32 (+ r0 +rec-c0-evt1-pid+))
                 (r32 (+ r0 +rec-c0-evt2-res+))
                 (r32 (+ r0 +rec-c0-qmem-res+)) (r32 (+ r0 +rec-c0-qmem-base+))
                 (r32 (+ r0 +rec-c0-qmem-size+)) (r32 (+ r0 +rec-c0-qmem-state+)) (r32 (+ r0 +rec-c0-qmem-perm+))
                 (r32 (+ r0 +rec-c0-read-res+)) (r32 (+ r0 +rec-c0-read-val+))
                 (r32 (+ r0 +rec-c0-write-res+)) (r32 (+ r0 +rec-c0-parent-priv+))
                 (r32 +parent-priv-pa+) (r32 +child-priv-pa+)
                 (r32 (+ r0 +rec-c0-getctx-res+)) (r32 (+ r0 +rec-c0-get-x19+))
                 (r32 (+ r0 +rec-c0-get-x20+)) (r32 (+ r0 +rec-c0-get-elr-nz+))
                 (r32 (+ r0 +rec-c0-setctx-res+)) (r32 (+ r0 +rec-c0-cont-res+))
                 (r32 (+ r1 +rec-c1-x19+)) (r32 (+ r1 +rec-c1-x20+))
                 (r32 (+ r1 +rec-c1-mem-patched+)) (r32 (+ r1 +rec-c1-verify-ok+))
                 (r32 (+ r1 +rec-sec-cont-wres+)) (r32 (+ r2 +rec-sec-cont-wres+)) (r32 (+ r3 +rec-sec-cont-wres+))
                 (r32 (+ +shared+ +mb-dbg-attach-cnt+)) (r32 (+ +shared+ +mb-dbg-break-cnt+))
                 (r32 (+ +shared+ +mb-dbg-evt-cnt+)) (r32 (+ +shared+ +mb-dbg-qmem-cnt+))
                 (r32 (+ +shared+ +mb-dbg-read-cnt+)) (r32 (+ +shared+ +mb-dbg-write-cnt+))
                 (r32 (+ +shared+ +mb-dbg-getctx-cnt+)) (r32 (+ +shared+ +mb-dbg-setctx-cnt+))
                 (r32 (+ +shared+ +mb-dbg-cont-cnt+)))
           (list +res-ok+ +dbg-handle+
                 +res-ok+
                 +res-ok+ +dbg-evt-attach+ +child-pid+
                 +res-ok+ +dbg-evt-exception+ +child-pid+
                 +res-no-more-evts+
                 +res-ok+ +proc-priv-va+
                 #x1000 +mem-state-normal+ +mem-perm-rw+
                 +res-ok+ +child-priv-val+
                 +res-ok+ +parent-priv-val+
                 +parent-priv-val+ +child-mem-patched+
                 +res-ok+ +c1-x19-sentinel+
                 +c1-x20-sentinel+ 1
                 +res-ok+ +res-ok+
                 +c1-x19-sentinel+ +c1-x20-mutated+
                 +child-mem-patched+ 1
                 +res-ok+ +res-ok+ +res-ok+
                 1 1 3 1 1 1 1 1 1))

    ;; Stage 3 check
    (check "Stage 3: Cross-ASID IPC (gm35), SHM unmap, TerminateDebugProcess & SGI #3/#6/#7"
           (list (r32 (+ r0 +rec-c0-served+)) (r32 (+ r0 +rec-c0-bad-sfci+))
                 (r32 (+ r0 +rec-c0-final-rr-res+))
                 (r32 (+ r0 +rec-c0-unmap-res+))
                 (r32 (+ r0 +rec-c0-term-res+))
                 (r32 (+ r0 +rec-c0-close-dbg+)) (r32 (+ r0 +rec-c0-close-proc+))
                 (r32 (+ r1 +rec-sec-conn-res+)) (r32 (+ r2 +rec-sec-conn-res+)) (r32 (+ r3 +rec-sec-conn-res+))
                 (r32 (+ r1 +rec-sec-sync-res+)) (r32 (+ r2 +rec-sec-sync-res+)) (r32 (+ r3 +rec-sec-sync-res+))
                 (r32 (+ r1 +rec-sec-sfco-magic+)) (r32 (+ r2 +rec-sec-sfco-magic+)) (r32 (+ r3 +rec-sec-sfco-magic+))
                 (r32 (+ r1 +rec-sec-sfco-res+))   (r32 (+ r2 +rec-sec-sfco-res+))   (r32 (+ r3 +rec-sec-sfco-res+))
                 (r32 (+ r1 +rec-sec-sfco-val+))   (r32 (+ r2 +rec-sec-sfco-val+))   (r32 (+ r3 +rec-sec-sfco-val+))
                 (r32 (+ r1 +rec-sec-close-res+))  (r32 (+ r2 +rec-sec-close-res+))  (r32 (+ r3 +rec-sec-close-res+))
                 (r32 (+ r1 +rec-sec-unmap-res+))  (r32 (+ r2 +rec-sec-unmap-res+))  (r32 (+ r3 +rec-sec-unmap-res+))
                 (r32 (+ r1 +rec-sec-term-wres+))  (r32 (+ r2 +rec-sec-term-wres+))  (r32 (+ r3 +rec-sec-term-wres+))
                 (r32 (+ r1 +rec-sec-tick-ok+))    (r32 (+ r2 +rec-sec-tick-ok+))    (r32 (+ r3 +rec-sec-tick-ok+))
                 (r32 (+ +shared+ +mb-ipc-processed+)) (r32 (+ +shared+ +mb-map-shm-cnt+))
                 (r32 (+ +shared+ +mb-unmap-shm-cnt+)) (r32 (+ +shared+ +mb-conn-cnt+))
                 (r32 (+ +shared+ +mb-sync-cnt+))      (r32 (+ +shared+ +mb-rr-cnt+))
                 (r32 (+ +shared+ +mb-close-sess-cnt+)) (r32 (+ +shared+ +mb-dbg-term-cnt+))
                 (r32 (+ +shared+ +mb-close-hdl-cnt+))
                 srv-pte-after cli-pte-after
                 (>= (r32 (+ +shared+ +mb-sgi3-cnt+)) 1)
                 (>= (r32 (+ +shared+ +mb-sgi6-cnt+)) 1)
                 (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1))
           (list 3 0
                 +res-ok+
                 +res-ok+
                 +res-ok+
                 +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +sfco-magic+ +sfco-magic+ +sfco-magic+
                 +res-ok+ +res-ok+ +res-ok+
                 (logxor (logior +cli-slot-base+ 1) +ipc-xor-key+)
                 (logxor (logior +cli-slot-base+ 2) +ipc-xor-key+)
                 (logxor (logior +cli-slot-base+ 3) +ipc-xor-key+)
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 1 1 1
                 3 4 4 3 3 4 3 1 2
                 0 0
                 t t t))

    (check "4-core ExitProcess, PMC_SCRATCH3/4, zero unexpected faults"
           (list (r32 (+ r0 +rec-procnum-ok+)) (r32 (+ r1 +rec-procnum-ok+))
                 (r32 (+ r2 +rec-procnum-ok+)) (r32 (+ r3 +rec-procnum-ok+))
                 (r32 (+ r0 +rec-done-magic+)) (r32 (+ r1 +rec-done-magic+))
                 (r32 (+ r2 +rec-done-magic+)) (r32 (+ r3 +rec-done-magic+))
                 (r32 (+ +shared+ +mb-procnum-cnt+))
                 (r32 (+ +shared+ +mb-svc-done-cnt+))
                 (r32 (+ +shared+ +mb-done-flag+))
                 (r32 (+ +pmc+ #x05C))
                 (r32 (+ +pmc+ #x060))
                 (r32 (+ +shared+ +mb-unexp-cnt+))
                 (r32 (+ +shared+ +mb-unexp-esr+))
                 (r32 (+ +shared+ +mb-unexp-el+))
                 *soc-unmapped*)
           (list 1 1 1 1
                 +done-magic+ +done-magic+ +done-magic+ +done-magic+
                 4 4 1
                 4 +done-mark+
                 0 0 0 0))))

(run-test)
(if (zerop *s305-fails*)
    (format t "nx_coldboot_smp4_horizon_multiproc_debug_ipc_grand_milestone_slice305: all passed~%")
    (progn
      (format t "nx_coldboot_smp4_horizon_multiproc_debug_ipc_grand_milestone_slice305: ~D failed~%" *s305-fails*)
      (error "nx_coldboot_smp4_horizon_multiproc_debug_ipc_grand_milestone_slice305 failed")))
