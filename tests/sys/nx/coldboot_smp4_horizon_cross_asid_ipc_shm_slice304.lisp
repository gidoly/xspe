;;;; coldboot_smp4_horizon_cross_asid_ipc_shm_slice304.lisp - Slice 304:
;;;;   4-Core SMP Switch/NX LLE Cross-Process ASID=1 Server <-> ASID=2 Client IPC
;;;;   + SharedMemory Mapped at Different VAs Across Address Spaces
;;;;
;;;; Proves end-to-end (final slice before Grand Milestone Slice 305):
;;;;   1. All 4 cores boot BPMP -> EL3 (GICv2 SGI #3 & #7) -> NS EL2h (CNTVOFF_EL2)
;;;;      -> NS EL1h (CNTKCTL_EL1 = 3, ASID=1, TTBR0_EL1 = (1<<48) | +pt-l1-parent+)
;;;;      -> EL0t.
;;;;   2. Cross-Process SharedMemory Mapped at Different VAs (same PA #x80059000):
;;;;      - Core 0 (Server, PID=1, ASID=1) registers "xas:" (#x3A736178), creates
;;;;        Client Process (PID=2, ASID=2, handle #x000B0001) via SVC #0x79, maps
;;;;        SharedMemory #x00060001 at Server VA #x80038000 (SVC #0x13 in ASID=1,
;;;;        #x8003D000 UNMAPPED in ASID=1), writes #x5A5A0304, and starts Clients
;;;;        (Cores 1..3) via SVC #0x7A (SGI #7).
;;;;      - Clients (Cores 1..3) switch TTBR0_EL1 to ASID=2 (+pt-l1-child+) with
;;;;        TLBI ASIDE1IS, map the SAME SharedMemory #x00060001 at a DIFFERENT Client
;;;;        VA #x8003D000 (SVC #0x13 in ASID=2, #x80038000 UNMAPPED in ASID=2), read
;;;;        #x5A5A0304, and write per-core slots (#x304C0001..#x304C0003) into
;;;;        #x8003D000 + core*4.
;;;;   3. Cross-ASID Userland IPC (SVC #0x1F / #0x21 in ASID=2 <-> #0x43 in ASID=1):
;;;;      - Clients connect to "xas:" (SVC #0x1F) and send CMIF/"SFCI" requests
;;;;        carrying their core_id (SVC #0x21, firing SGI #3 to Core 0).
;;;;      - Core 0 serves Cores 1..3 via SVC #0x43 ReplyAndReceive, reads each
;;;;        client's slot from Server VA #x80038000 + core*4, computes
;;;;        reply = slot ^ #x58415330 ("XAS0"), and replies with "SFCO".
;;;;      - Clients verify exact "SFCO" replies, close session handles (SVC #0x16),
;;;;        synchronize, unmap #x8003D000 (SVC #0x14), verify monotonic CNTVCT_EL0,
;;;;        and exit via SVC #0x07.
;;;;      - Core 0 unmaps #x80038000 (SVC #0x14), closes #x000B0001 (SVC #0x16),
;;;;        and exits via SVC #0x07.
;;;;   4. Final checks: PMC_SCRATCH3=4, PMC_SCRATCH4=#xD3040000, ipc_processed=3,
;;;;      sgi3_cnt>=1, sgi7_cnt>=1, all 3 client replies verified, both cross-ASID
;;;;      L3 PTEs == 0 (after having been mapped to #x80059000 | #xF43), zero
;;;;      unexpected faults, integer *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test-nx-smp4-horizon-cross-asid-ipc-shm-slice304
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-cross-asid-ipc-shm-slice304)

(defvar *s304-fails* 0)
(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn
        (incf *s304-fails*)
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
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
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
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200

;; Shared Stage-1 device & d1 page tables
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

;; Parent (ASID=1, PID=1) and Child (ASID=2, PID=2) Stage-1 page tables
(defconstant +pt-l1-parent+   #x80024000)
(defconstant +pt-l2-parent+   #x80027000)
(defconstant +pt-l3d0-parent+ #x80028000)
(defconstant +pt-l1-child+    #x8002B000)
(defconstant +pt-l2-child+    #x8002C000)
(defconstant +pt-l3d0-child+  #x8002D000)

;; Cross-Process SharedMemory (DIFFERENT VAs -> SAME PA #x80059000!)
(defconstant +srv-shm-l3+    #x38)
(defconstant +cli-shm-l3+    #x3D)
(defconstant +srv-shm-va+    #x80038000) ; Mapped ONLY in ASID=1 (Parent)
(defconstant +cli-shm-va+    #x8003D000) ; Mapped ONLY in ASID=2 (Child)
(defconstant +shm-pa+        #x80059000) ; Backing physical page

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
(defconstant +boot-seed+     #xB3040004)
(defconstant +done-mark+     #xD3040000)
(defconstant +done-magic+    #x58415300) ; "XAS\0"
(defconstant +shm-seed-val+  #x5A5A0304)
(defconstant +cli-slot-base+ #x304C0000) ; | core_id -> #x304C0001..#x304C0003
(defconstant +ipc-xor-key+   #x58415330) ; "XAS0"
(defconstant +port-xas+      #x3A736178) ; "xas:"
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
(defconstant +mb-map-shm-cnt+     #x090) ; expect 4 (1 server + 3 clients)
(defconstant +mb-unmap-shm-cnt+   #x094) ; expect 4 (1 server + 3 clients)
(defconstant +mb-conn-cnt+        #x098) ; expect 3
(defconstant +mb-sync-cnt+        #x09C) ; expect 3
(defconstant +mb-rr-cnt+          #x0A0) ; expect 4 (3 wait/rcv + 1 final no_wait)
(defconstant +mb-close-sess-cnt+  #x0A4) ; expect 3
(defconstant +mb-close-proc-cnt+  #x0A8) ; expect 1
(defconstant +mb-cli-done-ipc+    #x0AC) ; barrier before clients unmap #x8003D000
(defconstant +mb-parent-asid+     #x0B0) ; 4 words (initial ASID=1 on all 4 cores)
(defconstant +mb-child-asid+      #x0C0) ; 4 words (Cores 1..3 switch to ASID=2)
(defconstant +mb-reply-ready+     #x0D0) ; 4 words
(defconstant +mb-ring-buf+        #x0E0) ; 4 words (client core_id)
(defconstant +mb-ring-hdl+        #x0F0) ; 4 words (client session handle)
(defconstant +mb-srv-pte-lo+      #x100) ; recorded mapped Server L3[#x38] PTE
(defconstant +mb-srv-pte-hi+      #x104)
(defconstant +mb-cli-pte-lo+      #x108) ; recorded mapped Client L3[#x3D] PTE
(defconstant +mb-cli-pte-hi+      #x10C)
(defconstant +mb-srv-slots+       #x110) ; 4 words: slots read by Core 0 via #x80038000
(defconstant +mb-srv-replies+     #x120) ; 4 words: replies computed by Core 0

;; Per-core result record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-procnum-ok+      #x00)
(defconstant +rec-done-magic+      #x04)
;; Core 0 (Server, ASID=1)
(defconstant +rec-c0-create-res+   #x10)
(defconstant +rec-c0-proc-hdl+     #x14)
(defconstant +rec-c0-map-res+      #x18)
(defconstant +rec-c0-start-res+    #x1C)
(defconstant +rec-c0-served+       #x20)
(defconstant +rec-c0-bad-sfci+     #x24)
(defconstant +rec-c0-final-rr-res+ #x28)
(defconstant +rec-c0-unmap-res+    #x2C)
(defconstant +rec-c0-close-res+    #x30)
;; Cores 1..3 (Clients, ASID=2)
(defconstant +rec-sec-start-wres+  #x40)
(defconstant +rec-sec-map-res+     #x44)
(defconstant +rec-sec-seed-seen+   #x48)
(defconstant +rec-sec-conn-res+    #x4C)
(defconstant +rec-sec-sess-hdl+    #x50)
(defconstant +rec-sec-sync-res+    #x54)
(defconstant +rec-sec-sfco-magic+  #x58)
(defconstant +rec-sec-sfco-res+    #x5C)
(defconstant +rec-sec-sfco-val+    #x60)
(defconstant +rec-sec-close-res+   #x64)
(defconstant +rec-sec-unmap-res+   #x68)
(defconstant +rec-sec-tick-ok+     #x6C)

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
(defconstant +k-sess-table+   #x040) ; 4 slots x 16 bytes: [handle, owner, open, req_cnt]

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
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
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
(defun a64-ldrw-reg (rt rn rm)    (logior #xB8606800 (ash rm 16) (ash rn 5) rt))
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
(defvar *s304-emit-pc* 0)
(defun emit-at (addr) (setq *s304-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s304-emit-pc* insn)
  (incf *s304-emit-pc* 4))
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
  (let ((loop *s304-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s304-emit-pc*) -2)))))
(defun emit-lock-acquire (addr-reg val-reg status-reg)
  (let ((loop *s304-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-cbnz-w val-reg (ash (- loop *s304-emit-pc*) -2)))
    (emit-imm32 val-reg 1)
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s304-emit-pc*) -2)))))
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

;; Build distinct Parent (ASID=1) and Child (ASID=2) Stage-1 4 KiB page tables.
;; Both #x80038000 (L3[#x38]) and #x8003D000 (L3[#x3D]) start UNMAPPED in both tables:
;;   - SVC #0x13 in ASID=1 maps ONLY L3[#x38] -> +shm-pa+ (leaving L3[#x3D] == 0).
;;   - SVC #0x13 in ASID=2 maps ONLY L3[#x3D] -> +shm-pa+ (leaving L3[#x38] == 0).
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
      ;; Cross-ASID SharedMemory slots start strictly UNMAPPED (0) in both address spaces
      (w64 (+ l3d0 (* +srv-shm-l3+ 8)) 0)
      (w64 (+ l3d0 (* +cli-shm-l3+ 8)) 0))))

;; Stage 1: BPMP ARM7TDMI wakes CCPLEX Core 0 and halts (verbatim from slice301)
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

;; Stage 2a: 4-Core EL3 (verbatim from slice301, with +isenabler0+ = #x88 for SGI #3 & #7)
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
  (let ((b-sec *s304-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s304-emit-pc* b-sec) -2))))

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

;; Stage 2b: 4-Core NS EL2 -> NS EL1h (verbatim from slice301)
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
;;   X19 = core_id (0..3)
;;   X20 = +shared+
;;   X21 = +res-base+ + core_id * #x100
;;   X22 = TPIDRRO_EL0
;;   X23 = child proc handle (Core 0) / session handle (Cores 1..3) / reply_target (Core 0)
;;   X24 = mapped SharedMemory VA (#x80038000 Core 0 / #x8003D000 Cores 1..3)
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
  (let ((b-sec *s304-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: Server Process (PID=1, ASID=1, VA #x80038000)
    ;; ------------------------------------------------------------
    ;; 1. CreateProcess(pid=2, asid=2) -> X0=res, X1=proc_handle
    (emit-imm32 0 +child-pid+)
    (emit-imm32 1 +child-asid+)
    (emit (a64-svc +svc-create-proc+))
    (emit (a64-strw 0 21 +rec-c0-create-res+))
    (emit (a64-strw 1 21 +rec-c0-proc-hdl+))
    (emit (a64-add-x-imm 23 1 0))                       ; X23 = proc_handle

    ;; 2. MapSharedMemory(#x00060001, #x80038000, #x1000, RW=3) in ASID=1
    (emit-imm32 0 +shm-handle+)
    (emit-imm32 1 +srv-shm-va+)
    (emit-imm32 2 +shm-size+)
    (emit-imm32 3 3)
    (emit (a64-svc +svc-map-shm+))
    (emit (a64-strw 0 21 +rec-c0-map-res+))

    ;; 3. Write #x5A5A0304 to Server VA #x80038000 (PA #x80059000)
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

    ;; Save proc_handle in +rec-c0-proc-hdl+, reuse X23 as reply_target_handle
    (emit-imm32 23 0)

    ;; 5. Userland IPC Server Loop via SVC #0x43 ReplyAndReceive
    (let ((srv-loop *s304-emit-pc*))
      (emit (a64-add-x-imm 0 23 0))                     ; X0 = reply_target_handle
      (emit-imm32 1 0)                                  ; X1 = no_wait (0 = block)
      (emit (a64-svc +svc-reply-and-rcv+))
      (emit (a64-add-x-imm 23 1 0))                     ; X23 = client session handle
      ;; Read "SFCI" request from Core 0's own TPIDRRO_EL0 TLS
      (emit (a64-ldrw 9 22 +tls-magic+))
      (emit (a64-ldrw 10 22 +tls-arg-val+))             ; W10 = client core_id (1..3)
      (emit-imm32 11 +sfci-magic+)
      (emit (a64-cmp-w 9 11))
      (let ((b-sfci-ok *s304-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 21 +rec-c0-bad-sfci+))
        (emit (a64-add-w-imm 12 12 1))
        (emit (a64-strw 12 21 +rec-c0-bad-sfci+))
        (patch32 b-sfci-ok (a64-b-eq (ash (- *s304-emit-pc* b-sfci-ok) -2))))
      ;; Read client's slot from Server VA #x80038000 + client_core * 4!
      (emit (a64-lsl-x-imm 12 10 2))                    ; byte offset = client_core * 4
      (emit (a64-ldrw-reg 13 24 12))                    ; W13 = slot at #x80038000 + core*4
      ;; Record slot seen by Server
      (emit (a64-add-x-imm 14 20 +mb-srv-slots+))
      (emit (a64-strw-reg 13 14 12))
      ;; Compute reply = slot ^ #x58415330 ("XAS0")
      (emit-imm32 11 +ipc-xor-key+)
      (emit (a64-eor-x 13 13 11))
      (emit (a64-add-x-imm 14 20 +mb-srv-replies+))
      (emit (a64-strw-reg 13 14 12))
      ;; Write "SFCO" reply into Core 0's own TLS
      (emit-imm32 11 +sfco-magic+)
      (emit (a64-strw 11 22 +tls-magic+))
      (emit-imm32 11 0)
      (emit (a64-strw 11 22 +tls-cmd-res+))
      (emit (a64-strw 13 22 +tls-arg-val+))
      (emit (a64-dsb-ish))
      ;; Loop until 3 clients served
      (emit (a64-ldrw 12 21 +rec-c0-served+))
      (emit (a64-add-w-imm 12 12 1))
      (emit (a64-strw 12 21 +rec-c0-served+))
      (emit (a64-cmp-w-imm 12 3))
      (emit (a64-b-cc (ash (- srv-loop *s304-emit-pc*) -2))))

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
    ;; CORES 1..3: Client Process (PID=2, ASID=2, VA #x8003D000)
    ;; ------------------------------------------------------------
    (patch32 b-sec (a64-b-ne (ash (- *s304-emit-pc* b-sec) -2)))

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

    ;; 3. Read Server's #x5A5A0304 from Client VA #x8003D000 & write core slot
    (emit-imm32 24 +cli-shm-va+)
    (emit (a64-ldrw 9 24 0))
    (emit (a64-strw 9 21 +rec-sec-seed-seen+))
    (emit-imm32 10 +cli-slot-base+)
    (emit (a64-orr-x 10 10 19))                         ; W10 = #x304C0001..#x304C0003
    (emit (a64-lsl-x-imm 11 19 2))                      ; byte offset = core_id * 4
    (emit (a64-strw-reg 10 24 11))                      ; [#x8003D000 + core*4] = slot
    (emit (a64-dsb-ish))

    ;; 4. ConnectToNamedPort("xas:") -> X0=res, X1=session_handle
    (emit-imm32 0 +port-xas+)
    (emit (a64-svc +svc-connect-port+))
    (emit (a64-strw 0 21 +rec-sec-conn-res+))
    (emit (a64-strw 1 21 +rec-sec-sess-hdl+))
    (emit (a64-add-x-imm 23 1 0))                       ; X23 = session handle

    ;; 5. Write CMIF/"SFCI" request with core_id into TPIDRRO_EL0 TLS & SendSyncRequest
    (emit-imm32 9 +sfci-magic+)
    (emit (a64-strw 9 22 +tls-magic+))
    (emit-imm32 9 #x200)
    (emit (a64-orr-x 9 9 19))
    (emit (a64-strw 9 22 +tls-cmd-res+))
    (emit (a64-strw 19 22 +tls-arg-val+))               ; arg = core_id (1..3)
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-send-sync+))
    (emit (a64-strw 0 21 +rec-sec-sync-res+))

    ;; 6. Capture Server's CMIF/"SFCO" reply from TLS
    (emit (a64-ldrw 9 22 +tls-magic+))
    (emit (a64-strw 9 21 +rec-sec-sfco-magic+))
    (emit (a64-ldrw 9 22 +tls-cmd-res+))
    (emit (a64-strw 9 21 +rec-sec-sfco-res+))
    (emit (a64-ldrw 9 22 +tls-arg-val+))
    (emit (a64-strw 9 21 +rec-sec-sfco-val+))

    ;; 7. CloseHandle(session_handle)
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-sec-close-res+))

    ;; 8. Synchronize all 3 clients before unmapping shared ASID=2 VA #x8003D000
    (emit-imm32 11 (+ +shared+ +mb-cli-done-ipc+))
    (emit-atomic-inc 11 12 13)
    (emit (a64-dsb-ish))
    (let ((spin-cli *s304-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-cli-done-ipc+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- spin-cli *s304-emit-pc*) -2))))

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
    (let ((b-tbad *s304-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (emit (a64-strw 11 21 +rec-sec-tick-ok+))
      (patch32 b-tbad (a64-b-cc (ash (- *s304-emit-pc* b-tbad) -2))))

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

  ;; Enable Stage-1 MMU in Parent address space (ASID = 1)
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

  ;; Core 0 initializes named port "xas:" and handle allocator in +kdata+
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s304-emit-pc*)) (emit 0)
    (emit-imm32 9 +kdata+)
    (emit-imm32 10 +port-xas+)
    (emit (a64-strw 10 9 +k-port-name+))
    (emit-imm32 10 1)
    (emit (a64-strw 10 9 +k-port-valid+))
    (emit-imm32 10 +sess-hdl-base+)
    (emit (a64-strw 10 9 +k-next-handle+))
    (emit (a64-dsb-ish))
    (patch32 b-sec (a64-b-ne (ash (- *s304-emit-pc* b-sec) -2))))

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
  (let ((b-not3 *s304-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi3-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi3-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not3 (a64-b-ne (ash (- *s304-emit-pc* b-not3) -2))))

  ;; SGI #7 (StartProcess wakeup to Cores 1..3)
  (emit (a64-cmp-w-imm 28 +sgi-start+))
  (let ((b-not7 *s304-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s304-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s304-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 only; preserves EL0t X19..X24 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; W15 = EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; SVC64
  (let ((b-unexp *s304-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))
      (emit (a64-and-w-3 0 0))
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x79: CreateProcess(pid=W0, asid=W1) -> X0=res, X1=handle
    (emit (a64-cmp-w-imm 15 +svc-create-proc+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-proc-open+))
      (emit (a64-cbnz-w 12 0))
      (let ((b-busy (- *s304-emit-pc* 4)))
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
        (patch32 b-busy (a64-cbnz-w 12 (ash (- *s304-emit-pc* b-busy) -2)))
        (emit-imm32 0 +res-inv-state+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x7A: StartProcess(hdl=W0, main_prio=W1, stack_size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-start-proc+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s304-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-state+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-state (- *s304-emit-pc* 4)))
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
          (patch32 b-state (a64-cbnz-w 12 (ash (- *s304-emit-pc* b-state) -2)))
          (emit-imm32 0 +res-inv-state+)
          (emit (a64-eret)))
        (patch32 b-bad (a64-b-ne (ash (- *s304-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x13: MapSharedMemory(hdl=W0, va=X1, size=X2, perm=W3) -> X0=res
    ;;   ASID=1 (Core 0): maps ONLY +srv-shm-va+ (#x80038000) -> +shm-pa+ (#x80059000)
    ;;   ASID=2 (Cores 1..3): maps ONLY +cli-shm-va+ (#x8003D000) -> +shm-pa+ (#x80059000)
    (emit (a64-cmp-w-imm 15 +svc-map-shm+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s304-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s304-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))                    ; W14 = core_id
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s304-emit-pc* 4)))
            ;; Server (ASID=1): va must be #x80038000
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-s *s304-emit-pc*)) (emit 0)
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
              (patch32 b-bad-s (a64-b-ne (ash (- *s304-emit-pc* b-bad-s) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            ;; Client (ASID=2): va must be #x8003D000
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s304-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-c *s304-emit-pc*)) (emit 0)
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
              (patch32 b-bad-c (a64-b-ne (ash (- *s304-emit-pc* b-bad-c) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s304-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s304-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x14: UnmapSharedMemory(hdl=W0, va=X1, size=X2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-unmap-shm+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 12 +shm-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s304-emit-pc*)) (emit 0)
        (emit-imm32 12 +shm-size+)
        (emit (a64-cmp-w 2 12))
        (let ((b-bad-sz *s304-emit-pc*)) (emit 0)
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-cbnz-w 14 0))
          (let ((b-cli (- *s304-emit-pc* 4)))
            ;; Server (ASID=1): unmap L3[#x38]
            (emit-imm32 12 +srv-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-s *s304-emit-pc*)) (emit 0)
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
              (patch32 b-bad-s (a64-b-ne (ash (- *s304-emit-pc* b-bad-s) -2)))
              (emit-imm32 0 +res-inv-arg+)
              (emit (a64-eret)))
            ;; Client (ASID=2): unmap L3[#x3D]
            (patch32 b-cli (a64-cbnz-w 14 (ash (- *s304-emit-pc* b-cli) -2)))
            (emit-imm32 12 +cli-shm-va+)
            (emit (a64-cmp-w 1 12))
            (let ((b-bad-c *s304-emit-pc*)) (emit 0)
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
              (patch32 b-bad-c (a64-b-ne (ash (- *s304-emit-pc* b-bad-c) -2)))))
          (patch32 b-bad-sz (a64-b-ne (ash (- *s304-emit-pc* b-bad-sz) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s304-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x1F: ConnectToNamedPort(name_u32 = W0) -> X0=res, X1=session_handle
    (emit (a64-cmp-w-imm 15 +svc-connect-port+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-conn-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-port-valid+))
      (emit (a64-cbz-w 12 0))
      (let ((b-inv1 (- *s304-emit-pc* 4)))
        (emit (a64-ldrw 12 10 +k-port-name+))
        (emit (a64-cmp-w 0 12))
        (let ((b-inv2 *s304-emit-pc*)) (emit 0)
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
          (patch32 b-inv1 (a64-cbz-w 12 (ash (- *s304-emit-pc* b-inv1) -2)))
          (patch32 b-inv2 (a64-b-ne (ash (- *s304-emit-pc* b-inv2) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit-imm32 1 0)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x21: SendSyncRequest(handle = W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-send-sync+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-sync-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 (+ +sess-hdl-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s304-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +sess-hdl-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s304-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s304-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s304-emit-pc* 4)))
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
              (let ((wait-rep *s304-emit-pc*))
                (emit (a64-ldrw 12 13 +mb-reply-ready+))
                (emit (a64-cbz-w 12 (ash (- wait-rep *s304-emit-pc*) -2))))
              (emit (a64-dsb-ish))
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-cc (ash (- *s304-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-hi (ash (- *s304-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s304-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s304-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-hdl+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x43: ReplyAndReceive(reply_target_handle = W0, no_wait = W1) -> X0=res, X1=client_hdl
    (emit (a64-cmp-w-imm 15 +svc-reply-and-rcv+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-rr-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; 1) Reply stage: if W0 != 0, copy Core 0 TLS -> client TLS
      (emit (a64-cbz-w 0 0))
      (let ((b-no-reply (- *s304-emit-pc* 4)))
        (emit-imm32 12 (+ +sess-hdl-base+ 1))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad1 *s304-emit-pc*)) (emit 0)
          (emit-imm32 12 (+ +sess-hdl-base+ 3))
          (emit (a64-cmp-w 0 12))
          (let ((b-bad2 *s304-emit-pc*)) (emit 0)
            (emit (a64-and-w-3 13 0))
            (emit-imm32 10 (+ +kdata+ +k-sess-table+))
            (emit (a64-add-x-lsl 10 10 13 4))
            (emit (a64-ldrw 12 10 #x00))
            (emit (a64-cmp-w 12 0))
            (let ((b-bad3 *s304-emit-pc*)) (emit 0)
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
              (let ((b-after-reply *s304-emit-pc*)) (emit 0)
                (patch32 b-bad1 (a64-b-cc (ash (- *s304-emit-pc* b-bad1) -2)))
                (patch32 b-bad2 (a64-b-hi (ash (- *s304-emit-pc* b-bad2) -2)))
                (patch32 b-bad3 (a64-b-ne (ash (- *s304-emit-pc* b-bad3) -2)))
                (emit-imm32 0 +res-inv-hdl+)
                (emit-imm32 1 0)
                (emit (a64-eret))
                (patch32 b-after-reply (a64-b (ash (- *s304-emit-pc* b-after-reply) -2)))))))
        (patch32 b-no-reply (a64-cbz-w 0 (ash (- *s304-emit-pc* b-no-reply) -2))))
      ;; 2) If no_wait != 0, return immediately
      (emit (a64-cbz-w 1 0))
      (let ((b-do-rcv (- *s304-emit-pc* 4)))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-do-rcv (a64-cbz-w 1 (ash (- *s304-emit-pc* b-do-rcv) -2))))
      ;; 3) Receive stage: save/restore ELR_EL1 & SPSR_EL1 around DAIFClr #2 / WFI
      (emit-imm32 10 +shared+)
      (emit (a64-mrs 3 0 4 0 1 17))
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-daifclr-irq))
      (let ((wait-req *s304-emit-pc*))
        (emit (a64-ldrw 12 10 +mb-ring-head+))
        (emit (a64-ldrw 13 10 +mb-ring-tail+))
        (emit (a64-cmp-w 13 12))
        (let ((b-have-req *s304-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait-req *s304-emit-pc*) -2)))
          (patch32 b-have-req (a64-b-cc (ash (- *s304-emit-pc* b-have-req) -2)))))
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
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(hdl=W0) -> handles proc_handle AND session handles
    (emit (a64-cmp-w-imm 15 +svc-close-hdl+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-not-proc *s304-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-pclosed (- *s304-emit-pc* 4)))
          (emit-imm32 11 0)
          (emit (a64-strw 11 10 +k-proc-open+))
          (emit-imm32 11 (+ +shared+ +mb-close-proc-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-pclosed (a64-cbz-w 12 (ash (- *s304-emit-pc* b-pclosed) -2)))
          (emit-imm32 0 +res-inv-hdl+)
          (emit (a64-eret)))
        (patch32 b-not-proc (a64-b-ne (ash (- *s304-emit-pc* b-not-proc) -2))))
      ;; Otherwise check session handle (#x00010001..#x00010003)
      (emit-imm32 12 (+ +sess-hdl-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s304-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +sess-hdl-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s304-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s304-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s304-emit-pc* 4)))
              (emit-imm32 11 0)
              (emit (a64-strw 11 10 #x08))
              (emit-imm32 11 (+ +shared+ +mb-close-sess-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-cc (ash (- *s304-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-hi (ash (- *s304-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s304-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s304-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-hdl+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(mode=0: StartProcess via SGI #7 -> switch TTBR0_EL1 to ASID=2)
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s304-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-mrs 3 0 4 0 1 17))
      (emit (a64-mrs 3 0 4 0 0 18))
      (emit (a64-daifclr-irq))
      (let ((wait0 *s304-emit-pc*))
        (emit (a64-ldrw 12 10 +k-proc-state+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-woke0 (- *s304-emit-pc* 4)))
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait0 *s304-emit-pc*) -2)))
          (patch32 b-woke0 (a64-cbnz-w 12 (ash (- *s304-emit-pc* b-woke0) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))
      (emit (a64-msr 3 0 4 0 0 18))
      ;; Switch this core's TTBR0_EL1 to Child (ASID=2) + TLBI ASIDE1IS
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
      (patch32 b-next (a64-b-ne (ash (- *s304-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s304-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s304-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD3040000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s304-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128)  (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256)  (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512)  (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128)  (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +shm-pa+ (* i 4)) 0))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-el0-user)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 800000)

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
        (want-pte (logior +shm-pa+ +pte-el0-ng-rw+)))
    (check "Cross-ASID SharedMemory mapped at #x80038000 (ASID=1) vs #x8003D000 (ASID=2) -> PA #x80059000"
           (list (r32 (+ r0 +rec-c0-create-res+))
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
                 (r32 (+ +shm-pa+ 4)) (r32 (+ +shm-pa+ 8)) (r32 (+ +shm-pa+ 12))
                 (r32 (+ +shared+ +mb-map-shm-cnt+))
                 (r32 (+ +shared+ +mb-unmap-shm-cnt+)))
           (list +res-ok+ +proc-handle+ +res-ok+ +res-ok+ +res-ok+ +res-ok+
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
                 (logior +cli-slot-base+ 1)
                 (logior +cli-slot-base+ 2)
                 (logior +cli-slot-base+ 3)
                 4 4))

    (check "Cross-ASID IPC (xas:) ReplyAndReceive/SendSyncRequest + SGI #3/#7 & CNTVCT_EL0"
           (list (r32 (+ r0 +rec-c0-served+))
                 (r32 (+ r0 +rec-c0-bad-sfci+))
                 (r32 (+ r0 +rec-c0-final-rr-res+))
                 (r32 (+ +shared+ +mb-ipc-processed+))
                 (r32 (+ +shared+ +mb-conn-cnt+))
                 (r32 (+ +shared+ +mb-sync-cnt+))
                 (r32 (+ +shared+ +mb-rr-cnt+))
                 (r32 (+ +shared+ +mb-close-sess-cnt+))
                 (r32 (+ +shared+ +mb-close-proc-cnt+))
                 (r32 (+ +shared+ +mb-srv-slots+ 4))
                 (r32 (+ +shared+ +mb-srv-slots+ 8))
                 (r32 (+ +shared+ +mb-srv-slots+ 12))
                 (r32 (+ r1 +rec-sec-conn-res+))   (r32 (+ r2 +rec-sec-conn-res+))   (r32 (+ r3 +rec-sec-conn-res+))
                 (r32 (+ r1 +rec-sec-sync-res+))   (r32 (+ r2 +rec-sec-sync-res+))   (r32 (+ r3 +rec-sec-sync-res+))
                 (r32 (+ r1 +rec-sec-sfco-magic+)) (r32 (+ r2 +rec-sec-sfco-magic+)) (r32 (+ r3 +rec-sec-sfco-magic+))
                 (r32 (+ r1 +rec-sec-sfco-res+))   (r32 (+ r2 +rec-sec-sfco-res+))   (r32 (+ r3 +rec-sec-sfco-res+))
                 (r32 (+ r1 +rec-sec-sfco-val+))   (r32 (+ r2 +rec-sec-sfco-val+))   (r32 (+ r3 +rec-sec-sfco-val+))
                 (r32 (+ r1 +rec-sec-close-res+))  (r32 (+ r2 +rec-sec-close-res+))  (r32 (+ r3 +rec-sec-close-res+))
                 (r32 (+ r1 +rec-sec-tick-ok+))    (r32 (+ r2 +rec-sec-tick-ok+))    (r32 (+ r3 +rec-sec-tick-ok+))
                 (>= (r32 (+ +shared+ +mb-sgi3-cnt+)) 1)
                 (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1)
                 (r32 (+ r0 +rec-procnum-ok+)) (r32 (+ r1 +rec-procnum-ok+))
                 (r32 (+ r2 +rec-procnum-ok+)) (r32 (+ r3 +rec-procnum-ok+))
                 (r32 (+ r0 +rec-done-magic+)) (r32 (+ r1 +rec-done-magic+))
                 (r32 (+ r2 +rec-done-magic+)) (r32 (+ r3 +rec-done-magic+)))
           (list 3 0 +res-ok+
                 3 3 3 4 3 1
                 (logior +cli-slot-base+ 1)
                 (logior +cli-slot-base+ 2)
                 (logior +cli-slot-base+ 3)
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 +sfco-magic+ +sfco-magic+ +sfco-magic+
                 +res-ok+ +res-ok+ +res-ok+
                 (logxor (logior +cli-slot-base+ 1) +ipc-xor-key+)
                 (logxor (logior +cli-slot-base+ 2) +ipc-xor-key+)
                 (logxor (logior +cli-slot-base+ 3) +ipc-xor-key+)
                 +res-ok+ +res-ok+ +res-ok+
                 1 1 1
                 t t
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
         (list 4 1 4 +done-mark+
               0 0 0))

  (when (zerop *s304-fails*)
    (format t "nx_coldboot_smp4_horizon_cross_asid_ipc_shm_slice304: all passed~%")))

(run-test)
