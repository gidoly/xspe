;;;; coldboot_smp4_horizon_ipc_sync_grand_milestone_slice290.lisp - Slice 290 (Grand Milestone):
;;;;   Unified 4-Core SMP Switch/NX LLE Horizon IPC & Synchronization Suite
;;;;   1) Stage 1 (4-Core Boot EL3 -> EL2h -> EL1h -> EL0t with distinct TPIDRRO_EL0 TLS):
;;;;      BPMP (ARM7TDMI) writes boot seed (#xB2900004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;      Core 0 enables GICD + SYSCTR, releases Cores 1..3; all 4 cores boot EL3 -> EL2h
;;;;      (distinct CNTVOFF_EL2) -> EL1h (Stage-1 4 KiB MMU, +kdata+ AP=00, +shared+/+tls-base+
;;;;      AP=01, CNTKCTL_EL1=3, GICv2 SGI #3 + SGI #5) -> EL0t.
;;;;   2) Stage 2 (Named-Port ConnectToNamedPort/AcceptSession + ReplyAndReceive IPC A-Buffer +
;;;;      MoveHandle Event + WaitSynchronization + CloseHandle):
;;;;      Core 0 registers "obj:", accepts 3 sessions (SVC #0x41), serves 3 clients (SVC #0x43)
;;;;      with 4-word IPC A-buffer checksum + SVC #0x17 CreateEvent + SVC #0x19 SignalEvent +
;;;;      MoveHandle transfer. Clients test "bad" -> #xE401, connect "obj:", send A-buffer
;;;;      (SVC #0x21), verify checksum, call SVC #0x18 WaitSynchronization on moved Event,
;;;;      close Event & Session (SVC #0x16), verify post-close SVC #0x21 -> #xE401. Core 0
;;;;      verifies moved-away server Event returns #xE401 on SVC #0x19.
;;;;   3) Stage 3 (Condvar SVC #0x1C WaitProcessWideKeyAtomic / SVC #0x1D SignalProcessWideKey
;;;;      Producer-Consumer Barrier + GICv2 SGI #5):
;;;;      After IPC completes, Cores 1..3 acquire userland mutex (SVC #0x1A) and wait on shared
;;;;      process-wide key (SVC #0x1C) with ELR_EL1/SPSR_EL1 saved across EL1h IRQ/WFI; Core 0
;;;;      waits until all 3 waiters enter SVC #0x1C, sets shared completion flag under mutex,
;;;;      broadcasts SVC #0x1D (SGI #5), and releases mutex. All 4 cores verify monotonic
;;;;      CNTVCT_EL0 and exit via SVC #0x07. PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2900000, zero
;;;;      unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-ipc-sync-grand-milestone-slice290
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-ipc-sync-grand-milestone-slice290)

(defvar *s290-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s290-fails*)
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

(defconstant +sgi-ipc+       3)
(defconstant +sgi-cv+        5)
(defconstant +isenabler0+    #x00000028) ; SGI #3 | SGI #5
(defconstant +iprio-r0+      #x20000000) ; ID 3 (SGI #3) = #x20
(defconstant +iprio-r1+      #x00002000) ; ID 5 (SGI #5) = #x20
(defconstant +sgir-core0-3+  #x00018003) ; Filter=00 (target list), CPU0 (bit 0), NSATT=1, INTID=3
(defconstant +sgir-other-5+  #x01008005) ; Filter=01 (all other cores), NSATT=1, INTID=5

(defconstant +boot-seed+     #xB2900004)
(defconstant +done-mark+     #xD2900000)
(defconstant +done-magic+    #x474D5300) ; "GMS\0"
(defconstant +waiter-bit+    #x40000000)
(defconstant +res-ok+        #x0000)
(defconstant +res-not-found+ #xE401)
(defconstant +res-inv-hdl+   #xE401)

;; Named ports, handle spaces & CMIF/IPC constants
(defconstant +port-obj+      #x3A6A626F) ; "obj:"
(defconstant +port-bad+      #x00646162) ; "bad"
(defconstant +cli-sess-base+ #x00010000) ; client session handles: #x00010001..#x00010003
(defconstant +srv-sess-base+ #x00020000) ; server session handles: #x00020001..#x00020003
(defconstant +srv-evt-base+  #x00030000) ; server event handles:   #x00030001..#x00030003
(defconstant +cli-evt-base+  #x00040000) ; moved client events:    #x00040001..#x00040003
(defconstant +sfci-magic+    #x49434653) ; "SFCI"
(defconstant +sfco-magic+    #x4F434653) ; "SFCO"
(defconstant +buf-len-bytes+ 16)         ; 4-word A-buffer descriptor

;; TLS IPC buffer offsets (relative to TPIDRRO_EL0)
(defconstant +tls-magic+     #x00)
(defconstant +tls-cmd-res+   #x04)
(defconstant +tls-buf-va+    #x08)       ; A-buffer VA (EL0t data buffer)
(defconstant +tls-buf-len+   #x0C)       ; A-buffer size in bytes (16)
(defconstant +tls-move-hdl+  #x10)       ; MoveHandle slot (srv_evt -> cli_evt)
(defconstant +tls-checksum+  #x14)       ; 32-bit XOR/add checksum
(defconstant +tls-data-off+  #x80)       ; 4-word EL0t data buffer inside core TLS page

;; Horizon SVCs
(defconstant +svc-exit+          #x07)
(defconstant +svc-close-handle+  #x16)
(defconstant +svc-create-event+  #x17)
(defconstant +svc-wait-sync+     #x18)
(defconstant +svc-signal-event+  #x19)
(defconstant +svc-arb-lock+      #x1A)
(defconstant +svc-arb-unlk+      #x1B)
(defconstant +svc-wait-pwk+      #x1C)
(defconstant +svc-sig-pwk+       #x1D)
(defconstant +svc-connect-port+  #x1F)
(defconstant +svc-send-sync+     #x21)
(defconstant +svc-accept-sess+   #x41)
(defconstant +svc-reply-and-rcv+ #x43)

;; EL1-only kernel data offsets (+kdata+)
(defconstant +k-port-name+    #x000) ; u32: "obj:" (#x3A6A626F)
(defconstant +k-port-valid+   #x004) ; u32: 1 when registered
(defconstant +k-next-cli-hdl+ #x010) ; u32: starts at #x00010000
(defconstant +k-next-srv-evt+ #x014) ; u32: starts at #x00030000
(defconstant +k-next-cli-evt+ #x018) ; u32: starts at #x00040000
(defconstant +k-sess-table+   #x040) ; 4 slots x 16B: [cli_hdl, srv_hdl, owner, open]
(defconstant +k-srv-evt-tbl+  #x080) ; 4 slots x 16B: [srv_evt, owner, open, signaled]
(defconstant +k-cli-evt-tbl+  #x0C0) ; 4 slots x 16B: [cli_evt, owner, open, signaled]

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+         #x000) ; 4 words
(defconstant +mb-el2-cur+         #x010) ; 4 words
(defconstant +mb-el1-cur+         #x020) ; 4 words
(defconstant +mb-el1-tls+         #x030) ; 4 words
(defconstant +mb-cntvoff-exp+     #x040) ; 4 words: expected CNTVOFF_EL2
(defconstant +mb-ring-lock+       #x050) ; scalar spinlock
(defconstant +mb-ring-head+       #x054) ; scalar
(defconstant +mb-ring-tail+       #x058) ; scalar
(defconstant +mb-ipc-processed+   #x05C) ; scalar (expect 3)
(defconstant +mb-sgi3-cnt+        #x060) ; scalar (Core 0 SGI #3 IRQ count)
(defconstant +mb-sgi3-last-iar+   #x064) ; scalar (Core 0 last GICC_IAR)
(defconstant +mb-svc-conn-cnt+    #x068) ; scalar (expect 6: 3 bad + 3 obj:)
(defconstant +mb-svc-sync-cnt+    #x06C) ; scalar (expect 6: 3 open + 3 post-close)
(defconstant +mb-svc-close-cnt+   #x070) ; scalar (expect 6: 3 events + 3 sessions)
(defconstant +mb-svc-done-cnt+    #x074) ; scalar (expect 4)
(defconstant +mb-done-flag+       #x078) ; scalar
(defconstant +mb-unexp-cnt+       #x07C) ; scalar
(defconstant +mb-unexp-esr+       #x080) ; scalar
(defconstant +mb-unexp-el+        #x084) ; scalar
(defconstant +mb-port-ready+      #x088) ; scalar (Core 0 sets 1 after registering obj:)
(defconstant +mb-svc-rr-cnt+      #x08C) ; scalar (expect 4: 3 wait/rcv + 1 final no_wait)
(defconstant +mb-reply-ready+     #x090) ; 4 words
(defconstant +mb-ring-buf+        #x0A0) ; 4 words (client core_id)
(defconstant +mb-srv-cmd+         #x0B0) ; 4 words
(defconstant +mb-srv-reply+       #x0C0) ; 4 words (checksum)
(defconstant +mb-ring-hdl+        #x0D0) ; 4 words (srv_hdl)
(defconstant +mb-accept-lock+     #x0E0) ; scalar spinlock
(defconstant +mb-accept-head+     #x0E4) ; scalar
(defconstant +mb-accept-tail+     #x0E8) ; scalar
(defconstant +mb-accept-cnt+      #x0EC) ; scalar (expect 3)
(defconstant +mb-move-handle-cnt+ #x0F0) ; scalar (expect 3)
(defconstant +mb-wait-sync-cnt+   #x0F4) ; scalar (expect 3)
(defconstant +mb-accept-buf+      #x100) ; 4 words (pending srv_hdl)
;; Stage 3: Condvar / Process-Wide Key barrier mailbox
(defconstant +mb-cv-mutex+        #x110) ; scalar userland mutex
(defconstant +mb-cv-cond+         #x114) ; scalar condvar sequence counter
(defconstant +mb-cv-ready+        #x118) ; scalar completion flag (set by Core 0)
(defconstant +mb-cv-wait-cnt+     #x11C) ; scalar SVC #0x1C waiter count (expect 3)
(defconstant +mb-cv-sig-cnt+      #x120) ; scalar SVC #0x1D signal count (expect >= 1)
(defconstant +mb-cv-lock-cnt+     #x124) ; scalar SVC #0x1A lock count
(defconstant +mb-cv-unlk-cnt+     #x128) ; scalar SVC #0x1B unlock count
(defconstant +mb-cv-woke-cnt+     #x12C) ; scalar woken consumer count (expect 3)
(defconstant +mb-sgi5-cnt+        #x130) ; scalar SGI #5 IRQ count (expect >= 1)
(defconstant +mb-sgi5-last-iar+   #x134) ; scalar last SGI #5 GICC_IAR

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-core-id+        #x00)
(defconstant +rec-bad-res+        #x04)
(defconstant +rec-conn-res+       #x08)
(defconstant +rec-handle+         #x0C) ; client: cli_hdl; server: last srv_hdl
(defconstant +rec-sync-res+       #x10)
(defconstant +rec-sfco-magic+     #x14)
(defconstant +rec-sfco-res+       #x18)
(defconstant +rec-sfco-chk+       #x1C)
(defconstant +rec-cli-evt+        #x20) ; client: moved Event handle
(defconstant +rec-wait-res+       #x24) ; client: WaitSynchronization result
(defconstant +rec-close-evt-res+  #x28) ; client: CloseHandle(cli_evt) result
(defconstant +rec-close-sess-res+ #x2C) ; client: CloseHandle(cli_hdl) result
(defconstant +rec-postclose-res+  #x30) ; client: post-close SendSyncRequest result
(defconstant +rec-cntvct-mono+    #x34)
(defconstant +rec-cntvct-t0+      #x38)
(defconstant +rec-cntvct-t1+      #x3C)
(defconstant +rec-srv-served+     #x40) ; Core 0: served client count (expect 3)
(defconstant +rec-magic+          #x44)
(defconstant +rec-srv-bad-sfci+   #x48) ; Core 0: bad SFCI count (expect 0)
(defconstant +rec-srv-final-res+  #x4C) ; Core 0: final no_wait ReplyAndReceive res (expect 0)
(defconstant +rec-srv-moved-prb+  #x50) ; Core 0: post-MoveHandle SignalEvent probe (expect #xE401)
(defconstant +rec-srv-last-evt+   #x54) ; Core 0: last created srv_evt handle
(defconstant +rec-acc-h0+         #x58) ; Core 0: accepted server session 0
(defconstant +rec-acc-h1+         #x5C) ; Core 0: accepted server session 1
(defconstant +rec-acc-h2+         #x60) ; Core 0: accepted server session 2
(defconstant +rec-cv-woke+        #x64) ; all cores: Stage 3 condvar barrier completed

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
(defun a64-wfi ()                 #xD503207F)
(defun a64-sev ()                 #xD503209F)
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
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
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
(defvar *s290-emit-pc* 0)
(defun emit-at (addr) (setq *s290-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s290-emit-pc* insn)
  (incf *s290-emit-pc* 4))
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
  (let ((loop *s290-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s290-emit-pc*) -2)))))
(defun emit-lock-acquire (addr-reg val-reg status-reg)
  (let ((loop *s290-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-cbnz-w val-reg (ash (- loop *s290-emit-pc*) -2)))
    (emit-imm32 val-reg 1)
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s290-emit-pc*) -2)))))
(defun emit-delay (iters)
  (emit-imm32 12 iters)
  (let ((loop *s290-emit-pc*))
    (emit (a64-sub-w-imm 12 12 1))
    (emit (a64-cbnz-w 12 (ash (- loop *s290-emit-pc*) -2)))))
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

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + SGI #3 + release Cores 1..3 -> NS EL2h)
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
  (let ((b-sec *s290-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s290-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #3 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = SGI #3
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

;; Stage 3: 4-Core EL0t (no MPIDR_EL1 read in EL0t!)
;; On entry from EL1: X0 = core_id, SP_EL0 = +sp0-base+ + core_id * #x2000
;; Preserves: X19=core_id, X20=+shared+, X21=&res[core_id], X22=TPIDRRO_EL0, X23=handle
;; Does NOT use X24..X28 (reserved for IRQ handler)!
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]
  (emit (a64-mrs 3 3 13 0 3 22))                        ; X22 = TPIDRRO_EL0

  ;; All 4 cores verify monotonic CNTVCT_EL0 tick progression (CNTKCTL_EL1.EL0VCTEN=1)
  (emit (a64-mrs 3 3 14 0 2 10))                        ; X10 = CNTVCT_EL0 (t0)
  (emit (a64-strw 10 21 +rec-cntvct-t0+))
  (emit-delay 60)
  (emit (a64-mrs 3 3 14 0 2 11))                        ; X11 = CNTVCT_EL0 (t1)
  (emit (a64-strw 11 21 +rec-cntvct-t1+))
  (emit (a64-cmp-x 11 10))
  (let ((b-not-mono *s290-emit-pc*)) (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-cntvct-mono+))
    (patch32 b-not-mono (a64-b-ls (ash (- *s290-emit-pc* b-not-mono) -2))))

  ;; Core 0 runs EL0t AcceptSession (SVC #0x41) + ReplyAndReceive (SVC #0x43) server;
  ;; Cores 1..3 run Connect/SendSync (A-buffer)/WaitSynchronization(MoveHandle)/Close/PostClose.
  (emit (a64-cbz-w 19 0))
  (let ((b-core0 (- *s290-emit-pc* 4)))
    ;; --- Cores 1..3 (EL0t Clients) ---
    ;; 1) ConnectToNamedPort("bad") -> expect ResultNotFound (#xE401)
    (emit-imm32 0 +port-bad+)
    (emit (a64-svc +svc-connect-port+))
    (emit (a64-strw 0 21 +rec-bad-res+))

    ;; 2) ConnectToNamedPort("obj:") -> expect X0=0, X1=cli_hdl (#x00010001..#x00010003)
    (emit-imm32 0 +port-obj+)
    (emit (a64-svc +svc-connect-port+))
    (emit (a64-strw 0 21 +rec-conn-res+))
    (emit (a64-strw 1 21 +rec-handle+))
    (emit (a64-add-x-imm 23 1 0))                       ; X23 = cli_hdl

    ;; 3) Write 4-word payload into EL0t data buffer at TPIDRRO_EL0 + #x80
    (emit-imm32 9 #x11110000)
    (emit (a64-orr-x 9 9 19))
    (emit (a64-strw 9 22 (+ +tls-data-off+ 0)))
    (emit-imm32 9 #x22220000)
    (emit (a64-lsl-x-imm 10 19 4))
    (emit (a64-orr-x 9 9 10))
    (emit (a64-strw 9 22 (+ +tls-data-off+ 4)))
    (emit-imm32 9 #x33330000)
    (emit (a64-lsl-x-imm 10 19 8))
    (emit (a64-orr-x 9 9 10))
    (emit (a64-strw 9 22 (+ +tls-data-off+ 8)))
    (emit-imm32 9 #x44440000)
    (emit (a64-lsl-x-imm 10 19 12))
    (emit (a64-orr-x 9 9 10))
    (emit (a64-strw 9 22 (+ +tls-data-off+ 12)))

    ;; Write "SFCI" IPC buffer descriptor into TLS
    (emit-imm32 9 +sfci-magic+)
    (emit (a64-strw 9 22 +tls-magic+))
    (emit-imm32 9 #x200)
    (emit (a64-orr-x 9 9 19))
    (emit (a64-strw 9 22 +tls-cmd-res+))
    (emit (a64-add-x-imm 9 22 +tls-data-off+))          ; A-buffer VA
    (emit (a64-strw 9 22 +tls-buf-va+))
    (emit-imm32 9 +buf-len-bytes+)                      ; A-buffer len = 16
    (emit (a64-strw 9 22 +tls-buf-len+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 22 +tls-move-hdl+))
    (emit (a64-strw 9 22 +tls-checksum+))
    (emit (a64-dsb-ish))

    (emit (a64-add-x-imm 0 23 0))                       ; X0 = cli_hdl
    (emit (a64-svc +svc-send-sync+))
    (emit (a64-strw 0 21 +rec-sync-res+))

    ;; Read Core 0's CMIF/"SFCO" reply + translated MoveHandle Event from TLS
    (emit (a64-ldrw 9 22 +tls-magic+))
    (emit (a64-strw 9 21 +rec-sfco-magic+))
    (emit (a64-ldrw 9 22 +tls-cmd-res+))
    (emit (a64-strw 9 21 +rec-sfco-res+))
    (emit (a64-ldrw 9 22 +tls-checksum+))
    (emit (a64-strw 9 21 +rec-sfco-chk+))
    (emit (a64-ldrw 10 22 +tls-move-hdl+))              ; W10 = cli_evt
    (emit (a64-strw 10 21 +rec-cli-evt+))

    ;; 4) WaitSynchronization(cli_evt) -> expect immediate signaled return 0
    (emit (a64-add-x-imm 0 10 0))
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-wait-res+))

    ;; 5) CloseHandle(cli_evt) and CloseHandle(cli_hdl) -> expect 0 each
    (emit (a64-ldrw 0 21 +rec-cli-evt+))
    (emit (a64-svc +svc-close-handle+))
    (emit (a64-strw 0 21 +rec-close-evt-res+))
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-close-handle+))
    (emit (a64-strw 0 21 +rec-close-sess-res+))

    ;; 6) Post-close SendSyncRequest(cli_hdl) -> expect ResultInvalidHandle (#xE401)
    (emit (a64-add-x-imm 0 23 0))
    (emit (a64-svc +svc-send-sync+))
    (emit (a64-strw 0 21 +rec-postclose-res+))

    ;; Stage 3 (Cores 1..3): Condvar WaitProcessWideKeyAtomic barrier (SVC #0x1A/#0x1C/#0x1B)
    (emit (a64-add-x-imm 23 19 1))                      ; X23 = self_tag (core_id + 1)
    (emit-imm32 0 (+ +shared+ +mb-cv-mutex+))
    (emit (a64-add-x-imm 1 23 0))
    (emit (a64-svc +svc-arb-lock+))
    (let ((cv-wait-loop *s290-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-cv-ready+))
      (emit (a64-cbnz-w 9 0))
      (let ((b-cv-ready (- *s290-emit-pc* 4)))
        (emit-imm32 0 (+ +shared+ +mb-cv-mutex+))
        (emit-imm32 1 (+ +shared+ +mb-cv-cond+))
        (emit (a64-add-x-imm 2 23 0))
        (emit (a64-svc +svc-wait-pwk+))
        (emit (a64-b (ash (- cv-wait-loop *s290-emit-pc*) -2)))
        (patch32 b-cv-ready (a64-cbnz-w 9 (ash (- *s290-emit-pc* b-cv-ready) -2)))))
    (emit-imm32 11 (+ +shared+ +mb-cv-woke-cnt+))
    (emit-atomic-inc 11 12 13)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +rec-cv-woke+))
    (emit-imm32 0 (+ +shared+ +mb-cv-mutex+))
    (emit (a64-svc +svc-arb-unlk+))
    (let ((b-exit-client *s290-emit-pc*)) (emit 0)

      ;; --- Core 0 (EL0t Horizon Userland Server: AcceptSession + ReplyAndReceive) ---
      (patch32 b-core0 (a64-cbz-w 19 (ash (- *s290-emit-pc* b-core0) -2)))
      ;; 1) Accept 3 incoming client sessions via SVC #0x41 AcceptSession
      (emit-imm32 0 +port-obj+)
      (emit (a64-svc +svc-accept-sess+))
      (emit (a64-strw 1 21 +rec-acc-h0+))
      (emit-imm32 0 +port-obj+)
      (emit (a64-svc +svc-accept-sess+))
      (emit (a64-strw 1 21 +rec-acc-h1+))
      (emit-imm32 0 +port-obj+)
      (emit (a64-svc +svc-accept-sess+))
      (emit (a64-strw 1 21 +rec-acc-h2+))

      ;; 2) Serve 3 IPC requests via SVC #0x43 ReplyAndReceive
      (emit-imm32 23 0)                                 ; X23 = reply_target_handle (0 initially)
      (let ((srv-loop *s290-emit-pc*))
        (emit (a64-add-x-imm 0 23 0))                   ; X0 = reply_target_handle
        (emit-imm32 1 0)                                ; X1 = no_wait (0)
        (emit (a64-svc +svc-reply-and-rcv+))
        (emit (a64-add-x-imm 23 1 0))                   ; X23 = srv_hdl
        (emit (a64-strw 1 21 +rec-handle+))
        ;; Verify "SFCI" magic and buffer len == 16
        (emit (a64-ldrw 9 22 +tls-magic+))
        (emit-imm32 11 +sfci-magic+)
        (emit (a64-cmp-w 9 11))
        (let ((b-sfci-ok *s290-emit-pc*)) (emit 0)
          (emit (a64-ldrw 12 21 +rec-srv-bad-sfci+))
          (emit (a64-add-w-imm 12 12 1))
          (emit (a64-strw 12 21 +rec-srv-bad-sfci+))
          (patch32 b-sfci-ok (a64-b-eq (ash (- *s290-emit-pc* b-sfci-ok) -2))))
        ;; Read 4 copied words from Core 0 receive buffer (X22 + #x80), compute checksum
        (emit (a64-ldrw 9  22 (+ +tls-data-off+ 0)))
        (emit (a64-ldrw 10 22 (+ +tls-data-off+ 4)))
        (emit (a64-eor-w 9 9 10))                       ; w0 ^ w1
        (emit (a64-ldrw 10 22 (+ +tls-data-off+ 8)))
        (emit (a64-add-w 9 9 10))                       ; (w0 ^ w1) + w2
        (emit (a64-ldrw 10 22 (+ +tls-data-off+ 12)))
        (emit (a64-eor-w 9 9 10))                       ; ((w0 ^ w1) + w2) ^ w3
        (emit (a64-strw 9 22 +tls-checksum+))           ; save checksum in own TLS

        ;; CreateEvent (SVC #0x17) -> X1 = srv_evt, SignalEvent (SVC #0x19)
        (emit (a64-svc +svc-create-event+))
        (emit (a64-strw 1 21 +rec-srv-last-evt+))
        (emit (a64-strw 1 22 +tls-move-hdl+))           ; place srv_evt in MoveHandle slot
        (emit (a64-add-x-imm 0 1 0))
        (emit (a64-svc +svc-signal-event+))

        ;; Write "SFCO" header to own TLS
        (emit-imm32 11 +sfco-magic+)
        (emit (a64-strw 11 22 +tls-magic+))
        (emit-imm32 11 0)
        (emit (a64-strw 11 22 +tls-cmd-res+))
        (emit (a64-dsb-ish))

        ;; Increment served_cnt at [X21, +rec-srv-served+]
        (emit (a64-ldrw 12 21 +rec-srv-served+))
        (emit (a64-add-w-imm 12 12 1))
        (emit (a64-strw 12 21 +rec-srv-served+))
        (emit (a64-cmp-w-imm 12 3))
        (emit (a64-b-lo (ash (- srv-loop *s290-emit-pc*) -2))))

      ;; Final SVC #0x43 with no_wait=1 to deliver the 3rd reply + MoveHandle
      (emit (a64-add-x-imm 0 23 0))
      (emit-imm32 1 1)                                  ; no_wait = 1
      (emit (a64-svc +svc-reply-and-rcv+))
      (emit (a64-strw 0 21 +rec-srv-final-res+))

      ;; Probe moved-away server Event handle -> expect #xE401 (ownership removed!)
      (emit (a64-ldrw 0 21 +rec-srv-last-evt+))
      (emit (a64-svc +svc-signal-event+))
      (emit (a64-strw 0 21 +rec-srv-moved-prb+))

      ;; Stage 3 (Core 0): wait until all 3 clients enter SVC #0x1C, then broadcast SVC #0x1D
      (let ((wait-3 *s290-emit-pc*))
        (emit (a64-ldrw 9 20 +mb-cv-wait-cnt+))
        (emit (a64-cmp-w-imm 9 3))
        (emit (a64-b-ne (ash (- wait-3 *s290-emit-pc*) -2))))
      (emit-imm32 0 (+ +shared+ +mb-cv-mutex+))
      (emit-imm32 1 1)                                  ; self_tag = 1
      (emit (a64-svc +svc-arb-lock+))
      (emit-imm32 9 1)
      (emit (a64-strw 9 20 +mb-cv-ready+))
      (emit (a64-dsb-ish))
      (emit-imm32 0 (+ +shared+ +mb-cv-cond+))
      (emit-imm32 1 3)                                  ; broadcast to 3 waiters
      (emit (a64-svc +svc-sig-pwk+))
      (emit-imm32 0 (+ +shared+ +mb-cv-mutex+))
      (emit (a64-svc +svc-arb-unlk+))
      (emit-imm32 9 1)
      (emit (a64-strw 9 21 +rec-cv-woke+))
      (patch32 b-exit-client (a64-b (ash (- *s290-emit-pc* b-exit-client) -2)))))

  ;; Write record magic & core_id, exit via SVC #0x07
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + Named-Port Registry + Accept Queue +
;;           Session/Event Tables + A-Buffer Copy + MoveHandle + SGI #3 IRQ)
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

  ;; NS GICv2 per-core interface + SGI #3 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r0+)
  (emit (a64-strw 9 8 #x400))                           ; GICD_IPRIORITYR0: SGI #3 = #x20
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #5 = #x20

  ;; Per-core TPIDRRO_EL0 & SP_EL0
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))

  ;; Core 0 registers "obj:" and initializes handle bases in +kdata+, signals Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-client *s290-emit-pc*)) (emit 0)
    (emit-imm32 9 +kdata+)
    (emit-imm32 10 +port-obj+)
    (emit (a64-strw 10 9 +k-port-name+))
    (emit-imm32 10 1)
    (emit (a64-strw 10 9 +k-port-valid+))
    (emit-imm32 10 +cli-sess-base+)
    (emit (a64-strw 10 9 +k-next-cli-hdl+))
    (emit-imm32 10 +srv-evt-base+)
    (emit (a64-strw 10 9 +k-next-srv-evt+))
    (emit-imm32 10 +cli-evt-base+)
    (emit (a64-strw 10 9 +k-next-cli-evt+))
    (emit (a64-dsb-ish))
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-port-ready+))             ; signal Cores 1..3
    (emit (a64-dsb-ish))
    (let ((b-to-el0 *s290-emit-pc*)) (emit 0)
      ;; Cores 1..3 wait for Core 0 to finish registering "obj:"
      (patch32 b-client (a64-b-ne (ash (- *s290-emit-pc* b-client) -2)))
      (let ((wait-port *s290-emit-pc*))
        (emit (a64-ldrw 9 20 +mb-port-ready+))
        (emit (a64-cbz-w 9 (ash (- wait-port *s290-emit-pc*) -2))))
      (patch32 b-to-el0 (a64-b (ash (- *s290-emit-pc* b-to-el0) -2)))))

  ;; Drop EL1h -> EL0t with X0 = core_id
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t, DAIF unmasked
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))
  (emit (a64-add-x-imm 0 19 0))                         ; X0 = core_id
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
  ;; Uses X24..X28 ONLY so EL0t / EL1 SVC registers are untouched!
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-spx+)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID
  (emit (a64-cmp-w-imm 28 +sgi-ipc+))
  (let ((b-not-sgi3 *s290-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi3-last-iar+))
    (emit (a64-ldrw 28 25 +mb-sgi3-cnt+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 25 +mb-sgi3-cnt+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not-sgi3 (a64-b-ne (ash (- *s290-emit-pc* b-not-sgi3) -2))))

  (emit (a64-cmp-w-imm 28 +sgi-cv+))
  (let ((b-not-sgi5 *s290-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi5-last-iar+))
    (emit (a64-ldrw 28 25 +mb-sgi5-cnt+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 25 +mb-sgi5-cnt+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not-sgi5 (a64-b-ne (ash (- *s290-emit-pc* b-not-sgi5) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s290-emit-pc*)) (emit 0)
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
  (let ((b-unexp *s290-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x1F: ConnectToNamedPort(name_u32 = W0) -> X0=res, X1=cli_hdl
    (emit (a64-cmp-w-imm 15 +svc-connect-port+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-conn-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-port-valid+))
      (emit (a64-cbz-w 12 0))
      (let ((b-inv1 (- *s290-emit-pc* 4)))
        (emit (a64-ldrw 12 10 +k-port-name+))
        (emit (a64-cmp-w 0 12))
        (let ((b-inv2 *s290-emit-pc*)) (emit 0)
          ;; Match! Allocate paired cli_hdl (#x00010001..3) and srv_hdl (#x00020001..3)
          (emit-imm32 11 (+ +kdata+ +k-next-cli-hdl+))
          (emit-atomic-inc 11 12 13)                    ; W12 = cli_hdl
          (emit (a64-and-w-3 13 12))                    ; slot = 1..3
          (emit-imm32 14 +srv-sess-base+)
          (emit (a64-orr-x 16 14 13))                   ; W16 = srv_hdl
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))             ; &sess[slot]
          (emit (a64-strw 12 10 #x00))                  ; sess.cli_hdl
          (emit (a64-strw 16 10 #x04))                  ; sess.srv_hdl
          (emit (a64-mrs 3 0 0 0 5 14))
          (emit (a64-and-w-3 14 14))
          (emit (a64-strw 14 10 #x08))                  ; sess.owner = core_id
          (emit-imm32 14 1)
          (emit (a64-strw 14 10 #x0C))                  ; sess.open = 1
          ;; Enqueue srv_hdl into accept queue under lock
          (emit-imm32 11 (+ +shared+ +mb-accept-lock+))
          (emit-lock-acquire 11 14 13)
          (emit-imm32 10 +shared+)
          (emit (a64-ldrw 14 10 +mb-accept-head+))
          (emit (a64-add-x-imm 13 10 +mb-accept-buf+))
          (emit (a64-add-x-lsl 13 13 14 2))
          (emit (a64-strw 16 13 0))                     ; accept_buf[head] = srv_hdl
          (emit (a64-add-w-imm 14 14 1))
          (emit (a64-strw 14 10 +mb-accept-head+))
          (emit (a64-dsb-ish))
          (emit-imm32 14 0)
          (emit (a64-strw 14 11 0))                     ; release accept lock
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-add-x-imm 1 12 0))                 ; X1 = cli_hdl
          (emit (a64-eret))
          ;; Not found -> #xE401
          (patch32 b-inv1 (a64-cbz-w 12 (ash (- *s290-emit-pc* b-inv1) -2)))
          (patch32 b-inv2 (a64-b-ne (ash (- *s290-emit-pc* b-inv2) -2)))
          (emit-imm32 0 +res-not-found+)
          (emit-imm32 1 0)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x41: AcceptSession(port_name = W0) -> X0=res, X1=srv_hdl
    (emit (a64-cmp-w-imm 15 +svc-accept-sess+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 10 +shared+)
      (let ((wait-acc *s290-emit-pc*))
        (emit (a64-ldrw 12 10 +mb-accept-head+))
        (emit (a64-ldrw 13 10 +mb-accept-tail+))
        (emit (a64-cmp-w 13 12))
        (let ((b-have *s290-emit-pc*)) (emit 0)
          (emit (a64-b (ash (- wait-acc *s290-emit-pc*) -2)))
          (patch32 b-have (a64-b-lo (ash (- *s290-emit-pc* b-have) -2)))))
      (emit (a64-ldrw 13 10 +mb-accept-tail+))
      (emit (a64-add-x-imm 14 10 +mb-accept-buf+))
      (emit (a64-add-x-lsl 14 14 13 2))
      (emit (a64-ldrw 1 14 0))                          ; W1 = srv_hdl
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 10 +mb-accept-tail+))
      (emit-imm32 11 (+ +shared+ +mb-accept-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x17: CreateEvent() -> X0=res, X1=srv_evt (#x00030001..#x00030003)
    (emit (a64-cmp-w-imm 15 +svc-create-event+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +kdata+ +k-next-srv-evt+))
      (emit-atomic-inc 11 12 13)                        ; W12 = srv_evt
      (emit (a64-and-w-3 13 12))                        ; slot 1..3
      (emit-imm32 10 (+ +kdata+ +k-srv-evt-tbl+))
      (emit (a64-add-x-lsl 10 10 13 4))
      (emit (a64-strw 12 10 #x00))                      ; evt.handle
      (emit-imm32 14 0)
      (emit (a64-strw 14 10 #x04))                      ; evt.owner = 0 (Core 0)
      (emit-imm32 14 1)
      (emit (a64-strw 14 10 #x08))                      ; evt.open = 1
      (emit-imm32 14 0)
      (emit (a64-strw 14 10 #x0C))                      ; evt.signaled = 0
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-add-x-imm 1 12 0))                     ; X1 = srv_evt
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x19: SignalEvent(srv_evt = W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-signal-event+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 12 (+ +srv-evt-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s290-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +srv-evt-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s290-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-srv-evt-tbl+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s290-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))                ; evt.open (0 after MoveHandle!)
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s290-emit-pc* 4)))
              (emit-imm32 12 1)
              (emit (a64-strw 12 10 #x0C))              ; evt.signaled = 1
              (emit (a64-dsb-ish))
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (patch32 b-bad1 (a64-b-lo (ash (- *s290-emit-pc* b-bad1) -2)))
              (patch32 b-bad2 (a64-b-hi (ash (- *s290-emit-pc* b-bad2) -2)))
              (patch32 b-bad3 (a64-b-ne (ash (- *s290-emit-pc* b-bad3) -2)))
              (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s290-emit-pc* b-bad4) -2)))
              (emit-imm32 0 +res-inv-hdl+)
              (emit (a64-eret))))))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(cli_evt = W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-wait-sync-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 (+ +cli-evt-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s290-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +cli-evt-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s290-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-cli-evt-tbl+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s290-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x08))                ; open
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s290-emit-pc* 4)))
              (emit (a64-ldrw 12 10 #x0C))              ; signaled
              (emit (a64-cbz-w 12 0))
              (let ((b-bad5 (- *s290-emit-pc* 4)))
                (emit-imm32 0 +res-ok+)
                (emit (a64-eret))
                (patch32 b-bad1 (a64-b-lo (ash (- *s290-emit-pc* b-bad1) -2)))
                (patch32 b-bad2 (a64-b-hi (ash (- *s290-emit-pc* b-bad2) -2)))
                (patch32 b-bad3 (a64-b-ne (ash (- *s290-emit-pc* b-bad3) -2)))
                (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s290-emit-pc* b-bad4) -2)))
                (patch32 b-bad5 (a64-cbz-w 12 (ash (- *s290-emit-pc* b-bad5) -2)))
                (emit-imm32 0 +res-inv-hdl+)
                (emit (a64-eret)))))))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x21: SendSyncRequest(cli_hdl = W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-send-sync+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-sync-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 (+ +cli-sess-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s290-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +cli-sess-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s290-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))                  ; sess.cli_hdl
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s290-emit-pc*)) (emit 0)
            (emit (a64-ldrw 12 10 #x0C))                ; sess.open
            (emit (a64-cbz-w 12 0))
            (let ((b-bad4 (- *s290-emit-pc* 4)))
              (emit (a64-ldrw 16 10 #x04))              ; W16 = sess.srv_hdl
              (emit (a64-mrs 3 0 0 0 5 14))
              (emit (a64-and-w-3 14 14))                ; W14 = core_id
              ;; Validate client A-buffer len == 16 and VA inside +tls-base+ page
              (emit-imm32 11 +tls-base+)
              (emit (a64-add-x-lsl 12 11 14 9))         ; X12 = client TLS
              (emit (a64-ldrw 13 12 +tls-buf-len+))
              (emit (a64-cmp-w-imm 13 +buf-len-bytes+))
              (let ((b-bad5 *s290-emit-pc*)) (emit 0)
                (emit (a64-ldrw 13 12 +tls-buf-va+))
                (emit (a64-cmp-w 13 11))
                (let ((b-bad6 *s290-emit-pc*)) (emit 0)
                  (emit-imm32 11 (+ +tls-base+ #x800))
                  (emit (a64-cmp-w 13 11))
                  (let ((b-bad7 *s290-emit-pc*)) (emit 0)
                    ;; Enqueue (core_id, srv_hdl) under ring lock & fire SGI #3
                    (emit-imm32 11 (+ +shared+ +mb-ring-lock+))
                    (emit-lock-acquire 11 12 13)
                    (emit-imm32 10 +shared+)
                    (emit (a64-ldrw 12 10 +mb-ring-head+))
                    (emit (a64-add-x-imm 13 10 +mb-ring-buf+))
                    (emit (a64-add-x-lsl 13 13 12 2))
                    (emit (a64-strw 14 13 0))           ; ring_buf[head] = core_id
                    (emit (a64-add-x-imm 13 10 +mb-ring-hdl+))
                    (emit (a64-add-x-lsl 13 13 12 2))
                    (emit (a64-strw 16 13 0))           ; ring_hdl[head] = srv_hdl
                    (emit (a64-add-w-imm 12 12 1))
                    (emit (a64-strw 12 10 +mb-ring-head+))
                    (emit (a64-dsb-ish))
                    (emit-imm32 12 0)
                    (emit (a64-strw 12 11 0))           ; release lock
                    (emit (a64-dsb-ish))
                    ;; Fire GICv2 SGI #3 to Core 0
                    (emit-imm32 11 +gicd+)
                    (emit-imm32 12 +sgir-core0-3+)
                    (emit (a64-strw 12 11 #xF00))
                    (emit (a64-dsb-ish))
                    ;; Wait for reply_ready[core_id] == 1
                    (emit (a64-add-x-lsl 13 10 14 2))
                    (let ((wait-rep *s290-emit-pc*))
                      (emit (a64-ldrw 12 13 +mb-reply-ready+))
                      (emit (a64-cbz-w 12 (ash (- wait-rep *s290-emit-pc*) -2))))
                    (emit (a64-dsb-ish))
                    (emit-imm32 0 +res-ok+)
                    (emit (a64-eret))
                    ;; Invalid handle / buffer -> #xE401
                    (patch32 b-bad1 (a64-b-lo (ash (- *s290-emit-pc* b-bad1) -2)))
                    (patch32 b-bad2 (a64-b-hi (ash (- *s290-emit-pc* b-bad2) -2)))
                    (patch32 b-bad3 (a64-b-ne (ash (- *s290-emit-pc* b-bad3) -2)))
                    (patch32 b-bad4 (a64-cbz-w 12 (ash (- *s290-emit-pc* b-bad4) -2)))
                    (patch32 b-bad5 (a64-b-ne (ash (- *s290-emit-pc* b-bad5) -2)))
                    (patch32 b-bad6 (a64-b-lo (ash (- *s290-emit-pc* b-bad6) -2)))
                    (patch32 b-bad7 (a64-b-hi (ash (- *s290-emit-pc* b-bad7) -2)))
                    (emit-imm32 0 +res-inv-hdl+)
                    (emit (a64-eret)))))))))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x43: ReplyAndReceive(reply_target_srv_hdl = W0, no_wait = W1)
    ;; Preserves W1 across reply stage!
    (emit (a64-cmp-w-imm 15 +svc-reply-and-rcv+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-rr-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; 1) Reply stage: if W0 != 0, translate MoveHandle and copy reply -> client TLS
      (emit (a64-cbz-w 0 0))
      (let ((b-no-reply (- *s290-emit-pc* 4)))
        (emit-imm32 12 (+ +srv-sess-base+ 1))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad1 *s290-emit-pc*)) (emit 0)
          (emit-imm32 12 (+ +srv-sess-base+ 3))
          (emit (a64-cmp-w 0 12))
          (let ((b-bad2 *s290-emit-pc*)) (emit 0)
            (emit (a64-and-w-3 13 0))
            (emit-imm32 10 (+ +kdata+ +k-sess-table+))
            (emit (a64-add-x-lsl 10 10 13 4))
            (emit (a64-ldrw 12 10 #x04))                ; sess.srv_hdl
            (emit (a64-cmp-w 12 0))
            (let ((b-bad3 *s290-emit-pc*)) (emit 0)
              (emit (a64-ldrw 14 10 #x08))              ; W14 = sess.owner (client core_id)
              ;; Read srv_evt from Core 0 TLS MoveHandle slot & perform MoveHandle!
              (emit-imm32 11 +tls-base+)                ; X11 = Core 0 TLS
              (emit (a64-ldrw 16 11 +tls-move-hdl+))    ; W16 = srv_evt
              (emit (a64-and-w-3 13 16))                ; eslot 1..3
              (emit-imm32 10 (+ +kdata+ +k-srv-evt-tbl+))
              (emit (a64-add-x-lsl 10 10 13 4))
              (emit-imm32 12 0)
              (emit (a64-strw 12 10 #x08))              ; remove from Core 0: srv_evt.open = 0
              (emit (a64-ldrw 17 10 #x0C))              ; W17 = signaled bit
              ;; Allocate fresh client-owned Event handle (#x00040001..3)
              (emit-imm32 10 (+ +kdata+ +k-next-cli-evt+))
              (emit-atomic-inc 10 16 12)                ; W16 = cli_evt
              (emit (a64-and-w-3 13 16))
              (emit-imm32 10 (+ +kdata+ +k-cli-evt-tbl+))
              (emit (a64-add-x-lsl 10 10 13 4))
              (emit (a64-strw 16 10 #x00))              ; cli_evt.handle
              (emit (a64-strw 14 10 #x04))              ; cli_evt.owner = client core_id
              (emit-imm32 12 1)
              (emit (a64-strw 12 10 #x08))              ; cli_evt.open = 1
              (emit (a64-strw 17 10 #x0C))              ; cli_evt.signaled = copied bit
              (emit-imm32 10 (+ +shared+ +mb-move-handle-cnt+))
              (emit-atomic-inc 10 12 13)
              ;; Copy "SFCO" reply + translated cli_evt -> client TLS
              (emit (a64-add-x-lsl 12 11 14 9))         ; X12 = client TLS
              (emit (a64-ldrw 13 11 +tls-magic+))
              (emit (a64-strw 13 12 +tls-magic+))
              (emit (a64-ldrw 13 11 +tls-cmd-res+))
              (emit (a64-strw 13 12 +tls-cmd-res+))
              (emit (a64-strw 16 12 +tls-move-hdl+))    ; translated cli_evt!
              (emit (a64-ldrw 13 11 +tls-checksum+))
              (emit (a64-strw 13 12 +tls-checksum+))
              (emit-imm32 10 +shared+)
              (emit (a64-add-x-lsl 15 10 14 2))
              (emit (a64-strw 13 15 +mb-srv-reply+))
              (emit (a64-dsb-ish))
              (emit-imm32 13 1)
              (emit (a64-strw 13 15 +mb-reply-ready+))  ; wake waiting client
              (emit (a64-ldrw 13 10 +mb-ipc-processed+))
              (emit (a64-add-w-imm 13 13 1))
              (emit (a64-strw 13 10 +mb-ipc-processed+))
              (emit (a64-dsb-ish))
              (let ((b-after-reply *s290-emit-pc*)) (emit 0)
                (patch32 b-bad1 (a64-b-lo (ash (- *s290-emit-pc* b-bad1) -2)))
                (patch32 b-bad2 (a64-b-hi (ash (- *s290-emit-pc* b-bad2) -2)))
                (patch32 b-bad3 (a64-b-ne (ash (- *s290-emit-pc* b-bad3) -2)))
                (emit-imm32 0 +res-inv-hdl+)
                (emit-imm32 1 0)
                (emit (a64-eret))
                (patch32 b-after-reply (a64-b (ash (- *s290-emit-pc* b-after-reply) -2)))))))
        (patch32 b-no-reply (a64-cbz-w 0 (ash (- *s290-emit-pc* b-no-reply) -2))))

      ;; 2) If no_wait != 0, return X0=0, X1=0 immediately
      (emit (a64-cbz-w 1 0))
      (let ((b-do-rcv (- *s290-emit-pc* 4)))
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 0)
        (emit (a64-eret))
        (patch32 b-do-rcv (a64-cbz-w 1 (ash (- *s290-emit-pc* b-do-rcv) -2))))

      ;; 3) Receive stage: save ELR_EL1/SPSR_EL1 around DAIFClr #2 / WFI
      (emit-imm32 10 +shared+)
      (emit (a64-mrs 3 0 4 0 1 17))                     ; save ELR_EL1
      (emit (a64-mrs 3 0 4 0 0 18))                     ; save SPSR_EL1
      (emit (a64-daifclr-irq))
      (let ((wait-req *s290-emit-pc*))
        (emit (a64-ldrw 12 10 +mb-ring-head+))
        (emit (a64-ldrw 13 10 +mb-ring-tail+))
        (emit (a64-cmp-w 13 12))
        (let ((b-have-req *s290-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait-req *s290-emit-pc*) -2)))
          (patch32 b-have-req (a64-b-lo (ash (- *s290-emit-pc* b-have-req) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))                     ; restore ELR_EL1
      (emit (a64-msr 3 0 4 0 0 18))                     ; restore SPSR_EL1

      ;; Pop (req_core, srv_hdl), copy client TLS header + 4-word A-buffer -> Core 0
      (emit (a64-ldrw 13 10 +mb-ring-tail+))
      (emit (a64-add-x-imm 14 10 +mb-ring-buf+))
      (emit (a64-add-x-lsl 14 14 13 2))
      (emit (a64-ldrw 14 14 0))                         ; W14 = req_core (1..3)
      (emit (a64-add-x-imm 15 10 +mb-ring-hdl+))
      (emit (a64-add-x-lsl 15 15 13 2))
      (emit (a64-ldrw 1 15 0))                          ; W1 = srv_hdl
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 10 +mb-ring-tail+))
      (emit-imm32 11 +tls-base+)                        ; X11 = Core 0 TLS
      (emit (a64-add-x-lsl 12 11 14 9))                 ; X12 = client TLS
      (emit (a64-ldrw 13 12 +tls-magic+))
      (emit (a64-strw 13 11 +tls-magic+))
      (emit (a64-ldrw 13 12 +tls-cmd-res+))
      (emit (a64-strw 13 11 +tls-cmd-res+))
      (emit (a64-add-x-lsl 15 10 14 2))
      (emit (a64-strw 13 15 +mb-srv-cmd+))
      (emit (a64-ldrw 13 12 +tls-buf-len+))
      (emit (a64-strw 13 11 +tls-buf-len+))
      ;; Copy 4-word A-buffer payload from client's buf_va -> Core 0's receive buf
      (emit (a64-ldrw 16 12 +tls-buf-va+))              ; X16 = client buf_va
      (emit (a64-ldrw 13 16 0))  (emit (a64-strw 13 11 (+ +tls-data-off+ 0)))
      (emit (a64-ldrw 13 16 4))  (emit (a64-strw 13 11 (+ +tls-data-off+ 4)))
      (emit (a64-ldrw 13 16 8))  (emit (a64-strw 13 11 (+ +tls-data-off+ 8)))
      (emit (a64-ldrw 13 16 12)) (emit (a64-strw 13 11 (+ +tls-data-off+ 12)))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(handle = W0) — supports cli_hdl (#x10001..3) and cli_evt (#x40001..3)
    (emit (a64-cmp-w-imm 15 +svc-close-handle+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-svc-close-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Check client session handle range (#x00010001..#x00010003)
      (emit-imm32 12 (+ +cli-sess-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-try-evt1 *s290-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +cli-sess-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-try-evt2 *s290-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-sess-table+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad-sess *s290-emit-pc*)) (emit 0)
            (emit-imm32 12 0)
            (emit (a64-strw 12 10 #x0C))                ; sess.open = 0
            (emit (a64-dsb-ish))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-try-evt1 (a64-b-lo (ash (- *s290-emit-pc* b-try-evt1) -2)))
            (patch32 b-try-evt2 (a64-b-hi (ash (- *s290-emit-pc* b-try-evt2) -2)))
            (patch32 b-bad-sess (a64-b-ne (ash (- *s290-emit-pc* b-bad-sess) -2))))))
      ;; Check client Event handle range (#x00040001..#x00040003)
      (emit-imm32 12 (+ +cli-evt-base+ 1))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad1 *s290-emit-pc*)) (emit 0)
        (emit-imm32 12 (+ +cli-evt-base+ 3))
        (emit (a64-cmp-w 0 12))
        (let ((b-bad2 *s290-emit-pc*)) (emit 0)
          (emit (a64-and-w-3 13 0))
          (emit-imm32 10 (+ +kdata+ +k-cli-evt-tbl+))
          (emit (a64-add-x-lsl 10 10 13 4))
          (emit (a64-ldrw 12 10 #x00))
          (emit (a64-cmp-w 12 0))
          (let ((b-bad3 *s290-emit-pc*)) (emit 0)
            (emit-imm32 12 0)
            (emit (a64-strw 12 10 #x08))                ; cli_evt.open = 0
            (emit (a64-dsb-ish))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-bad1 (a64-b-lo (ash (- *s290-emit-pc* b-bad1) -2)))
            (patch32 b-bad2 (a64-b-hi (ash (- *s290-emit-pc* b-bad2) -2)))
            (patch32 b-bad3 (a64-b-ne (ash (- *s290-emit-pc* b-bad3) -2)))
            (emit-imm32 0 +res-inv-hdl+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x1A: ArbitrateLock(mutex_addr=X0, self_tag=X1)
    (emit (a64-cmp-w-imm 15 +svc-arb-lock+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-cv-lock-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 13 +waiter-bit+)
      (let ((lock-loop *s290-emit-pc*))
        (emit (a64-ldaxr-w 12 0))
        (emit (a64-cbz-w 12 0))
        (let ((b-try (- *s290-emit-pc* 4)))
          (emit (a64-tbnz 12 30 0))
          (let ((b-wfe (- *s290-emit-pc* 4)))
            (emit (a64-orr-w 12 12 13))
            (emit (a64-stlxr-w 14 12 0))
            (emit (a64-cbnz-w 14 (ash (- lock-loop *s290-emit-pc*) -2)))
            (patch32 b-wfe (a64-tbnz 12 30 (ash (- *s290-emit-pc* b-wfe) -2)))
            (emit (a64-dsb-ish))
            (emit (a64-wfe))
            (emit (a64-b (ash (- lock-loop *s290-emit-pc*) -2)))
            (patch32 b-try (a64-cbz-w 12 (ash (- *s290-emit-pc* b-try) -2)))
            (emit (a64-stlxr-w 14 1 0))
            (emit (a64-cbnz-w 14 (ash (- lock-loop *s290-emit-pc*) -2)))
            (emit (a64-dsb-ish))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x1B: ArbitrateUnlock(mutex_addr=X0)
    (emit (a64-cmp-w-imm 15 +svc-arb-unlk+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-cv-unlk-cnt+))
      (emit-atomic-inc 11 12 13)
      (let ((unlk-loop *s290-emit-pc*))
        (emit (a64-ldaxr-w 12 0))
        (emit (a64-stlxr-w 14 31 0))
        (emit (a64-cbnz-w 14 (ash (- unlk-loop *s290-emit-pc*) -2))))
      (emit (a64-dsb-ish))
      (emit (a64-sev))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x1C: WaitProcessWideKeyAtomic(mutex_addr=X0, cond_addr=X1, self_tag=X2)
    (emit (a64-cmp-w-imm 15 +svc-wait-pwk+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      ;; Increment waiter count while holding mutex so Core 0 sees all 3 waiters before broadcast
      (emit-imm32 11 (+ +shared+ +mb-cv-wait-cnt+))
      (emit-atomic-inc 11 12 13)
      ;; Save EL0t SVC caller ELR_EL1 / SPSR_EL1 across any EL1h IRQ during WFI
      (emit (a64-mrs 3 0 4 0 1 13))
      (emit (a64-mrs 3 0 4 0 0 14))
      ;; Snapshot cond_addr sequence number while still holding the mutex
      (emit (a64-ldrw 15 1 0))
      ;; Atomically release mutex_addr -> 0, DSB ISH, SEV
      (let ((rel-loop *s290-emit-pc*))
        (emit (a64-ldaxr-w 9 0))
        (emit (a64-stlxr-w 10 31 0))
        (emit (a64-cbnz-w 10 (ash (- rel-loop *s290-emit-pc*) -2))))
      (emit (a64-dsb-ish))
      (emit (a64-sev))
      ;; Wait in EL1h with IRQs unmasked until *cond_addr != seq0
      (emit (a64-daifclr-irq))
      (let ((wait-loop *s290-emit-pc*))
        (emit (a64-ldrw 9 1 0))
        (emit (a64-cmp-w 9 15))
        (let ((b-woke *s290-emit-pc*)) (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait-loop *s290-emit-pc*) -2)))
          (patch32 b-woke (a64-b-ne (ash (- *s290-emit-pc* b-woke) -2)))))
      ;; Mask IRQ and restore EL0t caller ELR_EL1 / SPSR_EL1
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 13))
      (emit (a64-msr 3 0 4 0 0 14))
      ;; Re-acquire mutex_addr with self_tag (W2) before returning to EL0t
      (emit-imm32 12 +waiter-bit+)
      (let ((reacq-loop *s290-emit-pc*))
        (emit (a64-ldaxr-w 9 0))
        (emit (a64-cbz-w 9 0))
        (let ((b-try (- *s290-emit-pc* 4)))
          (emit (a64-tbnz 9 30 0))
          (let ((b-wfe (- *s290-emit-pc* 4)))
            (emit (a64-orr-w 9 9 12))
            (emit (a64-stlxr-w 10 9 0))
            (emit (a64-cbnz-w 10 (ash (- reacq-loop *s290-emit-pc*) -2)))
            (patch32 b-wfe (a64-tbnz 9 30 (ash (- *s290-emit-pc* b-wfe) -2)))
            (emit (a64-dsb-ish))
            (emit (a64-wfe))
            (emit (a64-b (ash (- reacq-loop *s290-emit-pc*) -2)))
            (patch32 b-try (a64-cbz-w 9 (ash (- *s290-emit-pc* b-try) -2)))
            (emit (a64-stlxr-w 10 2 0))
            (emit (a64-cbnz-w 10 (ash (- reacq-loop *s290-emit-pc*) -2)))
            (emit (a64-dsb-ish))
            (emit-imm32 0 +res-ok+)
            (emit (a64-isb))
            (emit (a64-eret)))))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x1D: SignalProcessWideKey(cond_addr=X0, count=X1)
    (emit (a64-cmp-w-imm 15 +svc-sig-pwk+))
    (let ((b-next *s290-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-cv-sig-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-atomic-inc 0 12 13)
      (emit (a64-dsb-ish))
      (emit-imm32 11 +gicd+)
      (emit-imm32 12 +sgir-other-5+)
      (emit (a64-strw 12 11 #xF00))
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s290-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s290-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s290-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2900000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s290-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun expected-checksum (c)
  (let ((w0 (logior #x11110000 c))
        (w1 (logior #x22220000 (ash c 4)))
        (w2 (logior #x33330000 (ash c 8)))
        (w3 (logior #x44440000 (ash c 12))))
    (logand (logxor (logand (+ (logxor w0 w1) w2) #xFFFFFFFF) w3) #xFFFFFFFF)))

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
  (bpmp-run-frame 520000)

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

  (let ((ok t)
        (cli-handles nil)
        (cli-events nil))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-core-id+)) c)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-cntvct-mono+)) 1)
                  (/= (r32 (+ rb +rec-cv-woke+)) 1))
          (setq ok nil))
        (if (zerop c)
            (let ((a0 (r32 (+ rb +rec-acc-h0+)))
                  (a1 (r32 (+ rb +rec-acc-h1+)))
                  (a2 (r32 (+ rb +rec-acc-h2+))))
              (when (or (/= (r32 (+ rb +rec-srv-served+)) 3)
                        (/= (r32 (+ rb +rec-srv-bad-sfci+)) 0)
                        (/= (r32 (+ rb +rec-srv-final-res+)) +res-ok+)
                        (/= (r32 (+ rb +rec-srv-moved-prb+)) +res-inv-hdl+)
                        (< a0 (+ +srv-sess-base+ 1)) (> a0 (+ +srv-sess-base+ 3))
                        (< a1 (+ +srv-sess-base+ 1)) (> a1 (+ +srv-sess-base+ 3))
                        (< a2 (+ +srv-sess-base+ 1)) (> a2 (+ +srv-sess-base+ 3))
                        (= a0 a1) (= a0 a2) (= a1 a2))
                (setq ok nil)))
            (let ((h (r32 (+ rb +rec-handle+)))
                  (e (r32 (+ rb +rec-cli-evt+)))
                  (want-chk (expected-checksum c)))
              (when (or (/= (r32 (+ rb +rec-bad-res+)) +res-not-found+)
                        (/= (r32 (+ rb +rec-conn-res+)) +res-ok+)
                        (< h (+ +cli-sess-base+ 1)) (> h (+ +cli-sess-base+ 3))
                        (member h cli-handles)
                        (/= (r32 (+ rb +rec-sync-res+)) +res-ok+)
                        (/= (r32 (+ rb +rec-sfco-magic+)) +sfco-magic+)
                        (/= (r32 (+ rb +rec-sfco-res+)) +res-ok+)
                        (/= (r32 (+ rb +rec-sfco-chk+)) want-chk)
                        (< e (+ +cli-evt-base+ 1)) (> e (+ +cli-evt-base+ 3))
                        (member e cli-events)
                        (/= (r32 (+ rb +rec-wait-res+)) +res-ok+)
                        (/= (r32 (+ rb +rec-close-evt-res+)) +res-ok+)
                        (/= (r32 (+ rb +rec-close-sess-res+)) +res-ok+)
                        (/= (r32 (+ rb +rec-postclose-res+)) +res-inv-hdl+))
                (setq ok nil))
              (push h cli-handles)
              (push e cli-events)))))
    (check "EL0t srv: AcceptSession (SVC #0x41) + ReplyAndReceive (SVC #0x43) A-buffer + MoveHandle + WaitSynchronization (SVC #0x18)"
           (list ok
                 (r32 (+ +shared+ +mb-accept-cnt+))
                 (r32 (+ +shared+ +mb-move-handle-cnt+))
                 (r32 (+ +shared+ +mb-wait-sync-cnt+))
                 (r32 (+ +shared+ +mb-ipc-processed+))
                 (r32 (+ +shared+ +mb-ring-head+))
                 (r32 (+ +shared+ +mb-ring-tail+))
                 (r32 (+ +shared+ +mb-ring-lock+))
                 (r32 (+ +shared+ +mb-svc-conn-cnt+))
                 (r32 (+ +shared+ +mb-svc-sync-cnt+))
                 (r32 (+ +shared+ +mb-svc-rr-cnt+))
                 (r32 (+ +shared+ +mb-svc-close-cnt+))
                 (>= (r32 (+ +shared+ +mb-sgi3-cnt+)) 1)
                 (logand (r32 (+ +shared+ +mb-sgi3-last-iar+)) #x3FF))
           (list t 3 3 3 3 3 3 0 6 6 4 6 t +sgi-ipc+)))

  (check "Stage 3 condvar PWK (SVC #0x1C/#0x1D) barrier + SGI #5 wakeup"
         (list (r32 (+ +shared+ +mb-cv-wait-cnt+))
               (>= (r32 (+ +shared+ +mb-cv-sig-cnt+)) 1)
               (r32 (+ +shared+ +mb-cv-woke-cnt+))
               (r32 (+ +shared+ +mb-cv-ready+))
               (r32 (+ +shared+ +mb-cv-mutex+))
               (>= (r32 (+ +shared+ +mb-sgi5-cnt+)) 1)
               (logand (r32 (+ +shared+ +mb-sgi5-last-iar+)) #x3FF))
         (list 3 t 3 1 0 t +sgi-cv+))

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

  (when (zerop *s290-fails*)
    (format t "nx_coldboot_smp4_horizon_ipc_sync_grand_milestone_slice290: all passed~%")))

(run-test)
