;;;; coldboot_smp4_horizon_event_wait_sync_timeout_slice273.lisp - Slice 273:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Waitable Event Objects (KReadableEvent/KWritableEvent)
;;;;   + Cross-Core WaitSynchronization + SignalEvent (SGI #4) + ClearEvent + CNTV Timeout (PPI 27)
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2730004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR + PPI 27 CNTV + SGI #4) -> NS EL2h -> EL1h
;;;;      with Stage-1 4 KiB MMU enabled (+evt-base+ EL1-only AP=00, +shared+/+tls-base+ AP=01).
;;;;   3) Horizon EL1 VBAR_EL1 + #x400 dispatches SVCs:
;;;;      - SVC #0x45 CreateEvent -> allocates handle 0..3 in EL1-only kernel event table
;;;;      - SVC #0x11 SignalEvent(handle) -> sets signaled=1, DSB, broadcasts GICv2 SGI #4
;;;;      - SVC #0x12 ClearEvent(handle) -> clears signaled=0, DSB
;;;;      - SVC #0x18 WaitSynchronization(handle, timeout_ticks) -> fast path if signaled, else
;;;;        arms CNTV_TVAL_EL0 (if timeout_ticks != 0) and executes WFI in EL1h until either
;;;;        SGI #4 observes signaled=1 (returns 0) or CNTV PPI 27 fires (returns #xEA01)
;;;;      - SVC #0x07 ExitProcess -> marks core exited, increments PMC_SCRATCH3 to 4
;;;;   4) Phase A (Timeout on all 4 cores): unsignaled event_0 with timeout_ticks=64 -> #xEA01.
;;;;      Phase B (Cross-core wakeup): Cores 1..3 wait on event_0 (infinite); Core 0 writes
;;;;        #xE273CAFE and calls SignalEvent(event_0) -> all wake with X0==0 and read payload.
;;;;      Phase C (ClearEvent + re-signal): Core 0 calls ClearEvent(event_0), verifies timeout
;;;;        on cleared event_0, writes #xE273BEEF, calls SignalEvent(event_1) -> Cores 1..3 wake
;;;;        with X0==0 and read #xE273BEEF.
;;;;   5) All 4 cores write verification records to +shared+ + #x400 + core_id * #x100,
;;;;      atomically increment PMC_SCRATCH3 to 4, write PMC_SCRATCH4 = #xD2730000,
;;;;      zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-event-wait-sync-timeout-slice273
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-event-wait-sync-timeout-slice273)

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
(defconstant +el1-irq-spx+   #x80014600) ; VBAR_EL1 + #x280 (IRQ while WFI in EL1h)
(defconstant +el1-sync-el0t+ #x80014800) ; VBAR_EL1 + #x400 (SVC from EL0t)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000) ; L3[#x20] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[#x21] AP=01 (EL1/EL0 RW), 4 cores x #x200
(defconstant +evt-base+      #x80030000) ; L3[#x30] AP=00 (EL1-only RW), 4 events x #x10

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

(defconstant +sgi-wake+      4)
(defconstant +ppi-cntv+      27)
(defconstant +isenabler0+    #x08000010) ; PPI 27 (CNTV) | SGI #4
(defconstant +iprio-r1+      #x00000020) ; ID 4 (SGI #4) = #x20
(defconstant +iprio-r6+      #x20000000) ; ID 27 (CNTV) = #x20
(defconstant +sgir-other-4+  #x01008004) ; Filter=01 (all other cores), NSATT=1, INTID=4

(defconstant +boot-seed+     #xB2730004)
(defconstant +done-mark+     #xD2730000)
(defconstant +done-magic+    #x45565400) ; "EVT\0"

(defconstant +payload-1+     #xE273CAFE)
(defconstant +payload-2+     #xE273BEEF)
(defconstant +res-ok+        #x0000)
(defconstant +res-timed-out+ #xEA01)     ; Horizon ResultTimedOut
(defconstant +res-bad-h+     #xD001)     ; Invalid handle / table full

;; Horizon SVCs
(defconstant +svc-exit+      #x07)
(defconstant +svc-signal+    #x11)
(defconstant +svc-clear+     #x12)
(defconstant +svc-wait-sync+ #x18)
(defconstant +svc-create-ev+ #x45)

;; Event table layout (+evt-base+ + handle * #x10)
(defconstant +evt-max+       4)
(defconstant +evt-alloc+     #x00)
(defconstant +evt-signaled+  #x04)
(defconstant +evt-sig-cnt+   #x08)
(defconstant +evt-clr-cnt+   #x0C)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+      #x000) ; 4 words
(defconstant +mb-el2-cur+      #x010) ; 4 words
(defconstant +mb-el1-cur+      #x020) ; 4 words
(defconstant +mb-evt-alloc-n+  #x040) ; scalar: next event handle index
(defconstant +mb-svc-done-cnt+ #x060) ; scalar
(defconstant +mb-done-flag+    #x064) ; scalar
(defconstant +mb-unexp-cnt+    #x068) ; scalar
(defconstant +mb-unexp-esr+    #x06C) ; scalar
(defconstant +mb-unexp-el+     #x070) ; scalar
(defconstant +mb-cntv-irqs+    #x080) ; 4 words
(defconstant +mb-sgi4-irqs+    #x090) ; 4 words
(defconstant +mb-timed-out+    #x0A0) ; 4 words
(defconstant +mb-last-iar+     #x0B0) ; 4 words
(defconstant +mb-evt0-h+       #x0E0) ; scalar
(defconstant +mb-evt1-h+       #x0E4) ; scalar
(defconstant +mb-evts-ready+   #x0E8) ; scalar
(defconstant +mb-payload1+     #x0EC) ; scalar
(defconstant +mb-payload2+     #x0F0) ; scalar
(defconstant +mb-waiters-b+    #x0F4) ; scalar
(defconstant +mb-bar-a+        #x0F8) ; scalar
(defconstant +mb-bar-b+        #x0FC) ; scalar
(defconstant +mb-bar-c+        #x100) ; scalar
(defconstant +mb-bar-init+     #x104) ; scalar

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-timeout-res+ #x00)
(defconstant +rec-wait-res+    #x04)
(defconstant +rec-payload1+    #x08)
(defconstant +rec-clear-res+   #x0C)
(defconstant +rec-resig-res+   #x10)
(defconstant +rec-payload2+    #x14)
(defconstant +rec-cntv-irqs+   #x18)
(defconstant +rec-sgi4-irqs+   #x1C)
(defconstant +rec-last-iar+    #x20)
(defconstant +rec-magic+       #x24)
(defconstant +rec-core-id+     #x28)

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
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hs (off-words)       (logior #x54000002 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-x (rt off-w)       (logior #xB4000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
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
  ;; User RW pages in d0: +shared+ and +tls-base+ (+evt-base+ stays EL1-only!)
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

;; Stage 3: 4-Core EL0t userland test program (no MPIDR_EL1 read in EL0t!)
;; On entry from EL1: X0 = core_id, SP_EL0 = +sp0-base+ + core_id * #x2000
;; Preserves: X19=core_id, X20=+shared+, X21=+res-base++core*#x100, X22=evt0, X23=evt1
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]

  ;; Core 0 creates event_0 and event_1 via SVC #0x45 (CreateEvent)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*)) (emit 0)
    (emit (a64-svc +svc-create-ev+))                    ; X0 = evt0
    (emit (a64-strw 0 20 +mb-evt0-h+))
    (emit (a64-svc +svc-create-ev+))                    ; X0 = evt1
    (emit (a64-strw 0 20 +mb-evt1-h+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-evts-ready+))
    (patch32 b-sec (a64-b-ne (ash (- *emit-pc* b-sec) -2))))

  ;; All 4 cores wait for evts_ready == 1 and load evt0 / evt1 handles
  (let ((spin *emit-pc*))
    (emit (a64-ldrw 9 20 +mb-evts-ready+))
    (emit (a64-cbz-w 9 (ash (- spin *emit-pc*) -2))))
  (emit (a64-ldrw 22 20 +mb-evt0-h+))                   ; X22 = evt0
  (emit (a64-ldrw 23 20 +mb-evt1-h+))                   ; X23 = evt1
  (emit-barrier +mb-bar-init+)

  ;; --- Phase A: Timeout test on all 4 cores (unsignaled evt0, timeout_ticks = 64) ---
  (emit (a64-add-x-imm 0 22 0))                         ; X0 = evt0
  (emit-imm32 1 64)                                     ; X1 = timeout_ticks
  (emit (a64-svc +svc-wait-sync+))                      ; expects X0 = #xEA01
  (emit (a64-strw 0 21 +rec-timeout-res+))
  (emit-barrier +mb-bar-a+)

  ;; --- Phase B: Cross-core signal wakeup (Cores 1..3 wait on evt0, Core 0 signals) ---
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-waiter *emit-pc*)) (emit 0)
    ;; Core 0: wait for all 3 waiters to enter Phase B, write payload, SignalEvent(evt0)
    (let ((spin *emit-pc*))
      (emit (a64-ldrw 9 20 +mb-waiters-b+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- spin *emit-pc*) -2))))
    (emit-imm32 9 +payload-1+)
    (emit (a64-strw 9 20 +mb-payload1+))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 22 0))                       ; X0 = evt0
    (emit (a64-svc +svc-signal+))                       ; returns 0
    (emit (a64-strw 0 21 +rec-wait-res+))
    (emit (a64-ldrw 9 20 +mb-payload1+))
    (emit (a64-strw 9 21 +rec-payload1+))
    (let ((b-after-b *emit-pc*)) (emit 0)
      ;; Cores 1..3: announce ready, WaitSynchronization(evt0, 0 [infinite])
      (patch32 b-waiter (a64-b-ne (ash (- *emit-pc* b-waiter) -2)))
      (emit-imm32 9 (+ +shared+ +mb-waiters-b+))
      (emit-atomic-inc 9 10 11)
      (emit (a64-dsb-ish))
      (emit (a64-add-x-imm 0 22 0))                     ; X0 = evt0
      (emit-imm32 1 0)                                  ; X1 = 0 (infinite)
      (emit (a64-svc +svc-wait-sync+))                  ; expects X0 = 0
      (emit (a64-strw 0 21 +rec-wait-res+))
      (emit (a64-ldrw 9 20 +mb-payload1+))
      (emit (a64-strw 9 21 +rec-payload1+))
      (patch32 b-after-b (a64-b (ash (- *emit-pc* b-after-b) -2)))))
  (emit-barrier +mb-bar-b+)

  ;; --- Phase C: ClearEvent(evt0) + verify timeout + SignalEvent(evt1) ---
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-waiter *emit-pc*)) (emit 0)
    ;; Core 0: ClearEvent(evt0), verify WaitSynchronization(evt0, 32) times out (#xEA01)
    (emit (a64-add-x-imm 0 22 0))                       ; X0 = evt0
    (emit (a64-svc +svc-clear+))
    (emit (a64-add-x-imm 0 22 0))                       ; X0 = evt0
    (emit-imm32 1 32)                                   ; X1 = short timeout
    (emit (a64-svc +svc-wait-sync+))                    ; expects X0 = #xEA01
    (emit (a64-strw 0 21 +rec-clear-res+))
    ;; Write payload2 and re-signal evt1 for Cores 1..3
    (emit-imm32 9 +payload-2+)
    (emit (a64-strw 9 20 +mb-payload2+))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 23 0))                       ; X0 = evt1
    (emit (a64-svc +svc-signal+))
    (emit (a64-strw 0 21 +rec-resig-res+))
    (emit (a64-ldrw 9 20 +mb-payload2+))
    (emit (a64-strw 9 21 +rec-payload2+))
    (let ((b-after-c *emit-pc*)) (emit 0)
      ;; Cores 1..3: wait on evt1 (infinite) and read payload2
      (patch32 b-waiter (a64-b-ne (ash (- *emit-pc* b-waiter) -2)))
      (emit-imm32 9 +res-ok+)
      (emit (a64-strw 9 21 +rec-clear-res+))
      (emit (a64-add-x-imm 0 23 0))                     ; X0 = evt1
      (emit-imm32 1 0)
      (emit (a64-svc +svc-wait-sync+))                  ; expects X0 = 0
      (emit (a64-strw 0 21 +rec-resig-res+))
      (emit (a64-ldrw 9 20 +mb-payload2+))
      (emit (a64-strw 9 21 +rec-payload2+))
      (patch32 b-after-c (a64-b (ash (- *emit-pc* b-after-c) -2)))))
  (emit-barrier +mb-bar-c+)

  ;; Record per-core IRQ metrics, magic, core_id, and exit via SVC #0x07
  (emit (a64-add-x-lsl 10 20 19 2))                     ; X10 = +shared+ + core_id*4
  (emit (a64-ldrw 9 10 +mb-cntv-irqs+)) (emit (a64-strw 9 21 +rec-cntv-irqs+))
  (emit (a64-ldrw 9 10 +mb-sgi4-irqs+)) (emit (a64-strw 9 21 +rec-sgi4-irqs+))
  (emit (a64-ldrw 9 10 +mb-last-iar+))  (emit (a64-strw 9 21 +rec-last-iar+))
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 21 +rec-magic+))
  (emit (a64-strw 19 21 +rec-core-id+))
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + GICv2 + Event SVCs + SPx IRQ handler)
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

  ;; NS GICv2 per-core interface + SGI #4 & PPI 27 priorities (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = #xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = EnableGrp1
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #4 = #x20
  (emit-imm32 9 +iprio-r6+)
  (emit (a64-strw 9 8 #x418))                           ; GICD_IPRIORITYR6: PPI 27 = #x20

  ;; Per-core TPIDRRO_EL0 & SP_EL0, pass X0 = core_id, ERET to EL0t
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))                         ; TPIDRRO_EL0
  (emit-imm32 9 +sp0-base+)
  (emit (a64-add-x-lsl 9 9 19 13))
  (emit (a64-msr 3 0 4 1 0 9))                          ; SP_EL0
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t, DAIF unmasked
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-add-x-imm 0 19 0))                         ; X0 = core_id
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-spx+)      ; WFI in EL1h (SVC #0x18)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)    ; SVC from EL0t
  (emit-vec-branch +vbar-el1+ #x480 +el1-irq-spx+)      ; IRQ while in EL0t (SGI #4 arriving before/after SVC)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; ------------------------------------------------------------------
  ;; Current-EL SPx IRQ Handler (VBAR_EL1 + #x280): CNTV PPI 27 & SGI #4
  ;; Uses X24..X28 ONLY so X0..X23 in SVC #0x18 wait loop are untouched!
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-spx+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 25 25 24 2))                     ; X25 = +shared+ + core_id*4
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID
  (emit (a64-strw 27 25 +mb-last-iar+))

  ;; Check PPI 27 (CNTV timeout)
  (emit (a64-cmp-w-imm 28 +ppi-cntv+))
  (let ((b-not-cntv *emit-pc*)) (emit 0)
    (emit-imm32 28 0)
    (emit (a64-msr 3 3 14 3 1 28))                      ; CNTP/CNTV disable: CNTV_CTL_EL0 = 0
    (emit (a64-ldrw 28 25 +mb-cntv-irqs+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 25 +mb-cntv-irqs+))
    (emit-imm32 28 1)
    (emit (a64-strw 28 25 +mb-timed-out+))              ; timed_out[core_id] = 1
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-eret))
    (patch32 b-not-cntv (a64-b-ne (ash (- *emit-pc* b-not-cntv) -2))))

  ;; Check SGI #4 (Event signal wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-wake+))
  (let ((b-not-sgi *emit-pc*)) (emit 0)
    (emit (a64-ldrw 28 25 +mb-sgi4-irqs+))
    (emit (a64-add-w-imm 28 28 1))
    (emit (a64-strw 28 25 +mb-sgi4-irqs+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-eret))
    (patch32 b-not-sgi (a64-b-ne (ash (- *emit-pc* b-not-sgi) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400): Horizon Event SVCs + Exit
  ;; Uses X9..X15 only; preserves X19..X23 across all SVCs!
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

    ;; SVC #0x45: CreateEvent -> X0 = handle (0..3)
    (emit (a64-cmp-w-imm 15 +svc-create-ev+))
    (let ((b-next *emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-evt-alloc-n+))
      (let ((loop *emit-pc*))
        (emit (a64-ldaxr-w 12 11))                      ; W12 = cur_n
        (emit (a64-cmp-w-imm 12 +evt-max+))
        (let ((b-full *emit-pc*)) (emit 0)
          (emit (a64-add-w-imm 13 12 1))
          (emit (a64-stlxr-w 14 13 11))
          (emit (a64-cbnz-w 14 (ash (- loop *emit-pc*) -2)))
          ;; Initialize evt[W12]
          (emit-imm32 11 +evt-base+)
          (emit (a64-add-x-lsl 11 11 12 4))             ; + handle * #x10
          (emit-imm32 13 1)
          (emit (a64-strw 13 11 +evt-alloc+))
          (emit-imm32 13 0)
          (emit (a64-strw 13 11 +evt-signaled+))
          (emit (a64-strw 13 11 +evt-sig-cnt+))
          (emit (a64-strw 13 11 +evt-clr-cnt+))
          (emit (a64-add-x-imm 0 12 0))                 ; X0 = handle
          (emit (a64-eret))
          (patch32 b-full (a64-b-hs (ash (- *emit-pc* b-full) -2)))
          (emit-imm32 0 +res-bad-h+)
          (emit (a64-eret))))
      (patch32 b-next (a64-b-ne (ash (- *emit-pc* b-next) -2))))

    ;; SVC #0x11: SignalEvent(handle=X0)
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
          ;; Broadcast GICv2 SGI #4 to all other cores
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
        (emit (a64-add-x-lsl 11 11 0 4))                ; X11 = &evt[handle]
        (emit (a64-ldrw 12 11 +evt-alloc+))
        (emit (a64-cbz-w 12 0))
        (let ((b-unalloc (- *emit-pc* 4)))
          ;; Save EL0t SVC caller ELR_EL1 / SPSR_EL1 across any EL1h IRQ during WFI
          (emit (a64-mrs 3 0 4 0 1 13))                 ; X13 = saved ELR_EL1
          (emit (a64-mrs 3 0 4 0 0 14))                 ; X14 = saved SPSR_EL1
          ;; Fast path: already signaled?
          (emit (a64-ldrw 12 11 +evt-signaled+))
          (emit (a64-cbnz-w 12 0))
          (let ((b-fast-ok (- *emit-pc* 4)))
            ;; Clear timed_out[core_id] = 0
            (emit-imm32 12 0)
            (emit (a64-strw 12 10 +mb-timed-out+))
            ;; If X1 != 0, arm CNTV_TVAL_EL0 = X1, CNTV_CTL_EL0 = 1
            (emit (a64-cbz-x 1 0))
            (let ((b-no-tmo (- *emit-pc* 4)))
              (emit (a64-msr 3 3 14 3 0 1))             ; CNTV_TVAL_EL0 = X1
              (emit-imm32 12 1)
              (emit (a64-msr 3 3 14 3 1 12))            ; CNTV_CTL_EL0 = 1
              (emit (a64-isb))
              (patch32 b-no-tmo (a64-cbz-x 1 (ash (- *emit-pc* b-no-tmo) -2))))
            ;; Wait loop in EL1h with IRQs unmasked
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
                  ;; done_ok: mask IRQ, restore caller ELR/SPSR, disable CNTV, return 0
                  (patch32 b-fast-ok (a64-cbnz-w 12 (ash (- *emit-pc* b-fast-ok) -2)))
                  (patch32 b-sig-ok  (a64-cbnz-w 12 (ash (- *emit-pc* b-sig-ok) -2)))
                  (emit (a64-daifset-irq))
                  (emit (a64-msr 3 0 4 0 1 13))         ; restore ELR_EL1
                  (emit (a64-msr 3 0 4 0 0 14))         ; restore SPSR_EL1
                  (emit-imm32 12 0)
                  (emit (a64-msr 3 3 14 3 1 12))        ; CNTV_CTL_EL0 = 0
                  (emit-imm32 0 +res-ok+)
                  (emit (a64-isb))
                  (emit (a64-eret))
                  ;; done_timeout: mask IRQ, restore caller ELR/SPSR, disable CNTV, return #xEA01
                  (patch32 b-tmo (a64-cbnz-w 12 (ash (- *emit-pc* b-tmo) -2)))
                  (emit (a64-daifset-irq))
                  (emit (a64-msr 3 0 4 0 1 13))         ; restore ELR_EL1
                  (emit (a64-msr 3 0 4 0 0 14))         ; restore SPSR_EL1
                  (emit-imm32 12 0)
                  (emit (a64-msr 3 3 14 3 1 12))        ; CNTV_CTL_EL0 = 0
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
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2730000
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
  (dotimes (i 64)  (w32 (+ +evt-base+ (* i 4)) 0))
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
        (when (or (/= (r32 (+ rb +rec-timeout-res+)) +res-timed-out+)
                  (< (r32 (+ rb +rec-cntv-irqs+)) (if (= c 0) 2 1)))
          (setq ok nil))))
    (check "Phase A: all 4 cores timed out on unsignaled event_0 via live CNTV PPI 27 (#xEA01)"
           ok t))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-wait-res+)) +res-ok+)
                  (/= (r32 (+ rb +rec-payload1+)) +payload-1+)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))))
    (check "Phase B: cross-core SignalEvent(event_0) woke Cores 1..3 via SGI #4 with payload #xE273CAFE"
           ok t))

  (let ((ok t)
        (e0 +evt-base+)
        (e1 (+ +evt-base+ #x10)))
    (when (or (/= (r32 (+ e0 +evt-alloc+)) 1)
              (/= (r32 (+ e0 +evt-signaled+)) 0)
              (/= (r32 (+ e0 +evt-sig-cnt+)) 1)
              (/= (r32 (+ e0 +evt-clr-cnt+)) 1)
              (/= (r32 (+ e1 +evt-alloc+)) 1)
              (/= (r32 (+ e1 +evt-signaled+)) 1)
              (/= (r32 (+ e1 +evt-sig-cnt+)) 1)
              (/= (r32 (+ e1 +evt-clr-cnt+)) 0)
              (/= (r32 (+ +res-base+ +rec-clear-res+)) +res-timed-out+))
      (setq ok nil))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-resig-res+)) +res-ok+)
                  (/= (r32 (+ rb +rec-payload2+)) +payload-2+))
          (setq ok nil))))
    (check "Phase C: ClearEvent(event_0) cleared signaled=0 (re-timed out) and SignalEvent(event_1) woke all"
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
    (format t "nx_coldboot_smp4_horizon_event_wait_sync_timeout_slice273: all passed~%")))

(run-test)
