;;;; coldboot_smp4_horizon_ipc_kthread_futex_slice269.lisp - Slice 269:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Multi-Core IPC + Cross-Core SGI + Futex/Mutex + TLS
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2690004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) 4-Core CCPLEX boots EL3 -> EL2h -> EL1h with Stage-1 L3 identity MMU enabled
;;;;      (including GICD/GICC, PMC/FUSE, +shared+, +tls-base+ AP=01), GICv2 initialized,
;;;;      and per-core TPIDRRO_EL0 set to a distinct Horizon TLS page (+tls-base+ + core_id * #x200).
;;;;   3) Core 0 acts as a Horizon IPC server (sm:-style service) sleeping in WFI for GICv2 SGI #3.
;;;;      Cores 1..3 run in EL0t, read TPIDRRO_EL0, write CMIF/SFCI request ("SFCI", #x100 + core_id,
;;;;      #xCAFE0000 | core_id) to their TLS IPC buffer, and invoke SVC #0x21 (SendSyncRequest).
;;;;      EL1 VBAR_EL1 enqueues into a lock-free ring (LDAXR/STLXR spinlock), fires GICv2 SGI #3
;;;;      to Core 0, and waits for reply-ready. Core 0 wakes from WFI on SGI #3, processes all 3
;;;;      requests, writes CMIF/SFCO reply ("SFCO", 0, arg ^ #x534D3030) into each client's TLS,
;;;;      and sets reply-ready.
;;;;   4) All 4 cores run EL0t CLREX verification (LDAXR -> CLREX -> STLXR must fail with status 1)
;;;;      and increment a shared EL0t futex counter 16 times each (-> 64) using LDAXR/STLXR.
;;;;   5) All 4 cores write completion records to +shared+ + #x400 + core_id * #x100, exit via
;;;;      SVC #0x07, increment PMC_SCRATCH3 to 4, write PMC_SCRATCH4 = #xD2690000,
;;;;      zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-ipc-futex-slice269
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-ipc-futex-slice269)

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

;; TZRAM layout (EL3)
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-irq+       #x80014600)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014F00)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000) ; L3[32] AP=01 (EL1/EL0 RW)
(defconstant +res-base+      #x80020400) ; +shared+ + #x400, 4 cores x #x100
(defconstant +tls-base+      #x80021000) ; L3[33] AP=01 (EL1/EL0 RW), 4 cores x #x200

;; Stage-1 4 KiB identity page tables
(defconstant +pt-l1+         #x80024000)
(defconstant +pt-l2-dev+     #x80025000)
(defconstant +pt-l3-pmc+     #x80026000)
(defconstant +pt-l2-dram+    #x80027000)
(defconstant +pt-l3-d0+      #x80028000)
(defconstant +pt-l3-d1+      #x80029000)
(defconstant +pt-l3-gic+     #x8002A000)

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
(defconstant +sp0-base+      #x80211800)

;; Control register & protocol constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005) ; I(12) | C(2) | M(0)
(defconstant +cpacr-fpen+    #x00300000) ; FPEN=11
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +sgi-en-all+    #x0000FFFF) ; SGIs 0..15
(defconstant +sgir-core0-3+  #x00018003) ; filter=00 (target list), CPU0 (bit 0), NSATT=1, INTID=3

(defconstant +boot-seed+     #xB2690004)
(defconstant +done-mark+     #xD2690000)

;; Horizon IPC CMIF / SFM constants
(defconstant +svc-exit+      #x07)
(defconstant +svc-sendsync+  #x21)
(defconstant +esr-svc-exit+  #x56000007)
(defconstant +sfci-magic+    #x49434653) ; "SFCI"
(defconstant +sfco-magic+    #x4F434653) ; "SFCO"
(defconstant +ipc-cmd-base+  #x00000100)
(defconstant +ipc-arg-base+  #xCAFE0000)
(defconstant +ipc-xor-key+   #x534D3030) ; "SM00"
(defconstant +done-magic+    #x49504300) ; "IPC\0"
(defconstant +futex-iters+   16)

;; TLS IPC buffer offsets (+tls-base+ + core_id * #x200)
(defconstant +tls-magic+     #x00)
(defconstant +tls-cmd-res+   #x04)       ; cmd_id in SFCI request, result (0) in SFCO reply
(defconstant +tls-arg-val+   #x08)       ; arg in SFCI request, reply_val in SFCO reply

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+       #x000) ; 4 words
(defconstant +mb-el2-cur+       #x010) ; 4 words
(defconstant +mb-el1-cur+       #x020) ; 4 words
(defconstant +mb-el0-spsr+      #x030) ; 4 words
(defconstant +mb-done-esr+      #x040) ; 4 words
(defconstant +mb-el1-tls+       #x050) ; 4 words (TPIDRRO_EL0 set in EL1)
(defconstant +mb-svc-done-cnt+  #x060) ; scalar
(defconstant +mb-done-flag+     #x064) ; scalar
(defconstant +mb-unexp-cnt+     #x068) ; scalar
(defconstant +mb-unexp-esr+     #x06C) ; scalar
(defconstant +mb-unexp-el+      #x070) ; scalar
(defconstant +mb-sgi-cnt+       #x074) ; scalar (Core 0 IRQ count)
(defconstant +mb-sgi-last-iar+  #x078) ; scalar (last GICC_IAR on Core 0)
(defconstant +mb-ring-lock+     #x080) ; scalar (LDAXR/STLXR spinlock)
(defconstant +mb-ring-head+     #x084) ; scalar
(defconstant +mb-ring-tail+     #x088) ; scalar
(defconstant +mb-ipc-processed+ #x08C) ; scalar
(defconstant +mb-ring-buf+      #x090) ; 4 words (ring entries: core_id)
(defconstant +mb-reply-ready+   #x0A0) ; 4 words (per-core reply-ready flag)
(defconstant +mb-srv-cmd+       #x0B0) ; 4 words (cmd_id seen by Core 0 server)
(defconstant +mb-srv-reply+     #x0C0) ; 4 words (reply_val sent by Core 0 server)
(defconstant +mb-futex-cnt+     #x0D0) ; scalar (4 cores x 16 = 64)
(defconstant +mb-clrex-scratch+ #x0D4) ; scalar (scratch word for CLREX test)
(defconstant +mb-unexp-iar+     #x0D8) ; scalar
(defconstant +mb-unexp-iar-cnt+ #x0DC) ; scalar

;; Per-core EL0t completion record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-tls-ptr+    #x00)
(defconstant +rec-svc-st+     #x04)
(defconstant +rec-sfco-magic+ #x08)
(defconstant +rec-sfco-res+   #x0C)
(defconstant +rec-sfco-val+   #x10)
(defconstant +rec-clrex-st+   #x14)
(defconstant +rec-magic+      #x18)
(defconstant +rec-core-id+    #x1C)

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
(defun a64-wfi ()                 #xD503207F)
(defun a64-clrex ()               #xD5033F5F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-tlbi-vmalle1 ()        #xD508871F)
(defun a64-eret ()                #xD69F03E0)
(defun a64-msr-daifset (imm4)     (logior #xD50340DF (ash (logand imm4 #xF) 8)))
(defun a64-msr-daifclr (imm4)     (logior #xD50340FF (ash (logand imm4 #xF) 8)))
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hs (off-words)       (logior #x54000002 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-w-imm (rd rn im)   (logior #x51000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-w-3ff (rd rn)      (logior #x12002400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-x (rd rn rm)       (logior #xCA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-cmp-w (rn rm)          (logior #x6B00001F (ash rm 16) (ash rn 5)))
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
(defun emit-lock-acquire (lock-addr-reg tmp-val-reg tmp-st-reg)
  (let ((loop *emit-pc*))
    (emit (a64-ldaxr-w tmp-val-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-val-reg (ash (- loop *emit-pc*) -2)))
    (emit-imm32 tmp-val-reg 1)
    (emit (a64-stlxr-w tmp-st-reg tmp-val-reg lock-addr-reg))
    (emit (a64-cbnz-w tmp-st-reg (ash (- loop *emit-pc*) -2)))))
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

;; Stage-1 4 KiB identity page tables (GICD/GICC/PMC Device #x707; EL1 #x703; EL0 #x743)
(defun build-page-tables ()
  (dolist (pg (list +pt-l1+ +pt-l2-dev+ +pt-l3-pmc+ +pt-l2-dram+ +pt-l3-d0+ +pt-l3-d1+ +pt-l3-gic+))
    (dotimes (i 1024)
      (w32 (+ pg (* i 4)) 0)))
  (w64 (+ +pt-l1+ (* 1 8)) (logior +pt-l2-dev+ +pte-table+))
  (w64 (+ +pt-l1+ (* 2 8)) (logior +pt-l2-dram+ +pte-table+))
  ;; Device: GICD (#x50041000) & GICC (#x50042000) -> L1[1], L2[128], L3[65/66]
  (w64 (+ +pt-l2-dev+ (* 128 8)) (logior +pt-l3-gic+ +pte-table+))
  (w64 (+ +pt-l3-gic+ (* 65 8))  (logior +gicd+ +pte-el1-dev+))
  (w64 (+ +pt-l3-gic+ (* 66 8))  (logior +gicc+ +pte-el1-dev+))
  ;; Device: PMC (#x7000E000) -> L1[1], L2[384], L3[14]
  (w64 (+ +pt-l2-dev+ (* 384 8)) (logior +pt-l3-pmc+ +pte-table+))
  (w64 (+ +pt-l3-pmc+ (* 14 8))  (logior #x7000E000 +pte-el1-dev+))
  ;; DRAM L2
  (w64 (+ +pt-l2-dram+ (* 0 8)) (logior +pt-l3-d0+ +pte-table+))
  (w64 (+ +pt-l2-dram+ (* 1 8)) (logior +pt-l3-d1+ +pte-table+))
  ;; L3 d0: AP=00 (#x703) everywhere except +shared+ (#x20) and +tls-base+ (#x21) = AP=01 (#x743)
  (dotimes (i 512)
    (w64 (+ +pt-l3-d0+ (* i 8)) (logior (+ #x80000000 (ash i 12)) +pte-el1-rw+)))
  (w64 (+ +pt-l3-d0+ (* #x20 8)) (logior +shared+ +pte-el0-rw+))
  (w64 (+ +pt-l3-d0+ (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))
  ;; L3 d1: AP=01 (#x743) everywhere for EL0 code and stacks
  (dotimes (i 512)
    (w64 (+ +pt-l3-d1+ (* i 8)) (logior (+ #x80200000 (ash i 12)) +pte-el0-rw+))))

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
  (emit-bpmp-store-lit 0 1)                             ; PMC_SCRATCH0 = boot seed
  (emit-bpmp-store-lit 2 3)
  (emit-bpmp-store-lit 4 5)
  (emit-bpmp-store-lit 4 6)
  (emit-bpmp-store-lit 4 7)
  (emit-bpmp-store-lit 8 9)
  (emit-bpmp-store-lit 10 11)
  (emit-bpmp-store-lit 12 13)
  (emit-bpmp-store-lit 14 15)
  (emit +arm-b-self+))

;; Stage 2a: 4-Core EL3 (GICv2 init + release Cores 1..3 + drop to NS EL2h)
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

  ;; Per-core banked GICv2 Group 1 NS setup
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 = Group 1 NS
  (emit-imm32 10 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 10 #x004))                          ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))                          ; GICC_CTLR = EnableGrp0 | EnableGrp1

  ;; Core 0: enable GICD globally and release Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x084))                         ; GICD_IGROUPR1 = Group 1 NS
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR = 3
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

;; Stage 2d: 4-Core EL0t (NO MPIDR_EL1 read in EL0! core_id in X0, res_ptr in X1)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id
  (emit (a64-add-x-imm 20 1 0))                         ; X20 = +res-base+ + core_id * #x100
  ;; Read per-core TLS pointer via TPIDRRO_EL0 (verify readable in EL0t!)
  (emit (a64-mrs 3 3 13 0 3 21))                        ; X21 = TPIDRRO_EL0
  (emit (a64-strw 21 20 +rec-tls-ptr+))

  ;; Core 0 skips IPC client request (it already ran as the IPC server in EL1h)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-core0 *emit-pc*))
    (emit 0)
    ;; Clients (Cores 1..3): write CMIF/SFCI command into TLS IPC buffer
    (emit-imm32 2 +sfci-magic+)
    (emit (a64-strw 2 21 +tls-magic+))
    (emit-imm32 2 +ipc-cmd-base+)
    (emit (a64-add-x-lsl 2 2 19 0))                     ; cmd_id = #x100 + core_id
    (emit (a64-strw 2 21 +tls-cmd-res+))
    (emit-imm32 2 +ipc-arg-base+)
    (emit (a64-orr-x 2 2 19))                           ; arg = #xCAFE0000 | core_id
    (emit (a64-strw 2 21 +tls-arg-val+))
    (emit (a64-dsb-ish))
    ;; Invoke SVC #0x21 (SendSyncRequest)
    (emit (a64-svc +svc-sendsync+))
    (emit (a64-strw 0 20 +rec-svc-st+))
    ;; Read CMIF/SFCO reply written directly into TLS by Core 0 server
    (emit (a64-ldrw 2 21 +tls-magic+))
    (emit (a64-strw 2 20 +rec-sfco-magic+))
    (emit (a64-ldrw 2 21 +tls-cmd-res+))
    (emit (a64-strw 2 20 +rec-sfco-res+))
    (emit (a64-ldrw 2 21 +tls-arg-val+))
    (emit (a64-strw 2 20 +rec-sfco-val+))
    (patch32 b-core0 (a64-b-eq (ash (- *emit-pc* b-core0) -2))))

  ;; All 4 cores: EL0t CLREX test (LDAXR -> CLREX -> STLXR must fail with status 1)
  (emit-imm32 4 (+ +shared+ +mb-clrex-scratch+))
  (emit (a64-ldaxr-w 2 4))
  (emit (a64-clrex))
  (emit-imm32 5 #x55AA)
  (emit (a64-stlxr-w 3 5 4))                            ; W3 must be 1 (exclusive cleared)
  (emit (a64-strw 3 20 +rec-clrex-st+))

  ;; All 4 cores: 16 iterations of LDAXR/STLXR atomic increment on shared futex counter (4x16=64)
  (emit-imm32 4 (+ +shared+ +mb-futex-cnt+))
  (emit-imm32 7 +futex-iters+)
  (let ((loop *emit-pc*))
    (emit-atomic-inc 4 5 6)
    (emit (a64-sub-w-imm 7 7 1))
    (emit (a64-cbnz-w 7 (ash (- loop *emit-pc*) -2))))

  ;; Write per-core completion record
  (emit-imm32 9 +done-magic+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 20 +rec-magic+))
  (emit (a64-strw 19 20 +rec-core-id+))
  ;; SVC #0x07 (ExitProcess)
  (emit (a64-svc +svc-exit+))
  (emit (a64-b 0)))

;; Stage 2c: 4-Core Horizon EL1 Kernel (MMU + TPIDRRO_EL0 + Core 0 IPC Server + SVC/IRQ)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  ;; Enable FP/SIMD
  (emit-imm32 9 +cpacr-fpen+)
  (emit (a64-msr 3 0 1 0 2 9))
  ;; Enable banked SGIs 0..15 in GICD_ISENABLER0
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +sgi-en-all+)
  (emit (a64-strw 9 8 #x100))
  (emit (a64-dsb-ish))

  ;; Enable Stage-1 L3 Identity MMU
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

  ;; Set per-core TPIDRRO_EL0 = +tls-base+ + core_id * #x200
  (emit-imm32 9 +tls-base+)
  (emit (a64-add-x-lsl 9 9 19 9))
  (emit (a64-msr 3 3 13 0 3 9))                         ; TPIDRRO_EL0
  (emit (a64-mrs 3 3 13 0 3 9))
  (emit (a64-strw 9 21 +mb-el1-tls+))

  ;; Core 0 acts as Horizon IPC Server in EL1h (uses X19..X23 + X0..X8; IRQ uses X10..X15!)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-client *emit-pc*))
    (emit 0)
    (emit-imm32 21 +tls-base+)
    (emit-imm32 22 0)                                   ; W22 = processed count (0..3)
    (emit-imm32 23 0)                                   ; W23 = ring_tail (0..3)
    (emit (a64-msr-daifclr 2))                          ; unmask IRQs for SGI #3 wake
    (let ((srv-loop *emit-pc*))
      (let ((drain-loop *emit-pc*))
        (emit (a64-ldrw 0 20 +mb-ring-head+))
        (emit (a64-cmp-w 23 0))
        (let ((b-empty *emit-pc*))
          (emit 0)
          ;; Pop req_core from ring_buf[ring_tail]
          (emit (a64-add-x-imm 1 20 +mb-ring-buf+))
          (emit (a64-add-x-lsl 1 1 23 2))
          (emit (a64-ldrw 2 1 0))                       ; W2 = req_core (1..3)
          (emit (a64-add-w-imm 23 23 1))
          (emit (a64-strw 23 20 +mb-ring-tail+))
          ;; Client TLS pointer X3 = +tls-base+ + (req_core << 9)
          (emit (a64-add-x-lsl 3 21 2 9))
          (emit (a64-ldrw 4 3 +tls-magic+))             ; magic ("SFCI")
          (emit (a64-ldrw 5 3 +tls-cmd-res+))           ; cmd_id
          (emit (a64-ldrw 6 3 +tls-arg-val+))           ; arg
          ;; Verify "SFCI" magic
          (emit-imm32 7 +sfci-magic+)
          (emit (a64-cmp-w 4 7))
          (let ((b-bad *emit-pc*))
            (emit 0)
            ;; Write CMIF/SFCO reply directly into client's TLS buffer
            (emit-imm32 7 +sfco-magic+)
            (emit (a64-strw 7 3 +tls-magic+))
            (emit-imm32 7 0)
            (emit (a64-strw 7 3 +tls-cmd-res+))
            (emit-imm32 7 +ipc-xor-key+)
            (emit (a64-eor-x 7 6 7))                    ; reply_val = arg ^ #x534D3030
            (emit (a64-strw 7 3 +tls-arg-val+))
            ;; Record server-side cmd_id and reply_val
            (emit (a64-add-x-lsl 8 20 2 2))
            (emit (a64-strw 5 8 +mb-srv-cmd+))
            (emit (a64-strw 7 8 +mb-srv-reply+))
            (emit (a64-dsb-ish))
            ;; Wake waiting client by setting reply_ready[req_core] = 1
            (emit-imm32 7 1)
            (emit (a64-strw 7 8 +mb-reply-ready+))
            (emit (a64-add-w-imm 22 22 1))
            (emit (a64-strw 22 20 +mb-ipc-processed+))
            (emit (a64-b (ash (- drain-loop *emit-pc*) -2)))
            (patch32 b-bad (a64-b-ne (ash (- +el1-unexp+ b-bad) -2))))
          (patch32 b-empty (a64-b-hs (ash (- *emit-pc* b-empty) -2))))
        ;; If fewer than 3 requests processed, sleep in WFI for GICv2 SGI #3
        (emit (a64-cmp-w-imm 22 3))
        (let ((b-done *emit-pc*))
          (emit 0)
          (emit (a64-wfi))
          (emit (a64-b (ash (- srv-loop *emit-pc*) -2)))
          (patch32 b-done (a64-b-hs (ash (- *emit-pc* b-done) -2))))))
    (emit (a64-msr-daifset 2))                          ; mask IRQs before dropping to EL0t
    (patch32 b-client (a64-b-ne (ash (- *emit-pc* b-client) -2))))

  ;; Drop EL1h -> EL0t with X0 = core_id, X1 = +res-base+ + core_id * #x100
  (emit (a64-add-x-imm 0 19 0))
  (emit-imm32 1 +res-base+)
  (emit (a64-add-x-lsl 1 1 19 8))
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t (IRQs unmasked)
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; EL1h IRQ handler (Core 0 SGI #3 wake; uses X10..X15 only!)
  (emit-at +el1-irq+)
  (emit-imm32 11 +shared+)
  (emit-imm32 13 +gicc+)
  (emit (a64-ldrw 14 13 #x00C))                         ; W14 = GICC_IAR
  (emit (a64-and-w-3ff 15 14))                          ; W15 = INTID
  (emit (a64-cmp-w-imm 15 3))
  (let ((b-unexp-irq *emit-pc*))
    (emit 0)
    (emit (a64-strw 14 11 +mb-sgi-last-iar+))
    (emit (a64-ldrw 15 11 +mb-sgi-cnt+))
    (emit (a64-add-w-imm 15 15 1))
    (emit (a64-strw 15 11 +mb-sgi-cnt+))
    (let ((b-eoi *emit-pc*))
      (emit 0)
      (patch32 b-unexp-irq (a64-b-ne (ash (- *emit-pc* b-unexp-irq) -2)))
      (emit (a64-strw 14 11 +mb-unexp-iar+))
      (emit (a64-ldrw 15 11 +mb-unexp-iar-cnt+))
      (emit (a64-add-w-imm 15 15 1))
      (emit (a64-strw 15 11 +mb-unexp-iar-cnt+))
      (patch32 b-eoi (a64-b (ash (- *emit-pc* b-eoi) -2)))))
  (emit (a64-strw 14 13 #x010))                         ; GICC_EOIR = IAR
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; Horizon EL1 SVC Dispatcher (uses X23..X29 only; preserves EL0t X19..X22!)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id (safe in EL1)
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; EC
  (emit (a64-cmp-w-imm 28 #x15))                        ; SVC64
  (let ((b-unexp *emit-pc*)) (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))                         ; imm16
    ;; SVC #0x21: SendSyncRequest -> enqueue under LDAXR/STLXR lock, fire SGI #3 to Core 0, wait reply
    (emit (a64-cmp-w-imm 28 +svc-sendsync+))
    (let ((b-not-ipc *emit-pc*)) (emit 0)
      (emit-imm32 23 (+ +shared+ +mb-ring-lock+))
      (emit-lock-acquire 23 27 28)
      (emit (a64-ldrw 27 25 +mb-ring-head+))
      (emit (a64-add-x-imm 28 25 +mb-ring-buf+))
      (emit (a64-add-x-lsl 28 28 27 2))
      (emit (a64-strw 24 28 0))                         ; ring_buf[head] = core_id
      (emit (a64-add-w-imm 27 27 1))
      (emit (a64-strw 27 25 +mb-ring-head+))
      (emit (a64-dsb-ish))
      (emit-imm32 27 0)
      (emit (a64-strw 27 23 0))                         ; release lock
      (emit (a64-dsb-ish))
      ;; Fire GICv2 SGI #3 specifically to Core 0
      (emit-imm32 27 +gicd+)
      (emit-imm32 28 +sgir-core0-3+)
      (emit (a64-strw 28 27 #xF00))                     ; GICD_SGIR
      (emit (a64-dsb-ish))
      ;; Wait for Core 0 server to set reply_ready[core_id] == 1
      (let ((wait-loop *emit-pc*))
        (emit (a64-ldrw 27 26 +mb-reply-ready+))
        (emit (a64-cbz-w 27 (ash (- wait-loop *emit-pc*) -2))))
      (emit-imm32 0 0)
      (emit (a64-eret))
      (patch32 b-not-ipc (a64-b-ne (ash (- *emit-pc* b-not-ipc) -2))))
    ;; SVC #0x07: ExitProcess -> clean per-core completion
    (emit (a64-cmp-w-imm 28 +svc-exit+))
    (let ((b-unexp2 *emit-pc*)) (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*)) (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2690000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256) (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512) (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (build-page-tables)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 80000)

  (check "BPMP wrote boot seed, woke Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2h -> EL1h with distinct TPIDRRO_EL0 TLS pages"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               (+ +tls-base+ #x000) (+ +tls-base+ #x200)
               (+ +tls-base+ #x400) (+ +tls-base+ #x600)))

  (check "Core 0 woke from WFI on GICv2 SGI #3 and served all 3 SFCI/SFCO IPC requests"
         (list (>= (r32 (+ +shared+ +mb-sgi-cnt+)) 1)
               (logand (r32 (+ +shared+ +mb-sgi-last-iar+)) #x3FF)
               (r32 (+ +shared+ +mb-unexp-iar-cnt+))
               (r32 (+ +shared+ +mb-ring-head+))
               (r32 (+ +shared+ +mb-ring-tail+))
               (r32 (+ +shared+ +mb-ipc-processed+))
               (r32 (+ +shared+ +mb-ring-lock+))
               (r32 (+ +shared+ +mb-reply-ready+ 4))
               (r32 (+ +shared+ +mb-reply-ready+ 8))
               (r32 (+ +shared+ +mb-reply-ready+ 12))
               (r32 (+ +shared+ +mb-srv-cmd+ 4))
               (r32 (+ +shared+ +mb-srv-cmd+ 8))
               (r32 (+ +shared+ +mb-srv-cmd+ 12))
               (r32 (+ +shared+ +mb-srv-reply+ 4))
               (r32 (+ +shared+ +mb-srv-reply+ 8))
               (r32 (+ +shared+ +mb-srv-reply+ 12)))
         (list t 3 0
               3 3 3 0
               1 1 1
               (+ +ipc-cmd-base+ 1) (+ +ipc-cmd-base+ 2) (+ +ipc-cmd-base+ 3)
               (logxor (logior +ipc-arg-base+ 1) +ipc-xor-key+)
               (logxor (logior +ipc-arg-base+ 2) +ipc-xor-key+)
               (logxor (logior +ipc-arg-base+ 3) +ipc-xor-key+)))

  (let ((ok t))
    (dotimes (c 4)
      (let ((rb (+ +res-base+ (* c #x100))))
        (when (or (/= (r32 (+ rb +rec-tls-ptr+)) (+ +tls-base+ (* c #x200)))
                  (/= (r32 (+ rb +rec-clrex-st+)) 1)
                  (/= (r32 (+ rb +rec-magic+)) (logior +done-magic+ c))
                  (/= (r32 (+ rb +rec-core-id+)) c))
          (setq ok nil))
        (when (> c 0)
          (when (or (/= (r32 (+ rb +rec-svc-st+)) 0)
                    (/= (r32 (+ rb +rec-sfco-magic+)) +sfco-magic+)
                    (/= (r32 (+ rb +rec-sfco-res+)) 0)
                    (/= (r32 (+ rb +rec-sfco-val+))
                        (logxor (logior +ipc-arg-base+ c) +ipc-xor-key+)))
            (setq ok nil)))))
    (check "EL0t TPIDRRO_EL0, SFCO replies, CLREX clear, and completion records" ok t))

  (check "4-core EL0t futex counter (64), SVC #0x07 ExitProcess, PMC_SCRATCH3/4, zero faults"
         (list (r32 (+ +shared+ +mb-futex-cnt+))
               (r32 (+ +shared+ +mb-el0-spsr+ 0)) (r32 (+ +shared+ +mb-el0-spsr+ 4))
               (r32 (+ +shared+ +mb-el0-spsr+ 8)) (r32 (+ +shared+ +mb-el0-spsr+ 12))
               (r32 (+ +shared+ +mb-done-esr+ 0)) (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8)) (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               *soc-unmapped*)
         (list 64
               0 0 0 0
               +esr-svc-exit+ +esr-svc-exit+ +esr-svc-exit+ +esr-svc-exit+
               4 1 4 +done-mark+
               0 0 0))

  (when (zerop *fails*)
    (format t "nx_coldboot_smp4_horizon_ipc_kthread_futex_slice269: all passed~%")))

(run-test)
