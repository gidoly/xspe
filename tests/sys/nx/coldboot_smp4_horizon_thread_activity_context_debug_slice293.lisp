;;;; coldboot_smp4_horizon_thread_activity_context_debug_slice293.lisp - Slice 293:
;;;;   Live 4-Core SMP Switch/NX LLE Horizon OS Thread Identity, System Info,
;;;;   Kernel Debug Log, and Live Thread Pause/Resume Context Inspection SVCs
;;;;   (SVC #0x2E GetThreadId + SVC #0x2F GetProcessId + SVC #0x2A GetSystemInfo +
;;;;    SVC #0x27 OutputDebugString + SVC #0x2D SetThreadActivity +
;;;;    SVC #0x34 GetThreadContext3 + SVC #0x07 ExitProcess)
;;;;   1) BPMP (ARM7TDMI) writes boot seed (#xB2930004) to PMC_SCRATCH0, wakes Core 0, halts.
;;;;   2) All 4 CCPLEX cores boot EL3 (GICv2 + SYSCTR + SGI #6/#7) -> NS EL2h (distinct
;;;;      per-core CNTVOFF_EL2 = (core_id + 1) * #x1000) -> EL1h with Stage-1 4 KiB MMU
;;;;      enabled (+shared+/+tls-base+ AP=01, +kdata+ AP=00).
;;;;   3) All 4 cores drop to EL0t and call SVC #0x2E GetThreadId (distinct TIDs 100..103)
;;;;      and SVC #0x2F GetProcessId (shared PID #x00000051).
;;;;   4) Core 0 calls SVC #0x2A GetSystemInfo (type 0 -> #x100000000, type 1 -> #x00400000,
;;;;      negative type 99 -> #xE001) and SVC #0x27 OutputDebugString("NX293_OK", 8) into
;;;;      EL1-only +kdata+ debug ring buffer.
;;;;   5) Core 1 loads sentinel values into EL0t callee-saved registers (X19=#x19190293,
;;;;      X20=#x20200293, X21=#x21210293), sets core1_ready=1, and spins waiting for
;;;;      core1_release=1. Core 0 calls SVC #0x2D SetThreadActivity(hdl_core1, Paused=1)
;;;;      -> EL1 fires SGI #6 -> Core 1 traps into EL1 IRQ handler, saves live EL0t context
;;;;      (X19/X20/X21/ELR_EL1/SP_EL0/SPSR_EL1) to +kdata+, marks core1_paused=1, and sleeps
;;;;      in WFI until resumed. Core 0 calls SVC #0x34 GetThreadContext3(out_buf, hdl_core1)
;;;;      and verifies exact X19/X20/X21 and valid ELR_EL1 inside Core 1's EL0t loop.
;;;;      Core 0 sets core1_release=1 and calls SVC #0x2D SetThreadActivity(hdl_core1, Runnable=0)
;;;;      -> EL1 fires SGI #7 -> Core 1 restores context, exits spin loop, verifies
;;;;      X19/X20/X21 still intact.
;;;;   6) All 4 cores exit via SVC #0x07 ExitProcess. PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2930000,
;;;;      zero unexpected faults, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-smp4-horizon-thread-activity-context-debug-slice293
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-thread-activity-context-debug-slice293)

(defvar *s293-fails* 0)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn
        (incf *s293-fails*)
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
(defconstant +ctx-out-buf+   #x80020100) ; +shared+ + #x100 (5 x 8-byte context output)
(defconstant +dbg-src-buf+   #x80020180) ; +shared+ + #x180 (8-byte "NX293_OK" EL0t source)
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

;; EL1-only kernel data page
(defconstant +kdata+         #x80040000) ; L3[#x40] AP=00 (EL1-only RW)

;; PTE attributes
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-rw+    #x703)      ; Normal WB, AP=00 (EL1 RW)
(defconstant +pte-el0-rw+    #x743)      ; Normal WB, AP=01 (EL1/EL0 RW)
(defconstant +pte-el1-dev+   #x707)      ; Device-nGnRnE, AP=00

;; EL2 / EL0 layout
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

(defconstant +boot-seed+     #xB2930004)
(defconstant +done-mark+     #xD2930000)
(defconstant +done-magic+    #x43545800) ; "CTX\0"
(defconstant +res-ok+        #x0000)
(defconstant +res-inv-arg+   #xE001)
(defconstant +res-inv-hdl+   #xE401)

;; Test patterns, handles, and constants
(defconstant +pid-val+       #x00000051)
(defconstant +tid-base+      100)        ; Core 0..3 -> 100, 101, 102, 103
(defconstant +c1-handle+     #x00020001)
(defconstant +tot-mem-val+   #x100000000)
(defconstant +used-mem-val+  #x00400000)
(defconstant +dbg-w0+        #x3932584E) ; "NX29" little-endian
(defconstant +dbg-w1+        #x4B4F5F33) ; "3_OK" little-endian
(defconstant +dbg-str+       "NX293_OK")
(defconstant +c1-x19-sent+   #x19190293)
(defconstant +c1-x20-sent+   #x20200293)
(defconstant +c1-x21-sent+   #x21210293)

;; Horizon SVCs
(defconstant +svc-exit+      #x07)
(defconstant +svc-dbg-str+   #x27)
(defconstant +svc-sysinfo+   #x2A)
(defconstant +svc-set-act+   #x2D)
(defconstant +svc-get-tid+   #x2E)
(defconstant +svc-get-pid+   #x2F)
(defconstant +svc-get-ctx3+  #x34)

;; EL1-only kernel data offsets (+kdata+)
(defconstant +k-dbg-len+      #x000)
(defconstant +k-dbg-buf+      #x010) ; 8 bytes
(defconstant +k-c1-pause-req+ #x040)
(defconstant +k-c1-ctx+       #x050) ; 6 x 8-byte slots: X19, X20, X21, ELR_EL1, SP_EL0, SPSR_EL1

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el1-tls+        #x030) ; 4 words
(defconstant +mb-cntvoff-exp+    #x040) ; 4 words
(defconstant +mb-tid-cnt+        #x050) ; scalar (expect 4)
(defconstant +mb-pid-cnt+        #x054) ; scalar (expect 4)
(defconstant +mb-sysinfo-cnt+    #x058) ; scalar (expect 3)
(defconstant +mb-dbg-cnt+        #x05C) ; scalar (expect 1)
(defconstant +mb-dbg-len+        #x060) ; scalar (expect 8)
(defconstant +mb-activity-cnt+   #x064) ; scalar (expect 2)
(defconstant +mb-getctx-cnt+     #x068) ; scalar (expect 1)
(defconstant +mb-core1-ready+    #x06C) ; scalar (Core 1 sets 1 after loading sentinels)
(defconstant +mb-core1-paused+   #x070) ; scalar (Core 1 EL1 sets 1 after saving ctx)
(defconstant +mb-core1-release+  #x074) ; scalar (Core 0 sets 1 before resume)
(defconstant +mb-svc-done-cnt+   #x078) ; scalar (expect 4)
(defconstant +mb-done-flag+      #x07C) ; scalar (expect 1)
(defconstant +mb-sgi6-cnt+       #x080) ; scalar (expect >= 1)
(defconstant +mb-sgi6-last-iar+  #x084) ; scalar
(defconstant +mb-sgi7-cnt+       #x088) ; scalar (expect >= 1)
(defconstant +mb-sgi7-last-iar+  #x08C) ; scalar
(defconstant +mb-unexp-cnt+      #x090) ; scalar (expect 0)
(defconstant +mb-unexp-esr+      #x094) ; scalar (expect 0)
(defconstant +mb-unexp-el+       #x098) ; scalar (expect 0)
(defconstant +mb-c1-loop-start+  #x0A0) ; 64-bit Core 1 loop start PC
(defconstant +mb-c1-loop-end+    #x0A8) ; 64-bit Core 1 loop end PC

;; Per-core verification record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-core-id+       #x00)
(defconstant +rec-magic+         #x04)
(defconstant +rec-tid-res+       #x08)
(defconstant +rec-tid-val+       #x0C)
(defconstant +rec-pid-res+       #x10)
(defconstant +rec-pid-val+       #x14)
;; Core 0 fields:
(defconstant +rec-c0-si0-res+    #x18)
(defconstant +rec-c0-si0-lo+     #x20)
(defconstant +rec-c0-si0-hi+     #x24)
(defconstant +rec-c0-si1-res+    #x28)
(defconstant +rec-c0-si1-val+    #x2C)
(defconstant +rec-c0-si2-res+    #x30)
(defconstant +rec-c0-dbg-res+    #x34)
(defconstant +rec-c0-pause-res+  #x38)
(defconstant +rec-c0-getctx-res+ #x3C)
(defconstant +rec-c0-ctx-ok+     #x40)
(defconstant +rec-c0-elr-ok+     #x44)
(defconstant +rec-c0-resume-res+ #x48)
;; Core 1 fields:
(defconstant +rec-c1-x19+        #x18)
(defconstant +rec-c1-x20+        #x1C)
(defconstant +rec-c1-x21+        #x20)
(defconstant +rec-c1-intact+     #x24)

;; Memory helpers
(defun r32 (pa)     (logand (soc-read32 pa) #xFFFFFFFF))
(defun r64 (pa)     (logior (r32 pa) (ash (r32 (+ pa 4)) 32)))
(defun w32 (pa val) (soc-write32 pa (logand val #xFFFFFFFF) +all+))
(defun w64 (pa val)
  (w32 pa (logand val #xFFFFFFFF))
  (w32 (+ pa 4) (logand (ash val -32) #xFFFFFFFF)))

(defun read-ascii-string (pa len)
  (let ((s (make-string len)))
    (dotimes (i len s)
      (let* ((word (r32 (+ pa (logand i #xFFFFFFFC))))
             (shift (* (logand i 3) 8))
             (byte (logand (ash word (- shift)) #xFF)))
        (setf (char s i) (code-char byte))))))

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
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-lo (off-words)       (logior #x54000003 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-hi (off-words)       (logior #x54000008 (ash (logand off-words #x7FFFF) 5)))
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
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w (rn rm)          (logior #x6B00001F (ash rm 16) (ash rn 5)))
(defun a64-ubfm-x (rd rn ir is)
  (logior #xD3400000 (ash (logand ir #x3F) 16) (ash (logand is #x3F) 10) (ash rn 5) rd))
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

;; Emitter
(defvar *s293-emit-pc* 0)
(defvar *s293-c1-loop-start* 0)
(defvar *s293-c1-loop-end* 0)
(defun emit-at (addr) (setq *s293-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s293-emit-pc* insn)
  (incf *s293-emit-pc* 4))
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
  (let ((loop *s293-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s293-emit-pc*) -2)))))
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

;; Stage 2a: 4-Core EL3 (GICv2 + SYSCTR + SGI #6/#7 + release Cores 1..3 -> NS EL2h)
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
  (let ((b-sec *s293-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s293-emit-pc* b-sec) -2))))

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
  ;; Determine core_id from TPIDRRO_EL0 (programmed by EL1 as +tls-base+ + core_id * #x200)
  (emit (a64-mrs 3 3 13 0 3 19))
  (emit-imm32 10 +tls-base+)
  (emit (a64-sub-x 19 19 10))
  (emit (a64-lsr-x-imm 19 19 9))                        ; X19 = core_id (0..3)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = &res[core_id]

  ;; 1) All 4 cores call SVC #0x2E GetThreadId and SVC #0x2F GetProcessId
  (emit-imm32 0 +c1-handle+)
  (emit (a64-svc +svc-get-tid+))
  (emit (a64-strw 0 21 +rec-tid-res+))
  (emit (a64-strw 1 21 +rec-tid-val+))

  (emit-imm32 0 +c1-handle+)
  (emit (a64-svc +svc-get-pid+))
  (emit (a64-strw 0 21 +rec-pid-res+))
  (emit (a64-strw 1 21 +rec-pid-val+))

  ;; Dispatch: Core 0, Core 1, Cores 2..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *s293-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: GetSystemInfo, OutputDebugString, Pause/Inspect/Resume Core 1
    ;; ------------------------------------------------------------
    ;; 2a) GetSystemInfo type 0 -> #x100000000
    (emit-imm32 0 0)
    (emit-imm32 1 0)
    (emit-imm32 2 0)
    (emit (a64-svc +svc-sysinfo+))
    (emit (a64-strw 0 21 +rec-c0-si0-res+))
    (emit (a64-strx 1 21 +rec-c0-si0-lo+))

    ;; 2b) GetSystemInfo type 1 -> #x00400000
    (emit-imm32 0 1)
    (emit-imm32 1 0)
    (emit-imm32 2 0)
    (emit (a64-svc +svc-sysinfo+))
    (emit (a64-strw 0 21 +rec-c0-si1-res+))
    (emit (a64-strw 1 21 +rec-c0-si1-val+))

    ;; 2c) GetSystemInfo negative type 99 -> #xE001
    (emit-imm32 0 99)
    (emit-imm32 1 0)
    (emit-imm32 2 0)
    (emit (a64-svc +svc-sysinfo+))
    (emit (a64-strw 0 21 +rec-c0-si2-res+))

    ;; 3) OutputDebugString("NX293_OK", 8)
    (emit-imm32 9 +dbg-src-buf+)
    (emit-imm32 10 +dbg-w0+)
    (emit (a64-strw 10 9 0))
    (emit-imm32 10 +dbg-w1+)
    (emit (a64-strw 10 9 4))
    (emit (a64-dsb-ish))
    (emit-imm32 0 +dbg-src-buf+)
    (emit-imm32 1 8)
    (emit (a64-svc +svc-dbg-str+))
    (emit (a64-strw 0 21 +rec-c0-dbg-res+))

    ;; 4a) Wait for Core 1 to load sentinels and enter EL0t spin loop
    (let ((wait-rdy *s293-emit-pc*))
      (emit (a64-ldrw 10 20 +mb-core1-ready+))
      (emit (a64-cbz-w 10 (ash (- wait-rdy *s293-emit-pc*) -2))))

    ;; 4b) Pause Core 1 via SVC #0x2D SetThreadActivity(hdl_core1, Paused=1)
    (emit-imm32 0 +c1-handle+)
    (emit-imm32 1 1)
    (emit (a64-svc +svc-set-act+))
    (emit (a64-strw 0 21 +rec-c0-pause-res+))

    ;; Wait until Core 1 EL1 IRQ handler has saved context and entered WFI
    (let ((wait-paused *s293-emit-pc*))
      (emit (a64-ldrw 10 20 +mb-core1-paused+))
      (emit (a64-cbz-w 10 (ash (- wait-paused *s293-emit-pc*) -2))))

    ;; 4c) Inspect Core 1's live saved context via SVC #0x34 GetThreadContext3
    (emit-imm32 0 +ctx-out-buf+)
    (emit-imm32 1 +c1-handle+)
    (emit (a64-svc +svc-get-ctx3+))
    (emit (a64-strw 0 21 +rec-c0-getctx-res+))

    ;; Verify exact X19/X20/X21 in Core 0's EL0t output buffer
    (emit-imm32 9 +ctx-out-buf+)
    (emit (a64-ldrx 10 9 0))
    (emit-imm32 11 +c1-x19-sent+)
    (emit (a64-cmp-x 10 11))
    (let ((b-bad1 *s293-emit-pc*)) (emit 0)
      (emit (a64-ldrx 10 9 8))
      (emit-imm32 11 +c1-x20-sent+)
      (emit (a64-cmp-x 10 11))
      (let ((b-bad2 *s293-emit-pc*)) (emit 0)
        (emit (a64-ldrx 10 9 16))
        (emit-imm32 11 +c1-x21-sent+)
        (emit (a64-cmp-x 10 11))
        (let ((b-bad3 *s293-emit-pc*)) (emit 0)
          (emit-imm32 10 1)
          (emit (a64-strw 10 21 +rec-c0-ctx-ok+))
          (patch32 b-bad1 (a64-b-ne (ash (- *s293-emit-pc* b-bad1) -2)))
          (patch32 b-bad2 (a64-b-ne (ash (- *s293-emit-pc* b-bad2) -2)))
          (patch32 b-bad3 (a64-b-ne (ash (- *s293-emit-pc* b-bad3) -2))))))

    ;; Verify saved ELR_EL1 is within [c1_loop_start, c1_loop_end]
    (emit (a64-ldrx 10 9 24))                           ; ELR_EL1
    (emit (a64-ldrx 11 20 +mb-c1-loop-start+))
    (emit (a64-cmp-x 10 11))
    (let ((b-lo *s293-emit-pc*)) (emit 0)
      (emit (a64-ldrx 11 20 +mb-c1-loop-end+))
      (emit (a64-cmp-x 10 11))
      (let ((b-hi *s293-emit-pc*)) (emit 0)
        (emit-imm32 10 1)
        (emit (a64-strw 10 21 +rec-c0-elr-ok+))
        (patch32 b-lo (a64-b-lo (ash (- *s293-emit-pc* b-lo) -2)))
        (patch32 b-hi (a64-b-hi (ash (- *s293-emit-pc* b-hi) -2)))))

    ;; 4d) Release Core 1 and resume via SVC #0x2D SetThreadActivity(hdl_core1, Runnable=0)
    (emit-imm32 10 1)
    (emit (a64-strw 10 20 +mb-core1-release+))
    (emit (a64-dsb-ish))
    (emit-imm32 0 +c1-handle+)
    (emit-imm32 1 0)
    (emit (a64-svc +svc-set-act+))
    (emit (a64-strw 0 21 +rec-c0-resume-res+))

    ;; Core 0 record & exit
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-magic+))
    (emit (a64-strw 19 21 +rec-core-id+))
    (emit (a64-dsb-ish))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORE 1 vs CORES 2..3
    ;; ------------------------------------------------------------
    (patch32 b-not0 (a64-b-ne (ash (- *s293-emit-pc* b-not0) -2))))

  (emit (a64-cmp-w-imm 19 1))
  (let ((b-not1 *s293-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 1: Save X22=+shared+, X23=&res[1], load sentinels into X19/X20/X21
    ;; ------------------------------------------------------------
    (emit (a64-add-x-imm 22 20 0))                      ; X22 = +shared+
    (emit (a64-add-x-imm 23 21 0))                      ; X23 = &res[1]
    (emit-imm32 19 +c1-x19-sent+)
    (emit-imm32 20 +c1-x20-sent+)
    (emit-imm32 21 +c1-x21-sent+)
    (emit-imm32 10 1)
    (emit (a64-strw 10 22 +mb-core1-ready+))
    (emit (a64-dsb-ish))

    ;; Live EL0t spin loop (X19/X20/X21 remain live and untouched!)
    (setq *s293-c1-loop-start* *s293-emit-pc*)
    (emit (a64-ldrw 10 22 +mb-core1-release+))
    (setq *s293-c1-loop-end* *s293-emit-pc*)
    (emit (a64-cbz-w 10 (ash (- *s293-c1-loop-start* *s293-emit-pc*) -2)))

    ;; After resume: record X19/X20/X21 and verify intact
    (emit (a64-strw 19 23 +rec-c1-x19+))
    (emit (a64-strw 20 23 +rec-c1-x20+))
    (emit (a64-strw 21 23 +rec-c1-x21+))
    (emit-imm32 10 +c1-x19-sent+)
    (emit (a64-cmp-x 19 10))
    (let ((b-bad1 *s293-emit-pc*)) (emit 0)
      (emit-imm32 10 +c1-x20-sent+)
      (emit (a64-cmp-x 20 10))
      (let ((b-bad2 *s293-emit-pc*)) (emit 0)
        (emit-imm32 10 +c1-x21-sent+)
        (emit (a64-cmp-x 21 10))
        (let ((b-bad3 *s293-emit-pc*)) (emit 0)
          (emit-imm32 10 1)
          (emit (a64-strw 10 23 +rec-c1-intact+))
          (patch32 b-bad1 (a64-b-ne (ash (- *s293-emit-pc* b-bad1) -2)))
          (patch32 b-bad2 (a64-b-ne (ash (- *s293-emit-pc* b-bad2) -2)))
          (patch32 b-bad3 (a64-b-ne (ash (- *s293-emit-pc* b-bad3) -2))))))

    (emit-imm32 9 (logior +done-magic+ 1))
    (emit (a64-strw 9 23 +rec-magic+))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 +rec-core-id+))
    (emit (a64-dsb-ish))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORES 2..3: Record magic & core_id, ExitProcess
    ;; ------------------------------------------------------------
    (patch32 b-not1 (a64-b-ne (ash (- *s293-emit-pc* b-not1) -2))))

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

  ;; NS GICv2 per-core interface + SGI #6/#7 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #6/#7 = #x20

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
  ;; Uses X25..X28 ONLY so EL0t X19..X23 are completely untouched!
  ;; ------------------------------------------------------------------
  (emit-at +el1-irq-spx+)
  (emit-imm32 25 +shared+)
  (emit-imm32 26 +gicc+)
  (emit (a64-ldrw 27 26 #x00C))                         ; W27 = GICC_IAR
  (emit-imm32 28 #x3FF)
  (emit (a64-and-x 28 27 28))                           ; W28 = INTID

  ;; SGI #6: Pause Core 1, save live EL0t context, sleep in WFI until SGI #7
  (emit (a64-cmp-w-imm 28 +sgi-pause+))
  (let ((b-not6 *s293-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi6-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi6-cnt+))
    (emit-atomic-inc 26 27 28)
    ;; Save live EL0t context into EL1-only +kdata+
    (emit-imm32 26 +kdata+)
    (emit (a64-strx 19 26 (+ +k-c1-ctx+ 0)))            ; X19
    (emit (a64-strx 20 26 (+ +k-c1-ctx+ 8)))            ; X20
    (emit (a64-strx 21 26 (+ +k-c1-ctx+ 16)))           ; X21
    (emit (a64-mrs 3 0 4 0 1 27))                       ; ELR_EL1
    (emit (a64-strx 27 26 (+ +k-c1-ctx+ 24)))
    (emit (a64-mrs 3 0 4 1 0 27))                       ; SP_EL0
    (emit (a64-strx 27 26 (+ +k-c1-ctx+ 32)))
    (emit (a64-mrs 3 0 4 0 0 27))                       ; SPSR_EL1
    (emit (a64-strx 27 26 (+ +k-c1-ctx+ 40)))
    (emit (a64-dsb-ish))
    ;; Publish core1_paused = 1
    (emit-imm32 27 1)
    (emit (a64-strw 27 25 +mb-core1-paused+))
    (emit (a64-dsb-ish))
    ;; Enable IRQs so nested SGI #7 (via VBAR_EL1 + #x280) wakes WFI
    (emit (a64-daifclr-irq))
    (let ((pause-loop *s293-emit-pc*))
      (emit-imm32 26 +kdata+)
      (emit (a64-ldrw 27 26 +k-c1-pause-req+))
      (emit (a64-cbz-w 27 0))
      (let ((b-wake (- *s293-emit-pc* 4)))
        (emit (a64-wfi))
        (emit (a64-b (ash (- pause-loop *s293-emit-pc*) -2)))
        (patch32 b-wake (a64-cbz-w 27 (ash (- *s293-emit-pc* b-wake) -2)))))
    ;; Restore EL0t ELR_EL1 and SPSR_EL1 with IRQs masked, then ERET
    (emit (a64-daifset-irq))
    (emit-imm32 26 +kdata+)
    (emit (a64-ldrx 27 26 (+ +k-c1-ctx+ 24)))
    (emit (a64-msr 3 0 4 0 1 27))
    (emit (a64-ldrx 27 26 (+ +k-c1-ctx+ 40)))
    (emit (a64-msr 3 0 4 0 0 27))
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not6 (a64-b-ne (ash (- *s293-emit-pc* b-not6) -2))))

  ;; SGI #7: Resume wakeup
  (emit (a64-cmp-w-imm 28 +sgi-resume+))
  (let ((b-not7 *s293-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))                       ; GICC_EOIR = IAR
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s293-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s293-emit-pc*)) (emit 0)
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
  (let ((b-unexp *s293-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x2E: GetThreadId(handle=W0) -> X0=res, X1=100+core_id
    (emit (a64-cmp-w-imm 15 +svc-get-tid+))
    (let ((b-next *s293-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-tid-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 1))                      ; MPIDR_EL1
      (emit (a64-and-w-3 1 1))                          ; core_id
      (emit (a64-add-w-imm 1 1 +tid-base+))             ; 100..103
      (emit-imm32 0 +res-ok+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s293-emit-pc* b-next) -2))))

    ;; SVC #0x2F: GetProcessId(handle=W0) -> X0=res, X1=+pid-val+
    (emit (a64-cmp-w-imm 15 +svc-get-pid+))
    (let ((b-next *s293-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-pid-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 0 +res-ok+)
      (emit-imm32 1 +pid-val+)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s293-emit-pc* b-next) -2))))

    ;; SVC #0x2A: GetSystemInfo(type=W0, handle=W1, sub_id=W2) -> X0=res, X1=val
    (emit (a64-cmp-w-imm 15 +svc-sysinfo+))
    (let ((b-next *s293-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-sysinfo-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-cmp-w-imm 0 0))
      (let ((b-not0 *s293-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+)
        (emit-imm64 1 +tot-mem-val+)
        (emit (a64-eret))
        (patch32 b-not0 (a64-b-ne (ash (- *s293-emit-pc* b-not0) -2))))
      (emit (a64-cmp-w-imm 0 1))
      (let ((b-not1 *s293-emit-pc*)) (emit 0)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +used-mem-val+)
        (emit (a64-eret))
        (patch32 b-not1 (a64-b-ne (ash (- *s293-emit-pc* b-not1) -2))))
      (emit-imm32 0 +res-inv-arg+)
      (emit-imm32 1 0)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s293-emit-pc* b-next) -2))))

    ;; SVC #0x27: OutputDebugString(ptr=W0, len=W1) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-dbg-str+))
    (let ((b-next *s293-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-dbg-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-cmp-w-imm 1 8))
      (let ((b-bad *s293-emit-pc*)) (emit 0)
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
        (patch32 b-bad (a64-b-ne (ash (- *s293-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-arg+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s293-emit-pc* b-next) -2))))

    ;; SVC #0x2D: SetThreadActivity(handle=W0, activity=W1) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-set-act+))
    (let ((b-next *s293-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-activity-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +c1-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad-hdl *s293-emit-pc*)) (emit 0)
        (emit (a64-cmp-w-imm 1 1))
        (let ((b-not-pause *s293-emit-pc*)) (emit 0)
          ;; Paused=1: set pause_req=1, clear core1_paused=0, fire SGI #6 to Core 1
          (emit-imm32 10 +kdata+)
          (emit-imm32 12 1)
          (emit (a64-strw 12 10 +k-c1-pause-req+))
          (emit-imm32 10 +shared+)
          (emit-imm32 12 0)
          (emit (a64-strw 12 10 +mb-core1-paused+))
          (emit (a64-dsb-ish))
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-c1-6+)
          (emit (a64-strw 12 11 #xF00))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-not-pause (a64-b-ne (ash (- *s293-emit-pc* b-not-pause) -2))))
        (emit (a64-cmp-w-imm 1 0))
        (let ((b-bad-act *s293-emit-pc*)) (emit 0)
          ;; Runnable=0: clear pause_req=0, fire SGI #7 to Core 1
          (emit-imm32 10 +kdata+)
          (emit-imm32 12 0)
          (emit (a64-strw 12 10 +k-c1-pause-req+))
          (emit (a64-dsb-ish))
          (emit-imm32 11 +gicd+)
          (emit-imm32 12 +sgir-c1-7+)
          (emit (a64-strw 12 11 #xF00))
          (emit (a64-dsb-ish))
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-bad-act (a64-b-ne (ash (- *s293-emit-pc* b-bad-act) -2)))
          (emit-imm32 0 +res-inv-arg+)
          (emit (a64-eret)))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s293-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s293-emit-pc* b-next) -2))))

    ;; SVC #0x34: GetThreadContext3(out_buf=W0, handle=W1) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-get-ctx3+))
    (let ((b-next *s293-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-getctx-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit-imm32 12 +c1-handle+)
      (emit (a64-cmp-w 1 12))
      (let ((b-bad-hdl *s293-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        ;; Copy X19, X20, X21, ELR_EL1, SP_EL0 (5 x 64-bit) to out_buf
        (dotimes (i 5)
          (let ((off (* i 8)))
            (emit (a64-ldrx 12 10 (+ +k-c1-ctx+ off)))
            (emit (a64-strx 12 0 off))))
        (emit (a64-dsb-ish))
        (emit-imm32 0 +res-ok+)
        (emit (a64-eret))
        (patch32 b-bad-hdl (a64-b-ne (ash (- *s293-emit-pc* b-bad-hdl) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s293-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s293-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s293-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD2930000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s293-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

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
  (w64 (+ +shared+ +mb-c1-loop-start+) *s293-c1-loop-start*)
  (w64 (+ +shared+ +mb-c1-loop-end+) *s293-c1-loop-end*)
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
    (check "All 4 cores GetThreadId (100..103), GetProcessId (#x51), GetSystemInfo, and OutputDebugString (NX293_OK)"
           (list (r32 (+ rb0 +rec-tid-res+)) (r32 (+ rb1 +rec-tid-res+))
                 (r32 (+ rb2 +rec-tid-res+)) (r32 (+ rb3 +rec-tid-res+))
                 (r32 (+ rb0 +rec-tid-val+)) (r32 (+ rb1 +rec-tid-val+))
                 (r32 (+ rb2 +rec-tid-val+)) (r32 (+ rb3 +rec-tid-val+))
                 (r32 (+ rb0 +rec-pid-res+)) (r32 (+ rb1 +rec-pid-res+))
                 (r32 (+ rb2 +rec-pid-res+)) (r32 (+ rb3 +rec-pid-res+))
                 (r32 (+ rb0 +rec-pid-val+)) (r32 (+ rb1 +rec-pid-val+))
                 (r32 (+ rb2 +rec-pid-val+)) (r32 (+ rb3 +rec-pid-val+))
                 (r32 (+ rb0 +rec-c0-si0-res+)) (r64 (+ rb0 +rec-c0-si0-lo+))
                 (r32 (+ rb0 +rec-c0-si1-res+)) (r32 (+ rb0 +rec-c0-si1-val+))
                 (r32 (+ rb0 +rec-c0-si2-res+))
                 (r32 (+ rb0 +rec-c0-dbg-res+))
                 (r32 (+ +kdata+ +k-dbg-len+))
                 (read-ascii-string (+ +kdata+ +k-dbg-buf+) 8)
                 (r32 (+ +shared+ +mb-tid-cnt+))
                 (r32 (+ +shared+ +mb-pid-cnt+))
                 (r32 (+ +shared+ +mb-sysinfo-cnt+))
                 (r32 (+ +shared+ +mb-dbg-cnt+))
                 (r32 (+ +shared+ +mb-dbg-len+)))
           (list +res-ok+ +res-ok+ +res-ok+ +res-ok+
                 100 101 102 103
                 +res-ok+ +res-ok+ +res-ok+ +res-ok+
                 +pid-val+ +pid-val+ +pid-val+ +pid-val+
                 +res-ok+ +tot-mem-val+
                 +res-ok+ +used-mem-val+
                 +res-inv-arg+
                 +res-ok+
                 8 +dbg-str+
                 4 4 3 1 8))

    (let ((ctx-elr (r64 (+ +ctx-out-buf+ 24))))
      (check "Thread Pause/Resume (SVC #0x2D, SGI #6/#7) and live GetThreadContext3 (SVC #0x34)"
             (list (r32 (+ rb0 +rec-c0-pause-res+))
                   (r32 (+ rb0 +rec-c0-getctx-res+))
                   (r32 (+ rb0 +rec-c0-ctx-ok+))
                   (r32 (+ rb0 +rec-c0-elr-ok+))
                   (r32 (+ rb0 +rec-c0-resume-res+))
                   (r64 (+ +ctx-out-buf+ 0))
                   (r64 (+ +ctx-out-buf+ 8))
                   (r64 (+ +ctx-out-buf+ 16))
                   (and (>= ctx-elr *s293-c1-loop-start*)
                        (<= ctx-elr *s293-c1-loop-end*))
                   (r32 (+ rb1 +rec-c1-x19+))
                   (r32 (+ rb1 +rec-c1-x20+))
                   (r32 (+ rb1 +rec-c1-x21+))
                   (r32 (+ rb1 +rec-c1-intact+))
                   (r32 (+ rb0 +rec-magic+)) (r32 (+ rb1 +rec-magic+))
                   (r32 (+ rb2 +rec-magic+)) (r32 (+ rb3 +rec-magic+))
                   (r32 (+ rb0 +rec-core-id+)) (r32 (+ rb1 +rec-core-id+))
                   (r32 (+ rb2 +rec-core-id+)) (r32 (+ rb3 +rec-core-id+))
                   (r32 (+ +shared+ +mb-activity-cnt+))
                   (r32 (+ +shared+ +mb-getctx-cnt+))
                   (>= (r32 (+ +shared+ +mb-sgi6-cnt+)) 1)
                   (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1))
             (list +res-ok+ +res-ok+ 1 1 +res-ok+
                   +c1-x19-sent+ +c1-x20-sent+ +c1-x21-sent+
                   t
                   +c1-x19-sent+ +c1-x20-sent+ +c1-x21-sent+ 1
                   +done-magic+ (logior +done-magic+ 1)
                   (logior +done-magic+ 2) (logior +done-magic+ 3)
                   0 1 2 3
                   2 1 t t))))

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

  (when (zerop *s293-fails*)
    (format t "nx_coldboot_smp4_horizon_thread_activity_context_debug_slice293: all passed~%")))

(run-test)
