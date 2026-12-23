;;;; coldboot_smp4_horizon_debug_active_process_rw_mem_slice302.lisp - Slice 302:
;;;;   4-Core SMP Switch/NX LLE Horizon Cross-Process Debugger SVCs:
;;;;   SVC #0x60 DebugActiveProcess + SVC #0x63 GetDebugEvent
;;;;   + SVC #0x6A ReadDebugProcessMemory + SVC #0x6B WriteDebugProcessMemory
;;;;   + SVC #0x64 ContinueDebugEvent across ASID=1 Debugger <-> ASID=2 Debuggee
;;;;
;;;; Proves end-to-end:
;;;;   1. All 4 cores boot BPMP -> EL3 -> NS EL2h (CNTVOFF_EL2) -> NS EL1h
;;;;      (CNTKCTL_EL1 = 3, ASID=1, TTBR0_EL1 = (1<<48) | +pt-l1-parent+) -> EL0t.
;;;;   2. Launch Child (ASID=2) & Attach Debugger (SVC #0x60, SVC #0x63):
;;;;      - Core 0 (Debugger, PID=1, ASID=1) launches Child (PID=2, ASID=2,
;;;;        Cores 1..3) via SVC #0x79 CreateProcess / SVC #0x7A StartProcess.
;;;;      - Child switches TTBR0_EL1 to ASID=2, writes #xC0DE0302 into its private
;;;;        VA #x8003E000 (PA #x80058000), and signals readiness.
;;;;      - Debugger writes #x11110302 into its OWN VA #x8003E000 (PA #x80057000).
;;;;      - Core 0 calls SVC #0x60 DebugActiveProcess(pid=2) -> returns Debug
;;;;        handle #x000C0001 and enqueues AttachProcess event (type=0, pid=2).
;;;;      - Core 0 calls SVC #0x63 GetDebugEvent(out_buf, #x000C0001) -> type=0,
;;;;        pid=2; second GetDebugEvent returns ERR_NO_MORE_EVENTS (#x8C01).
;;;;   3. Cross-ASID Memory Inspection & Patching (SVC #0x6A, #0x6B, #0x64):
;;;;      - Core 0 calls SVC #0x6A ReadDebugProcessMemory(dst_buf, #x000C0001,
;;;;        #x8003E000, 4) -> EL1 walks Child's L1->L2->L3 tables to PA #x80058000
;;;;        and copies #xC0DE0302 into Debugger's buffer.
;;;;      - Core 0 calls SVC #0x6B WriteDebugProcessMemory(#x000C0001, src_buf,
;;;;        #x8003E000, 4) -> writes #x7A7C0302 to Child's PA #x80058000 while
;;;;        leaving Debugger's own VA #x8003E000 untouched as #x11110302.
;;;;      - Core 0 calls SVC #0x64 ContinueDebugEvent(#x000C0001) -> wakes
;;;;        Cores 1..3 via SGI #6 -> Child reads VA #x8003E000 and verifies
;;;;        live patch #x7A7C0302, checks monotonic CNTVCT_EL0, exits cleanly.
;;;;      - Core 0 closes #x000C0001 & #x000B0001 (SVC #0x16) and exits (SVC #0x07).
;;;;   4. Final checks: PMC_SCRATCH3=4, PMC_SCRATCH4=#xD3020000,
;;;;      parent_val=#x11110302, dbg_read_val=#xC0DE0302,
;;;;      child_patched_val=#x7A7C0302, dbg_attach_cnt=1, dbg_evt_cnt=2,
;;;;      dbg_read_cnt=1, dbg_write_cnt=1, dbg_cont_cnt=1,
;;;;      sgi6_cnt>=1, sgi7_cnt>=1, zero unexpected faults, integer *soc-unmapped* == 0.

(defpackage :test-nx-smp4-horizon-debug-active-process-rw-mem-slice302
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-smp4-horizon-debug-active-process-rw-mem-slice302)

(defvar *s302-fails* 0)
(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn
        (incf *s302-fails*)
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

;; Private per-process page (SAME VA #x8003E000, DISTINCT PAs!)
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

;; GICv2 SGI #6 (ContinueDebugEvent) & SGI #7 (StartProcess)
(defconstant +sgi-cont+      6)
(defconstant +sgi-start+     7)
(defconstant +isenabler0+    #x000000C0) ; SGI #6 & SGI #7
(defconstant +iprio-r1+      #x20200000) ; ID 6 = #x20, ID 7 = #x20
(defconstant +sgir-sec-6+    #x000E8006) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=6
(defconstant +sgir-sec-7+    #x000E8007) ; TargetList=CPU1..3 (0xE), NSATT=1, INTID=7

;; Test markers & Horizon constants
(defconstant +boot-seed+         #xB3020004)
(defconstant +done-mark+         #xD3020000)
(defconstant +done-magic+        #x44424700) ; "DBG\0"
(defconstant +parent-val+        #x11110302)
(defconstant +child-init-val+    #xC0DE0302)
(defconstant +child-patched-val+ #x7A7C0302)

(defconstant +res-ok+            #x0000)
(defconstant +res-no-more-evts+  #x8C01) ; ERR_NO_MORE_EVENTS
(defconstant +res-inv-arg+       #xE001)
(defconstant +res-inv-hdl+       #xE401)
(defconstant +res-inv-state+     #xE601)

(defconstant +proc-handle+   #x000B0001)
(defconstant +dbg-handle+    #x000C0001)
(defconstant +parent-pid+    1)
(defconstant +child-pid+     2)
(defconstant +parent-asid+   1)
(defconstant +child-asid+    2)
(defconstant +main-prio+     44)
(defconstant +stack-size+    #x1000)

(defconstant +proc-state-created+ 0)
(defconstant +proc-state-running+ 1)
(defconstant +dbg-evt-attach+     0) ; AttachProcess

;; SVCs
(defconstant +svc-exit+            #x07)
(defconstant +svc-procnum+         #x10)
(defconstant +svc-close-hdl+       #x16)
(defconstant +svc-wait-sync+       #x18)
(defconstant +svc-dbg-active-proc+ #x60)
(defconstant +svc-get-dbg-evt+     #x63)
(defconstant +svc-cont-dbg-evt+    #x64)
(defconstant +svc-read-dbg-mem+    #x6A)
(defconstant +svc-write-dbg-mem+   #x6B)
(defconstant +svc-create-proc+     #x79)
(defconstant +svc-start-proc+      #x7A)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+         #x000) ; 4 words
(defconstant +mb-el2-cur+         #x010) ; 4 words
(defconstant +mb-el1-cur+         #x020) ; 4 words
(defconstant +mb-el1-tls+         #x030) ; 4 words
(defconstant +mb-cntvoff-exp+     #x040) ; 4 words
(defconstant +mb-svc-done-cnt+    #x050)
(defconstant +mb-done-flag+       #x054)
(defconstant +mb-unexp-cnt+       #x058)
(defconstant +mb-unexp-esr+       #x05C)
(defconstant +mb-unexp-el+        #x060)
(defconstant +mb-sgi6-cnt+        #x064)
(defconstant +mb-sgi6-last-iar+   #x068)
(defconstant +mb-sgi7-cnt+        #x06C)
(defconstant +mb-sgi7-last-iar+   #x070)
(defconstant +mb-procnum-cnt+     #x074)
(defconstant +mb-create-proc-cnt+ #x078)
(defconstant +mb-start-proc-cnt+  #x07C)
(defconstant +mb-close-hdl-cnt+   #x080)
(defconstant +mb-child-ready-cnt+ #x084)
(defconstant +mb-dbg-attach-cnt+  #x088)
(defconstant +mb-dbg-evt-cnt+     #x08C)
(defconstant +mb-parent-asid+     #x090) ; 4 words
(defconstant +mb-child-asid+      #x0A0) ; 4 words
(defconstant +mb-dbg-read-cnt+    #x0B0)
(defconstant +mb-dbg-write-cnt+   #x0B4)
(defconstant +mb-dbg-cont-cnt+    #x0B8)

;; Debugger EL0/EL1 shared buffers (inside +shared+ page, AP=01)
(defconstant +dbg-evt-buf+        (+ +shared+ #x100)) ; +0=type, +4=pid
(defconstant +dbg-read-buf+       (+ +shared+ #x110)) ; +0=u32 read value
(defconstant +dbg-write-buf+      (+ +shared+ #x120)) ; +0=u32 write value

;; Per-core result record offsets (+res-base+ + core_id * #x100)
(defconstant +rec-procnum-ok+      #x00)
(defconstant +rec-done-magic+      #x04)
;; Core 0 (Debugger)
(defconstant +rec-c0-create-res+   #x10)
(defconstant +rec-c0-proc-hdl+     #x14)
(defconstant +rec-c0-start-res+    #x18)
(defconstant +rec-c0-attach-res+   #x1C)
(defconstant +rec-c0-dbg-hdl+      #x20)
(defconstant +rec-c0-evt0-res+     #x24)
(defconstant +rec-c0-evt0-type+    #x28)
(defconstant +rec-c0-evt0-pid+     #x2C)
(defconstant +rec-c0-evt1-res+     #x30)
(defconstant +rec-c0-read-res+     #x34)
(defconstant +rec-c0-read-val+     #x38)
(defconstant +rec-c0-write-res+    #x3C)
(defconstant +rec-c0-parent-val+   #x40)
(defconstant +rec-c0-cont-res+     #x44)
(defconstant +rec-c0-close-dbg+    #x48)
(defconstant +rec-c0-close-proc+   #x4C)
;; Cores 1..3 (Child / Debuggee)
(defconstant +rec-sec-start-wres+  #x50)
(defconstant +rec-sec-init-val+    #x54)
(defconstant +rec-sec-init-ok+     #x58)
(defconstant +rec-sec-cont-wres+   #x5C)
(defconstant +rec-sec-patch-val+   #x60)
(defconstant +rec-sec-patch-ok+    #x64)
(defconstant +rec-sec-tick-ok+     #x68)

;; EL1-only kernel state (+kdata+)
(defconstant +k-proc-open+     #x00)
(defconstant +k-proc-pid+      #x04)
(defconstant +k-proc-asid+     #x08)
(defconstant +k-proc-state+    #x0C) ; 0=Created, 1=Running
(defconstant +k-proc-prio+     #x10)
(defconstant +k-proc-stack+    #x14)
(defconstant +k-dbg-open+      #x18)
(defconstant +k-dbg-pid+       #x1C)
(defconstant +k-dbg-evt-pend+  #x20)
(defconstant +k-dbg-evt-type+  #x24)
(defconstant +k-dbg-evt-pid+   #x28)
(defconstant +k-dbg-cont+      #x2C)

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
(defun a64-tlbi-aside1is (rt)     (logior #xD5088340 (logand rt 31)))
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-cc (off-words)       (logior #x54000003 (ash (logand off-words #x7FFFF) 5)))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-w (rt off-w)       (logior #x34000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-cbz-x (rt off-w)       (logior #xB4000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x (rd rn rm)       (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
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
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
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
(defvar *s302-emit-pc* 0)
(defun emit-at (addr) (setq *s302-emit-pc* addr))
(defun patch32 (addr insn) (w32 addr insn))
(defun emit (insn)
  (w32 *s302-emit-pc* insn)
  (incf *s302-emit-pc* 4))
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
  (let ((loop *s302-emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- loop *s302-emit-pc*) -2)))))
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
    (push *s302-emit-pc* fail-patches)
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
    (push *s302-emit-pc* fail-patches)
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
    (push *s302-emit-pc* fail-patches)
    (emit 0)
    (emit (a64-and-x 11 11 16))
    ;; Add page offset: va & #xFFF
    (emit-imm32 13 #xFFF)
    (emit (a64-and-x 12 2 13))
    (emit (a64-add-x 11 11 12))
    fail-patches))

;; Build distinct Parent (ASID=1) and Child (ASID=2) Stage-1 4 KiB page tables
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
      (w64 (+ l3d0 (* #x21 8)) (logior +tls-base+ +pte-el0-rw+))))
  ;; Parent's private VA #x8003E000 -> PA #x80057000 (nG=1, EL0 RW)
  (w64 (+ +pt-l3d0-parent+ (* +priv-l3-idx+ 8))
       (logior +parent-priv-pa+ +pte-el0-ng-rw+))
  ;; Child's private VA #x8003E000 -> initially UNMAPPED (0); mapped by SVC #0x79 CreateProcess!
  (w64 (+ +pt-l3d0-child+ (* +priv-l3-idx+ 8)) 0))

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

;; Stage 2a: 4-Core EL3 (verbatim from slice301)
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
  (let ((b-sec *s302-emit-pc*))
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
    (patch32 b-sec (a64-b-ne (ash (- *s302-emit-pc* b-sec) -2))))

  ;; Per-core banked GICv2 SGI #6 & #7 config & GICC enable
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 = SGI #6 & #7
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
;; Uses X19..X24 across SVCs (X25..X28 reserved for IRQ handler).
(defun emit-el0-user ()
  (emit-at +el0-entry+)
  (emit (a64-svc +svc-procnum+))
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = core_id (0..3)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +res-base+)
  (emit (a64-add-x-lsl 21 21 19 8))                     ; X21 = rec base
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +rec-procnum-ok+))

  ;; Branch: Core 0 = Debugger (ASID=1), Cores 1..3 = Child / Debuggee (ASID=2)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *s302-emit-pc*)) (emit 0)

    ;; ------------------------------------------------------------
    ;; CORE 0: Debugger Process (PID=1, ASID=1)
    ;; ------------------------------------------------------------
    ;; 1. SVC #0x79 CreateProcess(pid=2, asid=2) -> X0=res, X1=proc_hdl
    (emit-imm32 0 +child-pid+)
    (emit-imm32 1 +child-asid+)
    (emit (a64-svc +svc-create-proc+))
    (emit (a64-strw 0 21 +rec-c0-create-res+))
    (emit (a64-strw 1 21 +rec-c0-proc-hdl+))
    (emit (a64-add-x-imm 22 1 0))                       ; X22 = proc_hdl

    ;; 2. Write #x11110302 to Debugger's private VA #x8003E000 (PA #x80057000)
    (emit-imm32 23 +proc-priv-va+)
    (emit-imm32 9 +parent-val+)
    (emit (a64-strw 9 23 0))
    (emit (a64-dsb-ish))

    ;; 3. SVC #0x7A StartProcess(proc_hdl, main_prio=44, stack_size=#x1000)
    (emit (a64-add-x-imm 0 22 0))
    (emit-imm32 1 +main-prio+)
    (emit-imm32 2 +stack-size+)
    (emit (a64-svc +svc-start-proc+))
    (emit (a64-strw 0 21 +rec-c0-start-res+))

    ;; 4. Wait until all 3 Child cores wrote #xC0DE0302 to their VA #x8003E000
    (let ((spin *s302-emit-pc*))
      (emit (a64-ldrw 9 20 +mb-child-ready-cnt+))
      (emit (a64-cmp-w-imm 9 3))
      (emit (a64-b-ne (ash (- spin *s302-emit-pc*) -2))))
    (emit (a64-dsb-ish))

    ;; 5. SVC #0x60 DebugActiveProcess(pid=2) -> X0=res, X1=dbg_hdl (#x000C0001)
    (emit-imm32 0 +child-pid+)
    (emit (a64-svc +svc-dbg-active-proc+))
    (emit (a64-strw 0 21 +rec-c0-attach-res+))
    (emit (a64-strw 1 21 +rec-c0-dbg-hdl+))
    (emit (a64-add-x-imm 24 1 0))                       ; X24 = dbg_hdl

    ;; 6. SVC #0x63 GetDebugEvent(out_buf, dbg_hdl) -> AttachProcess (type=0, pid=2)
    (emit-imm32 0 +dbg-evt-buf+)
    (emit (a64-add-x-imm 1 24 0))
    (emit (a64-svc +svc-get-dbg-evt+))
    (emit (a64-strw 0 21 +rec-c0-evt0-res+))
    (emit-imm32 10 +dbg-evt-buf+)
    (emit (a64-ldrw 9 10 0))
    (emit (a64-strw 9 21 +rec-c0-evt0-type+))
    (emit (a64-ldrw 9 10 4))
    (emit (a64-strw 9 21 +rec-c0-evt0-pid+))

    ;; 7. Second SVC #0x63 GetDebugEvent(out_buf, dbg_hdl) -> ERR_NO_MORE_EVENTS (#x8C01)
    (emit-imm32 0 +dbg-evt-buf+)
    (emit (a64-add-x-imm 1 24 0))
    (emit (a64-svc +svc-get-dbg-evt+))
    (emit (a64-strw 0 21 +rec-c0-evt1-res+))

    ;; 8. SVC #0x6A ReadDebugProcessMemory(dst_buf, dbg_hdl, child_va=#x8003E000, size=4)
    (emit-imm32 0 +dbg-read-buf+)
    (emit (a64-add-x-imm 1 24 0))
    (emit-imm32 2 +proc-priv-va+)
    (emit-imm32 3 4)
    (emit (a64-svc +svc-read-dbg-mem+))
    (emit (a64-strw 0 21 +rec-c0-read-res+))
    (emit-imm32 10 +dbg-read-buf+)
    (emit (a64-ldrw 9 10 0))
    (emit (a64-strw 9 21 +rec-c0-read-val+))

    ;; 9. SVC #0x6B WriteDebugProcessMemory(dbg_hdl, src_buf, child_va=#x8003E000, size=4)
    (emit-imm32 10 +dbg-write-buf+)
    (emit-imm32 9 +child-patched-val+)
    (emit (a64-strw 9 10 0))
    (emit (a64-dsb-ish))
    (emit (a64-add-x-imm 0 24 0))
    (emit-imm32 1 +dbg-write-buf+)
    (emit-imm32 2 +proc-priv-va+)
    (emit-imm32 3 4)
    (emit (a64-svc +svc-write-dbg-mem+))
    (emit (a64-strw 0 21 +rec-c0-write-res+))

    ;; 10. Verify Debugger's own VA #x8003E000 (PA #x80057000) is STILL #x11110302
    (emit (a64-ldrw 9 23 0))
    (emit (a64-strw 9 21 +rec-c0-parent-val+))

    ;; 11. SVC #0x64 ContinueDebugEvent(dbg_hdl) -> wakes Cores 1..3 via SGI #6
    (emit (a64-add-x-imm 0 24 0))
    (emit (a64-svc +svc-cont-dbg-evt+))
    (emit (a64-strw 0 21 +rec-c0-cont-res+))

    ;; 12. SVC #0x16 CloseHandle(#x000C0001) & CloseHandle(#x000B0001)
    (emit (a64-add-x-imm 0 24 0))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-c0-close-dbg+))
    (emit (a64-add-x-imm 0 22 0))
    (emit (a64-svc +svc-close-hdl+))
    (emit (a64-strw 0 21 +rec-c0-close-proc+))

    ;; 13. Done magic & ExitProcess
    (emit-imm32 9 +done-magic+)
    (emit (a64-strw 9 21 +rec-done-magic+))
    (emit (a64-svc +svc-exit+))
    (emit (a64-b 0))

    ;; ------------------------------------------------------------
    ;; CORES 1..3: Child / Debuggee Process (PID=2, ASID=2)
    ;; ------------------------------------------------------------
    (patch32 b-sec (a64-b-ne (ash (- *s302-emit-pc* b-sec) -2)))

    ;; 1. Wait for StartProcess (SGI #7); EL1 switches TTBR0_EL1 to ASID=2 + TLBI ASIDE1IS
    (emit-imm32 0 0)
    (emit-imm32 1 1)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-sec-start-wres+))

    ;; 2. Write initial secret #xC0DE0302 to VA #x8003E000 (PA #x80058000) & read back
    (emit-imm32 23 +proc-priv-va+)
    (emit-imm32 9 +child-init-val+)
    (emit (a64-strw 9 23 0))
    (emit (a64-dsb-ish))
    (emit (a64-ldrw 10 23 0))
    (emit (a64-strw 10 21 +rec-sec-init-val+))
    (emit (a64-cmp-w 10 9))
    (let ((b-bad *s302-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (emit (a64-strw 11 21 +rec-sec-init-ok+))
      (patch32 b-bad (a64-b-ne (ash (- *s302-emit-pc* b-bad) -2))))

    ;; 3. Signal Child ready so Debugger can attach, inspect, and patch
    (emit-imm32 11 (+ +shared+ +mb-child-ready-cnt+))
    (emit-atomic-inc 11 12 13)
    (emit (a64-dsb-ish))

    ;; 4. Wait for ContinueDebugEvent (SGI #6)
    (emit-imm32 0 1)
    (emit-imm32 1 1)
    (emit (a64-svc +svc-wait-sync+))
    (emit (a64-strw 0 21 +rec-sec-cont-wres+))

    ;; 5. Verify VA #x8003E000 was live-patched to #x7A7C0302
    (emit (a64-dsb-ish))
    (emit (a64-ldrw 10 23 0))
    (emit (a64-strw 10 21 +rec-sec-patch-val+))
    (emit-imm32 9 +child-patched-val+)
    (emit (a64-cmp-w 10 9))
    (let ((b-pbad *s302-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (emit (a64-strw 11 21 +rec-sec-patch-ok+))
      (patch32 b-pbad (a64-b-ne (ash (- *s302-emit-pc* b-pbad) -2))))

    ;; 6. Verify monotonic CNTVCT_EL0
    (emit (a64-mrs 3 3 14 0 2 9))
    (emit (a64-isb))
    (emit (a64-mrs 3 3 14 0 2 10))
    (emit (a64-cmp-x 10 9))
    (let ((b-tbad *s302-emit-pc*)) (emit 0)
      (emit-imm32 11 1)
      (emit (a64-strw 11 21 +rec-sec-tick-ok+))
      (patch32 b-tbad (a64-b-cc (ash (- *s302-emit-pc* b-tbad) -2))))

    ;; 7. Done magic & ExitProcess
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
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 (EL0VCTEN | EL0PCTEN)

  ;; Enable Stage-1 MMU in Parent address space (ASID = 1)
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))
  (emit-imm64 9 (logior (ash +parent-asid+ 48) +pt-l1-parent+))
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1 = (1<<48) | +pt-l1-parent+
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

  ;; NS GICv2 per-core interface + SGI #6 & #7 priority (#x20)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +iprio-r1+)
  (emit (a64-strw 9 8 #x404))                           ; GICD_IPRIORITYR1: SGI #6 & #7 = #x20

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

  ;; SGI #6 (ContinueDebugEvent wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-cont+))
  (let ((b-not6 *s302-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi6-last-iar+))
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi6-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not6 (a64-b-ne (ash (- *s302-emit-pc* b-not6) -2))))

  ;; SGI #7 (StartProcess wakeup)
  (emit (a64-cmp-w-imm 28 +sgi-start+))
  (let ((b-not7 *s302-emit-pc*)) (emit 0)
    (emit (a64-strw 27 25 +mb-sgi7-last-iar+))
    (emit (a64-strw 27 26 #x010))
    (emit (a64-add-x-imm 26 25 +mb-sgi7-cnt+))
    (emit-atomic-inc 26 27 28)
    (emit (a64-dsb-ish))
    (emit (a64-isb))
    (emit (a64-eret))
    (patch32 b-not7 (a64-b-ne (ash (- *s302-emit-pc* b-not7) -2))))

  ;; Ignore spurious GICv2 IAR (INTID = 1023 / #x3FF)
  (emit (a64-cmp-w-imm 28 #x3FF))
  (let ((b-unexp-irq *s302-emit-pc*)) (emit 0)
    (emit (a64-eret))
    (patch32 b-unexp-irq (a64-b-ne (ash (- +el1-unexp+ b-unexp-irq) -2))))

  ;; ------------------------------------------------------------------
  ;; Lower-EL Sync Handler (VBAR_EL1 + #x400)
  ;; Uses X9..X18 only; preserves EL0t X19..X24 across all SVCs!
  ;; ------------------------------------------------------------------
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 14))                         ; X14 = ESR_EL1
  (emit (a64-lsr-x-imm 15 14 26))                       ; W15 = EC
  (emit (a64-cmp-w-imm 15 #x15))                        ; Must be SVC64
  (let ((b-unexp *s302-emit-pc*)) (emit 0)
    (emit-imm32 15 #xFFFF)
    (emit (a64-and-x 15 14 15))                         ; W15 = imm16

    ;; SVC #0x10: GetCurrentProcessorNumber() -> X0 = core_id
    (emit (a64-cmp-w-imm 15 +svc-procnum+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 11 (+ +shared+ +mb-procnum-cnt+))
      (emit-atomic-inc 11 12 13)
      (emit (a64-mrs 3 0 0 0 5 0))
      (emit (a64-and-w-3 0 0))
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x79: CreateProcess(pid=W0, asid=W1) -> X0=res, X1=proc_hdl
    (emit (a64-cmp-w-imm 15 +svc-create-proc+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-proc-open+))
      (emit (a64-cbnz-w 12 0))
      (let ((b-busy (- *s302-emit-pc* 4)))
        (emit-imm32 11 1)
        (emit (a64-strw 11 10 +k-proc-open+))
        (emit (a64-strw 0 10 +k-proc-pid+))
        (emit (a64-strw 1 10 +k-proc-asid+))
        (emit-imm32 11 +proc-state-created+)
        (emit (a64-strw 11 10 +k-proc-state+))
        ;; Map Child's private L3[#x3E] -> +child-priv-pa+ (nG=1, EL0 RW)
        (emit-imm32 11 (+ +pt-l3d0-child+ (* +priv-l3-idx+ 8)))
        (emit-imm64 12 (logior +child-priv-pa+ +pte-el0-ng-rw+))
        (emit (a64-strx 12 11 0))
        (emit (a64-dsb-ish))
        (emit-imm32 11 (+ +shared+ +mb-create-proc-cnt+))
        (emit-atomic-inc 11 12 13)
        (emit-imm32 0 +res-ok+)
        (emit-imm32 1 +proc-handle+)
        (emit (a64-eret))
        (patch32 b-busy (a64-cbnz-w 12 (ash (- *s302-emit-pc* b-busy) -2)))
        (emit-imm32 0 +res-inv-state+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x7A: StartProcess(hdl=W0, main_prio=W1, stack_size=W2) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-start-proc+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s302-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-proc-state+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-state (- *s302-emit-pc* 4)))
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
          (patch32 b-state (a64-cbnz-w 12 (ash (- *s302-emit-pc* b-state) -2)))
          (emit-imm32 0 +res-inv-state+)
          (emit (a64-eret)))
        (patch32 b-bad (a64-b-ne (ash (- *s302-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x60: DebugActiveProcess(pid=W0) -> X0=res, X1=dbg_hdl
    (emit (a64-cmp-w-imm 15 +svc-dbg-active-proc+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-ldrw 12 10 +k-proc-pid+))
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s302-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-busy (- *s302-emit-pc* 4)))
          (emit-imm32 11 1)
          (emit (a64-strw 11 10 +k-dbg-open+))
          (emit (a64-strw 0 10 +k-dbg-pid+))
          ;; Enqueue AttachProcess event (type=0, pid=2)
          (emit (a64-strw 11 10 +k-dbg-evt-pend+))
          (emit-imm32 11 +dbg-evt-attach+)
          (emit (a64-strw 11 10 +k-dbg-evt-type+))
          (emit (a64-strw 0 10 +k-dbg-evt-pid+))
          (emit (a64-dsb-ish))
          (emit-imm32 11 (+ +shared+ +mb-dbg-attach-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit-imm32 1 +dbg-handle+)
          (emit (a64-eret))
          (patch32 b-busy (a64-cbnz-w 12 (ash (- *s302-emit-pc* b-busy) -2)))
          (emit-imm32 0 +res-inv-state+)
          (emit-imm32 1 0)
          (emit (a64-eret)))
        (patch32 b-bad (a64-b-ne (ash (- *s302-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-arg+)
        (emit-imm32 1 0)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x63: GetDebugEvent(out_buf=X0, dbg_hdl=W1) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-get-dbg-evt+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 1 12))
      (let ((b-bad *s302-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s302-emit-pc* 4)))
          (emit-imm32 11 (+ +shared+ +mb-dbg-evt-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit (a64-ldrw 12 10 +k-dbg-evt-pend+))
          (emit (a64-cbz-w 12 0))
          (let ((b-empty (- *s302-emit-pc* 4)))
            (emit (a64-ldrw 11 10 +k-dbg-evt-type+))
            (emit (a64-strw 11 0 0))
            (emit (a64-ldrw 11 10 +k-dbg-evt-pid+))
            (emit (a64-strw 11 0 4))
            (emit-imm32 11 0)
            (emit (a64-strw 11 10 +k-dbg-evt-pend+))
            (emit-imm32 0 +res-ok+)
            (emit (a64-eret))
            (patch32 b-empty (a64-cbz-w 12 (ash (- *s302-emit-pc* b-empty) -2)))
            (emit-imm32 0 +res-no-more-evts+)
            (emit (a64-eret)))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s302-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s302-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x6A: ReadDebugProcessMemory(dst=X0, dbg_hdl=W1, child_va=X2, size=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-read-dbg-mem+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 1 12))
      (let ((b-bad *s302-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s302-emit-pc* 4)))
          (emit (a64-cmp-w-imm 3 4))
          (let ((b-size *s302-emit-pc*)) (emit 0)
            (let ((fail-patches (emit-walk-child-va)))
              ;; X11 = translated Child PA (#x80058000); copy u32 into dst (X0)
              (emit (a64-ldrw 12 11 0))
              (emit (a64-strw 12 0 0))
              (emit (a64-dsb-ish))
              (emit-imm32 11 (+ +shared+ +mb-dbg-read-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (let ((fail-pc *s302-emit-pc*))
                (dolist (p fail-patches)
                  (patch32 p (a64-cbz-x 13 (ash (- fail-pc p) -2))))))
            (patch32 b-size (a64-b-ne (ash (- *s302-emit-pc* b-size) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s302-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s302-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x6B: WriteDebugProcessMemory(dbg_hdl=W0, src=X1, child_va=X2, size=W3) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-write-dbg-mem+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s302-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s302-emit-pc* 4)))
          (emit (a64-cmp-w-imm 3 4))
          (let ((b-size *s302-emit-pc*)) (emit 0)
            (let ((fail-patches (emit-walk-child-va)))
              ;; X11 = translated Child PA (#x80058000); copy u32 from src (X1)
              (emit (a64-ldrw 12 1 0))
              (emit (a64-strw 12 11 0))
              (emit (a64-dsb-ish))
              (emit-imm32 11 (+ +shared+ +mb-dbg-write-cnt+))
              (emit-atomic-inc 11 12 13)
              (emit-imm32 0 +res-ok+)
              (emit (a64-eret))
              (let ((fail-pc *s302-emit-pc*))
                (dolist (p fail-patches)
                  (patch32 p (a64-cbz-x 13 (ash (- fail-pc p) -2))))))
            (patch32 b-size (a64-b-ne (ash (- *s302-emit-pc* b-size) -2)))
            (emit-imm32 0 +res-inv-arg+)
            (emit (a64-eret)))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s302-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s302-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x64: ContinueDebugEvent(dbg_hdl=W0) -> X0=res
    (emit (a64-cmp-w-imm 15 +svc-cont-dbg-evt+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s302-emit-pc*)) (emit 0)
        (emit-imm32 10 +kdata+)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s302-emit-pc* 4)))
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
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s302-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s302-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x16: CloseHandle(hdl=W0) -> X0=res (supports #x000C0001 and #x000B0001)
    (emit (a64-cmp-w-imm 15 +svc-close-hdl+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit-imm32 12 +dbg-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-not-dbg *s302-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 10 +k-dbg-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s302-emit-pc* 4)))
          (emit-imm32 11 0)
          (emit (a64-strw 11 10 +k-dbg-open+))
          (emit-imm32 11 (+ +shared+ +mb-close-hdl-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s302-emit-pc* b-closed) -2))))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret))
        (patch32 b-not-dbg (a64-b-ne (ash (- *s302-emit-pc* b-not-dbg) -2))))
      (emit-imm32 12 +proc-handle+)
      (emit (a64-cmp-w 0 12))
      (let ((b-bad *s302-emit-pc*)) (emit 0)
        (emit (a64-ldrw 12 10 +k-proc-open+))
        (emit (a64-cbz-w 12 0))
        (let ((b-closed (- *s302-emit-pc* 4)))
          (emit-imm32 11 0)
          (emit (a64-strw 11 10 +k-proc-open+))
          (emit-imm32 11 (+ +shared+ +mb-close-hdl-cnt+))
          (emit-atomic-inc 11 12 13)
          (emit-imm32 0 +res-ok+)
          (emit (a64-eret))
          (patch32 b-closed (a64-cbz-w 12 (ash (- *s302-emit-pc* b-closed) -2))))
        (patch32 b-bad (a64-b-ne (ash (- *s302-emit-pc* b-bad) -2)))
        (emit-imm32 0 +res-inv-hdl+)
        (emit (a64-eret)))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x18: WaitSynchronization(mode=W0, timeout=W1) -> X0=res, X1=idx
    ;; mode 0: wait for StartProcess (state != 0 via SGI #7), switch TTBR0_EL1 to ASID=2
    ;; mode 1: wait for ContinueDebugEvent (k_dbg_cont != 0 via SGI #6)
    (emit (a64-cmp-w-imm 15 +svc-wait-sync+))
    (let ((b-next *s302-emit-pc*)) (emit 0)
      (emit-imm32 10 +kdata+)
      (emit (a64-mrs 3 0 4 0 1 17))                     ; save ELR_EL1
      (emit (a64-mrs 3 0 4 0 0 18))                     ; save SPSR_EL1
      (emit (a64-daifclr-irq))
      (emit (a64-cbnz-w 0 0))
      (let ((b-mode1 (- *s302-emit-pc* 4)))
        ;; mode 0: wait until k_proc_state != 0
        (let ((wait0 *s302-emit-pc*))
          (emit (a64-ldrw 12 10 +k-proc-state+))
          (emit (a64-cbnz-w 12 0))
          (let ((b-woke0 (- *s302-emit-pc* 4)))
            (emit (a64-wfi))
            (emit (a64-b (ash (- wait0 *s302-emit-pc*) -2)))
            (patch32 b-woke0 (a64-cbnz-w 12 (ash (- *s302-emit-pc* b-woke0) -2)))))
        (emit (a64-daifset-irq))
        (emit (a64-msr 3 0 4 0 1 17))                   ; restore ELR_EL1
        (emit (a64-msr 3 0 4 0 0 18))                   ; restore SPSR_EL1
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

        ;; mode 1: wait until k_dbg_cont != 0
        (patch32 b-mode1 (a64-cbnz-w 0 (ash (- *s302-emit-pc* b-mode1) -2))))
      (let ((wait1 *s302-emit-pc*))
        (emit (a64-ldrw 12 10 +k-dbg-cont+))
        (emit (a64-cbnz-w 12 0))
        (let ((b-woke1 (- *s302-emit-pc* 4)))
          (emit (a64-wfi))
          (emit (a64-b (ash (- wait1 *s302-emit-pc*) -2)))
          (patch32 b-woke1 (a64-cbnz-w 12 (ash (- *s302-emit-pc* b-woke1) -2)))))
      (emit (a64-daifset-irq))
      (emit (a64-msr 3 0 4 0 1 17))                     ; restore ELR_EL1
      (emit (a64-msr 3 0 4 0 0 18))                     ; restore SPSR_EL1
      (emit (a64-dsb-ish))
      (emit-imm32 0 +res-ok+)
      (emit-imm32 1 0)
      (emit (a64-eret))
      (patch32 b-next (a64-b-ne (ash (- *s302-emit-pc* b-next) -2))))

    ;; SVC #0x07: ExitProcess
    (emit (a64-cmp-w-imm 15 +svc-exit+))
    (let ((b-unexp2 *s302-emit-pc*)) (emit 0)
      (emit-imm32 13 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 13 14 15)
      (emit (a64-cmp-w-imm 14 4))
      (let ((b-not4 *s302-emit-pc*)) (emit 0)
        (emit-imm32 13 +pmc+)
        (emit-imm32 14 4)
        (emit (a64-strw 14 13 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 14 +done-mark+)
        (emit (a64-strw 14 13 #x060))                   ; PMC_SCRATCH4 = #xD3020000
        (emit-imm32 13 +shared+)
        (emit-imm32 14 1)
        (emit (a64-strw 14 13 +mb-done-flag+))
        (patch32 b-not4 (a64-b-ne (ash (- *s302-emit-pc* b-not4) -2))))
      (emit (a64-b 0))
      (patch32 b-unexp2 (a64-b-ne (ash (- +el1-unexp+ b-unexp2) -2))))
    (patch32 b-unexp (a64-b-ne (ash (- +el1-unexp+ b-unexp) -2)))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 128)  (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 256)  (w32 (+ +res-base+ (* i 4)) 0))
  (dotimes (i 512)  (w32 (+ +tls-base+ (* i 4)) 0))
  (dotimes (i 128)  (w32 (+ +kdata+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +parent-priv-pa+ (* i 4)) 0))
  (dotimes (i 1024) (w32 (+ +child-priv-pa+ (* i 4)) 0))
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

  (check "All 4 cores booted EL3 -> EL2h (CNTVOFF_EL2) -> EL1h with ASID=1 and distinct TPIDRRO_EL0"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0)) (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8)) (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0)) (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8)) (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0)) (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8)) (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-parent-asid+ 0)) (r32 (+ +shared+ +mb-parent-asid+ 4))
               (r32 (+ +shared+ +mb-parent-asid+ 8)) (r32 (+ +shared+ +mb-parent-asid+ 12))
               (r32 (+ +shared+ +mb-el1-tls+ 0)) (r32 (+ +shared+ +mb-el1-tls+ 4))
               (r32 (+ +shared+ +mb-el1-tls+ 8)) (r32 (+ +shared+ +mb-el1-tls+ 12))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 0)) (r32 (+ +shared+ +mb-cntvoff-exp+ 4))
               (r32 (+ +shared+ +mb-cntvoff-exp+ 8)) (r32 (+ +shared+ +mb-cntvoff-exp+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 1 1 1
               +tls-base+ (+ +tls-base+ #x200) (+ +tls-base+ #x400) (+ +tls-base+ #x600)
               #x1000 #x2000 #x3000 #x4000))

  (let ((r0 +res-base+)
        (r1 (+ +res-base+ #x100))
        (r2 (+ +res-base+ #x200))
        (r3 (+ +res-base+ #x300)))
    (check "DebugActiveProcess/GetDebugEvent attach & ERR_NO_MORE_EVENTS + CloseHandle"
           (list (r32 (+ r0 +rec-c0-create-res+))
                 (r32 (+ r0 +rec-c0-proc-hdl+))
                 (r32 (+ r0 +rec-c0-start-res+))
                 (r32 (+ r0 +rec-c0-attach-res+))
                 (r32 (+ r0 +rec-c0-dbg-hdl+))
                 (r32 (+ r0 +rec-c0-evt0-res+))
                 (r32 (+ r0 +rec-c0-evt0-type+))
                 (r32 (+ r0 +rec-c0-evt0-pid+))
                 (r32 (+ r0 +rec-c0-evt1-res+))
                 (r32 (+ r0 +rec-c0-close-dbg+))
                 (r32 (+ r0 +rec-c0-close-proc+))
                 (r32 (+ +kdata+ +k-proc-open+))
                 (r32 (+ +kdata+ +k-dbg-open+))
                 (r32 (+ +shared+ +mb-create-proc-cnt+))
                 (r32 (+ +shared+ +mb-start-proc-cnt+))
                 (r32 (+ +shared+ +mb-dbg-attach-cnt+))
                 (r32 (+ +shared+ +mb-dbg-evt-cnt+))
                 (r32 (+ +shared+ +mb-close-hdl-cnt+)))
           (list +res-ok+ +proc-handle+
                 +res-ok+
                 +res-ok+ +dbg-handle+
                 +res-ok+ +dbg-evt-attach+ +child-pid+
                 +res-no-more-evts+
                 +res-ok+ +res-ok+
                 0 0
                 1 1 1 2 2))

    (check "Cross-ASID Read/WriteDebugProcessMemory, ContinueDebugEvent, ASID=1/2 isolation & CNTVCT_EL0"
           (list (r32 (+ r0 +rec-c0-read-res+))
                 (r32 (+ r0 +rec-c0-read-val+))
                 (r32 (+ r0 +rec-c0-write-res+))
                 (r32 (+ r0 +rec-c0-parent-val+))
                 (r32 +parent-priv-pa+)
                 (r32 +child-priv-pa+)
                 (r32 (+ r0 +rec-c0-cont-res+))
                 (r32 (+ r1 +rec-sec-init-val+)) (r32 (+ r2 +rec-sec-init-val+)) (r32 (+ r3 +rec-sec-init-val+))
                 (r32 (+ r1 +rec-sec-init-ok+))  (r32 (+ r2 +rec-sec-init-ok+))  (r32 (+ r3 +rec-sec-init-ok+))
                 (r32 (+ r1 +rec-sec-patch-val+)) (r32 (+ r2 +rec-sec-patch-val+)) (r32 (+ r3 +rec-sec-patch-val+))
                 (r32 (+ r1 +rec-sec-patch-ok+))  (r32 (+ r2 +rec-sec-patch-ok+))  (r32 (+ r3 +rec-sec-patch-ok+))
                 (r32 (+ +shared+ +mb-child-asid+ 4))
                 (r32 (+ +shared+ +mb-child-asid+ 8))
                 (r32 (+ +shared+ +mb-child-asid+ 12))
                 (r32 (+ r1 +rec-sec-start-wres+)) (r32 (+ r2 +rec-sec-start-wres+)) (r32 (+ r3 +rec-sec-start-wres+))
                 (r32 (+ r1 +rec-sec-cont-wres+))  (r32 (+ r2 +rec-sec-cont-wres+))  (r32 (+ r3 +rec-sec-cont-wres+))
                 (r32 (+ r1 +rec-sec-tick-ok+))    (r32 (+ r2 +rec-sec-tick-ok+))    (r32 (+ r3 +rec-sec-tick-ok+))
                 (r32 (+ +shared+ +mb-child-ready-cnt+))
                 (r32 (+ +shared+ +mb-dbg-read-cnt+))
                 (r32 (+ +shared+ +mb-dbg-write-cnt+))
                 (r32 (+ +shared+ +mb-dbg-cont-cnt+))
                 (>= (r32 (+ +shared+ +mb-sgi6-cnt+)) 1)
                 (>= (r32 (+ +shared+ +mb-sgi7-cnt+)) 1)
                 (r32 (+ r0 +rec-procnum-ok+)) (r32 (+ r1 +rec-procnum-ok+))
                 (r32 (+ r2 +rec-procnum-ok+)) (r32 (+ r3 +rec-procnum-ok+))
                 (r32 (+ r0 +rec-done-magic+)) (r32 (+ r1 +rec-done-magic+))
                 (r32 (+ r2 +rec-done-magic+)) (r32 (+ r3 +rec-done-magic+)))
           (list +res-ok+ +child-init-val+
                 +res-ok+
                 +parent-val+
                 +parent-val+
                 +child-patched-val+
                 +res-ok+
                 +child-init-val+ +child-init-val+ +child-init-val+
                 1 1 1
                 +child-patched-val+ +child-patched-val+ +child-patched-val+
                 1 1 1
                 2 2 2
                 +res-ok+ +res-ok+ +res-ok+
                 +res-ok+ +res-ok+ +res-ok+
                 1 1 1
                 3 1 1 1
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

  (when (zerop *s302-fails*)
    (format t "nx_coldboot_smp4_horizon_debug_active_process_rw_mem_slice302: all passed~%")))

(run-test)
