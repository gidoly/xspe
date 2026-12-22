;;;; ccplex_horizon_multiproc_ipc_sched.lisp - Slice 192: Horizon OS Multi-Process
;;;;   Preemptive Scheduler & Synchronous IPC (4K Split MMU, ASID 1 <-> ASID 2
;;;;   address-space isolation at identical VA #x00400000, distinct TPIDRRO_EL0 TLS
;;;;   pages, SVC #x21 SendSyncRequest / SVC #x43 ReplyAndReceive, and live CNTV
;;;;   PPI 27 timer preemption tick via GICv2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+            #xFFFFFFFF)
(defconstant +car+            #x60006000)
(defconstant +flow+           #x60007000)
(defconstant +sb+             #x6000C000)
(defconstant +pmc+            #x7000E400)
(defconstant +gicd+           #x50041000)
(defconstant +gicc+           #x50042000)
(defconstant +sysctr+         #x700F0000)
(defconstant +tzram+          #x7C010000)
(defconstant +vbar-el3+       #x7C011000)
(defconstant +sp-el3+         #x7C013000)

;; Physical DRAM layout
(defconstant +el1-entry+      #x80010000)
(defconstant +el1-high-pa+    #x80010400)
(defconstant +vbar-el1-pa+    #x80014000)
(defconstant +sp-el1-pa+      #x80018000)
(defconstant +shared-pa+      #x80020000)

;; Process A (ASID=1) physical pages
(defconstant +proc-a-data-pa+ #x80030000)
(defconstant +proc-a-code-pa+ #x80031000)
(defconstant +proc-a-tls-pa+  #x80032000)
(defconstant +proc-a-stk-pa+  #x80033000)

;; Process B (ASID=2) physical pages
(defconstant +proc-b-data-pa+ #x80040000)
(defconstant +proc-b-code-pa+ #x80041000)
(defconstant +proc-b-tls-pa+  #x80042000)
(defconstant +proc-b-stk-pa+  #x80043000)

;; 4 KiB-granule Stage-1 page tables
(defconstant +pt0a-l1+        #x80050000)
(defconstant +pt0a-l2-lo+     #x80051000)
(defconstant +pt0a-l3-lo+     #x80052000)
(defconstant +pt0a-l2-id+     #x80053000)
(defconstant +pt0a-l3-id+     #x80054000)
(defconstant +pt0b-l1+        #x80058000)
(defconstant +pt0b-l2-lo+     #x80059000)
(defconstant +pt0b-l3-lo+     #x8005A000)
(defconstant +pt1-l1+         #x80060000)
(defconstant +pt1-l2+         #x80061000)
(defconstant +pt1-l3+         #x80062000)

;; Virtual addresses
(defconstant +va-el1-high+    #xFFFFFFFF80010400)
(defconstant +va-vbar-el1+    #xFFFFFFFF80014000)
(defconstant +va-sp-el1+      #xFFFFFFFF80018000)
(defconstant +va-shared+      #xFFFFFFFF80020000)
(defconstant +va-proc-a-tls+  #xFFFFFFFF80032000)
(defconstant +va-proc-b-tls+  #xFFFFFFFF80042000)
(defconstant +va-gicc+        #xFFFFFFFF800F0000)

;; User virtual addresses (BOTH processes map #x00400000 to distinct PAs)
(defconstant +va-user-data+   #x0000000000400000)
(defconstant +va-user-code+   #x0000000000401000)
(defconstant +va-proc-a-tls-u+ #x0000000000402000)
(defconstant +va-proc-a-sp+   #x0000000000404000)
(defconstant +va-proc-b-tls-u+ #x0000000000406000)
(defconstant +va-proc-b-sp+   #x0000000000408000)

;; Page-table descriptor attributes (4 KiB granule)
(defconstant +pte-table+      #x003)
(defconstant +pte-el1-rw+     #x703) ; Normal WB, SH=3 IS, AF=1, AP=00 (EL1 RW), nG=0
(defconstant +pte-el1-ro+     #x783) ; Normal WB, SH=3 IS, AF=1, AP=10 (EL1 RO), nG=0
(defconstant +pte-el1-dev+    #x407) ; Device-nGnRnE (AttrIndx=1), AF=1, AP=00 (EL1 RW), nG=0
(defconstant +pte-el0-rw-ng+  #xF43) ; Normal WB, SH=3 IS, AF=1, AP=01 (EL1/EL0 RW), nG=1
(defconstant +pte-el0-ro-ng+  #xFC3) ; Normal WB, SH=3 IS, AF=1, AP=11 (EL1/EL0 RO), nG=1

;; ASID-tagged TTBR0_EL1 values (8-bit ASID in [55:48] with TCR_EL1.AS=0)
(defconstant +asid-a+         1)
(defconstant +asid-b+         2)
(defconstant +ttbr0-a+        #x0001000080050000)
(defconstant +ttbr0-b+        #x0002000080058000)

;; System register constants
(defconstant +cntfrq-19m2+    19200000)
(defconstant +tcr-val+        #x0000000080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=0
(defconstant +mair-val+       #x00000000000000FF) ; AttrIndx0=WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+       #x00001005)         ; M=1, C=1, I=1
(defconstant +cpacr-fpen+     #x00300000)         ; FPEN=3
(defconstant +scr-el3-ns+     #x00000501)         ; NS=1, HCE=1, RW=1
(defconstant +hcr-el2-rw+     #x80000000)         ; RW=1

;; Protocol markers & IPC payload
(defconstant +proc-a-mark+    #xAAAA0192)
(defconstant +proc-b-mark+    #xBBBB0192)
(defconstant +ipc-req0+       #x1920CAFE)
(defconstant +ipc-req1+       #x1920BEEF)
(defconstant +ipc-reply+      #x00007411)         ; #x1920CAFE ^ #x1920BEEF
(defconstant +done-mark+      #xCAFE0192)
(defconstant +ppi-cntv+       27)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun w64 (pa v)
  (declare (type u64 pa v))
  (w32 pa (logand v +all+))
  (w32 (+ pa 4) (logand (ash v -32) +all+)))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))
(defun a64-adr (rd imm21)
  (declare (type u32 rd) (type integer imm21))
  (let* ((u (logand imm21 #x1FFFFF))
         (immlo (logand u 3))
         (immhi (ash u -2)))
    (logior #x10000000 (ash immlo 29) (ash immhi 5) rd)))
(defun a64-lsr-x (rd rn shift)
  (declare (type u32 rd rn shift))
  (logior #xD340FC00 (ash (logand shift #x3F) 16) (ash rn 5) rd))
(defun a64-and-x-imm16 (rd rn)
  (declare (type u32 rd rn))
  (logior #xD3403C00 (ash rn 5) rd)) ; UBFX Xd, Xn, #0, #16
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-eor-w (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (off-words)
  (declare (type integer off-words))
  (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)
  (declare (type integer off-words))
  (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbz-w (rt off-words)
  (declare (type u32 rt) (type integer off-words))
  (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash rn 5)))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9000000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xF9400000 (ash (ash off -3) 10) (ash rn 5) rt))
(defun a64-svc (imm16)
  (declare (type u32 imm16))
  (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-msr-cntfrq-el0 (rt)  (declare (type u32 rt)) (logior #xD51BE000 rt))
(defun a64-msr-cntv-tval-el0 (rt) (declare (type u32 rt)) (logior #xD51BE300 rt))
(defun a64-msr-cntv-ctl-el0 (rt) (declare (type u32 rt)) (logior #xD51BE320 rt))
(defun a64-msr-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD51BD060 rt))
(defun a64-mrs-tpidrro-el0 (rt) (declare (type u32 rt)) (logior #xD53BD060 rt))
(defun a64-msr-cpacr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181040 rt))
(defun a64-msr-vbar-el3 (rt)    (declare (type u32 rt)) (logior #xD51EC000 rt))
(defun a64-msr-vbar-el1 (rt)    (declare (type u32 rt)) (logior #xD518C000 rt))
(defun a64-msr-scr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E1100 rt))
(defun a64-msr-hcr-el2 (rt)     (declare (type u32 rt)) (logior #xD51C1100 rt))
(defun a64-msr-spsr-el3 (rt)    (declare (type u32 rt)) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)     (declare (type u32 rt)) (logior #xD51E4020 rt))
(defun a64-msr-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5184000 rt))
(defun a64-mrs-spsr-el1 (rt)    (declare (type u32 rt)) (logior #xD5384000 rt))
(defun a64-msr-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5184020 rt))
(defun a64-mrs-elr-el1 (rt)     (declare (type u32 rt)) (logior #xD5384020 rt))
(defun a64-mrs-esr-el1 (rt)     (declare (type u32 rt)) (logior #xD5385200 rt))
(defun a64-msr-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5184100 rt))
(defun a64-mrs-sp-el0 (rt)      (declare (type u32 rt)) (logior #xD5384100 rt))
(defun a64-msr-mair-el1 (rt)    (declare (type u32 rt)) (logior #xD518A200 rt))
(defun a64-msr-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5182000 rt))
(defun a64-mrs-ttbr0-el1 (rt)   (declare (type u32 rt)) (logior #xD5382000 rt))
(defun a64-msr-ttbr1-el1 (rt)   (declare (type u32 rt)) (logior #xD5182020 rt))
(defun a64-msr-tcr-el1 (rt)     (declare (type u32 rt)) (logior #xD5182040 rt))
(defun a64-msr-sctlr-el1 (rt)   (declare (type u32 rt)) (logior #xD5181000 rt))

(defconstant +insn-isb+       #xD5033FDF)
(defconstant +insn-eret+      #xD69F03E0)
(defconstant +insn-wfi+       #xD503207F)
(defconstant +insn-sub-sp-32+ #xD10083FF)
(defconstant +insn-add-sp-32+ #x910083FF)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (declare (type u32 rd) (type u64 val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun patch-b-eq (branch-pa target-pa)
  (declare (type u64 branch-pa target-pa))
  (let ((off (ash (- target-pa branch-pa) -2)))
    (w32 branch-pa (a64-b-eq off))))

(defun setup-gic-and-sysctr ()
  (w32 +sysctr+ 1)
  (w32 (+ +gicd+ #x080) #xFFFFFFFF)   ; GICD_IGROUPR0: Group 1 (Non-Secure) for SGIs/PPIs
  (w32 (+ +gicd+ #x000) 3)            ; GICD_CTLR: EnableGrp0 | EnableGrp1
  (w32 (+ +gicc+ #x000) 3)            ; GICC_CTLR: EnableGrp0 | EnableGrp1
  (w32 (+ +gicc+ #x004) #xF0)
  (w32 (+ +gicd+ #x100) (ash 1 +ppi-cntv+)))

;; Build 4 KiB-granule AArch64 split translation tables (ASID=1, ASID=2, TTBR1)
(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0a-l1+    (* i 8)) 0)
    (w64 (+ +pt0a-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0a-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0a-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0a-l3-id+ (* i 8)) 0)
    (w64 (+ +pt0b-l1+    (* i 8)) 0)
    (w64 (+ +pt0b-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0b-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt1-l1+     (* i 8)) 0)
    (w64 (+ +pt1-l2+     (* i 8)) 0)
    (w64 (+ +pt1-l3+     (* i 8)) 0))
  ;; Process A (ASID=1) TTBR0_EL1: VA #x00400000 (data), #x00401000 (code),
  ;; #x00402000 (TLS), #x00403000 (stack)
  (w64 (+ +pt0a-l1+    (* 0 8)) (logior +pt0a-l2-lo+ +pte-table+))
  (w64 (+ +pt0a-l2-lo+ (* 2 8)) (logior +pt0a-l3-lo+ +pte-table+))
  (w64 (+ +pt0a-l3-lo+ (* 0 8)) (logior +proc-a-data-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l3-lo+ (* 1 8)) (logior +proc-a-code-pa+ +pte-el0-ro-ng+))
  (w64 (+ +pt0a-l3-lo+ (* 2 8)) (logior +proc-a-tls-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0a-l3-lo+ (* 3 8)) (logior +proc-a-stk-pa+  +pte-el0-rw-ng+))
  ;; Temporary boot identity page at #x80010000 (EL1 RO, global)
  (w64 (+ +pt0a-l1+    (* 2 8))    (logior +pt0a-l2-id+ +pte-table+))
  (w64 (+ +pt0a-l2-id+ (* 0 8))    (logior +pt0a-l3-id+ +pte-table+))
  (w64 (+ +pt0a-l3-id+ (* #x10 8)) (logior +el1-entry+ +pte-el1-ro+))
  ;; Process B (ASID=2) TTBR0_EL1: EXACT SAME data VA #x00400000 -> #x80040000
  ;; plus #x00401000 (code), distinct TLS #x00406000, stack #x00407000
  (w64 (+ +pt0b-l1+    (* 0 8)) (logior +pt0b-l2-lo+ +pte-table+))
  (w64 (+ +pt0b-l2-lo+ (* 2 8)) (logior +pt0b-l3-lo+ +pte-table+))
  (w64 (+ +pt0b-l3-lo+ (* 0 8)) (logior +proc-b-data-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0b-l3-lo+ (* 1 8)) (logior +proc-b-code-pa+ +pte-el0-ro-ng+))
  (w64 (+ +pt0b-l3-lo+ (* 6 8)) (logior +proc-b-tls-pa+  +pte-el0-rw-ng+))
  (w64 (+ +pt0b-l3-lo+ (* 7 8)) (logior +proc-b-stk-pa+  +pte-el0-rw-ng+))
  ;; Kernel TTBR1_EL1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8)) (logior +pt1-l2+ +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))     (logior +pt1-l3+ +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))  (logior +el1-entry+     +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))  (logior +vbar-el1-pa+   +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x17 8))  (logior #x80017000      +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x20 8))  (logior +shared-pa+     +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x32 8))  (logior +proc-a-tls-pa+ +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #x42 8))  (logior +proc-b-tls-pa+ +pte-el1-rw+))
  (w64 (+ +pt1-l3+ (* #xF0 8))  (logior +gicc+          +pte-el1-dev+)))

;; Secure EL3 (SecMon) entry at +tzram+
(defun emit-el3-secmon ()
  (emit-at +tzram+)
  (emit-imm32 0 +sp-el3+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +cntfrq-19m2+)
  (emit (a64-msr-cntfrq-el0 0))
  (emit-imm32 0 +hcr-el2-rw+)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 +scr-el3-ns+)
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 +vbar-el3+)
  (emit (a64-msr-vbar-el3 0))
  (emit-imm32 0 #x3C5)                ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-entry+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

;; NS EL1h boot stub (identity PA/VA): enable split MMU with ASID=1, jump high
(defun emit-el1-boot ()
  (emit-at +el1-entry+)
  (emit-imm64 0 +mair-val+)
  (emit (a64-msr-mair-el1 0))
  (emit-imm64 0 +tcr-val+)
  (emit (a64-msr-tcr-el1 0))
  (emit-imm64 0 +ttbr0-a+)
  (emit (a64-msr-ttbr0-el1 0))
  (emit-imm64 0 +pt1-l1+)
  (emit (a64-msr-ttbr1-el1 0))
  (emit +insn-isb+)
  (emit-imm32 0 +sctlr-on+)
  (emit (a64-msr-sctlr-el1 0))
  (emit +insn-isb+)
  (emit-imm64 5 +va-el1-high+)
  (emit (a64-br 5)))

;; NS EL1h high-half Horizon kernel setup at VA +va-el1-high+
(defun emit-el1-high ()
  (emit-at +el1-high-pa+)
  (emit-imm64 20 +va-shared+)         ; 4 insns (16 bytes)
  (emit (a64-adr 1 0))                ; PC = #xFFFFFFFF80010410
  (emit (a64-strw 1 20 #x0C))
  (emit (a64-lsr-x 2 1 32))
  (emit (a64-strw 2 20 #x10))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr-vbar-el1 0))
  (emit-imm64 0 +va-sp-el1+)
  (emit (a64-mov-sp 0))
  (emit-imm64 0 +va-proc-a-tls-u+)
  (emit (a64-msr-tpidrro-el0 0))
  (emit-imm32 0 +cpacr-fpen+)
  (emit (a64-msr-cpacr-el1 0))
  ;; Drop to EL0t Process A (ASID=1) at VA #x00401000
  (emit-imm64 0 +va-proc-a-sp+)
  (emit (a64-msr-sp-el0 0))
  (emit-imm32 0 #x3C0)                ; SPSR_EL1: EL0t, DAIF masked
  (emit (a64-msr-spsr-el1 0))
  (emit-imm64 0 +va-user-code+)
  (emit (a64-msr-elr-el1 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

;; NS EL1h vector table at VA +va-vbar-el1+ (PA +vbar-el1-pa+)
(defun emit-el1-vectors ()
  ;; +0x200: Current EL SPx sync (unexpected fault)
  (emit-at (+ +vbar-el1-pa+ #x200))
  (emit-imm64 20 +va-shared+)
  (emit (a64-ldrw 21 20 #x04))
  (emit (a64-addw-imm 21 21 1))
  (emit (a64-strw 21 20 #x04))
  (emit (a64-mrs-esr-el1 21))
  (emit (a64-strw 21 20 #x08))
  (emit +insn-wfi+)

  ;; +0x280: Current EL SPx IRQ (unexpected)
  (emit-at (+ +vbar-el1-pa+ #x280))
  (emit-imm64 20 +va-shared+)
  (emit (a64-ldrw 21 20 #x04))
  (emit (a64-addw-imm 21 21 1))
  (emit (a64-strw 21 20 #x04))
  (emit-imm32 21 #xDEAD0280)
  (emit (a64-strw 21 20 #x08))
  (emit +insn-wfi+)

  ;; +0x400: Lower-EL AArch64 sync (SVC #x21 SendSyncRequest, SVC #x43 ReplyAndReceive, SVC #x07 exit)
  (emit-at (+ +vbar-el1-pa+ #x400))
  (emit-imm64 20 +va-shared+)
  (emit (a64-mrs-esr-el1 10))
  (emit (a64-and-x-imm16 10 10))
  (let ((b-send 0) (b-reply 0) (b-exit 0)
        (lbl-send 0) (lbl-reply 0) (lbl-exit 0))
    (emit (a64-cmp-w-imm 10 #x21))
    (setq b-send *emit-pc*)
    (emit 0)
    (emit (a64-cmp-w-imm 10 #x43))
    (setq b-reply *emit-pc*)
    (emit 0)
    (emit (a64-cmp-w-imm 10 #x07))
    (setq b-exit *emit-pc*)
    (emit 0)
    ;; Unexpected SVC -> record ISS and halt
    (emit (a64-ldrw 21 20 #x04))
    (emit (a64-addw-imm 21 21 1))
    (emit (a64-strw 21 20 #x04))
    (emit (a64-strw 10 20 #x08))
    (emit +insn-wfi+)

    ;; Place SVC handlers after the 2 KiB vector table so +0x480 IRQ slot is never overwritten
    (emit-at (+ +vbar-el1-pa+ #x800))

    ;; lbl_send (SVC #x21 SendSyncRequest): Process A (ASID=1) -> Process B (ASID=2)
    (setq lbl-send *emit-pc*)
    (emit-imm32 12 1)
    (emit (a64-strw 12 20 #x20))      ; asid_switch_count = 1
    (emit (a64-mrs-ttbr0-el1 12))
    (emit (a64-lsr-x 12 12 48))
    (emit (a64-strw 12 20 #x30))      ; asid_seen_first = 1
    (emit (a64-mrs-tpidrro-el0 12))
    (emit (a64-strw 12 20 #xA0))      ; tpidrro_a_seen = #x00402000
    ;; Save Process A context (ELR_EL1, SP_EL0, SPSR_EL1, x0..x3)
    (emit (a64-mrs-elr-el1 12))
    (emit (a64-strx 12 20 #x40))
    (emit (a64-mrs-sp-el0 12))
    (emit (a64-strx 12 20 #x48))
    (emit (a64-mrs-spsr-el1 12))
    (emit (a64-strx 12 20 #x50))
    (emit (a64-strx 0 20 #x58))
    (emit (a64-strx 1 20 #x60))
    (emit (a64-strx 2 20 #x68))
    (emit (a64-strx 3 20 #x70))
    ;; Copy IPC request (req0, req1) from Process A TLS to Process B TLS
    (emit-imm64 13 +va-proc-a-tls+)
    (emit-imm64 14 +va-proc-b-tls+)
    (emit (a64-ldrw 15 13 #x00))
    (emit (a64-strw 15 14 #x00))
    (emit (a64-strw 15 20 #x28))
    (emit (a64-ldrw 15 13 #x04))
    (emit (a64-strw 15 14 #x04))
    (emit (a64-strw 15 20 #x2C))
    ;; Switch TTBR0_EL1 to Process B (ASID=2) + ISB
    (emit-imm64 12 +ttbr0-b+)
    (emit (a64-msr-ttbr0-el1 12))
    (emit +insn-isb+)
    ;; Switch TPIDRRO_EL0, SP_EL0, SPSR_EL1, ELR_EL1 -> Process B
    (emit-imm64 12 +va-proc-b-tls-u+)
    (emit (a64-msr-tpidrro-el0 12))
    (emit-imm64 12 +va-proc-b-sp+)
    (emit (a64-msr-sp-el0 12))
    (emit-imm32 12 #x3C0)             ; EL0t, DAIF masked
    (emit (a64-msr-spsr-el1 12))
    (emit-imm64 12 +va-user-code+)
    (emit (a64-msr-elr-el1 12))
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; lbl_reply (SVC #x43 ReplyAndReceive): Process B (ASID=2) -> Process A (ASID=1)
    (setq lbl-reply *emit-pc*)
    (emit-imm32 12 2)
    (emit (a64-strw 12 20 #x20))      ; asid_switch_count = 2
    (emit (a64-mrs-ttbr0-el1 12))
    (emit (a64-lsr-x 12 12 48))
    (emit (a64-strw 12 20 #x34))      ; asid_seen_second = 2
    (emit (a64-mrs-tpidrro-el0 12))
    (emit (a64-strw 12 20 #xA4))      ; tpidrro_b_seen = #x00406000
    ;; Save Process B context
    (emit (a64-mrs-elr-el1 12))
    (emit (a64-strx 12 20 #x80))
    (emit (a64-mrs-sp-el0 12))
    (emit (a64-strx 12 20 #x88))
    (emit (a64-mrs-spsr-el1 12))
    (emit (a64-strx 12 20 #x90))
    ;; Copy IPC reply and Process B isolation read from Process B TLS
    (emit-imm64 13 +va-proc-a-tls+)
    (emit-imm64 14 +va-proc-b-tls+)
    (emit (a64-ldrw 15 14 #x08))      ; reply = req0 ^ req1
    (emit (a64-strw 15 13 #x08))      ; write reply to Process A TLS
    (emit (a64-strw 15 20 #x1C))      ; ipc_reply_seen
    (emit (a64-ldrw 15 14 #x0C))      ; B's initial read of VA #x400000
    (emit (a64-strw 15 20 #x14))      ; b_iso_read (must be 0)
    ;; Switch TTBR0_EL1 back to Process A (ASID=1) + ISB
    (emit-imm64 12 +ttbr0-a+)
    (emit (a64-msr-ttbr0-el1 12))
    (emit +insn-isb+)
    ;; Restore Process A context (ELR_EL1, SP_EL0, TPIDRRO_EL0, x0..x3)
    (emit (a64-ldrx 12 20 #x40))
    (emit (a64-msr-elr-el1 12))
    (emit (a64-ldrx 12 20 #x48))
    (emit (a64-msr-sp-el0 12))
    (emit-imm64 12 +va-proc-a-tls-u+)
    (emit (a64-msr-tpidrro-el0 12))
    (emit (a64-ldrx 0 20 #x58))
    (emit (a64-ldrx 1 20 #x60))
    (emit (a64-ldrx 2 20 #x68))
    (emit (a64-ldrx 3 20 #x70))
    ;; Arm CNTV_TVAL_EL0 = 50, CNTV_CTL_EL0 = 1 (PPI 27), unmask IRQ ONLY in SPSR_EL1 for ERET
    (emit-imm32 12 50)
    (emit (a64-msr-cntv-tval-el0 12))
    (emit-imm32 12 1)
    (emit (a64-msr-cntv-ctl-el0 12))
    (emit-imm32 12 #x340)             ; SPSR_EL1: EL0t, IRQ unmasked after ERET
    (emit (a64-msr-spsr-el1 12))
    (emit +insn-isb+)
    (emit +insn-eret+)

    ;; lbl_exit (SVC #x07): Process A finished after IPC reply + CNTV PPI 27 tick
    (setq lbl-exit *emit-pc*)
    (emit (a64-mrs-ttbr0-el1 12))
    (emit (a64-lsr-x 12 12 48))
    (emit (a64-strw 12 20 #x38))      ; asid_seen_third = 1
    (emit (a64-strw 0 20 #x18))       ; a_preserved_read = #xAAAA0192
    (emit (a64-strw 1 20 #x1C))       ; ipc_reply_seen = #x00007411
    (emit-imm32 12 +done-mark+)
    (emit (a64-strw 12 20 #x00))
    (emit +insn-wfi+)

    (patch-b-eq b-send  lbl-send)
    (patch-b-eq b-reply lbl-reply)
    (patch-b-eq b-exit  lbl-exit))

  ;; +0x480: Lower-EL AArch64 IRQ (CNTV PPI 27 preemption tick)
  (emit-at (+ +vbar-el1-pa+ #x480))
  (emit +insn-sub-sp-32+)
  (emit (a64-strx 10 31 0))
  (emit (a64-strx 11 31 8))
  (emit (a64-strx 12 31 16))
  (emit-imm64 10 +va-gicc+)
  (emit (a64-ldrw 11 10 #x0C))        ; w11 = GICC_IAR (must be 27)
  (emit-imm64 12 +va-shared+)
  (emit (a64-strw 11 12 #x3C))        ; last_iar = 27
  (emit (a64-ldrw 11 12 #x24))
  (emit (a64-addw-imm 11 11 1))
  (emit (a64-strw 11 12 #x24))        ; preempt_count++
  ;; Disable CNTV_CTL_EL0 so PPI 27 stops asserting
  (emit-imm32 11 0)
  (emit (a64-msr-cntv-ctl-el0 11))
  ;; Signal Process A that the preemption tick ran
  (emit-imm64 12 +va-proc-a-tls+)
  (emit-imm32 11 1)
  (emit (a64-strw 11 12 #x18))
  ;; Acknowledge EOI via GICC_EOIR
  (emit-imm64 12 +va-shared+)
  (emit (a64-ldrw 11 12 #x3C))
  (emit (a64-strw 11 10 #x10))        ; GICC_EOIR = last_iar
  (emit (a64-ldrx 10 31 0))
  (emit (a64-ldrx 11 31 8))
  (emit (a64-ldrx 12 31 16))
  (emit +insn-add-sp-32+)
  (emit +insn-eret+))

;; Process A (ASID=1) at VA #x00401000 (PA +proc-a-code-pa+)
(defun emit-proc-a ()
  (emit-at +proc-a-code-pa+)
  (emit-imm64 1 +va-user-data+)       ; x1 = #x00400000
  (emit-imm32 2 +proc-a-mark+)
  (emit (a64-strw 2 1 0))             ; [VA #x400000] = #xAAAA0192
  (emit (a64-mrs-tpidrro-el0 3))      ; x3 = TLS A (#x00402000)
  (emit-imm32 4 +ipc-req0+)
  (emit (a64-strw 4 3 #x00))          ; TLS[0] = #x1920CAFE
  (emit-imm32 4 +ipc-req1+)
  (emit (a64-strw 4 3 #x04))          ; TLS[4] = #x1920BEEF
  (emit (a64-svc #x21))               ; SendSyncRequest -> switches to Process B
  ;; Resumed from Process B with IRQ unmasked + CNTV armed
  (emit (a64-ldrw 0 1 0))             ; w0 = [VA #x400000] (must still be #xAAAA0192)
  (emit (a64-ldrw 1 3 #x08))          ; w1 = IPC reply (must be #x00007411)
  (emit-imm32 4 1)
  (emit (a64-strw 4 3 #x14))          ; ready flag: A verified data+reply, awaiting PPI 27
  ;; Wait until CNTV PPI 27 handler sets TLS[0x18] = 1
  (emit (a64-ldrw 4 3 #x18))          ; wait_loop:
  (emit (a64-cbz-w 4 -1))
  (emit (a64-svc #x07))               ; finish & park
  (emit (a64-b 0)))

;; Process B (ASID=2) at VA #x00401000 (PA +proc-b-code-pa+)
(defun emit-proc-b ()
  (emit-at +proc-b-code-pa+)
  (emit-imm64 1 +va-user-data+)       ; x1 = #x00400000 (isolated PA #x80040000!)
  (emit (a64-ldrw 0 1 0))             ; w0 = [VA #x400000] (must be 0, NOT #xAAAA0192)
  (emit-imm32 2 +proc-b-mark+)
  (emit (a64-strw 2 1 0))             ; [VA #x400000] = #xBBBB0192
  (emit (a64-mrs-tpidrro-el0 3))      ; x3 = TLS B (#x00406000)
  (emit (a64-strw 0 3 #x0C))          ; TLS[0x0C] = isolation read (0)
  (emit (a64-ldrw 4 3 #x00))          ; w4 = req0 (#x1920CAFE)
  (emit (a64-ldrw 5 3 #x04))          ; w5 = req1 (#x1920BEEF)
  (emit (a64-eor-w 6 4 5))            ; w6 = req0 ^ req1 (#x00007411)
  (emit (a64-strw 6 3 #x08))          ; TLS[0x08] = reply
  (emit (a64-svc #x43))               ; ReplyAndReceive -> switches back to Process A
  (emit (a64-b 0)))

(defun test-horizon-multiproc-ipc-sched ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Ensure isolated physical pages start clean
  (w32 +proc-a-data-pa+ 0)
  (w32 +proc-b-data-pa+ 0)

  (setup-gic-and-sysctr)
  (build-page-tables)
  (emit-el3-secmon)
  (emit-el1-boot)
  (emit-el1-high)
  (emit-el1-vectors)
  (emit-proc-a)
  (emit-proc-b)

  ;; Power on Core 0 at +tzram+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Phase 1: run until Process A completes IPC round-trip and signals ready for PPI 27
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 1000) (= (r32 (+ +proc-a-tls-pa+ #x14)) 0)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  ;; Advance SoC timer by 10 us (192 ticks >= 50) to fire CNTV PPI 27 preemption tick
  (soc-advance 10)

  ;; Phase 2: take live PPI 27 IRQ tick, return to Process A, complete SVC #x07
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 600) (/= (r32 +shared-pa+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared-pa+) (r32 (+ +shared-pa+ #x04)) (r32 (+ +shared-pa+ #x08)))
         (list +done-mark+ 0 0))

  (check "kernel executed at high-half TTBR1 VA"
         (list (r32 (+ +shared-pa+ #x10)) (r32 (+ +shared-pa+ #x0C)))
         (list #xFFFFFFFF #x80010410))

  (check "ASID 1 and ASID 2 physical pages isolated at identical VA #x00400000"
         (list (r32 (+ +shared-pa+ #x14))
               (r32 (+ +shared-pa+ #x18))
               (r32 +proc-a-data-pa+)
               (r32 +proc-b-data-pa+))
         (list 0 +proc-a-mark+ +proc-a-mark+ +proc-b-mark+))

  (check "synchronous IPC request and reply copied through distinct TLS pages"
         (list (r32 (+ +shared-pa+ #x28))
               (r32 (+ +shared-pa+ #x2C))
               (r32 (+ +shared-pa+ #x1C))
               (r32 (+ +shared-pa+ #xA0))
               (r32 (+ +shared-pa+ #xA4)))
         (list +ipc-req0+ +ipc-req1+ +ipc-reply+ #x00402000 #x00406000))

  (check "ASID switches and CNTV PPI 27 preemption tick recorded"
         (list (r32 (+ +shared-pa+ #x30))
               (r32 (+ +shared-pa+ #x34))
               (r32 (+ +shared-pa+ #x38))
               (r32 (+ +shared-pa+ #x20))
               (r32 (+ +shared-pa+ #x24))
               (r32 (+ +shared-pa+ #x3C)))
         (list +asid-a+ +asid-b+ +asid-a+ 2 1 +ppi-cntv+))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-horizon-multiproc-ipc-sched)
(format t "nx_ccplex_horizon_multiproc_ipc_sched: all passed~%")
