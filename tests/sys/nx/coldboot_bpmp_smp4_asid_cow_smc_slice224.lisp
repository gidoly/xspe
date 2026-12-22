;;;; coldboot_bpmp_smp4_asid_cow_smc_slice224.lisp - Slice 224:
;;;;   BPMP -> 4-Core SMP Multi-Process Horizon Kernel
;;;;   (Per-Core Distinct ASIDs 1..4 + Per-Core EL0t COW DFSC=#x0F Fault Recovery
;;;;    + SMC #0x224 SecMon Service)
;;;;
;;;;   - Stage 1 (BPMP ARM7TDMI at +iram-code+ = #x40010000):
;;;;     1) Writes boot seed #xB2240004 to PMC_SCRATCH0 (#x7000E450).
;;;;     2) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH to +tzram+, releases CCPLEX Core 0 via
;;;;        CAR RST_CPUG_CMPLX_CLR, and halts COP via FLOW_CTLR_HALT_COP_EVENTS.
;;;;   - Stage 2 (4-Core EL3 SecMon -> NS EL1h Multi-Process MMU -> NS EL0t):
;;;;     1) Core 0 installs VBAR_EL3 with an SMC #0x224 service returning
;;;;        PMC_SCRATCH0 ^ (#xE1300000 | core_id) in X0, configures GICv2 + SYSCTR,
;;;;        powers on CE1..CE3, and releases Cores 1..3.
;;;;     2) 4 distinct 4 KiB TTBR0 page tables (one per core c = 0..3, ASID = c + 1)
;;;;        map the SAME user VA +va-cow+ (#x00400000) initially read-only (AP=11,
;;;;        nG=1) to the shared template page P_SHARED (#x80240000 = #xC0000000).
;;;;     3) Each core enables SCTLR_EL1 (M=1, C=1, I=1) with its own
;;;;        TTBR0_EL1 = ((c + 1) << 48) | pt0_l1[c], jumps to TTBR1 high VA,
;;;;        installs VBAR_EL1, and ERETs to NS EL0t.
;;;;   - Stage 3 (4-Core Live EL0t Per-Core COW + SVC -> SMC Round-Trip):
;;;;     1) Each core c in EL0t reads +va-cow+ (#xC0000000), then writes
;;;;        #x22400000 | (c + 1) to +va-cow+, triggering a Permission Fault
;;;;        (EC=#x24, DFSC=#x0F) in EL1 Sync.
;;;;     2) EL1 COW handler copies P_SHARED into core c's private page P_PRIV[c],
;;;;        updates core c's TTBR0 L3 PTE to RW (AP=01, nG=1), runs DSB ISHST +
;;;;        TLBI VAE1IS (with core c's ASID!) + DSB ISH + ISB, and ERETs to retry
;;;;        the exact EL0t store.
;;;;     3) Each core c reads back +va-cow+ verifying #x22400000 | (c + 1) while
;;;;        P_SHARED stays #xC0000000 untouched, invokes SVC #0x224 -> EL1 ->
;;;;        SMC #0x224 -> EL3 verifying the per-core SecMon token, and signals
;;;;        completion. Core 0 issues SVC #0x7F to write PMC_SCRATCH3 = 4 (#x45C)
;;;;        and PMC_SCRATCH4 = #xD2240000 (#x460).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-bpmp-smp4-asid-cow-smc-slice224
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-bpmp-smp4-asid-cow-smc-slice224)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+              #xFFFFFFFF)
(defconstant +iram-code+        #x40010000)
(defconstant +iram-lit+         #x40010800)
(defconstant +gicd+             #x50041000)
(defconstant +gicc+             #x50042000)
(defconstant +car+              #x60006000)
(defconstant +flow+             #x60007000)
(defconstant +sb+               #x6000C200)
(defconstant +pmc+              #x7000E400)
(defconstant +pmc-toggle+       #x7000E430)
(defconstant +sysctr+           #x700F0000)
(defconstant +tzram+            #x7C010000)
(defconstant +vbar-el3+         #x7C011000)
(defconstant +sp3-base+         #x7C013000)

;; DRAM physical layout (4 KiB aligned)
(defconstant +el1-entry+        #x80010000)
(defconstant +vbar-el1-pa+      #x80014000)
(defconstant +el1-sync-pa+      (+ +vbar-el1-pa+ #x900))
(defconstant +sp1-base+         #x80016800)
(defconstant +shared-pa+        #x80020000)
(defconstant +el0-entry+        #x80030000)
(defconstant +sp0-base+         #x80031800)

;; 4 distinct 4 KiB TTBR0 page tables (ASID = core_id + 1) + shared TTBR1
(defconstant +pt0-l1-base+      #x80040000) ; 4 pages: cores 0..3
(defconstant +pt0-l2-lo-base+   #x80044000) ; 4 pages: cores 0..3
(defconstant +pt0-l2-id+        #x80048000) ; shared identity L2
(defconstant +pt0-l3-id+        #x80049000) ; shared identity L3
(defconstant +pt1-l1+           #x8004C000)
(defconstant +pt1-l2+           #x8004D000)
(defconstant +pt1-l3+           #x8004E000)
(defconstant +pt0-l3-lo-base+   #x80050000) ; 4 contiguous pages: cores 0..3

;; COW backing pages (shared RO template + 4 contiguous private RW pages)
(defconstant +pa-cow-shared+    #x80240000)
(defconstant +pa-cow-priv-base+ #x80241000) ; #x80241000..#x80244FFF

;; Virtual addresses
(defconstant +va-cow+           #x00400000)
(defconstant +va-vbar-el1+      #xFFFFFFFF80014000)
(defconstant +va-sp1-base+      #xFFFFFFFF80016800)
(defconstant +va-shared+        #xFFFFFFFF80020000)
(defconstant +va-pmc+           #xFFFFFFFF80023000)
(defconstant +va-pt0-l3-base+   #xFFFFFFFF80050000)
(defconstant +va-cow-shared+    #xFFFFFFFF80060000)
(defconstant +va-cow-priv-base+ #xFFFFFFFF80061000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+        #x003)
(defconstant +pte-el1-g+        #x703) ; AttrIndx=0 Normal WB, AP=00, nG=0
(defconstant +pte-el1-ro+       #x783) ; AttrIndx=0 Normal WB, AP=10, nG=0
(defconstant +pte-el1-dev+      #x707) ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0
(defconstant +pte-el0-rw-ng+    #xF43) ; AttrIndx=0 Normal WB, AP=01, nG=1
(defconstant +pte-el0-ro-ng+    #xFC3) ; AttrIndx=0 Normal WB, AP=11, nG=1

;; MMU / control register & GIC constants
(defconstant +tcr-val+          #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+         #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+         #x00001005)         ; M=1, C=1, I=1
(defconstant +cntfrq-19m2+      19200000)
(defconstant +scr-ns-rw-hce+    #x501)              ; RW(10) | HCE(8) | NS(0) (SMD=0)
(defconstant +hcr-rw+           #x80000000)         ; RW(31)
(defconstant +cpacr-fpen3+      #x00300000)         ; FPEN(21:20) = 3
(defconstant +rel-sec-mask+     #x200E000E)         ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; Protocol constants & markers
(defconstant +boot-seed+        #xB2240004)
(defconstant +done-mark+        #xD2240000)
(defconstant +el3-xor+          #xE1300000)
(defconstant +cow-shared-val+   #xC0000000)
(defconstant +cow-priv-base-v+  #x22400000)
(defconstant +svc-imm-smc+      #x224)
(defconstant +svc-imm-done+     #x7F)
(defconstant +smc-imm-rt+       #x224)
(defconstant +ec-svc-a64+       #x15)
(defconstant +ec-dabt-lo+       #x24)
(defconstant +dfsc-perm-l3+     #x0F)
(defconstant +esr-svc-smc+      #x56000224)         ; EC=0x15, ISS=0x224
(defconstant +esr-svc-done+     #x5600007F)         ; EC=0x15, ISS=0x07F
(defconstant +esr-smc-rt+       #x5E000224)         ; EC=0x17, ISS=0x224

;; Shared mailbox offsets (+shared-pa+ / +va-shared+, zeroed before run)
(defconstant +mb-done-cnt+      #x00) ; cores finished COW + SVC->SMC (0 -> 4)
(defconstant +mb-done-flag+     #x04) ; Core 0 SVC #0x7F finished flag (1)
(defconstant +mb-unexp-cnt+     #x08) ; unexpected fault/exception count (0)
(defconstant +mb-unexp-esr+     #x0C) ; unexpected ESR (0)
(defconstant +mb-smc-cnt+       #x10) ; total EL3 SMC #0x224 count (4)
(defconstant +mb-svc-done-cnt+  #x14) ; Core 0 SVC #0x7F count (1)
(defconstant +mb-el3-cur+       #x20) ; per-core CurrentEL at EL3 (4 words)
(defconstant +mb-el1-cur+       #x30) ; per-core CurrentEL at EL1 (4 words)
(defconstant +mb-el0-seen+      #x40) ; per-core EL0t entry flag (4 words)
(defconstant +mb-el0-spsr+      #x50) ; per-core SPSR_EL1[3:0] on SVC #0x224 (4 words, 0=EL0t)
(defconstant +mb-ttbr0-lo+      #x60) ; per-core TTBR0_EL1[31:0] (4 words)
(defconstant +mb-ttbr0-hi+      #x70) ; per-core TTBR0_EL1[63:32] (4 words, ASID in [23:16])
(defconstant +mb-cow-before+    #x80) ; per-core +va-cow+ read before write (4 words)
(defconstant +mb-cow-after+     #x90) ; per-core +va-cow+ read after COW retry (4 words)
(defconstant +mb-cow-fault-cnt+ #xA0) ; per-core COW DFSC=#x0F fault count (4 words)
(defconstant +mb-cow-esr+       #xB0) ; per-core COW ESR_EL1 (4 words)
(defconstant +mb-cow-far+       #xC0) ; per-core COW FAR_EL1 (4 words)
(defconstant +mb-svc-smc-cnt+   #xD0) ; per-core SVC #0x224 count (4 words)
(defconstant +mb-smc-tok+       #xE0) ; per-core EL3 SMC token (4 words)
(defconstant +mb-smc-esr+       #xF0) ; per-core EL3 SMC ESR_EL3 (4 words)
(defconstant +mb-el0-smc-tok+   #x100) ; per-core token returned to EL0t in X0 (4 words)
(defconstant +mb-core-done+     #x110) ; per-core completion marker (4 words)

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

;; ARM7TDMI instruction encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-dsb-ishst ()           #xD5033A9F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-br (rn)                (logior #xD61F0000 (ash rn 5)))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm sh)
  (logior #x8B000000 (ash (logand rm 31) 16) (ash (logand sh 63) 10) (ash (logand rn 31) 5) rd))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-subs-w-imm (rd rn im)  (logior #x71000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd)) ; AND Wd, Wn, #3
(defun a64-and-w-f (rd rn)        (logior #x12000C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xF
(defun a64-orr-w (rd rn rm)       (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-w (rd rn rm)       (logior #x4A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-x (rd rn sh)       (logior #xD340FC00 (ash (logand sh #x3F) 16) (ash rn 5) rd))
(defun a64-ubfx-x (rd rn lsb w)
  (logior #xD3400000 (ash (logand lsb #x3F) 16) (ash (logand (+ lsb w -1) #x3F) 10) (ash rn 5) rd))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w-imm (rn im)      (logior #x7100001F (ash (logand im #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldrx (rt rn off)       (logior #xF9400000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)       (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-tlbi-vae1is (rt)       (logior #xD5088320 rt)) ; SYS #0, C8, C3, #1, Xt
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)            (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u64 addr) (type u32 insn))
  (w32 addr insn))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-imm64 (rd val)
  (let ((w0 (logand val #xFFFF))
        (w1 (logand (ash val -16) #xFFFF))
        (w2 (logand (ash val -32) #xFFFF))
        (w3 (logand (ash val -48) #xFFFF)))
    (emit (a64-movz rd w0 0))
    (when (/= w1 0) (emit (a64-movk rd w1 1)))
    (when (/= w2 0) (emit (a64-movk rd w2 2)))
    (when (/= w3 0) (emit (a64-movk rd w3 3)))))

(defun emit-wait-eq (base-reg off val)
  (declare (type u32 base-reg off val))
  (let ((lbl *emit-pc*))
    (emit (a64-ldrw 9 base-reg off))
    (emit (a64-cmp-w-imm 9 val))
    (emit (a64-b-ne (ash (- lbl *emit-pc*) -2)))))

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

(defun emit-cmp-branch-at (reg want tmp)
  (emit-imm64 tmp want)
  (emit (a64-cmp-x reg tmp))
  (let ((br-pos *emit-pc*))
    (emit 0)
    br-pos))

(defun emit-bpmp-store-lit (addr-idx val-idx)
  (declare (type u32 addr-idx val-idx))
  (emit (arm-ldr 1 0 (* 4 addr-idx)))
  (emit (arm-ldr 2 0 (* 4 val-idx)))
  (emit (arm-str 2 1 0)))

(defun put-bpmp-lits (vals)
  (let ((i 0))
    (declare (type u32 i))
    (dolist (v vals)
      (w32 (+ +iram-lit+ (* 4 i)) v)
      (setq i (+ i 1)))))

;; 4 distinct 4 KiB-granule TTBR0 page tables (ASIDs 1..4) + shared kernel TTBR1
(defun build-page-tables ()
  ;; Clear shared identity & TTBR1 tables
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; Shared TTBR0 identity / EL0 region (#x80000000..#x801FFFFF)
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+ +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-entry+ +pte-el1-ro+))
  (w64 (+ +pt0-l3-id+ (* #x20 8)) (logior +shared-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-id+ (* #x30 8)) (logior +el0-entry+ +pte-el0-ro-ng+))
  (w64 (+ +pt0-l3-id+ (* #x31 8)) (logior #x80031000  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-id+ (* #x32 8)) (logior #x80032000  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-id+ (* #x33 8)) (logior #x80033000  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-id+ (* #x34 8)) (logior #x80034000  +pte-el0-rw-ng+))
  ;; Per-core TTBR0 tables (c = 0..3): +va-cow+ (#x00400000) starts RO -> +pa-cow-shared+
  (dotimes (c 4)
    (declare (type u32 c))
    (let ((l1 (+ +pt0-l1-base+    (ash c 12)))
          (l2 (+ +pt0-l2-lo-base+ (ash c 12)))
          (l3 (+ +pt0-l3-lo-base+ (ash c 12))))
      (dotimes (i 512)
        (declare (type u32 i))
        (w64 (+ l1 (* i 8)) 0)
        (w64 (+ l2 (* i 8)) 0)
        (w64 (+ l3 (* i 8)) 0))
      (w64 (+ l1 (* 0 8)) (logior l2              +pte-table+))
      (w64 (+ l1 (* 2 8)) (logior +pt0-l2-id+     +pte-table+))
      (w64 (+ l2 (* 2 8)) (logior l3              +pte-table+))
      (w64 (+ l3 (* 0 8)) (logior +pa-cow-shared+ +pte-el0-ro-ng+))))
  ;; Kernel TTBR1 (T1SZ=25): VA #xFFFFFFFF_80000000 is L1[#x1FE]
  (w64 (+ +pt1-l1+ (* #x1FE 8))   (logior +pt1-l2+    +pte-table+))
  (w64 (+ +pt1-l2+ (* 0 8))       (logior +pt1-l3+    +pte-table+))
  (w64 (+ +pt1-l3+ (* #x10 8))    (logior +el1-entry+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x14 8))    (logior +vbar-el1-pa+ +pte-el1-ro+))
  (w64 (+ +pt1-l3+ (* #x16 8))    (logior #x80016000  +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x17 8))    (logior #x80017000  +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x18 8))    (logior #x80018000  +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x19 8))    (logior #x80019000  +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x20 8))    (logior +shared-pa+ +pte-el1-g+))
  (w64 (+ +pt1-l3+ (* #x21 8))    (logior +gicd+      +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x22 8))    (logior +gicc+      +pte-el1-dev+))
  (w64 (+ +pt1-l3+ (* #x23 8))    (logior +pmc+       +pte-el1-dev+))
  ;; Per-core TTBR0 L3 tables in kernel VA (#xFFFFFFFF80050000..#xFFFFFFFF80053FFF)
  (dotimes (c 4)
    (declare (type u32 c))
    (w64 (+ +pt1-l3+ (* (+ #x50 c) 8))
         (logior (+ +pt0-l3-lo-base+ (ash c 12)) +pte-el1-g+)))
  ;; Shared RO COW template page (#xFFFFFFFF80060000) & 4 private RW pages (#xFFFFFFFF80061000..#x64FFF)
  (w64 (+ +pt1-l3+ (* #x60 8)) (logior +pa-cow-shared+ +pte-el1-ro+))
  (dotimes (c 4)
    (declare (type u32 c))
    (w64 (+ +pt1-l3+ (* (+ #x61 c) 8))
         (logior (+ +pa-cow-priv-base+ (ash c 12)) +pte-el1-g+))))

;; Stage 1: BPMP ARM7TDMI live code in IRAM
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
                       +tzram+                          ; 9: TZRAM
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
  ;; R0 = +iram-lit+ (#x40010800)
  (emit #xE3A00101)                                     ; MOV R0, #0x40000000
  (emit #xE3800801)                                     ; ORR R0, R0, #0x00010000
  (emit #xE3800C08)                                     ; ORR R0, R0, #0x00000800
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

;; Stage 2a: Unified CCPLEX Secure EL3 SecMon (+tzram+ & +vbar-el3+) for all 4 cores
(defun emit-ccplex-el3 ()
  (emit-at +tzram+)
  ;; X19 = core_id = MPIDR_EL1[1:0]
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  ;; SP_EL3 = +sp3-base+ + (core_id << 12)
  (emit-imm32 0 +sp3-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  ;; Record CurrentEL (expected 12) in +mb-el3-cur+[core_id]
  (emit-imm32 20 +shared-pa+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el3-cur+))
  ;; Common timer/EL3 setup
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit-imm32 9 +cntfrq-19m2+)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0 = 19.2 MHz
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit-imm32 9 +hcr-rw+)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2.RW = 1
  (emit-imm32 9 +scr-ns-rw-hce+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = NS | RW | HCE (SMD=0)
  ;; Banked GICv2 Group 1 NS & CPU interface setup (all cores)
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 = all Group 1 NS
  (emit-imm32 10 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 10 #x004))                          ; GICC_PMR = 0xFF
  (emit-imm32 9 3)
  (emit (a64-strw 9 10 #x000))                          ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Core 0 only: GICD global setup, SYSCTR enable, and release Cores 1, 2, 3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x084))                         ; GICD_IGROUPR1 = all Group 1 NS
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
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  ;; Install VBAR_EL3 and ERET to NS EL1h (SPSR_EL3 = #x3C5)
  (emit-imm32 9 +vbar-el3+)
  (emit (a64-msr 3 6 12 0 0 9))
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 6 4 0 0 9))
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 6 4 0 1 9))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL3: 1-insn B stub at +0x400 (Lower-EL AArch64 Sync) -> handler at +0x800
  ;; Uses X25..X28 only (disjoint from EL0t X0..X9 and EL1 X10..X18); returns token in X0
  (patch32 (+ +vbar-el3+ #x400) (a64-b (ash #x400 -2)))
  (emit-at (+ +vbar-el3+ #x800))
  (emit-imm32 26 +shared-pa+)
  (emit (a64-mrs 3 6 5 2 0 25))                         ; X25 = ESR_EL3
  (let ((b-bad (emit-cmp-branch-at 25 +esr-smc-rt+ 27)))
    ;; SMC #0x224: return PMC_SCRATCH0 ^ (#xE1300000 | core_id) in X0
    (emit (a64-mrs 3 0 0 0 5 27))                       ; X27 = core_id
    (emit (a64-and-w-3 27 27))
    (emit (a64-add-x-lsl 28 26 27 2))                   ; X28 = +shared-pa+ + (core_id << 2)
    (emit (a64-strw 25 28 +mb-smc-esr+))
    (emit-imm32 25 (+ +pmc+ #x050))
    (emit (a64-ldrw 0 25 0))                            ; W0 = PMC_SCRATCH0
    (emit-imm32 25 +el3-xor+)
    (emit (a64-orr-w 25 25 27))                         ; W25 = #xE1300000 | core_id
    (emit (a64-eor-w 0 0 25))                           ; W0 = seed ^ (#xE1300000 | core_id)
    (emit (a64-strw 0 28 +mb-smc-tok+))
    ;; Atomically increment +mb-smc-cnt+ (0 -> 4)
    (emit-imm32 25 (+ +shared-pa+ +mb-smc-cnt+))
    (emit-atomic-inc 25 27 28)
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((bad *emit-pc*))
      (patch32 b-bad (a64-b-ne (ash (- bad b-bad) -2)))
      (emit-imm32 27 (+ +shared-pa+ +mb-unexp-cnt+))
      (emit-atomic-inc 27 28 26)
      (emit-imm32 26 +shared-pa+)
      (emit (a64-strw 25 26 +mb-unexp-esr+))
      (emit (a64-b 0)))))

;; Stage 2b: Unified NS EL1h kernel (+el1-entry+) with per-core TTBR0 ASID=1..4 + VBAR_EL1
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  ;; X19 = core_id = MPIDR_EL1[1:0]
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  ;; Configure 4 KiB split MMU with per-core TTBR0_EL1 = ((core_id + 1) << 48) | pt0_l1[core_id]
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))                         ; MAIR_EL1
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))                          ; TCR_EL1
  (emit (a64-add-w-imm 10 19 1))                        ; W10 = ASID = core_id + 1
  (emit (a64-add-x-lsl 11 31 10 48))                    ; X11 = ASID << 48
  (emit-imm64 12 +pt0-l1-base+)
  (emit (a64-add-x-lsl 12 12 19 12))                    ; X12 = pt0_l1[core_id]
  (emit (a64-orr-x 11 11 12))
  (emit (a64-msr 3 0 2 0 0 11))                         ; TTBR0_EL1
  (emit-imm64 9 +pt1-l1+)
  (emit (a64-msr 3 0 2 0 1 9))                          ; TTBR1_EL1
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))                          ; SCTLR_EL1 (M=1, C=1, I=1)
  (emit (a64-isb))
  ;; Branch to TTBR1 high VA continuation
  (let ((b-high *emit-pc*))
    (emit-imm64 9 #xFFFFFFFFFFFFFFFF)
    (emit (a64-br 9))
    (let ((high-pa *emit-pc*))
      (let ((high-va (logior #xFFFFFFFF00000000 high-pa)))
        (emit-at b-high)
        (emit-imm64 9 high-va)
        (emit (a64-br 9)))
      (emit-at high-pa)))
  ;; Now executing in TTBR1 high VA!
  ;; Per-core SP_EL1 (high VA) and SP_EL0 (TTBR0 identity VA)
  (emit-imm64 0 +va-sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
  ;; Per-core shared mailbox slot base
  (emit-imm64 20 +va-shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  ;; Record CurrentEL (expected 4) and TTBR0_EL1 (low/high halves)
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))
  (emit (a64-mrs 3 0 2 0 0 9))
  (emit (a64-strw 9 21 +mb-ttbr0-lo+))
  (emit (a64-lsr-x 9 9 32))
  (emit (a64-strw 9 21 +mb-ttbr0-hi+))
  ;; Enable FP/SIMD and install high-VA VBAR_EL1
  (emit-imm32 0 +cpacr-fpen3+)
  (emit (a64-msr 3 0 1 0 2 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 0))
  ;; Drop to NS EL0t (SPSR_EL1 = 0)
  (emit-imm32 0 0)
  (emit (a64-msr 3 0 4 0 0 0))                          ; SPSR_EL1 = EL0t
  (emit-imm32 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1: 1-insn PC-relative B stub to +0x900 (Sync from Lower EL AArch64)
  (patch32 (+ +vbar-el1-pa+ #x400) (a64-b (ash (- +el1-sync-pa+ (+ +vbar-el1-pa+ #x400)) -2)))

  ;; EL1 Sync handler at +0x900 (uses X10..X18 only; X19 = core_id)
  (emit-at +el1-sync-pa+)
  (emit-imm64 16 +va-shared+)
  (emit (a64-add-x-lsl 15 16 19 2))                     ; X15 = +va-shared+ + (core_id << 2)
  (emit (a64-mrs 3 0 5 2 0 17))                         ; X17 = ESR_EL1
  (emit (a64-ubfx-x 14 17 26 6))                        ; W14 = EC
  (emit (a64-cmp-w-imm 14 +ec-dabt-lo+))
  (let ((b-dabt *emit-pc*))
    (emit 0)
    (let ((b-smc  (emit-cmp-branch-at 17 +esr-svc-smc+  18))
          (b-done (emit-cmp-branch-at 17 +esr-svc-done+ 18)))
      ;; Unexpected EL1 Sync exception
      (emit-imm64 16 (+ +va-shared+ +mb-unexp-cnt+))
      (emit-atomic-inc 16 18 14)
      (emit-imm64 16 +va-shared+)
      (emit (a64-strw 17 16 +mb-unexp-esr+))
      (emit (a64-b 0))

      ;; Data Abort from Lower EL (EC=#x24): handle COW Permission Fault (DFSC=#x0F)
      (let ((lbl *emit-pc*))
        (patch32 b-dabt (a64-b-eq (ash (- lbl b-dabt) -2)))
        (emit (a64-ubfx-x 14 17 0 6))                   ; W14 = DFSC
        (emit (a64-cmp-w-imm 14 +dfsc-perm-l3+))
        (let ((b-cow-ok *emit-pc*))
          (emit 0)
          ;; Unexpected Data Abort
          (emit-imm64 16 (+ +va-shared+ +mb-unexp-cnt+))
          (emit-atomic-inc 16 18 14)
          (emit-imm64 16 +va-shared+)
          (emit (a64-strw 17 16 +mb-unexp-esr+))
          (emit (a64-b 0))
          (let ((lbl-ok *emit-pc*))
            (patch32 b-cow-ok (a64-b-eq (ash (- lbl-ok b-cow-ok) -2)))))
        ;; Record COW fault count, ESR_EL1, FAR_EL1
        (emit (a64-ldrw 18 15 +mb-cow-fault-cnt+))
        (emit (a64-add-w-imm 18 18 1))
        (emit (a64-strw 18 15 +mb-cow-fault-cnt+))
        (emit (a64-strw 17 15 +mb-cow-esr+))
        (emit (a64-mrs 3 0 6 0 0 18))                   ; FAR_EL1
        (emit (a64-strw 18 15 +mb-cow-far+))
        ;; Copy first 32 bytes (4 qwords) from P_SHARED to P_PRIV[core_id]
        (emit-imm64 14 +va-cow-shared+)
        (emit-imm64 13 +va-cow-priv-base+)
        (emit (a64-add-x-lsl 13 13 19 12))
        (emit-imm32 12 4)
        (let ((lbl-copy *emit-pc*))
          (emit (a64-ldrx 18 14 0))
          (emit (a64-strx 18 13 0))
          (emit (a64-add-x-imm 14 14 8))
          (emit (a64-add-x-imm 13 13 8))
          (emit (a64-subs-w-imm 12 12 1))
          (emit (a64-b-ne (ash (- lbl-copy *emit-pc*) -2))))
        ;; Update core_id's TTBR0 L3[0] PTE to P_PRIV[core_id] | +pte-el0-rw-ng+
        (emit-imm64 14 +va-pt0-l3-base+)
        (emit (a64-add-x-lsl 14 14 19 12))
        (emit-imm64 13 +pa-cow-priv-base+)
        (emit (a64-add-x-lsl 13 13 19 12))
        (emit-imm64 18 +pte-el0-rw-ng+)
        (emit (a64-orr-x 13 13 18))
        (emit (a64-strx 13 14 0))
        (emit (a64-dsb-ishst))
        ;; TLBI VAE1IS, (((core_id + 1) << 48) | (+va-cow+ >> 12))
        (emit (a64-add-w-imm 18 19 1))                  ; ASID = core_id + 1
        (emit (a64-add-x-lsl 18 31 18 48))
        (emit-imm64 13 (ash +va-cow+ -12))
        (emit (a64-orr-x 18 18 13))
        (emit (a64-tlbi-vae1is 18))
        (emit (a64-dsb-ish))
        (emit (a64-isb))
        (emit (a64-eret)))

      ;; SVC #0x224: record SPSR_EL1[3:0], forward to EL3 SMC #0x224, return X0 to EL0t
      (let ((lbl *emit-pc*))
        (patch32 b-smc (a64-b-eq (ash (- lbl b-smc) -2)))
        (emit (a64-mrs 3 0 4 0 0 18))                   ; SPSR_EL1
        (emit (a64-and-w-f 18 18))                      ; mode bits [3:0] (EL0t == 0)
        (emit (a64-strw 18 15 +mb-el0-spsr+))
        (emit (a64-ldrw 18 15 +mb-svc-smc-cnt+))
        (emit (a64-add-w-imm 18 18 1))
        (emit (a64-strw 18 15 +mb-svc-smc-cnt+))
        (emit (a64-smc +smc-imm-rt+))
        (emit (a64-isb))
        (emit (a64-eret)))

      ;; SVC #0x7F: Core 0 writes PMC_SCRATCH3/4 completion marker and spins
      (let ((lbl *emit-pc*))
        (patch32 b-done (a64-b-eq (ash (- lbl b-done) -2)))
        (emit (a64-ldrw 18 16 +mb-svc-done-cnt+))
        (emit (a64-add-w-imm 18 18 1))
        (emit (a64-strw 18 16 +mb-svc-done-cnt+))
        (emit-imm64 17 +va-pmc+)
        (emit (a64-ldrw 18 16 +mb-done-cnt+))
        (emit (a64-strw 18 17 #x45C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 18 +done-mark+)
        (emit (a64-strw 18 17 #x460))                   ; PMC_SCRATCH4 = #xD2240000
        (emit-imm32 18 1)
        (emit (a64-strw 18 16 +mb-done-flag+))
        (emit (a64-b 0))))))

;; Stage 3: Live 4-Core NS EL0t (+el0-entry+, uses X0..X9 only; X19 = core_id)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-add-x-lsl 2 1 19 2))
  (emit-imm32 4 +va-cow+)
  ;; Mark EL0t entry
  (emit-imm32 3 1)
  (emit (a64-strw 3 2 +mb-el0-seen+))
  ;; Read +va-cow+ (initially RO shared template #xC0000000)
  (emit (a64-ldrw 3 4 0))
  (emit (a64-strw 3 2 +mb-cow-before+))
  ;; Write #x22400000 | (core_id + 1) to +va-cow+ -> triggers COW DFSC=#x0F fault & retry!
  (emit (a64-add-w-imm 5 19 1))
  (emit-imm32 3 +cow-priv-base-v+)
  (emit (a64-orr-w 3 3 5))
  (emit (a64-strw 3 4 0))
  ;; Read back +va-cow+ verifying private COW value
  (emit (a64-ldrw 6 4 0))
  (emit (a64-strw 6 2 +mb-cow-after+))
  ;; Invoke SVC #0x224 -> EL1 -> SMC #0x224 -> EL3, record token returned in X0
  (emit (a64-svc +svc-imm-smc+))
  (emit (a64-strw 0 2 +mb-el0-smc-tok+))
  ;; Mark per-core done and atomically increment +mb-done-cnt+ (0 -> 4)
  (emit-imm32 3 +done-mark+)
  (emit (a64-orr-w 3 3 19))
  (emit (a64-strw 3 2 +mb-core-done+))
  (emit-imm32 4 (+ +shared-pa+ +mb-done-cnt+))
  (emit-atomic-inc 4 5 6)
  ;; Core 0 waits for all 4 cores, then SVC #0x7F writes PMC_SCRATCH3/4
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-wait-eq 1 +mb-done-cnt+ 4)
    (emit (a64-svc +svc-imm-done+))
    (emit (a64-b 0))
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))
      (emit (a64-b 0)))))

(defun run-test ()
  (soc-reset)
  (build-page-tables)
  (w32 +pa-cow-shared+ +cow-shared-val+)
  (dotimes (c 4)
    (w32 (+ +pa-cow-priv-base+ (ash c 12)) 0))
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el1)
  (emit-ccplex-el0)
  ;; Zero shared mailbox and plant sentinels so EL0t SPSR == 0 is proven live
  (dotimes (i 96)
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (dotimes (c 4)
    (w32 (+ +shared-pa+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  ;; Reset CPUs and run coupled lockstep execution
  (nx-cpu-direct-reset)
  (bpmp-run-frame 8000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> NS EL1h (distinct ASIDs 1..4) -> NS EL0t"
         (list (r32 (+ +shared-pa+ +mb-el3-cur+ 0))
               (r32 (+ +shared-pa+ +mb-el3-cur+ 4))
               (r32 (+ +shared-pa+ +mb-el3-cur+ 8))
               (r32 (+ +shared-pa+ +mb-el3-cur+ 12))
               (r32 (+ +shared-pa+ +mb-el1-cur+ 0))
               (r32 (+ +shared-pa+ +mb-el1-cur+ 4))
               (r32 (+ +shared-pa+ +mb-el1-cur+ 8))
               (r32 (+ +shared-pa+ +mb-el1-cur+ 12))
               (r32 (+ +shared-pa+ +mb-el0-seen+ 0))
               (r32 (+ +shared-pa+ +mb-el0-seen+ 4))
               (r32 (+ +shared-pa+ +mb-el0-seen+ 8))
               (r32 (+ +shared-pa+ +mb-el0-seen+ 12))
               (logand (ash (r32 (+ +shared-pa+ +mb-ttbr0-hi+ 0)) -16) #xFFFF)
               (logand (ash (r32 (+ +shared-pa+ +mb-ttbr0-hi+ 4)) -16) #xFFFF)
               (logand (ash (r32 (+ +shared-pa+ +mb-ttbr0-hi+ 8)) -16) #xFFFF)
               (logand (ash (r32 (+ +shared-pa+ +mb-ttbr0-hi+ 12)) -16) #xFFFF)
               (r32 (+ +shared-pa+ +mb-ttbr0-lo+ 0))
               (r32 (+ +shared-pa+ +mb-ttbr0-lo+ 4))
               (r32 (+ +shared-pa+ +mb-ttbr0-lo+ 8))
               (r32 (+ +shared-pa+ +mb-ttbr0-lo+ 12))
               (r32 +sysctr+))
         (list 12 12 12 12
               4 4 4 4
               1 1 1 1
               1 2 3 4
               (+ +pt0-l1-base+ #x0000)
               (+ +pt0-l1-base+ #x1000)
               (+ +pt0-l1-base+ #x2000)
               (+ +pt0-l1-base+ #x3000)
               1))
  (check "All 4 cores took 1 COW DFSC=#x0F fault and isolated private pages"
         (list (r32 (+ +shared-pa+ +mb-cow-before+ 0))
               (r32 (+ +shared-pa+ +mb-cow-before+ 4))
               (r32 (+ +shared-pa+ +mb-cow-before+ 8))
               (r32 (+ +shared-pa+ +mb-cow-before+ 12))
               (r32 (+ +shared-pa+ +mb-cow-fault-cnt+ 0))
               (r32 (+ +shared-pa+ +mb-cow-fault-cnt+ 4))
               (r32 (+ +shared-pa+ +mb-cow-fault-cnt+ 8))
               (r32 (+ +shared-pa+ +mb-cow-fault-cnt+ 12))
               (r32 (+ +shared-pa+ +mb-cow-far+ 0))
               (r32 (+ +shared-pa+ +mb-cow-far+ 4))
               (r32 (+ +shared-pa+ +mb-cow-far+ 8))
               (r32 (+ +shared-pa+ +mb-cow-far+ 12))
               (logand (r32 (+ +shared-pa+ +mb-cow-esr+ 0)) #x3F)
               (logand (r32 (+ +shared-pa+ +mb-cow-esr+ 4)) #x3F)
               (logand (r32 (+ +shared-pa+ +mb-cow-esr+ 8)) #x3F)
               (logand (r32 (+ +shared-pa+ +mb-cow-esr+ 12)) #x3F)
               (r32 (+ +shared-pa+ +mb-cow-after+ 0))
               (r32 (+ +shared-pa+ +mb-cow-after+ 4))
               (r32 (+ +shared-pa+ +mb-cow-after+ 8))
               (r32 (+ +shared-pa+ +mb-cow-after+ 12))
               (r32 +pa-cow-shared+)
               (r32 (+ +pa-cow-priv-base+ #x0000))
               (r32 (+ +pa-cow-priv-base+ #x1000))
               (r32 (+ +pa-cow-priv-base+ #x2000))
               (r32 (+ +pa-cow-priv-base+ #x3000)))
         (list +cow-shared-val+ +cow-shared-val+ +cow-shared-val+ +cow-shared-val+
               1 1 1 1
               +va-cow+ +va-cow+ +va-cow+ +va-cow+
               +dfsc-perm-l3+ +dfsc-perm-l3+ +dfsc-perm-l3+ +dfsc-perm-l3+
               (logior +cow-priv-base-v+ 1)
               (logior +cow-priv-base-v+ 2)
               (logior +cow-priv-base-v+ 3)
               (logior +cow-priv-base-v+ 4)
               +cow-shared-val+
               (logior +cow-priv-base-v+ 1)
               (logior +cow-priv-base-v+ 2)
               (logior +cow-priv-base-v+ 3)
               (logior +cow-priv-base-v+ 4)))
  (let ((tok0 (logxor +boot-seed+ (logior +el3-xor+ 0)))
        (tok1 (logxor +boot-seed+ (logior +el3-xor+ 1)))
        (tok2 (logxor +boot-seed+ (logior +el3-xor+ 2)))
        (tok3 (logxor +boot-seed+ (logior +el3-xor+ 3))))
    (check "All 4 cores completed SVC -> SMC #0x224 SecMon round-trip"
           (list (r32 (+ +shared-pa+ +mb-el0-spsr+ 0))
                 (r32 (+ +shared-pa+ +mb-el0-spsr+ 4))
                 (r32 (+ +shared-pa+ +mb-el0-spsr+ 8))
                 (r32 (+ +shared-pa+ +mb-el0-spsr+ 12))
                 (r32 (+ +shared-pa+ +mb-svc-smc-cnt+ 0))
                 (r32 (+ +shared-pa+ +mb-svc-smc-cnt+ 4))
                 (r32 (+ +shared-pa+ +mb-svc-smc-cnt+ 8))
                 (r32 (+ +shared-pa+ +mb-svc-smc-cnt+ 12))
                 (r32 (+ +shared-pa+ +mb-smc-cnt+))
                 (r32 (+ +shared-pa+ +mb-smc-esr+ 0))
                 (r32 (+ +shared-pa+ +mb-smc-esr+ 4))
                 (r32 (+ +shared-pa+ +mb-smc-esr+ 8))
                 (r32 (+ +shared-pa+ +mb-smc-esr+ 12))
                 (r32 (+ +shared-pa+ +mb-smc-tok+ 0))
                 (r32 (+ +shared-pa+ +mb-smc-tok+ 4))
                 (r32 (+ +shared-pa+ +mb-smc-tok+ 8))
                 (r32 (+ +shared-pa+ +mb-smc-tok+ 12))
                 (r32 (+ +shared-pa+ +mb-el0-smc-tok+ 0))
                 (r32 (+ +shared-pa+ +mb-el0-smc-tok+ 4))
                 (r32 (+ +shared-pa+ +mb-el0-smc-tok+ 8))
                 (r32 (+ +shared-pa+ +mb-el0-smc-tok+ 12)))
           (list 0 0 0 0
                 1 1 1 1
                 4
                 +esr-smc-rt+ +esr-smc-rt+ +esr-smc-rt+ +esr-smc-rt+
                 tok0 tok1 tok2 tok3
                 tok0 tok1 tok2 tok3)))
  (check "PMC_SCRATCH0/3/4 completion marker verified"
         (list (r32 (+ +pmc+ #x050))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared-pa+ +mb-done-cnt+))
               (r32 (+ +shared-pa+ +mb-svc-done-cnt+))
               (r32 (+ +shared-pa+ +mb-done-flag+))
               (r32 (+ +shared-pa+ +mb-core-done+ 0))
               (r32 (+ +shared-pa+ +mb-core-done+ 4))
               (r32 (+ +shared-pa+ +mb-core-done+ 8))
               (r32 (+ +shared-pa+ +mb-core-done+ 12)))
         (list +boot-seed+ 4 +done-mark+ 4 1 1
               +done-mark+
               (logior +done-mark+ 1)
               (logior +done-mark+ 2)
               (logior +done-mark+ 3)))
  (check "Zero unexpected faults and no unmapped SoC accesses"
         (list (r32 (+ +shared-pa+ +mb-unexp-cnt+))
               (r32 (+ +shared-pa+ +mb-unexp-esr+))
               sys.nx.soc::*soc-unmapped*)
         '(0 0 0))
  (format t "nx_coldboot_bpmp_smp4_asid_cow_smc_slice224: all passed~%"))

(run-test)
