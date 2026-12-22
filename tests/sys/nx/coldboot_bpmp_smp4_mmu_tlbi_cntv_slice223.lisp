;;;; coldboot_bpmp_smp4_mmu_tlbi_cntv_slice223.lisp - Slice 223:
;;;;   BPMP -> 4-Core SMP CCPLEX with 4 KiB Split MMU (TTBR0/TTBR1 ASID=1)
;;;;   + Per-Core CNTV PPI 27 Timer Preemption + Cross-Core TLBI VAE1IS Shootdown
;;;;
;;;;   - Stage 1 (BPMP ARM7TDMI at +iram-code+ = #x40010000):
;;;;     1) Writes boot seed #xB2230004 to PMC_SCRATCH0 (#x7000E450).
;;;;     2) Runs FLOW_CTLR_RAM_REPAIR, powers on CRAIL/C0NC/CE0 via PMC_PWRGATE_TOGGLE,
;;;;        programs SB_AA64_RESET_LOW/HIGH to +tzram+, releases CCPLEX Core 0 via
;;;;        CAR RST_CPUG_CMPLX_CLR, and halts COP via FLOW_CTLR_HALT_COP_EVENTS.
;;;;   - Stage 2 (4-Core EL3 -> NS EL1h with 4 KiB Split MMU -> NS EL0t):
;;;;     1) Core 0 builds shared 4 KiB TTBR0/TTBR1 page tables (T0SZ=25, T1SZ=25, AS=1,
;;;;        ASID=1), mapping V_DATA (#x00400000) -> P_OLD (#x80240000, #x01D00001),
;;;;        configures GICv2 + SYSCTR, powers on CE1..CE3, and releases Cores 1..3.
;;;;     2) All 4 cores transition EL3 -> NS EL1h, program MAIR/TCR/TTBR0/TTBR1, enable
;;;;        SCTLR_EL1 (M=1, C=1, I=1), jump to TTBR1 high VA, enable PPI 27 in
;;;;        GICD_ISENABLER0, arm CNTV_TVAL_EL0 / CNTV_CTL_EL0 = 1, and ERET to NS EL0t.
;;;;   - Stage 3 (4-Core Live EL0t CNTV PPI 27 + TLBI VAE1IS Shootdown):
;;;;     1) All 4 cores read V_DATA (#x01D00001, warming each core's TLB) and wait for
;;;;        their own CNTV PPI 27 IRQ to fire once in EL1 (masking CNTV_CTL_EL0 and
;;;;        incrementing per-core timer count 1, 1, 1, 1).
;;;;     2) Once all 4 cores warmed their TLBs and took PPI 27, Core 0 issues
;;;;        SVC #0x223 so EL1 remaps V_DATA -> P_NEW (#x80242000, #x2230BEEF), runs
;;;;        DSB ISHST + TLBI VAE1IS + DSB ISH + ISB, and releases the shootdown barrier.
;;;;     3) All 4 cores in EL0t re-read V_DATA and verify every core observes
;;;;        #x2230BEEF, then Core 0 issues SVC #0x7F to write PMC_SCRATCH3/4.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-bpmp-smp4-mmu-tlbi-cntv-slice223
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-bpmp-smp4-mmu-tlbi-cntv-slice223)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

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
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +sp3-base+      #x7C013000)

;; DRAM physical layout (4 KiB aligned)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1-pa+   #x80014000)
(defconstant +el1-irq-pa+    (+ +vbar-el1-pa+ #x800))
(defconstant +el1-sync-pa+   (+ +vbar-el1-pa+ #x900))
(defconstant +sp1-base+      #x80016800)
(defconstant +shared-pa+     #x80020000)
(defconstant +el0-entry+     #x80030000)
(defconstant +sp0-base+      #x80031800)

;; 4 KiB page tables (T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1)
(defconstant +pt0-l1+        #x80040000)
(defconstant +pt0-l2-lo+     #x80041000)
(defconstant +pt0-l3-lo+     #x80042000)
(defconstant +pt0-l2-id+     #x80043000)
(defconstant +pt0-l3-id+     #x80044000)
(defconstant +pt1-l1+        #x80048000)
(defconstant +pt1-l2+        #x80049000)
(defconstant +pt1-l3+        #x8004A000)

;; Remapped data backing pages
(defconstant +pa-old+        #x80240000)
(defconstant +pa-new+        #x80242000)

;; Virtual addresses
(defconstant +va-data+       #x00400000)
(defconstant +va-vbar-el1+   #xFFFFFFFF80014000)
(defconstant +va-sp1-base+   #xFFFFFFFF80016800)
(defconstant +va-shared+     #xFFFFFFFF80020000)
(defconstant +va-gicd+       #xFFFFFFFF80021000)
(defconstant +va-gicc+       #xFFFFFFFF80022000)
(defconstant +va-pmc+        #xFFFFFFFF80023000)
(defconstant +va-pt0-l3-lo+  #xFFFFFFFF80042000)

;; Page-table descriptor attributes (4 KiB granule, SH=3 IS, AF=1)
(defconstant +pte-table+     #x003)
(defconstant +pte-el1-g+     #x703) ; AttrIndx=0 Normal WB, AP=00, nG=0
(defconstant +pte-el1-ro+    #x783) ; AttrIndx=0 Normal WB, AP=10, nG=0
(defconstant +pte-el1-dev+   #x707) ; AttrIndx=1 Device-nGnRnE, AP=00, nG=0
(defconstant +pte-el0-rw-ng+ #xF43) ; AttrIndx=0 Normal WB, AP=01, nG=1
(defconstant +pte-el0-ro-ng+ #xFC3) ; AttrIndx=0 Normal WB, AP=11, nG=1

;; MMU / control register & GIC constants
(defconstant +asid+          1)
(defconstant +ttbr0-val+     (logior (ash +asid+ 48) +pt0-l1+))
(defconstant +tcr-val+       #x0000001080190019) ; T0SZ=25, T1SZ=25, TG0=4K, TG1=4K, AS=1
(defconstant +mair-val+      #x00000000000000FF) ; AttrIndx0=Normal WB, AttrIndx1=Device-nGnRnE
(defconstant +sctlr-on+      #x00001005)         ; M=1, C=1, I=1
(defconstant +cntfrq-19m2+   19200000)
(defconstant +scr-ns-rw-hce+ #x501)              ; RW(10) | HCE(8) | NS(0)
(defconstant +hcr-rw+        #x80000000)         ; RW(31)
(defconstant +cpacr-fpen3+   #x00300000)         ; FPEN(21:20) = 3
(defconstant +ppi-cntv+      27)
(defconstant +ppi-cntv-en+   #x08000000)         ; bit 27 in GICD_ISENABLER0
(defconstant +cntv-tval+     100)
(defconstant +rel-sec-mask+  #x200E000E)         ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; Protocol constants & markers
(defconstant +boot-seed+     #xB2230004)
(defconstant +done-mark+     #xD2230000)
(defconstant +val-old+       #x01D00001)
(defconstant +val-new+       #x2230BEEF)
(defconstant +svc-imm-sd+    #x223)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-sd+    #x56000223)         ; EC=0x15, ISS=0x223
(defconstant +esr-svc-done+  #x5600007F)         ; EC=0x15, ISS=0x07F

;; Shared mailbox offsets (+shared-pa+ / +va-shared+, zeroed before run)
(defconstant +mb-warm-cnt+       #x00) ; cores that read V_DATA before remap (0 -> 4)
(defconstant +mb-timer-done-cnt+ #x04) ; cores that handled CNTV PPI 27 (0 -> 4)
(defconstant +mb-sd-done+        #x08) ; Core 0 finished remap + TLBI VAE1IS (0 -> 1)
(defconstant +mb-after-cnt+      #x0C) ; secondary cores that re-read V_DATA (0 -> 3)
(defconstant +mb-svc-sd-cnt+     #x10) ; Core 0 SVC #0x223 count (1)
(defconstant +mb-svc-done-cnt+   #x14) ; Core 0 SVC #0x7F count (1)
(defconstant +mb-el0-spsr+       #x18) ; SPSR_EL1[3:0] saved on SVC #0x223 (0 = EL0t)
(defconstant +mb-done-flag+      #x1C) ; Core 0 finished flag (1)
(defconstant +mb-unexp-cnt+      #x20) ; unexpected fault/exception count (0)
(defconstant +mb-unexp-esr+      #x24) ; unexpected ESR (0)
(defconstant +mb-unexp-iar-c+    #x28) ; unexpected IRQ IAR count (0)
(defconstant +mb-unexp-iar+      #x2C) ; unexpected IRQ IAR (0)
(defconstant +mb-el3-cur+        #x30) ; per-core CurrentEL at EL3 (4 words)
(defconstant +mb-el1-cur+        #x40) ; per-core CurrentEL at EL1 (4 words)
(defconstant +mb-before+         #x50) ; per-core V_DATA before remap (4 words)
(defconstant +mb-after+          #x60) ; per-core V_DATA after TLBI VAE1IS (4 words)
(defconstant +mb-cntv-cnt+       #x70) ; per-core CNTV PPI 27 IRQ count (4 words)
(defconstant +mb-cntv-iar+       #x80) ; per-core CNTV GICC_IAR value (4 words)
(defconstant +mb-el0-seen+       #x90) ; per-core EL0t entry flag (4 words)
(defconstant +mb-core-done+      #xA0) ; per-core completion marker (4 words)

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
(defun a64-dsb-ishst ()         #xD5033A9F)
(defun a64-dsb-ish ()           #xD5033B9F)
(defun a64-isb ()               #xD5033FDF)
(defun a64-eret ()              #xD69F03E0)
(defun a64-b (off-words)        (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)     (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)     (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)    (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-br (rn)              (logior #xD61F0000 (ash rn 5)))
(defun a64-movz (rd imm16 hw)   (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)   (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)        (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm sh)
  (logior #x8B000000 (ash (logand rm 31) 16) (ash (logand sh 63) 10) (ash (logand rn 31) 5) rd))
(defun a64-add-w-imm (rd rn im) (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)      (logior #x12000400 (ash rn 5) rd)) ; AND Wd, Wn, #3
(defun a64-and-w-f (rd rn)      (logior #x12000C00 (ash rn 5) rd)) ; AND Wd, Wn, #0xF
(defun a64-and-w-3ff (rd rn)    (logior #x12002400 (ash rn 5) rd)) ; AND Wd, Wn, #0x3FF
(defun a64-orr-w (rd rn rm)     (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-x (rn rm)        (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w-imm (rn im)    (logior #x7100001F (ash (logand im #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)     (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)     (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strx (rt rn off)     (logior #xF9000000 (ash (logand (ash off -3) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)      (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)   (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-tlbi-vae1is (rt)     (logior #xD5088320 rt)) ; SYS #0, C8, C3, #1, Xt
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-svc (imm16)          (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))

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

;; Shared 4 KiB-granule split page tables (TTBR0 ASID=1 + kernel TTBR1)
(defun build-page-tables ()
  (dotimes (i 512)
    (declare (type u32 i))
    (w64 (+ +pt0-l1+    (* i 8)) 0)
    (w64 (+ +pt0-l2-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l3-lo+ (* i 8)) 0)
    (w64 (+ +pt0-l2-id+ (* i 8)) 0)
    (w64 (+ +pt0-l3-id+ (* i 8)) 0)
    (w64 (+ +pt1-l1+    (* i 8)) 0)
    (w64 (+ +pt1-l2+    (* i 8)) 0)
    (w64 (+ +pt1-l3+    (* i 8)) 0))
  ;; TTBR0 low VA: V_DATA (#x00400000) -> P_OLD (EL0 RW, nG=1)
  (w64 (+ +pt0-l1+    (* 0 8))    (logior +pt0-l2-lo+ +pte-table+))
  (w64 (+ +pt0-l2-lo+ (* 2 8))    (logior +pt0-l3-lo+ +pte-table+))
  (w64 (+ +pt0-l3-lo+ (* 0 8))    (logior +pa-old+    +pte-el0-rw-ng+))
  ;; TTBR0 identity / EL0 region (#x80000000..#x801FFFFF)
  (w64 (+ +pt0-l1+    (* 2 8))    (logior +pt0-l2-id+ +pte-table+))
  (w64 (+ +pt0-l2-id+ (* 0 8))    (logior +pt0-l3-id+ +pte-table+))
  (w64 (+ +pt0-l3-id+ (* #x10 8)) (logior +el1-entry+ +pte-el1-ro+))
  (w64 (+ +pt0-l3-id+ (* #x20 8)) (logior +shared-pa+ +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-id+ (* #x30 8)) (logior +el0-entry+ +pte-el0-ro-ng+))
  (w64 (+ +pt0-l3-id+ (* #x31 8)) (logior #x80031000  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-id+ (* #x32 8)) (logior #x80032000  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-id+ (* #x33 8)) (logior #x80033000  +pte-el0-rw-ng+))
  (w64 (+ +pt0-l3-id+ (* #x34 8)) (logior #x80034000  +pte-el0-rw-ng+))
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
  (w64 (+ +pt1-l3+ (* #x42 8))    (logior +pt0-l3-lo+ +pte-el1-g+)))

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

;; Stage 2a: Unified CCPLEX Secure EL3 SecMon (+tzram+) for all 4 cores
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
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = NS | RW | HCE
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
  (emit (a64-eret)))

;; Stage 2b: Unified NS EL1h kernel (+el1-entry+) with 4 KiB split MMU + VBAR_EL1
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  ;; X19 = core_id = MPIDR_EL1[1:0]
  (emit (a64-mrs 3 0 0 0 5 19))
  (emit (a64-and-w-3 19 19))
  ;; Configure 4 KiB split MMU (TTBR0 ASID=1 + kernel TTBR1) and jump to high VA
  (emit-imm64 9 +mair-val+)
  (emit (a64-msr 3 0 10 2 0 9))                         ; MAIR_EL1
  (emit-imm64 9 +tcr-val+)
  (emit (a64-msr 3 0 2 0 2 9))                          ; TCR_EL1
  (emit-imm64 9 +ttbr0-val+)
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1
  (emit-imm64 9 +pt1-l1+)
  (emit (a64-msr 3 0 2 0 1 9))                          ; TTBR1_EL1
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit-imm32 9 +sctlr-on+)
  (emit (a64-msr 3 0 1 0 0 9))                          ; SCTLR_EL1 (M=1, C=1, I=1)
  (emit (a64-isb))
  ;; Branch to TTBR1 high VA continuation
  (let ((b-high *emit-pc*))
    (emit-imm64 9 0)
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
  ;; Record CurrentEL (expected 4)
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))
  ;; Enable FP/SIMD and install high-VA VBAR_EL1
  (emit-imm32 0 +cpacr-fpen3+)
  (emit (a64-msr 3 0 1 0 2 0))
  (emit-imm64 0 +va-vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 0))
  ;; Enable banked CNTV PPI 27 in GICD_ISENABLER0
  (emit-imm64 8 +va-gicd+)
  (emit-imm32 9 +ppi-cntv-en+)
  (emit (a64-strw 9 8 #x100))
  ;; Arm per-core CNTV timer (CNTV_TVAL_EL0 = 100, CNTV_CTL_EL0 = 1)
  (emit-imm32 9 +cntv-tval+)
  (emit (a64-msr 3 3 14 3 0 9))                         ; CNTV_TVAL_EL0
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 14 3 1 9))                         ; CNTV_CTL_EL0 = ENABLE
  (emit (a64-dsb-ish))
  ;; Drop to NS EL0t (SPSR_EL1 = 0, IRQs unmasked)
  (emit-imm32 0 0)
  (emit (a64-msr 3 0 4 0 0 0))                          ; SPSR_EL1 = EL0t
  (emit-imm32 0 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 0))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1: 1-insn PC-relative B stubs to +0x800 (IRQ) and +0x900 (Sync from EL0t)
  (patch32 (+ +vbar-el1-pa+ #x280) (a64-b (ash (- +el1-irq-pa+  (+ +vbar-el1-pa+ #x280)) -2)))
  (patch32 (+ +vbar-el1-pa+ #x400) (a64-b (ash (- +el1-sync-pa+ (+ +vbar-el1-pa+ #x400)) -2)))
  (patch32 (+ +vbar-el1-pa+ #x480) (a64-b (ash (- +el1-irq-pa+  (+ +vbar-el1-pa+ #x480)) -2)))

  ;; EL1 IRQ handler at +0x800 (uses X10..X15 only, disjoint from EL0t X0..X9)
  (emit-at +el1-irq-pa+)
  (emit (a64-mrs 3 0 0 0 5 10))                         ; X10 = core_id
  (emit (a64-and-w-3 10 10))
  (emit-imm64 11 +va-shared+)
  (emit (a64-add-x-lsl 12 11 10 2))                     ; X12 = +va-shared+ + (core_id << 2)
  (emit-imm64 13 +va-gicc+)
  (emit (a64-ldrw 14 13 #x00C))                         ; W14 = GICC_IAR
  (emit (a64-and-w-3ff 15 14))                          ; W15 = INTID
  (emit (a64-cmp-w-imm 15 +ppi-cntv+))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    ;; CNTV PPI 27: mask timer (CNTV_CTL_EL0 = 0), record IAR, increment per-core count
    (emit (a64-msr 3 3 14 3 1 31))                      ; CNTV_CTL_EL0 = XZR
    (emit (a64-strw 14 12 +mb-cntv-iar+))
    (emit (a64-ldrw 15 12 +mb-cntv-cnt+))
    (emit (a64-add-w-imm 15 15 1))
    (emit (a64-strw 15 12 +mb-cntv-cnt+))
    (let ((b-eoi *emit-pc*))
      (emit 0)
      (let ((lbl *emit-pc*))
        (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2))))
      (emit (a64-strw 14 11 +mb-unexp-iar+))
      (emit (a64-ldrw 15 11 +mb-unexp-iar-c+))
      (emit (a64-add-w-imm 15 15 1))
      (emit (a64-strw 15 11 +mb-unexp-iar-c+))
      (let ((lbl *emit-pc*))
        (patch32 b-eoi (a64-b (ash (- lbl b-eoi) -2))))))
  (emit (a64-strw 14 13 #x010))                         ; GICC_EOIR = IAR
  (emit (a64-dsb-ish))
  (emit (a64-isb))
  (emit (a64-eret))

  ;; EL1 Sync handler at +0x900 (uses X16..X18 only)
  (emit-at +el1-sync-pa+)
  (emit-imm64 16 +va-shared+)
  (emit (a64-mrs 3 0 5 2 0 17))                         ; X17 = ESR_EL1
  (let ((b-sd   (emit-cmp-branch-at 17 +esr-svc-sd+   18))
        (b-done (emit-cmp-branch-at 17 +esr-svc-done+ 18)))
    ;; Unexpected EL1 Sync exception
    (emit (a64-ldrw 18 16 +mb-unexp-cnt+))
    (emit (a64-add-w-imm 18 18 1))
    (emit (a64-strw 18 16 +mb-unexp-cnt+))
    (emit (a64-strw 17 16 +mb-unexp-esr+))
    (emit (a64-b 0))
    ;; SVC #0x223: remap V_DATA -> P_NEW, DSB ISHST + TLBI VAE1IS + DSB ISH + ISB
    (let ((lbl *emit-pc*))
      (patch32 b-sd (a64-b-eq (ash (- lbl b-sd) -2)))
      (emit (a64-mrs 3 0 4 0 0 18))                     ; SPSR_EL1
      (emit (a64-and-w-f 18 18))                        ; mode bits [3:0] (EL0t == 0)
      (emit (a64-strw 18 16 +mb-el0-spsr+))
      (emit (a64-ldrw 18 16 +mb-svc-sd-cnt+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-strw 18 16 +mb-svc-sd-cnt+))
      ;; Remap pt0-l3-lo[0] -> +pa-new+ | +pte-el0-rw-ng+
      (emit-imm64 17 +va-pt0-l3-lo+)
      (emit-imm64 18 (logior +pa-new+ +pte-el0-rw-ng+))
      (emit (a64-strx 18 17 0))
      (emit (a64-dsb-ishst))
      ;; TLBI VAE1IS, ((ASID << 48) | (V_DATA >> 12))
      (emit-imm64 18 (logior (ash +asid+ 48) (ash +va-data+ -12)))
      (emit (a64-tlbi-vae1is 18))
      (emit (a64-dsb-ish))
      (emit (a64-isb))
      ;; Release barrier for all cores
      (emit-imm32 18 1)
      (emit (a64-strw 18 16 +mb-sd-done+))
      (emit (a64-eret)))
    ;; SVC #0x7F: write PMC_SCRATCH3/4 completion marker and spin
    (let ((lbl *emit-pc*))
      (patch32 b-done (a64-b-eq (ash (- lbl b-done) -2)))
      (emit (a64-ldrw 18 16 +mb-svc-done-cnt+))
      (emit (a64-add-w-imm 18 18 1))
      (emit (a64-strw 18 16 +mb-svc-done-cnt+))
      (emit-imm64 17 +va-pmc+)
      (emit (a64-ldrw 18 16 +mb-timer-done-cnt+))
      (emit (a64-strw 18 17 #x45C))                     ; PMC_SCRATCH3 = 4
      (emit-imm32 18 +done-mark+)
      (emit (a64-strw 18 17 #x460))                     ; PMC_SCRATCH4 = #xD2230000
      (emit (a64-strw 18 16 +mb-core-done+))
      (emit-imm32 18 1)
      (emit (a64-strw 18 16 +mb-done-flag+))
      (emit (a64-b 0)))))

;; Stage 3: Live 4-Core NS EL0t (+el0-entry+, uses X0..X9 only; X19 = core_id)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 1 +shared-pa+)
  (emit (a64-add-x-lsl 2 1 19 2))
  (emit-imm32 0 +va-data+)
  ;; Mark EL0t entry
  (emit-imm32 3 1)
  (emit (a64-strw 3 2 +mb-el0-seen+))
  ;; Read V_DATA before remap (warming each core's TLB)
  (emit (a64-ldrw 3 0 0))
  (emit (a64-strw 3 2 +mb-before+))
  ;; Atomically increment +mb-warm-cnt+ (0 -> 4)
  (emit-imm32 4 (+ +shared-pa+ +mb-warm-cnt+))
  (emit-atomic-inc 4 5 6)
  ;; Wait for this core's own CNTV PPI 27 IRQ to fire once in EL1
  (emit-wait-eq 2 +mb-cntv-cnt+ 1)
  ;; Atomically increment +mb-timer-done-cnt+ (0 -> 4)
  (emit-imm32 4 (+ +shared-pa+ +mb-timer-done-cnt+))
  (emit-atomic-inc 4 5 6)
  ;; Branch Core 0 vs Secondary Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    ;; Core 0: wait for all 4 cores to warm TLBs & handle PPI 27, then SVC #0x223
    (emit-wait-eq 1 +mb-warm-cnt+ 4)
    (emit-wait-eq 1 +mb-timer-done-cnt+ 4)
    (emit (a64-svc +svc-imm-sd+))
    ;; Re-read V_DATA after TLBI VAE1IS
    (emit (a64-ldrw 3 0 0))
    (emit (a64-strw 3 2 +mb-after+))
    ;; Wait for all 3 secondary cores to re-read V_DATA
    (emit-wait-eq 1 +mb-after-cnt+ 3)
    (emit (a64-svc +svc-imm-done+))
    (emit (a64-b 0))
    ;; Secondary Cores 1..3: wait for shootdown barrier, re-read V_DATA, ACK, finish
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2))))
    (emit-wait-eq 1 +mb-sd-done+ 1)
    (emit (a64-ldrw 3 0 0))
    (emit (a64-strw 3 2 +mb-after+))
    (emit-imm32 4 (+ +shared-pa+ +mb-after-cnt+))
    (emit-atomic-inc 4 5 6)
    (emit-imm32 3 +done-mark+)
    (emit (a64-orr-w 3 3 19))
    (emit (a64-strw 3 2 +mb-core-done+))
    (emit (a64-b 0))))

(defun run-test ()
  (soc-reset)
  (build-page-tables)
  (w32 +pa-old+ +val-old+)
  (w32 +pa-new+ +val-new+)
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el1)
  (emit-ccplex-el0)
  ;; Zero shared mailbox and plant sentinel so EL0t SPSR == 0 is proven live
  (dotimes (i 64)
    (w32 (+ +shared-pa+ (* i 4)) 0))
  (w32 (+ +shared-pa+ +mb-el0-spsr+) #xDEAD)
  ;; Reset CPUs and run coupled lockstep execution
  (nx-cpu-direct-reset)
  (bpmp-run-frame 8000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> NS EL1h (MMU on) -> NS EL0t"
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
               (r32 (+ +shared-pa+ +mb-el0-spsr+))
               (r32 +sysctr+))
         '(12 12 12 12
           4 4 4 4
           1 1 1 1
           0 1))
  (check "All 4 cores warmed TLB with P_OLD and handled CNTV PPI 27"
         (list (r32 (+ +shared-pa+ +mb-before+ 0))
               (r32 (+ +shared-pa+ +mb-before+ 4))
               (r32 (+ +shared-pa+ +mb-before+ 8))
               (r32 (+ +shared-pa+ +mb-before+ 12))
               (r32 (+ +shared-pa+ +mb-warm-cnt+))
               (r32 (+ +shared-pa+ +mb-cntv-cnt+ 0))
               (r32 (+ +shared-pa+ +mb-cntv-cnt+ 4))
               (r32 (+ +shared-pa+ +mb-cntv-cnt+ 8))
               (r32 (+ +shared-pa+ +mb-cntv-cnt+ 12))
               (r32 (+ +shared-pa+ +mb-cntv-iar+ 0))
               (r32 (+ +shared-pa+ +mb-cntv-iar+ 4))
               (r32 (+ +shared-pa+ +mb-cntv-iar+ 8))
               (r32 (+ +shared-pa+ +mb-cntv-iar+ 12))
               (r32 (+ +shared-pa+ +mb-timer-done-cnt+)))
         (list +val-old+ +val-old+ +val-old+ +val-old+ 4
               1 1 1 1
               +ppi-cntv+ +ppi-cntv+ +ppi-cntv+ +ppi-cntv+ 4))
  (check "Cross-core TLBI VAE1IS shootdown made P_NEW visible on all 4 cores"
         (list (r32 (+ +shared-pa+ +mb-svc-sd-cnt+))
               (r32 (+ +shared-pa+ +mb-sd-done+))
               (r32 (+ +shared-pa+ +mb-after+ 0))
               (r32 (+ +shared-pa+ +mb-after+ 4))
               (r32 (+ +shared-pa+ +mb-after+ 8))
               (r32 (+ +shared-pa+ +mb-after+ 12))
               (r32 (+ +shared-pa+ +mb-after-cnt+))
               (r32 (+ +shared-pa+ +mb-core-done+ 0))
               (r32 (+ +shared-pa+ +mb-core-done+ 4))
               (r32 (+ +shared-pa+ +mb-core-done+ 8))
               (r32 (+ +shared-pa+ +mb-core-done+ 12)))
         (list 1 1
               +val-new+ +val-new+ +val-new+ +val-new+ 3
               +done-mark+
               (logior +done-mark+ 1)
               (logior +done-mark+ 2)
               (logior +done-mark+ 3)))
  (check "PMC_SCRATCH0/3/4 completion marker verified"
         (list (r32 (+ +pmc+ #x050))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared-pa+ +mb-svc-done-cnt+))
               (r32 (+ +shared-pa+ +mb-done-flag+)))
         (list +boot-seed+ 4 +done-mark+ 1 1))
  (check "Zero unexpected faults/IARs and no unmapped SoC accesses"
         (list (r32 (+ +shared-pa+ +mb-unexp-cnt+))
               (r32 (+ +shared-pa+ +mb-unexp-esr+))
               (r32 (+ +shared-pa+ +mb-unexp-iar-c+))
               (r32 (+ +shared-pa+ +mb-unexp-iar+))
               sys.nx.soc::*soc-unmapped*)
         '(0 0 0 0 0))
  (format t "nx_coldboot_bpmp_smp4_mmu_tlbi_cntv_slice223: all passed~%"))

(run-test)
