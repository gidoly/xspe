;;;; coldboot_smp4_debug_pmu_dczva_slice237.lisp - Slice 237:
;;;;   Live 4-Core SMP AArch64 Self-Hosted Debug, PMU Counters & Cache/System Instructions
;;;;   - Cold-boots all 4 CCPLEX cores from BPMP -> EL3 -> EL2 -> EL1h -> EL0t.
;;;;   - Exercises per-core TPIDR_EL2, TPIDR_EL1, TPIDRRO_EL0, TPIDR_EL0 isolation,
;;;;     including EL0 write to TPIDRRO_EL0 trapping as UNDEF (EC=#x00, #x02000000).
;;;;   - Exercises DCZID_EL0 (BS=4, DZP=0 with SCTLR_EL1.DZE=1) and DC ZVA zeroing
;;;;     per-core 64-byte cache-line-aligned buffers previously filled with #xDEADBEEF.
;;;;   - Exercises CNTFRQ_EL0 (19.2 MHz) and monotonic CNTVCT_EL0 at EL0.
;;;;   - Exercises PMUSERENR_EL0, PMCR_EL0 (#x41013001), PMCNTENSET_EL0, and
;;;;     live PMCCNTR_EL0 cycle-counter progression across NOPs on all 4 cores.
;;;;   - Exercises BRK #imm16 from both EL1h (#x111, VBAR_EL1+0x200) and
;;;;     EL0t (#x222, VBAR_EL1+0x400) with exact ESR_EL1 (EC=#x3C) and ELR_EL1+=4 resume.
;;;;   - Exercises DBGBVR0_EL1/DBGBCR0_EL1 hardware breakpoint (EC=#x30, ISS=#x22)
;;;;     and DBGWVR0_EL1/DBGWCR0_EL1 hardware watchpoint (EC=#x34, ISS=#x62, FAR_EL1).
;;;;   - Exercises MDSCR_EL1.SS + SPSR_EL1.SS software single-step (EC=#x32,
;;;;     ISS=#x01000022, SPSR_EL1.SS cleared, ELR_EL1 advanced by 4, ADD executed).
;;;;   - Verifies PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2370000, mb-unexp-cnt=0,
;;;;     sys.nx.soc::*soc-unmapped*=0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-debug-pmu-dczva-slice237
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-debug-pmu-dczva-slice237)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +sysctr+        #x700F0000)

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM layout (identity-mapped VA=PA across EL2/EL1/EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el1h+ #x80014800)
(defconstant +el1-sync-el0t+ #x80014900)
(defconstant +el1-unexp+     #x80014D00)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000)
(defconstant +zva-buf+       #x80021000) ; 4 x 64-byte aligned buffers
(defconstant +wp-buf+        #x80021200) ; 4 x 8-byte watchpoint targets
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Control register constants
(defconstant +scr-el3-init+  #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; Protocol constants
(defconstant +boot-seed+     #xB2370004)
(defconstant +done-mark+     #xD2370000)
(defconstant +tpidr-el2-base+   #x20002370)
(defconstant +tpidr-el1-base+   #x10002370)
(defconstant +tpidrro-el0-base+ #x50002370)
(defconstant +tpidr-el0-base+   #x70002370)
(defconstant +wp-val+        #xCAFEBABE)
(defconstant +swstep-init+   #x1000)
(defconstant +cntfrq-hz+     19200000)
(defconstant +pmcr-expect+   #x41013001) ; IMP=0x41, IDCODE=1, N=6, E=1

;; Debug / SVC immediates
(defconstant +brk-el1-imm+   #x111)
(defconstant +brk-el0-imm+   #x222)
(defconstant +svc-imm-step+  #x55)
(defconstant +svc-imm-done+  #x7F)

;; Expected ESR values (IL=1 bit 25 set)
(defconstant +esr-undef+     #x02000000) ; EC=0x00, IL=1, ISS=0
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, imm16=0x07F
(defconstant +esr-hw-bp+     #xC2000022) ; EC=0x30, IL=1, ISS=0x22
(defconstant +esr-sw-step+   #xCB000022) ; EC=0x32, IL=1, ISS=0x01000022
(defconstant +esr-hw-wp-w+   #xD2000062) ; EC=0x34, IL=1, ISS=0x62 (write)
(defconstant +esr-brk-el1+   #xF2000111) ; EC=0x3C, IL=1, imm16=0x111
(defconstant +esr-brk-el0+   #xF2000222) ; EC=0x3C, IL=1, imm16=0x222

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+         #x000) ; 4 words
(defconstant +mb-el2-cur+         #x010) ; 4 words
(defconstant +mb-el1-cur+         #x020) ; 4 words
(defconstant +mb-el0-seen+        #x030) ; 4 words
(defconstant +mb-el0-spsr+        #x040) ; 4 words
(defconstant +mb-done-esr+        #x050) ; 4 words
(defconstant +mb-tpidr-el2+       #x060) ; 4 words
(defconstant +mb-tpidr-el1+       #x070) ; 4 words
(defconstant +mb-tpidrro-el0+     #x080) ; 4 words
(defconstant +mb-tpidr-el0+       #x090) ; 4 words
(defconstant +mb-tpidrro-trap-esr+ #x0A0) ; 4 words
(defconstant +mb-tpidrro-trap-cnt+ #x0B0) ; 4 words
(defconstant +mb-dczid+           #x0C0) ; 4 words
(defconstant +mb-cntfrq+          #x0D0) ; 4 words
(defconstant +mb-cntvct-mono+     #x0E0) ; 4 words
(defconstant +mb-pmcr-el0+        #x0F0) ; 4 words
(defconstant +mb-pmccntr-delta+   #x100) ; 4 words
(defconstant +mb-el1-brk-esr+     #x110) ; 4 words
(defconstant +mb-el1-brk-resumed+ #x120) ; 4 words
(defconstant +mb-el0-brk-esr+     #x130) ; 4 words
(defconstant +mb-hwbp-esr+        #x140) ; 4 words
(defconstant +mb-hwbp-elr-ok+     #x150) ; 4 words
(defconstant +mb-hwwp-esr+        #x160) ; 4 words
(defconstant +mb-hwwp-far+        #x170) ; 4 words
(defconstant +mb-swstep-start+    #x180) ; 4 words (ELR saved on SVC #0x55)
(defconstant +mb-swstep-esr+      #x190) ; 4 words
(defconstant +mb-swstep-spsr+     #x1A0) ; 4 words
(defconstant +mb-swstep-elr-ok+   #x1B0) ; 4 words
(defconstant +mb-swstep-val+      #x1C0) ; 4 words
(defconstant +mb-svc-done-cnt+    #x1D0)
(defconstant +mb-done-flag+       #x1D4)
(defconstant +mb-unexp-cnt+       #x1D8)
(defconstant +mb-unexp-esr+       #x1DC)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; ARM7TDMI encoders
(defun arm-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (declare (type u32 rd rn off))
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-brk (imm16)            (logior #xD4200000 (ash (logand imm16 #xFFFF) 5)))
(defun a64-dc-zva (rt)            (logior #xD50B7420 (logand rt 31)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-cc (off-words)       (logior #x54000003 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-x (rd rn rm)       (logior #xCB000000 (ash rm 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsr-x (rd rn sh)       (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

;; Emitters
(defvar *emit-pc* 0)
(declaim (type u64 *emit-pc*))
(defvar *el0-hwbp-addr* 0)
(declaim (type u64 *el0-hwbp-addr*))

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

(defun emit-atomic-inc (addr-reg val-reg status-reg)
  (declare (type u32 addr-reg val-reg status-reg))
  (let ((lbl *emit-pc*))
    (emit (a64-ldaxr-w val-reg addr-reg))
    (emit (a64-add-w-imm val-reg val-reg 1))
    (emit (a64-stlxr-w status-reg val-reg addr-reg))
    (emit (a64-cbnz-w status-reg (ash (- lbl *emit-pc*) -2)))))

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

(defun emit-vec-branch (base off target)
  (let ((pc (+ base off)))
    (w32 pc (a64-b (ash (- target pc) -2)))))

(defun emit-unexp-handler (addr)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 0 5 2 0 25))                         ; ESR_EL1
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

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
                       (logior +tzram+ 1)               ; 9: TZRAM | 1
                       (+ +sb+ #x34)                    ; 10: SB_AA64_RESET_HIGH
                       0                                ; 11: 0
                       (+ +car+ #x454)                  ; 12: RST_CPUG_CMPLX_CLR
                       (logior 1 (ash 1 16) (ash 1 29)) ; 13: release Core 0
                       (+ +flow+ #x04)                  ; 14: FLOW_CTLR_HALT_COP_EVENTS
                       #x40000000))                     ; 15: HALT mode 2
  (emit-at +iram-code+)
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

;; Stage 2a: 4-Core CCPLEX EL3 (+tzram+) -> EL2h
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
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit (a64-msr 3 6 1 3 1 9))                          ; MDCR_EL3 = 0
  (emit-imm32 9 +cntfrq-hz+)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | NS
  ;; Core 0 enables SYSCTR and releases Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 11 +sysctr+)
    (emit-imm32 9 1)
    (emit (a64-strw 9 11 0))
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
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h (+el2-entry+) -> EL1h
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  ;; TPIDR_EL2 per-core isolation check
  (emit-imm32 9 +tpidr-el2-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-msr 3 4 13 0 2 9))                         ; TPIDR_EL2
  (emit (a64-mrs 3 4 13 0 2 10))
  (emit (a64-strw 10 21 +mb-tpidr-el2+))
  ;; HCR_EL2 = RW(31), TDZ(28)=0 (allow DC ZVA)
  (emit (a64-movz 9 #x8000 1))
  (emit (a64-msr 3 4 1 1 0 9))
  ;; MDCR_EL2 = 0 (TDE=0, debug exceptions go to EL1)
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 1 9))
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret)))

;; Stage 3: 4-Core EL0t (+el0-entry+, X19 already holds core_id from EL1h)
;; Emitted before EL1 so *el0-hwbp-addr* is captured for DBGBVR0_EL1.
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))

  ;; Test 1: TPIDRRO_EL0 read, TPIDR_EL0 RW, and TPIDRRO_EL0 EL0 write trap (EC=#x00)
  (emit (a64-mrs 3 3 13 0 3 9))                         ; TPIDRRO_EL0
  (emit (a64-strw 9 21 +mb-tpidrro-el0+))
  (emit-imm32 9 +tpidr-el0-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-msr 3 3 13 0 2 9))                         ; TPIDR_EL0 write
  (emit (a64-mrs 3 3 13 0 2 10))                        ; TPIDR_EL0 read back
  (emit (a64-strw 10 21 +mb-tpidr-el0+))
  (emit (a64-msr 3 3 13 0 3 9))                         ; illegal EL0 write -> EC=#x00

  ;; Test 2: DCZID_EL0 & DC ZVA on per-core 64-byte aligned buffer
  (emit (a64-mrs 3 3 0 0 7 9))                          ; DCZID_EL0
  (emit (a64-strw 9 21 +mb-dczid+))
  (emit-imm32 9 +zva-buf+)
  (emit (a64-add-x-lsl 9 9 19 6))                       ; + core_id * 64
  (emit (a64-dc-zva 9))
  (emit (a64-dsb-ish))

  ;; Test 3: CNTFRQ_EL0 & monotonic CNTVCT_EL0
  (emit (a64-mrs 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit (a64-strw 9 21 +mb-cntfrq+))
  (emit (a64-mrs 3 3 14 0 2 10))                        ; CNTVCT_EL0 (t0)
  (dotimes (_ 4) (emit (a64-nop)))
  (emit (a64-mrs 3 3 14 0 2 11))                        ; CNTVCT_EL0 (t1)
  (emit (a64-cmp-x 11 10))
  (let ((b-bad *emit-pc*))
    (emit 0)
    (emit-imm32 9 1)
    (emit (a64-strw 9 21 +mb-cntvct-mono+))
    (let ((lbl *emit-pc*))
      (patch32 b-bad (a64-b-cc (ash (- lbl b-bad) -2)))))

  ;; Test 4: PMU PMCR_EL0 & PMCCNTR_EL0 delta across 8 NOPs
  (emit (a64-mrs 3 3 9 12 0 9))                         ; PMCR_EL0
  (emit (a64-strw 9 21 +mb-pmcr-el0+))
  (emit (a64-mrs 3 3 9 13 0 10))                        ; PMCCNTR_EL0 (c0)
  (dotimes (_ 8) (emit (a64-nop)))
  (emit (a64-mrs 3 3 9 13 0 11))                        ; PMCCNTR_EL0 (c1)
  (emit (a64-sub-x 11 11 10))
  (emit (a64-strw 11 21 +mb-pmccntr-delta+))

  ;; Test 5: Hardware breakpoint (DBGBVR0_EL1 / DBGBCR0_EL1 -> EC=#x30, ISS=#x22)
  (setq *el0-hwbp-addr* *emit-pc*)
  (emit (a64-nop))

  ;; Test 6: Hardware watchpoint write (DBGWVR0_EL1 / DBGWCR0_EL1 -> EC=#x34, ISS=#x62)
  (emit-imm32 9 +wp-buf+)
  (emit (a64-add-x-lsl 9 9 19 3))                       ; + core_id * 8
  (emit-imm32 10 +wp-val+)
  (emit (a64-strw 10 9 0))                              ; traps first, then completes

  ;; Test 7: BRK #0x222 from EL0t (EC=#x3C, ISS=#x222)
  (emit (a64-brk +brk-el0-imm+))

  ;; Test 8: Software single-step via SVC #0x55 -> single ADD W9, W9, #1
  (emit-imm32 9 +swstep-init+)
  (emit (a64-svc +svc-imm-step+))
  (emit (a64-add-w-imm 9 9 1))                          ; single-stepped!
  (emit (a64-strw 9 21 +mb-swstep-val+))

  ;; Completion barrier
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 4: 4-Core CCPLEX EL1h (+el1-entry+) & VBAR_EL1 (+vbar-el1+)
(defun emit-ccplex-el1 ()
  (emit-at +el1-entry+)
  (emit-imm32 0 +sp1-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 +vbar-el1+)
  (emit (a64-msr 3 0 12 0 0 9))                         ; VBAR_EL1
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el1-cur+))                   ; CurrentEL = 4
  ;; Identity Stage-1 MMU so 0x80000000 DRAM is Normal memory (DC ZVA requires Normal, not Device)
  (emit-imm32 9 #x000000FF)
  (emit (a64-msr 3 0 10 2 0 9))                         ; MAIR_EL1: idx0=Normal WBWA, idx1=Device
  (emit-imm32 9 #x00000019)
  (emit (a64-msr 3 0 2 0 2 9))                          ; TCR_EL1: T0SZ=25 (39-bit VA, L1 start, 4KB)
  (emit-imm32 9 #x80024000)
  (emit (a64-msr 3 0 2 0 0 9))                          ; TTBR0_EL1 = L1 table at 0x80024000
  ;; SCTLR_EL1 = DZE(14) | C(2) | M(0) (#x4005): enable MMU + allow DC ZVA at EL0
  (emit-imm32 9 #x4005)
  (emit (a64-msr 3 0 1 0 0 9))
  (emit (a64-isb))
  ;; CNTKCTL_EL1 = 3 (EL0VCTEN | EL0PCTEN)
  (emit-imm32 9 3)
  (emit (a64-msr 3 0 14 1 0 9))
  ;; PMUSERENR_EL0 = 1 (EN=1: allow EL0 PMU access)
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 9 14 0 9))
  ;; TPIDR_EL1 & TPIDRRO_EL0 per-core values
  (emit-imm32 9 +tpidr-el1-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-msr 3 0 13 0 4 9))                         ; TPIDR_EL1
  (emit (a64-mrs 3 0 13 0 4 10))
  (emit (a64-strw 10 21 +mb-tpidr-el1+))
  (emit-imm32 9 +tpidrro-el0-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-msr 3 3 13 0 3 9))                         ; TPIDRRO_EL0
  (emit (a64-isb))

  ;; EL1h BRK #0x111 test (caught at VBAR_EL1+0x200, ELR_EL1+=4 resume)
  (emit (a64-brk +brk-el1-imm+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el1-brk-resumed+))

  ;; Arm HW breakpoint 0 on *el0-hwbp-addr* (BAS=0xF, PMC=2 EL0, E=1 -> #x1E5)
  (emit-imm32 9 *el0-hwbp-addr*)
  (emit (a64-msr 2 0 0 0 4 9))                          ; DBGBVR0_EL1
  (emit-imm32 9 #x1E5)
  (emit (a64-msr 2 0 0 0 5 9))                          ; DBGBCR0_EL1
  ;; Arm HW watchpoint 0 on +wp-buf+ + core*8 (BAS=0xFF, LSC=3, PMC=2, E=1 -> #x1FFD)
  (emit-imm32 9 +wp-buf+)
  (emit (a64-add-x-lsl 9 9 19 3))
  (emit (a64-msr 2 0 0 0 6 9))                          ; DBGWVR0_EL1
  (emit-imm32 9 #x1FFD)
  (emit (a64-msr 2 0 0 0 7 9))                          ; DBGWCR0_EL1
  ;; Enable MDSCR_EL1.MDE (bit 15 = #x8000)
  (emit-imm32 9 #x8000)
  (emit (a64-msr 2 0 0 2 2 9))                          ; MDSCR_EL1

  ;; Arm PMU: PMCR_EL0 = E(1)|C(4) = 5, PMCNTENSET_EL0 = bit 31
  (emit-imm32 9 5)
  (emit (a64-msr 3 3 9 12 0 9))                         ; PMCR_EL0
  (emit-imm32 9 #x80000000)
  (emit (a64-msr 3 3 9 12 1 9))                         ; PMCNTENSET_EL0

  ;; Drop to EL0t with X19 holding core_id
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x200 +el1-sync-el1h+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)

  (emit-unexp-handler +el1-unexp+)

  ;; EL1h Sync handler: BRK #0x111
  (emit-at +el1-sync-el1h+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; core_id
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-strw 27 26 +mb-el1-brk-esr+))
  (emit (a64-mrs 3 0 4 0 1 27))                         ; ELR_EL1
  (emit (a64-add-x-imm 27 27 4))                        ; skip BRK #0x111
  (emit (a64-msr 3 0 4 0 1 27))
  (emit (a64-eret))

  ;; EL0t Sync handler: uses X24..X29 only (preserves EL0 X0..X23)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; core_id
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))                     ; X26 = +shared+ + core*4
  (emit (a64-mrs 3 0 5 2 0 27))                         ; X27 = ESR_EL1
  (emit (a64-lsr-x 28 27 26))                           ; X28 = EC

  ;; EC == #x00: illegal EL0 write to TPIDRRO_EL0
  (emit (a64-cmp-w-imm 28 #x00))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-tpidrro-trap-esr+))
    (emit (a64-ldrw 29 26 +mb-tpidrro-trap-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-tpidrro-trap-cnt+))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit (a64-add-x-imm 29 29 4))
    (emit (a64-msr 3 0 4 0 1 29))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x30: Hardware breakpoint
  (emit (a64-cmp-w-imm 28 #x30))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-hwbp-esr+))
    (emit (a64-mrs 3 0 4 0 1 29))                         ; ELR_EL1
    (emit-imm32 28 *el0-hwbp-addr*)
    (emit (a64-cmp-x 29 28))
    (let ((b-bad *emit-pc*))
      (emit 0)
      (emit-imm32 29 1)
      (emit (a64-strw 29 26 +mb-hwbp-elr-ok+))
      (let ((lbl *emit-pc*))
        (patch32 b-bad (a64-b-ne (ash (- lbl b-bad) -2)))))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 0 5 29))                         ; disable DBGBCR0_EL1
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x34: Hardware watchpoint
  (emit (a64-cmp-w-imm 28 #x34))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-hwwp-esr+))
    (emit (a64-mrs 3 0 6 0 0 29))                         ; FAR_EL1
    (emit (a64-strw 29 26 +mb-hwwp-far+))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 0 7 29))                         ; disable DBGWCR0_EL1
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x3C: BRK #0x222 from EL0t
  (emit (a64-cmp-w-imm 28 #x3C))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-el0-brk-esr+))
    (emit (a64-mrs 3 0 4 0 1 29))
    (emit (a64-add-x-imm 29 29 4))                        ; skip BRK #0x222
    (emit (a64-msr 3 0 4 0 1 29))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x32: Software single-step exception
  (emit (a64-cmp-w-imm 28 #x32))
  (let ((b-next *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-swstep-esr+))
    (emit (a64-mrs 3 0 4 0 0 29))                         ; SPSR_EL1 (must have SS=0)
    (emit (a64-strw 29 26 +mb-swstep-spsr+))
    (emit (a64-mrs 3 0 4 0 1 29))                         ; ELR_EL1
    (emit (a64-ldrw 28 26 +mb-swstep-start+))
    (emit (a64-add-x-imm 28 28 4))
    (emit (a64-cmp-x 29 28))
    (let ((b-bad *emit-pc*))
      (emit 0)
      (emit-imm32 29 1)
      (emit (a64-strw 29 26 +mb-swstep-elr-ok+))
      (let ((lbl *emit-pc*))
        (patch32 b-bad (a64-b-ne (ash (- lbl b-bad) -2)))))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 2 2 29))                         ; MDSCR_EL1 = 0
    (emit (a64-msr 3 0 4 0 0 29))                         ; SPSR_EL1 = 0 (EL0t)
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

  ;; EC == #x15: SVC (#x55 = arm SW step, #x7F = done)
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-unexp *emit-pc*))
    (emit 0)
    (emit-imm32 29 #xFFFF)
    (emit (a64-and-x 29 27 29))                           ; imm16
    ;; SVC #0x55: arm software single-step
    (emit (a64-cmp-w-imm 29 +svc-imm-step+))
    (let ((b-not-step *emit-pc*))
      (emit 0)
      (emit (a64-mrs 3 0 4 0 1 29))                       ; ELR_EL1 (at ADD W9, W9, #1)
      (emit (a64-strw 29 26 +mb-swstep-start+))
      (emit-imm32 29 1)
      (emit (a64-msr 2 0 0 2 2 29))                       ; MDSCR_EL1.SS = 1
      (emit (a64-movz 29 #x20 1))                         ; SPSR_EL1 = #x200000 (SS=1, EL0t)
      (emit (a64-msr 3 0 4 0 0 29))
      (emit (a64-eret))
      (let ((lbl *emit-pc*))
        (patch32 b-not-step (a64-b-ne (ash (- lbl b-not-step) -2)))))
    ;; SVC #0x7F: completion barrier
    (emit (a64-cmp-w-imm 29 +svc-imm-done+))
    (let ((b-not-done *emit-pc*))
      (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))                       ; SPSR_EL1
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*))
        (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                     ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                     ; PMC_SCRATCH4 = #xD2370000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (let ((lbl *emit-pc*))
          (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
      (emit (a64-b 0))
      (let ((lbl *emit-pc*))
        (patch32 b-not-done (a64-b-ne (ash (- lbl b-not-done) -2)))))
    (let ((lbl *emit-pc*))
      (patch32 b-unexp (a64-b-ne (ash (- lbl b-unexp) -2)))))
  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 192)
    (w32 (+ +shared+ (* i 4)) 0))
  ;; Fill 4 x 64-byte DC ZVA buffers with #xDEADBEEF
  (dotimes (c 4)
    (dotimes (w 16)
      (w32 (+ +zva-buf+ (* c #x40) (* w 4)) #xDEADBEEF)))
  ;; Fill 4 x 8-byte watchpoint targets with sentinel
  (dotimes (c 4)
    (w32 (+ +wp-buf+ (* c 8)) #x11223344)
    (w32 (+ +wp-buf+ (* c 8) 4) 0))
  ;; Sentinels so 0 values are proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-swstep-spsr+ (* c 4)) #xDEAD))
  ;; Identity L1 -> L2 -> L3 4 KiB page tables at #x80024000/#x80025000/#x80026000/#x80027000:
  ;;   L1[1]: 0x40000000..0x7FFFFFFF Device (AttrIndx=1, AF=1, AP=00 -> GIC/PMC/TZRAM)
  ;;   L1[2] -> L2[0] -> L3_el1 (#x80026000):
  ;;     idx 16..31 (0x80010000..0x8001FFFF): Normal EL1 RWX (EL1 code, VBAR_EL1, SP1)
  ;;     idx 32..35 (0x80020000..0x80023FFF): Normal EL0+EL1 RW (+shared+, +zva-buf+, +wp-buf+)
  ;;     idx 80..95 (0x80050000..0x8005FFFF): Normal EL1 RWX (EL2 code, SP2)
  ;;   L1[2] -> L2[1] -> L3_el0 (#x80027000):
  ;;     idx 0..31 (0x80200000..0x8021FFFF): Normal EL0+EL1 RWX (EL0 code, SP0)
  (dotimes (i 512)
    (w32 (+ #x80024000 (* i 8)) 0) (w32 (+ #x80024000 (* i 8) 4) 0)
    (w32 (+ #x80025000 (* i 8)) 0) (w32 (+ #x80025000 (* i 8) 4) 0)
    (w32 (+ #x80026000 (* i 8)) 0) (w32 (+ #x80026000 (* i 8) 4) 0)
    (w32 (+ #x80027000 (* i 8)) 0) (w32 (+ #x80027000 (* i 8) 4) 0))
  (w32 #x80024008 #x40000405) (w32 #x8002400C 0)
  (w32 #x80024010 #x80025003) (w32 #x80024014 0)
  (w32 #x80025000 #x80026003) (w32 #x80025004 0)
  (w32 #x80025008 #x80027003) (w32 #x8002500C 0)
  (loop for idx from 16 to 31
        for pa = (+ #x80000000 (* idx #x1000))
        do (w32 (+ #x80026000 (* idx 8)) (logior pa #x703))
           (w32 (+ #x80026000 (* idx 8) 4) 0))
  (loop for idx from 32 to 35
        for pa = (+ #x80000000 (* idx #x1000))
        do (w32 (+ #x80026000 (* idx 8)) (logior pa #x743))
           (w32 (+ #x80026000 (* idx 8) 4) 0))
  (loop for idx from 80 to 95
        for pa = (+ #x80000000 (* idx #x1000))
        do (w32 (+ #x80026000 (* idx 8)) (logior pa #x703))
           (w32 (+ #x80026000 (* idx 8) 4) 0))
  (loop for idx from 0 to 31
        for pa = (+ #x80200000 (* idx #x1000))
        do (w32 (+ #x80027000 (* idx 8)) (logior pa #x743))
           (w32 (+ #x80027000 (* idx 8) 4) 0))
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 25000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t with TPIDR* isolation and RO trap"
         (list (r32 (+ +shared+ +mb-el3-cur+ 0))
               (r32 (+ +shared+ +mb-el3-cur+ 4))
               (r32 (+ +shared+ +mb-el3-cur+ 8))
               (r32 (+ +shared+ +mb-el3-cur+ 12))
               (r32 (+ +shared+ +mb-el2-cur+ 0))
               (r32 (+ +shared+ +mb-el2-cur+ 4))
               (r32 (+ +shared+ +mb-el2-cur+ 8))
               (r32 (+ +shared+ +mb-el2-cur+ 12))
               (r32 (+ +shared+ +mb-el1-cur+ 0))
               (r32 (+ +shared+ +mb-el1-cur+ 4))
               (r32 (+ +shared+ +mb-el1-cur+ 8))
               (r32 (+ +shared+ +mb-el1-cur+ 12))
               (r32 (+ +shared+ +mb-el0-seen+ 0))
               (r32 (+ +shared+ +mb-el0-seen+ 4))
               (r32 (+ +shared+ +mb-el0-seen+ 8))
               (r32 (+ +shared+ +mb-el0-seen+ 12))
               (r32 (+ +shared+ +mb-tpidr-el2+ 0))
               (r32 (+ +shared+ +mb-tpidr-el2+ 4))
               (r32 (+ +shared+ +mb-tpidr-el2+ 8))
               (r32 (+ +shared+ +mb-tpidr-el2+ 12))
               (r32 (+ +shared+ +mb-tpidr-el1+ 0))
               (r32 (+ +shared+ +mb-tpidr-el1+ 4))
               (r32 (+ +shared+ +mb-tpidr-el1+ 8))
               (r32 (+ +shared+ +mb-tpidr-el1+ 12))
               (r32 (+ +shared+ +mb-tpidrro-el0+ 0))
               (r32 (+ +shared+ +mb-tpidrro-el0+ 4))
               (r32 (+ +shared+ +mb-tpidrro-el0+ 8))
               (r32 (+ +shared+ +mb-tpidrro-el0+ 12))
               (r32 (+ +shared+ +mb-tpidr-el0+ 0))
               (r32 (+ +shared+ +mb-tpidr-el0+ 4))
               (r32 (+ +shared+ +mb-tpidr-el0+ 8))
               (r32 (+ +shared+ +mb-tpidr-el0+ 12))
               (r32 (+ +shared+ +mb-tpidrro-trap-cnt+ 0))
               (r32 (+ +shared+ +mb-tpidrro-trap-cnt+ 4))
               (r32 (+ +shared+ +mb-tpidrro-trap-cnt+ 8))
               (r32 (+ +shared+ +mb-tpidrro-trap-cnt+ 12))
               (r32 (+ +shared+ +mb-tpidrro-trap-esr+ 0))
               (r32 (+ +shared+ +mb-tpidrro-trap-esr+ 4))
               (r32 (+ +shared+ +mb-tpidrro-trap-esr+ 8))
               (r32 (+ +shared+ +mb-tpidrro-trap-esr+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 1 1 1
               (+ +tpidr-el2-base+ 0) (+ +tpidr-el2-base+ 1)
               (+ +tpidr-el2-base+ 2) (+ +tpidr-el2-base+ 3)
               (+ +tpidr-el1-base+ 0) (+ +tpidr-el1-base+ 1)
               (+ +tpidr-el1-base+ 2) (+ +tpidr-el1-base+ 3)
               (+ +tpidrro-el0-base+ 0) (+ +tpidrro-el0-base+ 1)
               (+ +tpidrro-el0-base+ 2) (+ +tpidrro-el0-base+ 3)
               (+ +tpidr-el0-base+ 0) (+ +tpidr-el0-base+ 1)
               (+ +tpidr-el0-base+ 2) (+ +tpidr-el0-base+ 3)
               1 1 1 1
               +esr-undef+ +esr-undef+ +esr-undef+ +esr-undef+))
  (let ((zva-nonzero 0))
    (dotimes (c 4)
      (dotimes (w 16)
        (when (/= (r32 (+ +zva-buf+ (* c #x40) (* w 4))) 0)
          (setq zva-nonzero (+ zva-nonzero 1)))))
    (check "DCZID_EL0=4 and DC ZVA zeroed all 4 per-core 64-byte buffers"
           (list (r32 (+ +shared+ +mb-dczid+ 0))
                 (r32 (+ +shared+ +mb-dczid+ 4))
                 (r32 (+ +shared+ +mb-dczid+ 8))
                 (r32 (+ +shared+ +mb-dczid+ 12))
                 zva-nonzero)
           (list 4 4 4 4 0)))
  (check "CNTFRQ_EL0, monotonic CNTVCT_EL0, PMCR_EL0, and live PMCCNTR_EL0 delta"
         (list (r32 (+ +shared+ +mb-cntfrq+ 0))
               (r32 (+ +shared+ +mb-cntfrq+ 4))
               (r32 (+ +shared+ +mb-cntfrq+ 8))
               (r32 (+ +shared+ +mb-cntfrq+ 12))
               (r32 (+ +shared+ +mb-cntvct-mono+ 0))
               (r32 (+ +shared+ +mb-cntvct-mono+ 4))
               (r32 (+ +shared+ +mb-cntvct-mono+ 8))
               (r32 (+ +shared+ +mb-cntvct-mono+ 12))
               (r32 (+ +shared+ +mb-pmcr-el0+ 0))
               (r32 (+ +shared+ +mb-pmcr-el0+ 4))
               (r32 (+ +shared+ +mb-pmcr-el0+ 8))
               (r32 (+ +shared+ +mb-pmcr-el0+ 12))
               (>= (r32 (+ +shared+ +mb-pmccntr-delta+ 0)) 8)
               (>= (r32 (+ +shared+ +mb-pmccntr-delta+ 4)) 8)
               (>= (r32 (+ +shared+ +mb-pmccntr-delta+ 8)) 8)
               (>= (r32 (+ +shared+ +mb-pmccntr-delta+ 12)) 8))
         (list +cntfrq-hz+ +cntfrq-hz+ +cntfrq-hz+ +cntfrq-hz+
               1 1 1 1
               +pmcr-expect+ +pmcr-expect+ +pmcr-expect+ +pmcr-expect+
               t t t t))
  (check "BRK (EL1h/EL0t), HW breakpoint, HW watchpoint, and SW single-step"
         (list (r32 (+ +shared+ +mb-el1-brk-esr+ 0))
               (r32 (+ +shared+ +mb-el1-brk-esr+ 4))
               (r32 (+ +shared+ +mb-el1-brk-esr+ 8))
               (r32 (+ +shared+ +mb-el1-brk-esr+ 12))
               (r32 (+ +shared+ +mb-el1-brk-resumed+ 0))
               (r32 (+ +shared+ +mb-el1-brk-resumed+ 4))
               (r32 (+ +shared+ +mb-el1-brk-resumed+ 8))
               (r32 (+ +shared+ +mb-el1-brk-resumed+ 12))
               (r32 (+ +shared+ +mb-el0-brk-esr+ 0))
               (r32 (+ +shared+ +mb-el0-brk-esr+ 4))
               (r32 (+ +shared+ +mb-el0-brk-esr+ 8))
               (r32 (+ +shared+ +mb-el0-brk-esr+ 12))
               (r32 (+ +shared+ +mb-hwbp-esr+ 0))
               (r32 (+ +shared+ +mb-hwbp-esr+ 4))
               (r32 (+ +shared+ +mb-hwbp-esr+ 8))
               (r32 (+ +shared+ +mb-hwbp-esr+ 12))
               (r32 (+ +shared+ +mb-hwbp-elr-ok+ 0))
               (r32 (+ +shared+ +mb-hwbp-elr-ok+ 4))
               (r32 (+ +shared+ +mb-hwbp-elr-ok+ 8))
               (r32 (+ +shared+ +mb-hwbp-elr-ok+ 12))
               (r32 (+ +shared+ +mb-hwwp-esr+ 0))
               (r32 (+ +shared+ +mb-hwwp-esr+ 4))
               (r32 (+ +shared+ +mb-hwwp-esr+ 8))
               (r32 (+ +shared+ +mb-hwwp-esr+ 12))
               (r32 (+ +shared+ +mb-hwwp-far+ 0))
               (r32 (+ +shared+ +mb-hwwp-far+ 4))
               (r32 (+ +shared+ +mb-hwwp-far+ 8))
               (r32 (+ +shared+ +mb-hwwp-far+ 12))
               (r32 (+ +wp-buf+ 0))
               (r32 (+ +wp-buf+ 8))
               (r32 (+ +wp-buf+ 16))
               (r32 (+ +wp-buf+ 24))
               (r32 (+ +shared+ +mb-swstep-esr+ 0))
               (r32 (+ +shared+ +mb-swstep-esr+ 4))
               (r32 (+ +shared+ +mb-swstep-esr+ 8))
               (r32 (+ +shared+ +mb-swstep-esr+ 12))
               (r32 (+ +shared+ +mb-swstep-spsr+ 0))
               (r32 (+ +shared+ +mb-swstep-spsr+ 4))
               (r32 (+ +shared+ +mb-swstep-spsr+ 8))
               (r32 (+ +shared+ +mb-swstep-spsr+ 12))
               (r32 (+ +shared+ +mb-swstep-elr-ok+ 0))
               (r32 (+ +shared+ +mb-swstep-elr-ok+ 4))
               (r32 (+ +shared+ +mb-swstep-elr-ok+ 8))
               (r32 (+ +shared+ +mb-swstep-elr-ok+ 12))
               (r32 (+ +shared+ +mb-swstep-val+ 0))
               (r32 (+ +shared+ +mb-swstep-val+ 4))
               (r32 (+ +shared+ +mb-swstep-val+ 8))
               (r32 (+ +shared+ +mb-swstep-val+ 12)))
         (list +esr-brk-el1+ +esr-brk-el1+ +esr-brk-el1+ +esr-brk-el1+
               1 1 1 1
               +esr-brk-el0+ +esr-brk-el0+ +esr-brk-el0+ +esr-brk-el0+
               +esr-hw-bp+ +esr-hw-bp+ +esr-hw-bp+ +esr-hw-bp+
               1 1 1 1
               +esr-hw-wp-w+ +esr-hw-wp-w+ +esr-hw-wp-w+ +esr-hw-wp-w+
               (+ +wp-buf+ 0) (+ +wp-buf+ 8) (+ +wp-buf+ 16) (+ +wp-buf+ 24)
               +wp-val+ +wp-val+ +wp-val+ +wp-val+
               +esr-sw-step+ +esr-sw-step+ +esr-sw-step+ +esr-sw-step+
               0 0 0 0
               1 1 1 1
               (+ +swstep-init+ 1) (+ +swstep-init+ 1)
               (+ +swstep-init+ 1) (+ +swstep-init+ 1)))
  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-el0-spsr+ 0))
               (r32 (+ +shared+ +mb-el0-spsr+ 4))
               (r32 (+ +shared+ +mb-el0-spsr+ 8))
               (r32 (+ +shared+ +mb-el0-spsr+ 12))
               (r32 (+ +shared+ +mb-done-esr+ 0))
               (r32 (+ +shared+ +mb-done-esr+ 4))
               (r32 (+ +shared+ +mb-done-esr+ 8))
               (r32 (+ +shared+ +mb-done-esr+ 12))
               (r32 (+ +shared+ +mb-svc-done-cnt+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               (r32 (+ +shared+ +mb-unexp-esr+))
               sys.nx.soc::*soc-unmapped*)
         (list 0 0 0 0
               +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+
               4 4 +done-mark+ 1 0 0 0))
  (format t "nx_coldboot_smp4_debug_pmu_dczva_slice237: all passed~%"))

(run-test)
