;;;; coldboot_smp4_debug_hw_bp_wp_ss_brk_slice262.lisp - Slice 262:
;;;;   Live 4-Core SMP BPMP -> CCPLEX EL3 -> EL2h -> EL1h -> EL0t Debug Suite
;;;;   1) Per-core self-hosted debug setup in EL1h (all 4 cores):
;;;;      - MDSCR_EL1 = #x8000 (MDE=1 bit 15, KDE=0, SS=0).
;;;;      - DBGBVR0_EL1 = EL0t target NOP PC, DBGBCR0_EL1 = #x1E5 (BAS=0xF, PMC=EL0, E=1).
;;;;      - DBGWVR0_EL1 = per-core watchpoint word in DRAM (+wp-buf+ + core*16),
;;;;        DBGWCR0_EL1 = #x1F5 (BAS=0xF, LSC=store, PAC=EL0, E=1).
;;;;      - MDCR_EL2 = 0 (TDE=0, debug exceptions route to EL1).
;;;;      - Clean EL0t drop (SPSR_EL1 = 0, masked with #x0FFFFFFF; no MPIDR_EL1 read in EL0).
;;;;   2) Live EL0t debug exceptions routed to VBAR_EL1+0x400 on all 4 cores:
;;;;      - BRK #0x62 -> EC=#x3C (ESR_EL1=#xF2000062); handler advances ELR_EL1 += 4, ERETs.
;;;;      - HW Breakpoint (DBGBVR0_EL1) -> EC=#x30 (ESR_EL1=#xC2000022, ELR_EL1==DBGBVR0_EL1);
;;;;        handler clears DBGBCR0_EL1 = 0 and ERETs (re-executing target NOP).
;;;;      - HW Watchpoint (DBGWVR0_EL1 store) -> EC=#x34 (ESR_EL1=#xD2000062, FAR_EL1==wp_addr);
;;;;        handler clears DBGWCR0_EL1 = 0 and ERETs (re-executing store cleanly).
;;;;      - SW Single-Step via SVC #0x62 (EC=#x15, ESR_EL1=#x56000062): EL1 sets
;;;;        MDSCR_EL1.SS = 1 and SPSR_EL1.SS = 1 (bit 21), ERETs to execute 1 EL0 insn
;;;;        (ADD W24, W24, #0x42), traps EC=#x32 (ESR_EL1=#xCB000022, SPSR_EL1.SS == 0,
;;;;        ELR_EL1 == start + 4); handler clears MDSCR_EL1.SS = 0 & SPSR_EL1.SS = 0, ERETs.
;;;;   3) Clean EL0t SVC #0x7F completion, PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2620000,
;;;;      zero unexpected faults, and zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-debug-hw-bp-wp-ss-brk-slice262
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-debug-hw-bp-wp-ss-brk-slice262)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice262 check failed"))))

(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014C00)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000)
(defconstant +wp-buf+        #x80021000) ; 4 cores x 16-byte aligned watchpoint slots
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Control register & protocol constants
(defconstant +scr-el3-init+  #x501)      ; RW(10) | HCE(8) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2620004)
(defconstant +done-mark+     #xD2620000)
(defconstant +wp-base-val+   #xCAFE2620)
(defconstant +swstep-init+   #x1000)
(defconstant +swstep-delta+  #x42)

;; Debug register values
(defconstant +mdscr-mde+     #x8000)     ; MDE(15)=1, KDE(13)=0, SS(0)=0
(defconstant +mdscr-mde-ss+  #x8001)     ; MDE(15)=1, KDE(13)=0, SS(0)=1
(defconstant +dbgbcr-el0+    #x1E5)      ; BAS=0xF(8:5), PMC=EL0(2:1=10), E=1(0)
(defconstant +dbgwcr-el0-st+ #x1F5)      ; BAS=0xF(12:5), LSC=store(4:3=10), PAC=EL0(2:1=10), E=1(0)

;; Debug / SVC immediates
(defconstant +brk-imm-62+    #x62)
(defconstant +svc-imm-step+  #x62)
(defconstant +svc-imm-done+  #x7F)

;; Expected ESR values (IL=1 bit 25 set by a64-take)
(defconstant +esr-svc-62+    #x56000062) ; EC=0x15, IL=1, imm16=0x062
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, imm16=0x07F
(defconstant +esr-hw-bp+     #xC2000022) ; EC=0x30, IL=1, ISS=0x22
(defconstant +esr-sw-step+   #xCB000022) ; EC=0x32, IL=1, ISS=0x01000022
(defconstant +esr-hw-wp-w+   #xD2000062) ; EC=0x34, IL=1, ISS=0x62 (write)
(defconstant +esr-brk-62+    #xF2000062) ; EC=0x3C, IL=1, imm16=0x062

;; Shared mailbox offsets (+shared+, 4 words = 16 bytes per per-core array)
(defconstant +mb-el3-cur+      #x000)
(defconstant +mb-el2-cur+      #x010)
(defconstant +mb-el1-cur+      #x020)
(defconstant +mb-el0-seen+     #x030)
(defconstant +mb-el0-spsr+     #x040)
(defconstant +mb-done-esr+     #x050)
(defconstant +mb-brk-esr+      #x060)
(defconstant +mb-brk-cnt+      #x070)
(defconstant +mb-brk-resumed+  #x080)
(defconstant +mb-hwbp-esr+     #x090)
(defconstant +mb-hwbp-elr-ok+  #x0A0)
(defconstant +mb-hwbp-resumed+ #x0B0)
(defconstant +mb-hwwp-esr+     #x0C0)
(defconstant +mb-hwwp-far+     #x0D0)
(defconstant +mb-hwwp-val+     #x0E0)
(defconstant +mb-svc62-esr+    #x0F0)
(defconstant +mb-swstep-start+ #x100)
(defconstant +mb-swstep-esr+   #x110)
(defconstant +mb-swstep-spsr+  #x120)
(defconstant +mb-swstep-elr-ok+ #x130)
(defconstant +mb-swstep-val+   #x140)
(defconstant +mb-svc-done-cnt+ #x150)
(defconstant +mb-done-flag+    #x154)
(defconstant +mb-unexp-cnt+    #x158)
(defconstant +mb-unexp-esr+    #x15C)

(defun w32 (pa val)
  (declare (type u64 pa) (type u32 val))
  (soc-write32 pa (logand val #xFFFFFFFF) +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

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
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-lsr-x-imm (rd rn sh)   (logior #xD340FC00 (ash (logand sh 63) 16) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-bic-x-reg (rd rn rm)   (logior #x8A200000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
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
(defvar *hwbp-target-pc* 0)
(declaim (type u64 *emit-pc* *hwbp-target-pc*))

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
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | NS
  (emit (a64-isb))
  ;; Core 0 wakes secondary CCPLEX cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +pmc-toggle+)
    (dolist (p '(#x109 #x10A #x10B))                    ; CE1, CE2, CE3
      (emit-imm32 9 p)
      (emit (a64-strw 9 8 0)))
    (emit-imm32 8 (+ +car+ #x454))
    (emit-imm32 9 +rel-sec-mask+)
    (emit (a64-strw 9 8 0))
    (emit (a64-dsb-ish))
    (let ((lbl *emit-pc*))
      (patch32 b-sec (a64-b-ne (ash (- lbl b-sec) -2)))))
  (emit-imm32 9 #x3C9)                                  ; EL2h, DAIF masked
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3
  (emit (a64-eret)))

;; Stage 2b: 4-Core CCPLEX EL2h (+el2-entry+) -> EL1h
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
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1 (EL1 AArch64)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 1 9))                          ; MDCR_EL2 = 0 (TDE=0 -> debug to EL1)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit (a64-isb))
  (emit-imm32 9 #x3C5)                                  ; EL1h, DAIF masked
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2
  (emit (a64-eret)))

;; Stage 4: 4-Core EL0t (+el0-entry+, emitted BEFORE EL1 so *hwbp-target-pc* is known)
;; Enters with X0 = wp_addr, X1 = +shared+, X2 = core_id (no MPIDR_EL1 read in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit (a64-add-x-imm 19 0 0))                         ; X19 = wp_addr
  (emit (a64-add-x-imm 20 1 0))                         ; X20 = +shared+
  (emit (a64-add-x-imm 21 2 0))                         ; X21 = core_id
  (emit (a64-add-x-lsl 22 20 21 2))                     ; X22 = +shared+ + core_id*4
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 +mb-el0-seen+))
  ;; 1) BRK #0x62
  (emit (a64-brk +brk-imm-62+))
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 +mb-brk-resumed+))
  ;; 2) HW Breakpoint (DBGBVR0_EL1 points at this NOP)
  (setq *hwbp-target-pc* *emit-pc*)
  (emit (a64-nop))
  (emit-imm32 9 1)
  (emit (a64-strw 9 22 +mb-hwbp-resumed+))
  ;; 3) HW Watchpoint (store to DBGWVR0_EL1 = X19)
  (emit-imm32 23 +wp-base-val+)
  (emit (a64-add-x-lsl 23 23 21 0))                     ; W23 = #xCAFE2620 + core_id
  (emit (a64-strw 23 19 0))                             ; traps EC=#x34, then re-executes cleanly
  (emit (a64-ldrw 9 19 0))                              ; read back written value
  (emit (a64-strw 9 22 +mb-hwwp-val+))
  ;; 4) SW Single-Step via SVC #0x62
  (emit-imm32 5 +swstep-init+)
  (emit (a64-svc +svc-imm-step+))                       ; arms MDSCR_EL1.SS + SPSR_EL1.SS
  (emit (a64-add-w-imm 5 5 +swstep-delta+))             ; executes 1 insn, then traps EC=#x32
  (emit (a64-strw 5 22 +mb-swstep-val+))                ; stores #x1042
  ;; Completion
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 3: 4-Core CCPLEX EL1h (+el1-entry+) & VBAR_EL1 (+vbar-el1+)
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
  ;; Compute per-core watchpoint target address (+wp-buf+ + core_id * 16)
  (emit-imm32 22 +wp-buf+)
  (emit (a64-add-x-lsl 22 22 19 4))                     ; X22 = wp_addr
  (emit-imm32 9 0)
  (emit (a64-strw 9 22 0))                              ; clear watchpoint slot
  ;; Program self-hosted debug registers for EL0t
  (emit-imm32 9 *hwbp-target-pc*)
  (emit (a64-msr 2 0 0 0 4 9))                          ; DBGBVR0_EL1
  (emit-imm32 9 +dbgbcr-el0+)
  (emit (a64-msr 2 0 0 0 5 9))                          ; DBGBCR0_EL1
  (emit (a64-msr 2 0 0 0 6 22))                         ; DBGWVR0_EL1 = wp_addr
  (emit-imm32 9 +dbgwcr-el0-st+)
  (emit (a64-msr 2 0 0 0 7 9))                          ; DBGWCR0_EL1
  (emit-imm32 9 +mdscr-mde+)
  (emit (a64-msr 2 0 0 2 2 9))                          ; MDSCR_EL1 = MDE(15), KDE=0, SS=0
  (emit (a64-isb))
  ;; Pass (wp_addr, +shared+, core_id) to EL0t in X0, X1, X2
  (emit (a64-add-x-imm 0 22 0))
  (emit (a64-add-x-imm 1 20 0))
  (emit (a64-add-x-imm 2 19 0))
  ;; Drop to EL0t (SPSR_EL1 = 0, masked with #x0FFFFFFF)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1
  (emit (a64-eret))

  ;; Vector table: unexpected everywhere except Lower EL AArch64 sync (+0x400)
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380
                 #x480 #x500 #x580 #x600 #x680 #x700 #x780))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+)

  ;; EL1h handler for Lower EL AArch64 synchronous exceptions (VBAR_EL1+0x400)
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id (EL1h)
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))                     ; X26 = +shared+ + core_id*4
  (emit (a64-mrs 3 0 5 2 0 27))                         ; X27 = ESR_EL1
  (emit (a64-lsr-x-imm 28 27 26))                       ; X28 = EC

  ;; Dispatch EC == #x3C (BRK #0x62)
  (emit (a64-cmp-w-imm 28 #x3C))
  (let ((b-not-brk *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-brk-esr+))
    (emit (a64-ldrw 29 26 +mb-brk-cnt+))
    (emit (a64-add-w-imm 29 29 1))
    (emit (a64-strw 29 26 +mb-brk-cnt+))
    (emit (a64-mrs 3 0 4 0 1 29))                       ; ELR_EL1 += 4
    (emit (a64-add-x-imm 29 29 4))
    (emit (a64-msr 3 0 4 0 1 29))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-brk (a64-b-ne (ash (- lbl b-not-brk) -2)))))

  ;; Dispatch EC == #x30 (HW Breakpoint)
  (emit (a64-cmp-w-imm 28 #x30))
  (let ((b-not-bp *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-hwbp-esr+))
    (emit (a64-mrs 3 0 4 0 1 29))                       ; ELR_EL1
    (emit (a64-mrs 2 0 0 0 4 23))                       ; DBGBVR0_EL1
    (emit (a64-cmp-x 29 23))
    (let ((b-bp-ne *emit-pc*))
      (emit 0)
      (emit-imm32 29 1)
      (emit (a64-strw 29 26 +mb-hwbp-elr-ok+))
      (let ((lbl *emit-pc*))
        (patch32 b-bp-ne (a64-b-ne (ash (- lbl b-bp-ne) -2)))))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 0 5 29))                       ; DBGBCR0_EL1 = 0
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-bp (a64-b-ne (ash (- lbl b-not-bp) -2)))))

  ;; Dispatch EC == #x34 (HW Watchpoint)
  (emit (a64-cmp-w-imm 28 #x34))
  (let ((b-not-wp *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-hwwp-esr+))
    (emit (a64-mrs 3 0 6 0 0 29))                       ; FAR_EL1
    (emit (a64-strw 29 26 +mb-hwwp-far+))
    (emit-imm32 29 0)
    (emit (a64-msr 2 0 0 0 7 29))                       ; DBGWCR0_EL1 = 0
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-wp (a64-b-ne (ash (- lbl b-not-wp) -2)))))

  ;; Dispatch EC == #x32 (SW Single-Step)
  (emit (a64-cmp-w-imm 28 #x32))
  (let ((b-not-ss *emit-pc*))
    (emit 0)
    (emit (a64-strw 27 26 +mb-swstep-esr+))
    (emit (a64-mrs 3 0 4 0 0 29))                       ; SPSR_EL1
    (emit-imm32 23 #x0FFFFFFF)
    (emit (a64-and-x 29 29 23))
    (emit (a64-strw 29 26 +mb-swstep-spsr+))            ; bit 21 must be 0
    (emit (a64-movz 23 #x0020 1))                       ; #x200000 (SS bit 21)
    (emit (a64-bic-x-reg 29 29 23))                     ; clear SPSR_EL1.SS
    (emit (a64-msr 3 0 4 0 0 29))
    (emit (a64-mrs 3 0 4 0 1 29))                       ; ELR_EL1
    (emit (a64-ldrw 23 26 +mb-swstep-start+))           ; start PC
    (emit (a64-add-x-imm 23 23 4))                      ; start + 4
    (emit (a64-cmp-x 29 23))
    (let ((b-ss-ne *emit-pc*))
      (emit 0)
      (emit-imm32 29 1)
      (emit (a64-strw 29 26 +mb-swstep-elr-ok+))
      (let ((lbl *emit-pc*))
        (patch32 b-ss-ne (a64-b-ne (ash (- lbl b-ss-ne) -2)))))
    (emit-imm32 29 +mdscr-mde+)                         ; clear MDSCR_EL1.SS
    (emit (a64-msr 2 0 0 2 2 29))
    (emit (a64-isb))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-ss (a64-b-ne (ash (- lbl b-not-ss) -2)))))

  ;; Dispatch EC == #x15 (SVC)
  (emit (a64-cmp-w-imm 28 #x15))
  (let ((b-not-svc *emit-pc*))
    (emit 0)
    (emit-imm32 23 #xFFFF)
    (emit (a64-and-x 28 27 23))                         ; X28 = imm16
    ;; SVC #0x62: arm SW single-step
    (emit (a64-cmp-w-imm 28 +svc-imm-step+))
    (let ((b-not-62 *emit-pc*))
      (emit 0)
      (emit (a64-strw 27 26 +mb-svc62-esr+))
      (emit (a64-mrs 3 0 4 0 1 29))                     ; ELR_EL1
      (emit (a64-strw 29 26 +mb-swstep-start+))
      (emit (a64-mrs 3 0 4 0 0 29))                     ; SPSR_EL1
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-movz 23 #x0020 1))                     ; #x200000 (SS bit 21)
      (emit (a64-orr-x 29 29 23))                       ; set SPSR_EL1.SS = 1
      (emit (a64-msr 3 0 4 0 0 29))
      (emit-imm32 29 +mdscr-mde-ss+)                    ; set MDSCR_EL1.SS = 1
      (emit (a64-msr 2 0 0 2 2 29))
      (emit (a64-isb))
      (emit (a64-eret))
      (let ((lbl *emit-pc*))
        (patch32 b-not-62 (a64-b-ne (ash (- lbl b-not-62) -2)))))
    ;; SVC #0x7F: completion
    (emit (a64-cmp-w-imm 28 +svc-imm-done+))
    (let ((b-not-7f *emit-pc*))
      (emit 0)
      (emit (a64-mrs 3 0 4 0 0 29))                     ; SPSR_EL1
      (emit-imm32 23 #x0FFFFFFF)
      (emit (a64-and-x 29 29 23))
      (emit (a64-strw 29 26 +mb-el0-spsr+))
      (emit (a64-strw 27 26 +mb-done-esr+))
      (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
      (emit-atomic-inc 24 27 28)
      (emit (a64-cmp-w-imm 27 4))
      (let ((b-not4 *emit-pc*))
        (emit 0)
        (emit-imm32 24 +pmc+)
        (emit-imm32 27 4)
        (emit (a64-strw 27 24 #x05C))                   ; PMC_SCRATCH3 = 4
        (emit-imm32 27 +done-mark+)
        (emit (a64-strw 27 24 #x060))                   ; PMC_SCRATCH4 = #xD2620000
        (emit-imm32 27 1)
        (emit (a64-strw 27 25 +mb-done-flag+))
        (let ((lbl *emit-pc*))
          (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
      (emit (a64-b 0))
      (let ((lbl *emit-pc*))
        (patch32 b-not-7f (a64-b-ne (ash (- lbl b-not-7f) -2)))))
    (let ((lbl *emit-pc*))
      (patch32 b-not-svc (a64-b-ne (ash (- lbl b-not-svc) -2)))))

  ;; Unexpected EC fallback
  (emit (a64-b (ash (- +el1-unexp+ *emit-pc*) -2))))

(defun run-test ()
  (soc-reset)
  (dotimes (i 96)
    (w32 (+ +shared+ (* i 4)) 0))
  (dotimes (i 16)
    (w32 (+ +wp-buf+ (* i 4)) 0))
  ;; Sentinels so 0-valued mailbox checks are proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-swstep-spsr+ (* c 4)) #x200000))
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 40000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> EL2h -> EL1h -> EL0t"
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
               (r32 (+ +shared+ +mb-el0-seen+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 1 1 1))
  (check "EL0t BRK #0x62 trapped EC=#x3C and resumed on all 4 cores"
         (list (r32 (+ +shared+ +mb-brk-esr+ 0))
               (r32 (+ +shared+ +mb-brk-esr+ 4))
               (r32 (+ +shared+ +mb-brk-esr+ 8))
               (r32 (+ +shared+ +mb-brk-esr+ 12))
               (r32 (+ +shared+ +mb-brk-cnt+ 0))
               (r32 (+ +shared+ +mb-brk-cnt+ 4))
               (r32 (+ +shared+ +mb-brk-cnt+ 8))
               (r32 (+ +shared+ +mb-brk-cnt+ 12))
               (r32 (+ +shared+ +mb-brk-resumed+ 0))
               (r32 (+ +shared+ +mb-brk-resumed+ 4))
               (r32 (+ +shared+ +mb-brk-resumed+ 8))
               (r32 (+ +shared+ +mb-brk-resumed+ 12)))
         (list +esr-brk-62+ +esr-brk-62+ +esr-brk-62+ +esr-brk-62+
               1 1 1 1
               1 1 1 1))
  (check "EL0t HW breakpoint DBGBVR0/DBGBCR0 trapped EC=#x30 and resumed on all 4 cores"
         (list (r32 (+ +shared+ +mb-hwbp-esr+ 0))
               (r32 (+ +shared+ +mb-hwbp-esr+ 4))
               (r32 (+ +shared+ +mb-hwbp-esr+ 8))
               (r32 (+ +shared+ +mb-hwbp-esr+ 12))
               (r32 (+ +shared+ +mb-hwbp-elr-ok+ 0))
               (r32 (+ +shared+ +mb-hwbp-elr-ok+ 4))
               (r32 (+ +shared+ +mb-hwbp-elr-ok+ 8))
               (r32 (+ +shared+ +mb-hwbp-elr-ok+ 12))
               (r32 (+ +shared+ +mb-hwbp-resumed+ 0))
               (r32 (+ +shared+ +mb-hwbp-resumed+ 4))
               (r32 (+ +shared+ +mb-hwbp-resumed+ 8))
               (r32 (+ +shared+ +mb-hwbp-resumed+ 12)))
         (list +esr-hw-bp+ +esr-hw-bp+ +esr-hw-bp+ +esr-hw-bp+
               1 1 1 1
               1 1 1 1))
  (check "EL0t HW watchpoint DBGWVR0/DBGWCR0 trapped EC=#x34 with FAR_EL1 and completed store"
         (list (r32 (+ +shared+ +mb-hwwp-esr+ 0))
               (r32 (+ +shared+ +mb-hwwp-esr+ 4))
               (r32 (+ +shared+ +mb-hwwp-esr+ 8))
               (r32 (+ +shared+ +mb-hwwp-esr+ 12))
               (r32 (+ +shared+ +mb-hwwp-far+ 0))
               (r32 (+ +shared+ +mb-hwwp-far+ 4))
               (r32 (+ +shared+ +mb-hwwp-far+ 8))
               (r32 (+ +shared+ +mb-hwwp-far+ 12))
               (r32 (+ +shared+ +mb-hwwp-val+ 0))
               (r32 (+ +shared+ +mb-hwwp-val+ 4))
               (r32 (+ +shared+ +mb-hwwp-val+ 8))
               (r32 (+ +shared+ +mb-hwwp-val+ 12)))
         (list +esr-hw-wp-w+ +esr-hw-wp-w+ +esr-hw-wp-w+ +esr-hw-wp-w+
               (+ +wp-buf+ 0) (+ +wp-buf+ 16) (+ +wp-buf+ 32) (+ +wp-buf+ 48)
               (+ +wp-base-val+ 0) (+ +wp-base-val+ 1)
               (+ +wp-base-val+ 2) (+ +wp-base-val+ 3)))
  (check "EL0t SW single-step via SVC #0x62 trapped EC=#x32 with SPSR.SS=0 and ELR=start+4"
         (list (r32 (+ +shared+ +mb-svc62-esr+ 0))
               (r32 (+ +shared+ +mb-svc62-esr+ 4))
               (r32 (+ +shared+ +mb-svc62-esr+ 8))
               (r32 (+ +shared+ +mb-svc62-esr+ 12))
               (r32 (+ +shared+ +mb-swstep-esr+ 0))
               (r32 (+ +shared+ +mb-swstep-esr+ 4))
               (r32 (+ +shared+ +mb-swstep-esr+ 8))
               (r32 (+ +shared+ +mb-swstep-esr+ 12))
               (logand (r32 (+ +shared+ +mb-swstep-spsr+ 0)) #x200000)
               (logand (r32 (+ +shared+ +mb-swstep-spsr+ 4)) #x200000)
               (logand (r32 (+ +shared+ +mb-swstep-spsr+ 8)) #x200000)
               (logand (r32 (+ +shared+ +mb-swstep-spsr+ 12)) #x200000)
               (r32 (+ +shared+ +mb-swstep-elr-ok+ 0))
               (r32 (+ +shared+ +mb-swstep-elr-ok+ 4))
               (r32 (+ +shared+ +mb-swstep-elr-ok+ 8))
               (r32 (+ +shared+ +mb-swstep-elr-ok+ 12))
               (r32 (+ +shared+ +mb-swstep-val+ 0))
               (r32 (+ +shared+ +mb-swstep-val+ 4))
               (r32 (+ +shared+ +mb-swstep-val+ 8))
               (r32 (+ +shared+ +mb-swstep-val+ 12)))
         (list +esr-svc-62+ +esr-svc-62+ +esr-svc-62+ +esr-svc-62+
               +esr-sw-step+ +esr-sw-step+ +esr-sw-step+ +esr-sw-step+
               0 0 0 0
               1 1 1 1
               (+ +swstep-init+ +swstep-delta+) (+ +swstep-init+ +swstep-delta+)
               (+ +swstep-init+ +swstep-delta+) (+ +swstep-init+ +swstep-delta+)))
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
  (format t "nx_coldboot_smp4_debug_hw_bp_wp_ss_brk_slice262: all passed~%"))

(run-test)
