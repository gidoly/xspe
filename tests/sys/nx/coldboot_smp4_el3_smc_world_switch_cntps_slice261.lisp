;;;; coldboot_smp4_el3_smc_world_switch_cntps_slice261.lisp - Slice 261:
;;;;   Live 4-Core SMP BPMP -> CCPLEX EL3 Secure Monitor <-> NS World Switch
;;;;   1) Per-core banked Secure Physical Timer (CNTPS_TVAL_EL1 / CNTPS_CTL_EL1,
;;;;      PPI 29) -> Live EL3 FIQ (VBAR_EL3+0x500):
;;;;      - EL3 (all 4 cores, outside core_id == 0): CNTFRQ_EL0,
;;;;        GICD_IGROUPR0 = #xDFFFFFFF (PPI 29 Group 0 Secure, rest Group 1 NS),
;;;;        GICD_ISENABLER0 = #x20000000 (PPI 29 CNTPS), GICC_PMR = #xFF,
;;;;        GICC_CTLR = #x0B (FIQEn | AckCtl | EnableGrp1 | EnableGrp0).
;;;;      - Core 0 enables GICD_CTLR = 3, SYSCTR = 1, and wakes Cores 1..3.
;;;;      - SCR_EL3 = #x505 (RW | HCE | FIQ | NS), drop EL3 -> EL2h -> EL1h.
;;;;      - EL1h calls SMC #0x61 (VBAR_EL3+0x400, EC=#x17): toggle SCR_EL3.NS=0,
;;;;        arm CNTPS_TVAL_EL1 = 16 + core_id * 8, CNTPS_CTL_EL1 = 1, restore
;;;;        SCR_EL3.NS=1, and ERET back to NS EL1h.
;;;;      - NS EL1h waits for per-core cntps_cnt == 1 while SCR_EL3.FIQ=1 routes
;;;;        Group 0 PPI 29 directly to VBAR_EL3+0x500 (even with PSTATE.F=1).
;;;;      - VBAR_EL3+0x500 reads GICC_IAR FIRST (29), toggles SCR_EL3.NS=0,
;;;;        captures CNTPS_CTL_EL1 (== 5), disables CNTPS_CTL_EL1 = 0, restores
;;;;        SCR_EL3.NS=1, increments per-core cntps_cnt, writes GICC_EOIR, ERET.
;;;;   2) Secure Monitor Service Call (SMC #0x62 Key/Digest & TPIDR_EL3 Context):
;;;;      - Each core writes TPIDR_EL3 = #xE3000261 + core_id during EL3 boot.
;;;;      - NS EL1h invokes SMC #0x62 with X0 = core_id + 1; EL3 reads TPIDR_EL3,
;;;;        computes X0 = TPIDR_EL3 ^ (X0 << 8), records into mailbox, ERETs.
;;;;      - NS EL1h stores returned X0; TPIDR_EL3 verified intact across FIQ.
;;;;   3) Clean EL0t drop (no MPIDR_EL1 read in EL0) -> SVC #0x7F completion,
;;;;      PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2610000, zero unexpected faults, and
;;;;      zero unmapped SoC accesses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-el3-smc-world-switch-cntps-slice261
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-el3-smc-world-switch-cntps-slice261)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice261 check failed"))))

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

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-sync+      #x7C011800)
(defconstant +el3-fiq+       #x7C011A00)
(defconstant +el3-unexp+     #x7C011C00)
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM layout (NS EL2 / EL1 / EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014800)
(defconstant +el1-unexp+     #x80014A00)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050A00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Control register & protocol constants
(defconstant +scr-el3-ns+    #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +scr-el3-sec+   #x504)      ; RW(10) | HCE(8) | FIQ(2)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2610004)
(defconstant +done-mark+     #xD2610000)
(defconstant +tpidr3-base+   #xE3000261)

;; SMC / SVC immediates & expected ESR values (IL=1 bit 25 set)
(defconstant +smc-imm-arm+   #x61)
(defconstant +smc-imm-key+   #x62)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-smc-61+    #x5E000061) ; EC=0x17, IL=1, imm16=0x061
(defconstant +esr-smc-62+    #x5E000062) ; EC=0x17, IL=1, imm16=0x062
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, imm16=0x07F

;; Shared mailbox offsets (+shared+, 4 words = 16 bytes per per-core array)
(defconstant +mb-el3-cur+        #x000) ; 4 words (12)
(defconstant +mb-el2-cur+        #x010) ; 4 words (8)
(defconstant +mb-el1-cur+        #x020) ; 4 words (4)
(defconstant +mb-el0-seen+       #x030) ; 4 words (1)
(defconstant +mb-el0-spsr+       #x040) ; 4 words (0)
(defconstant +mb-done-esr+       #x050) ; 4 words (+esr-svc-done+)
(defconstant +mb-tpidr-boot+     #x060) ; 4 words (+tpidr3-base+ + core_id)
(defconstant +mb-smc61-esr+      #x070) ; 4 words (+esr-smc-61+)
(defconstant +mb-smc61-scr-sec+  #x080) ; 4 words (+scr-el3-sec+)
(defconstant +mb-smc61-scr-ns+   #x090) ; 4 words (+scr-el3-ns+)
(defconstant +mb-cntps-cnt+      #x0A0) ; 4 words (1)
(defconstant +mb-cntps-iar+      #x0B0) ; 4 words (29)
(defconstant +mb-cntps-ctl+      #x0C0) ; 4 words (5)
(defconstant +mb-cntps-tpidr+    #x0D0) ; 4 words (+tpidr3-base+ + core_id)
(defconstant +mb-cntps-scr-sec+  #x0E0) ; 4 words (+scr-el3-sec+)
(defconstant +mb-cntps-scr-ns+   #x0F0) ; 4 words (+scr-el3-ns+)
(defconstant +mb-smc62-esr+      #x100) ; 4 words (+esr-smc-62+)
(defconstant +mb-smc62-el3+      #x110) ; 4 words (TPIDR_EL3 ^ ((core_id + 1) << 8))
(defconstant +mb-smc62-el1+      #x120) ; 4 words (returned X0 stored by NS EL1h)
(defconstant +mb-el1-spsr3+      #x130) ; 4 words (#x3C5)
(defconstant +mb-el1-elr-ok+     #x140) ; 4 words (1)
(defconstant +mb-svc-done-cnt+   #x150) ; 1 word (4)
(defconstant +mb-done-flag+      #x154) ; 1 word (1)
(defconstant +mb-unexp-cnt+      #x158) ; 1 word (0)
(defconstant +mb-unexp-esr+      #x15C) ; 1 word (0)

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
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)            (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-lsl-x-imm (rd rn sh)
  (logior #xD3400000 (ash (logand (- 64 sh) 63) 16) (ash (logand (- 63 sh) 63) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-bic-x-reg (rd rn rm)   (logior #x8A200000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-x (rd rn rm)       (logior #xAA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-eor-x (rd rn rm)       (logior #xCA000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-x (rn rm)          (logior #xEB00001F (ash rm 16) (ash rn 5)))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-ldrw (rt rn off)       (logior #xB9400000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-strw (rt rn off)       (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash rn 5) rt))
(defun a64-ldaxr-w (rt rn)        (logior #x885FFC00 (ash rn 5) rt))
(defun a64-stlxr-w (rs rt rn)     (logior #x8800FC00 (ash rs 16) (ash rn 5) rt))
(defun a64-adr (rd off-bytes)
  (logior #x10000000
          (ash (logand off-bytes 3) 29)
          (ash (logand (ash off-bytes -2) #x7FFFF) 5)
          rd))
(defun a64-mrs (op0 op1 crn crm op2 rt)
  (logior #xD5200000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (ash (logand op0 3) 19) (ash (logand op1 7) 16)
          (ash (logand crn 15) 12) (ash (logand crm 15) 8) (ash (logand op2 7) 5) rt))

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

(defun emit-unexp-handler (addr esr-op1)
  (emit-at addr)
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit (a64-mrs 3 esr-op1 5 2 0 25))                   ; ESR_ELx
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

;; Stage 2a: 4-Core CCPLEX EL3 Secure Monitor (+tzram+) & VBAR_EL3 (+vbar-el3+)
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
  (emit (a64-msr 3 6 12 0 0 9))                         ; VBAR_EL3
  (emit-imm32 9 0)
  (emit (a64-msr 3 6 1 1 2 9))                          ; CPTR_EL3 = 0
  (emit (a64-msr 3 6 1 3 1 9))                          ; MDCR_EL3 = 0
  ;; Per-core TPIDR_EL3 = #xE3000261 + core_id
  (emit-imm32 9 +tpidr3-base+)
  (emit (a64-add-x-lsl 9 9 19 0))
  (emit (a64-msr 3 6 13 0 2 9))                         ; TPIDR_EL3
  (emit (a64-strw 9 21 +mb-tpidr-boot+))
  ;; Per-core timer & GICv2 banked PPI 29 (CNTPS = Group 0 FIQ) on ALL 4 cores
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 #xDFFFFFFF)                             ; PPI 29 Group 0, rest Group 1 NS
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0
  (emit-imm32 9 #x20000000)                             ; enable PPI 29 (CNTPS)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR
  (emit-imm32 9 #x0B)                                   ; FIQEn|AckCtl|EnableGrp1|EnableGrp0
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR
  ;; SCR_EL3 = #x505 (RW | HCE | FIQ | NS)
  (emit-imm32 9 +scr-el3-ns+)
  (emit (a64-msr 3 6 1 1 0 9))
  (emit (a64-isb))
  ;; Core 0 enables GICD_CTLR=3, SYSCTR=1, and wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 3)                                    ; EnableGrp0 | EnableGrp1
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR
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
  ;; Drop EL3 -> NS EL2h
  (emit-imm32 9 #x3C9)
  (emit (a64-msr 3 6 4 0 0 9))                          ; SPSR_EL3 = EL2h
  (emit-imm32 9 +el2-entry+)
  (emit (a64-msr 3 6 4 0 1 9))                          ; ELR_EL3 = +el2-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL3 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-vec-branch +vbar-el3+ #x400 +el3-sync+)
  (emit-vec-branch +vbar-el3+ #x500 +el3-fiq+)

  (emit-unexp-handler +el3-unexp+ 6)

  ;; EL3 Lower-EL AArch64 Sync handler (SMC #0x61 and SMC #0x62)
  ;; Uses X24..X29; leaves X4..X23 untouched.
  (emit-at +el3-sync+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id
  (emit (a64-and-w-3 24 24))
  (emit-imm32 28 +shared+)
  (emit (a64-add-x-lsl 29 28 24 2))                     ; X29 = &shared[core_id]
  (emit (a64-mrs 3 6 5 2 0 25))                         ; X25 = ESR_EL3
  (emit-imm32 26 #xFFFF)
  (emit (a64-and-x 26 25 26))                           ; X26 = imm16

  ;; SMC #0x61: NS -> Secure world switch, arm CNTPS_TVAL_EL1 = 16 + core_id*8,
  ;;            CNTPS_CTL_EL1 = 1, restore SCR_EL3.NS = 1, ERET to NS EL1h
  (emit (a64-cmp-w-imm 26 +smc-imm-arm+))
  (let ((b-not-61 *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 29 +mb-smc61-esr+))
    (emit-imm32 27 1)
    (emit (a64-mrs 3 6 1 1 0 25))                       ; SCR_EL3
    (emit (a64-bic-x-reg 25 25 27))                     ; NS = 0 (Secure world)
    (emit (a64-msr 3 6 1 1 0 25))
    (emit (a64-isb))
    (emit (a64-mrs 3 6 1 1 0 25))
    (emit (a64-strw 25 29 +mb-smc61-scr-sec+))
    (emit (a64-lsl-x-imm 25 24 3))                      ; core_id * 8
    (emit (a64-add-w-imm 25 25 16))                     ; + 16
    (emit (a64-msr 3 7 14 2 0 25))                      ; CNTPS_TVAL_EL1
    (emit (a64-msr 3 7 14 2 1 27))                      ; CNTPS_CTL_EL1 = 1
    (emit (a64-mrs 3 6 1 1 0 25))
    (emit (a64-orr-x 25 25 27))                         ; NS = 1 (Non-Secure)
    (emit (a64-msr 3 6 1 1 0 25))
    (emit (a64-isb))
    (emit (a64-mrs 3 6 1 1 0 25))
    (emit (a64-strw 25 29 +mb-smc61-scr-ns+))
    (emit-imm32 0 0)
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-61 (a64-b-ne (ash (- lbl b-not-61) -2)))))

  ;; SMC #0x62: Key/Digest service using TPIDR_EL3: X0 = TPIDR_EL3 ^ (X0 << 8)
  (emit (a64-cmp-w-imm 26 +smc-imm-key+))
  (let ((b-not-62 *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 29 +mb-smc62-esr+))
    (emit (a64-mrs 3 6 4 0 0 25))                       ; SPSR_EL3
    (emit (a64-strw 25 29 +mb-el1-spsr3+))
    (emit (a64-mrs 3 6 4 0 1 25))                       ; ELR_EL3
    (emit (a64-cmp-x 25 4))
    (let ((b-elr-bad *emit-pc*))
      (emit 0)
      (emit-imm32 25 1)
      (emit (a64-strw 25 29 +mb-el1-elr-ok+))
      (let ((lbl-ok *emit-pc*))
        (patch32 b-elr-bad (a64-b-ne (ash (- lbl-ok b-elr-bad) -2)))))
    (emit (a64-mrs 3 6 13 0 2 25))                      ; TPIDR_EL3
    (emit (a64-lsl-x-imm 27 0 8))                       ; X0 << 8
    (emit (a64-eor-x 0 25 27))                          ; X0 = TPIDR_EL3 ^ (X0 << 8)
    (emit (a64-strw 0 29 +mb-smc62-el3+))
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-62 (a64-b-ne (ash (- lbl b-not-62) -2)))))

  ;; Unknown SMC -> unexpected fault
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 27 29)
  (emit (a64-strw 25 28 +mb-unexp-esr+))
  (emit (a64-eret))

  ;; EL3 Lower-EL AArch64 FIQ handler (VBAR_EL3+0x500):
  ;; Read GICC_IAR FIRST, toggle SCR_EL3.NS=0, capture CNTPS_CTL_EL1 (==5),
  ;; disable CNTPS_CTL_EL1=0, restore SCR_EL3.NS=1, increment cntps_cnt, EOIR.
  ;; Uses X24..X29 only so interrupted NS EL1h registers stay intact.
  (emit-at +el3-fiq+)
  (emit (a64-mrs 3 0 0 0 5 24))                         ; X24 = core_id
  (emit (a64-and-w-3 24 24))
  (emit-imm32 28 +shared+)
  (emit (a64-add-x-lsl 29 28 24 2))                     ; X29 = &shared[core_id]
  (emit-imm32 25 +gicc+)
  (emit (a64-ldrw 26 25 #x00C))                         ; GICC_IAR FIRST (29)
  (emit (a64-strw 26 29 +mb-cntps-iar+))
  ;; Enter Secure world (SCR_EL3.NS = 0)
  (emit-imm32 27 1)
  (emit (a64-mrs 3 6 1 1 0 24))
  (emit (a64-bic-x-reg 24 24 27))
  (emit (a64-msr 3 6 1 1 0 24))
  (emit (a64-isb))
  (emit (a64-mrs 3 6 1 1 0 24))
  (emit (a64-strw 24 29 +mb-cntps-scr-sec+))
  ;; Capture CNTPS_CTL_EL1 (expect 5) and disable
  (emit (a64-mrs 3 7 14 2 1 24))
  (emit (a64-strw 24 29 +mb-cntps-ctl+))
  (emit-imm32 24 0)
  (emit (a64-msr 3 7 14 2 1 24))                        ; CNTPS_CTL_EL1 = 0
  ;; Restore Non-Secure world (SCR_EL3.NS = 1)
  (emit (a64-mrs 3 6 1 1 0 24))
  (emit (a64-orr-x 24 24 27))
  (emit (a64-msr 3 6 1 1 0 24))
  (emit (a64-isb))
  (emit (a64-mrs 3 6 1 1 0 24))
  (emit (a64-strw 24 29 +mb-cntps-scr-ns+))
  ;; Record preserved TPIDR_EL3 and increment per-core cntps_cnt
  (emit (a64-mrs 3 6 13 0 2 24))
  (emit (a64-strw 24 29 +mb-cntps-tpidr+))
  (emit (a64-ldrw 24 29 +mb-cntps-cnt+))
  (emit (a64-add-w-imm 24 24 1))
  (emit (a64-strw 24 29 +mb-cntps-cnt+))
  (emit (a64-strw 26 25 #x010))                         ; GICC_EOIR
  (emit (a64-eret)))

;; Stage 2b: 4-Core NS EL2 (+el2-entry+ & +vbar-el2+)
(defun emit-ccplex-el2 ()
  (emit-at +el2-entry+)
  (emit (a64-mrs 3 0 0 0 5 19))                         ; X19 = core_id
  (emit (a64-and-w-3 19 19))
  (emit-imm32 0 +sp2-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit (a64-mrs 3 0 4 2 2 9))
  (emit (a64-strw 9 21 +mb-el2-cur+))                   ; CurrentEL = 8
  (emit-imm32 9 +vbar-el2+)
  (emit (a64-msr 3 4 12 0 0 9))                         ; VBAR_EL2
  (emit-imm32 9 #x80000000)                             ; HCR_EL2.RW = 1
  (emit (a64-msr 3 4 1 1 0 9))
  ;; ERET to NS EL1h
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h (DAIF masked)
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 3: 4-Core NS EL1h (+el1-entry+ & +vbar-el1+)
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

  ;; 1) Arm per-core banked CNTPS via SMC #0x61 and wait for EL3 FIQ (VBAR_EL3+0x500)
  (emit (a64-smc +smc-imm-arm+))
  (emit-wait-eq 21 +mb-cntps-cnt+ 1)

  ;; 2) Invoke EL3 key/digest service SMC #0x62 with X0 = core_id + 1
  (emit (a64-add-w-imm 0 19 1))
  (emit (a64-adr 4 8))                                  ; X4 = PC + 8 (after_smc62)
  (emit (a64-smc +smc-imm-key+))
  (emit (a64-strw 0 21 +mb-smc62-el1+))

  ;; Drop to EL0t (X19 carries core_id; EL0 never reads MPIDR_EL1)
  (emit-imm32 9 0)
  (emit (a64-msr 3 0 4 0 0 9))                          ; SPSR_EL1 = EL0t
  (emit-imm32 9 +el0-entry+)
  (emit (a64-msr 3 0 4 0 1 9))                          ; ELR_EL1 = +el0-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL1 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)

  (emit-unexp-handler +el1-unexp+ 0)

  ;; EL0t Sync handler: SVC #0x7F completion barrier
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 0 0 5 24))
  (emit (a64-and-w-3 24 24))
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 24 2))
  (emit (a64-mrs 3 0 4 0 0 27))                         ; SPSR_EL1
  (emit (a64-strw 27 26 +mb-el0-spsr+))
  (emit (a64-mrs 3 0 5 2 0 27))                         ; ESR_EL1
  (emit (a64-strw 27 26 +mb-done-esr+))
  (emit-imm32 24 (+ +shared+ +mb-svc-done-cnt+))
  (emit-atomic-inc 24 27 28)
  (emit (a64-cmp-w-imm 27 4))
  (let ((b-not4 *emit-pc*))
    (emit 0)
    (emit-imm32 24 +pmc+)
    (emit-imm32 27 4)
    (emit (a64-strw 27 24 #x05C))                       ; PMC_SCRATCH3 = 4
    (emit-imm32 27 +done-mark+)
    (emit (a64-strw 27 24 #x060))                       ; PMC_SCRATCH4 = #xD2610000
    (emit-imm32 27 1)
    (emit (a64-strw 27 25 +mb-done-flag+))
    (let ((lbl *emit-pc*))
      (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
  (emit (a64-b 0)))

;; Stage 4: 4-Core EL0t (+el0-entry+, X19 holds core_id; no MPIDR_EL1 read in EL0)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-mov-sp-x 0))
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (dotimes (i 96)
    (w32 (+ +shared+ (* i 4)) 0))
  ;; Sentinels so EL0t SPSR == 0 is proven written live by SVC #0x7F
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el1)
  (emit-ccplex-el0)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 40000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> EL2h -> EL1h -> EL0t with TPIDR_EL3 initialized"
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
               (r32 (+ +shared+ +mb-tpidr-boot+ 0))
               (r32 (+ +shared+ +mb-tpidr-boot+ 4))
               (r32 (+ +shared+ +mb-tpidr-boot+ 8))
               (r32 (+ +shared+ +mb-tpidr-boot+ 12)))
         (list 12 12 12 12
               8 8 8 8
               4 4 4 4
               1 1 1 1
               (+ +tpidr3-base+ 0) (+ +tpidr3-base+ 1)
               (+ +tpidr3-base+ 2) (+ +tpidr3-base+ 3)))
  (check "SMC #0x61 world switch armed per-core CNTPS (PPI 29 -> EL3 FIQ IAR=29, CTL=5, count=1)"
         (list (r32 (+ +shared+ +mb-smc61-esr+ 0))
               (r32 (+ +shared+ +mb-smc61-esr+ 4))
               (r32 (+ +shared+ +mb-smc61-esr+ 8))
               (r32 (+ +shared+ +mb-smc61-esr+ 12))
               (r32 (+ +shared+ +mb-smc61-scr-sec+ 0))
               (r32 (+ +shared+ +mb-smc61-scr-sec+ 4))
               (r32 (+ +shared+ +mb-smc61-scr-sec+ 8))
               (r32 (+ +shared+ +mb-smc61-scr-sec+ 12))
               (r32 (+ +shared+ +mb-smc61-scr-ns+ 0))
               (r32 (+ +shared+ +mb-smc61-scr-ns+ 4))
               (r32 (+ +shared+ +mb-smc61-scr-ns+ 8))
               (r32 (+ +shared+ +mb-smc61-scr-ns+ 12))
               (r32 (+ +shared+ +mb-cntps-cnt+ 0))
               (r32 (+ +shared+ +mb-cntps-cnt+ 4))
               (r32 (+ +shared+ +mb-cntps-cnt+ 8))
               (r32 (+ +shared+ +mb-cntps-cnt+ 12))
               (r32 (+ +shared+ +mb-cntps-iar+ 0))
               (r32 (+ +shared+ +mb-cntps-iar+ 4))
               (r32 (+ +shared+ +mb-cntps-iar+ 8))
               (r32 (+ +shared+ +mb-cntps-iar+ 12))
               (r32 (+ +shared+ +mb-cntps-ctl+ 0))
               (r32 (+ +shared+ +mb-cntps-ctl+ 4))
               (r32 (+ +shared+ +mb-cntps-ctl+ 8))
               (r32 (+ +shared+ +mb-cntps-ctl+ 12))
               (r32 (+ +shared+ +mb-cntps-scr-sec+ 0))
               (r32 (+ +shared+ +mb-cntps-scr-sec+ 4))
               (r32 (+ +shared+ +mb-cntps-scr-sec+ 8))
               (r32 (+ +shared+ +mb-cntps-scr-sec+ 12))
               (r32 (+ +shared+ +mb-cntps-scr-ns+ 0))
               (r32 (+ +shared+ +mb-cntps-scr-ns+ 4))
               (r32 (+ +shared+ +mb-cntps-scr-ns+ 8))
               (r32 (+ +shared+ +mb-cntps-scr-ns+ 12))
               (r32 (+ +shared+ +mb-cntps-tpidr+ 0))
               (r32 (+ +shared+ +mb-cntps-tpidr+ 4))
               (r32 (+ +shared+ +mb-cntps-tpidr+ 8))
               (r32 (+ +shared+ +mb-cntps-tpidr+ 12)))
         (list +esr-smc-61+ +esr-smc-61+ +esr-smc-61+ +esr-smc-61+
               +scr-el3-sec+ +scr-el3-sec+ +scr-el3-sec+ +scr-el3-sec+
               +scr-el3-ns+ +scr-el3-ns+ +scr-el3-ns+ +scr-el3-ns+
               1 1 1 1
               29 29 29 29
               5 5 5 5
               +scr-el3-sec+ +scr-el3-sec+ +scr-el3-sec+ +scr-el3-sec+
               +scr-el3-ns+ +scr-el3-ns+ +scr-el3-ns+ +scr-el3-ns+
               (+ +tpidr3-base+ 0) (+ +tpidr3-base+ 1)
               (+ +tpidr3-base+ 2) (+ +tpidr3-base+ 3)))
  (check "SMC #0x62 key/digest service returned TPIDR_EL3 ^ ((core_id + 1) << 8) on all 4 cores"
         (list (r32 (+ +shared+ +mb-smc62-esr+ 0))
               (r32 (+ +shared+ +mb-smc62-esr+ 4))
               (r32 (+ +shared+ +mb-smc62-esr+ 8))
               (r32 (+ +shared+ +mb-smc62-esr+ 12))
               (logand (r32 (+ +shared+ +mb-el1-spsr3+ 0)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el1-spsr3+ 4)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el1-spsr3+ 8)) #x0FFFFFFF)
               (logand (r32 (+ +shared+ +mb-el1-spsr3+ 12)) #x0FFFFFFF)
               (r32 (+ +shared+ +mb-el1-elr-ok+ 0))
               (r32 (+ +shared+ +mb-el1-elr-ok+ 4))
               (r32 (+ +shared+ +mb-el1-elr-ok+ 8))
               (r32 (+ +shared+ +mb-el1-elr-ok+ 12))
               (r32 (+ +shared+ +mb-smc62-el3+ 0))
               (r32 (+ +shared+ +mb-smc62-el3+ 4))
               (r32 (+ +shared+ +mb-smc62-el3+ 8))
               (r32 (+ +shared+ +mb-smc62-el3+ 12))
               (r32 (+ +shared+ +mb-smc62-el1+ 0))
               (r32 (+ +shared+ +mb-smc62-el1+ 4))
               (r32 (+ +shared+ +mb-smc62-el1+ 8))
               (r32 (+ +shared+ +mb-smc62-el1+ 12)))
         (list +esr-smc-62+ +esr-smc-62+ +esr-smc-62+ +esr-smc-62+
               #x3C5 #x3C5 #x3C5 #x3C5
               1 1 1 1
               (logxor (+ +tpidr3-base+ 0) (ash 1 8))
               (logxor (+ +tpidr3-base+ 1) (ash 2 8))
               (logxor (+ +tpidr3-base+ 2) (ash 3 8))
               (logxor (+ +tpidr3-base+ 3) (ash 4 8))
               (logxor (+ +tpidr3-base+ 0) (ash 1 8))
               (logxor (+ +tpidr3-base+ 1) (ash 2 8))
               (logxor (+ +tpidr3-base+ 2) (ash 3 8))
               (logxor (+ +tpidr3-base+ 3) (ash 4 8))))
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
  (format t "nx_coldboot_smp4_el3_smc_world_switch_cntps_slice261: all passed~%"))

(run-test)
