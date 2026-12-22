;;;; coldboot_smp4_el3_smc_monitor_slice236.lisp - Slice 236:
;;;;   Live 4-Core SMP AArch64 EL3 Secure Monitor & SMC Dispatch
;;;;   - Cold-boots all 4 CCPLEX cores from BPMP -> EL3 -> EL2 -> EL1h -> EL0t.
;;;;   - Installs real VBAR_EL3 vector table (+0x400 Sync, +0x480 IRQ, +0x500 FIQ)
;;;;     and per-core TPIDR_EL3 secure context structs in TZRAM.
;;;;   - Exercises real SMC calls from both EL2 and EL1h using Horizon-style SMC IDs:
;;;;       #x101 get-config (EL2, all 4 cores; reads TPIDR_EL3 secure token)
;;;;       #x102 atomic secure counter inc (EL1h, all 4 cores; LDAXR/STLXR in TZRAM)
;;;;       #x103 secure random/token (EL1h, all 4 cores; returns derived X0..X3)
;;;;       #x106 arm CNTPS secure timer PPI 29 (EL1h, Core 0)
;;;;       #x104 set SCR_EL3.SMD=1 (EL1h, Core 0)
;;;;     Verifies ESR_EL3 (EC=#x17 + exact imm16), ELR_EL3 (pc+4), SPSR_EL3
;;;;     (#x3C9 EL2h / #x3C5 EL1h), and clean ERET return values in X0..X3.
;;;;   - Verifies SCR_EL3.FIQ=1 routes Group 0 CNTPS PPI 29 FIQ to VBAR_EL3+0x500
;;;;     even while PSTATE.F=1 at EL1h, with TPIDR_EL3 intact.
;;;;   - Verifies SCR_EL3.SMD=1 traps SMC as UNDEF (EC=#x00, #x02000000) at both
;;;;     EL1h (VBAR_EL1+0x200) and EL2h (VBAR_EL2+0x200).
;;;;   - Verifies PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2360000, unexp_cnt=0,
;;;;     sys.nx.soc::*soc-unmapped*=0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-el3-smc-monitor-slice236
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-el3-smc-monitor-slice236)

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

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-sync+      #x7C011800)
(defconstant +el3-fiq+       #x7C011B80)
(defconstant +el3-unexp+     #x7C011C80)
(defconstant +sec-ctx-base+  #x7C012000) ; #x100 bytes/core -> TPIDR_EL3
(defconstant +sec-counter+   #x7C012400) ; atomic secure counter in TZRAM
(defconstant +sp3-base+      #x7C013000) ; 4 cores: #x7C013000..#x7C016000

;; DRAM layout (identity-mapped VA=PA across EL2/EL1/EL0)
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el1h+ #x80014800)
(defconstant +el1-sync-el0t+ #x80014900)
(defconstant +el1-unexp+     #x80014B00)
(defconstant +sp1-base+      #x80016800) ; 4 cores: #x80016800..#x80019800
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-sync-el2h+ #x80050800)
(defconstant +el2-sync-el1h+ #x80050900)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800) ; 4 cores: #x80054800..#x80057800
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800) ; 4 cores: #x80211800..#x80214800

;; Control register constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +scr-smd-bit+   #x80)       ; SMD(7)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)

;; Protocol constants & SMC/HVC/SVC IDs
(defconstant +boot-seed+     #xB2360004)
(defconstant +done-mark+     #xD2360000)
(defconstant +sec-tok-base+  #x5EC00000)
(defconstant +smc-cfg-magic+ #xCAFE0236)
(defconstant +smc-rnd-magic+ #xA5A50236)
(defconstant +smc-fn-cfg+    #xC2000001)
(defconstant +smc-fn-inc+    #xC2000002)
(defconstant +smc-fn-rnd+    #xC2000003)
(defconstant +smc-fn-smd+    #xC2000004)
(defconstant +smc-fn-arm+    #xC2000006)
(defconstant +smc-imm-cfg+   #x101)
(defconstant +smc-imm-inc+   #x102)
(defconstant +smc-imm-rnd+   #x103)
(defconstant +smc-imm-smd+   #x104)
(defconstant +smc-imm-blk+   #x105)
(defconstant +smc-imm-arm+   #x106)
(defconstant +hvc-smd-el2+   #x236)
(defconstant +svc-imm-done+  #x7F)

;; Expected ESR values (IL=1 bit 25 set)
(defconstant +esr-undef+     #x02000000) ; EC=0x00, IL=1, ISS=0
(defconstant +esr-smc-101+   #x5E000101) ; EC=0x17, IL=1, imm16=0x101
(defconstant +esr-smc-102+   #x5E000102) ; EC=0x17, IL=1, imm16=0x102
(defconstant +esr-smc-103+   #x5E000103) ; EC=0x17, IL=1, imm16=0x103
(defconstant +esr-smc-104+   #x5E000104) ; EC=0x17, IL=1, imm16=0x104
(defconstant +esr-smc-106+   #x5E000106) ; EC=0x17, IL=1, imm16=0x106
(defconstant +esr-hvc-236+   #x5A000236) ; EC=0x16, IL=1, imm16=0x236
(defconstant +esr-svc-done+  #x5600007F) ; EC=0x15, IL=1, imm16=0x07F

;; Per-core secure context offsets (at +sec-ctx-base+ + core_id * #x100)
(defconstant +ctx-core-id+   #x00)
(defconstant +ctx-smc-cnt+   #x04)
(defconstant +ctx-last-imm+  #x08)
(defconstant +ctx-token+     #x0C)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el0-seen+       #x030) ; 4 words
(defconstant +mb-el0-spsr+       #x040) ; 4 words
(defconstant +mb-done-esr+       #x050) ; 4 words
(defconstant +mb-el2-r0+         #x060) ; 4 words (SM_OK=0)
(defconstant +mb-el2-r1+         #x070) ; 4 words (secure token)
(defconstant +mb-el2-r2+         #x080) ; 4 words (+smc-cfg-magic+)
(defconstant +mb-el2-r3+         #x090) ; 4 words (core_id)
(defconstant +mb-el1-r0+         #x0A0) ; 4 words (SM_OK=0)
(defconstant +mb-el1-r1+         #x0B0) ; 4 words (derived rnd/token)
(defconstant +mb-el1-r2+         #x0C0) ; 4 words (+smc-rnd-magic+)
(defconstant +mb-el1-r3+         #x0D0) ; 4 words (atomic inc seq 1..4)
(defconstant +mb-el2-elr-ok+     #x0E0) ; 4 words (1 if ELR_EL3 == after_smc)
(defconstant +mb-el1-elr-ok+     #x0F0) ; 4 words (1 if ELR_EL3 == after_smc)
(defconstant +mb-el2-spsr3+      #x100) ; 4 words (SPSR_EL3 from EL2h = #x3C9)
(defconstant +mb-el1-spsr3+      #x110) ; 4 words (SPSR_EL3 from EL1h = #x3C5)
(defconstant +mb-esr-smc101+     #x120)
(defconstant +mb-esr-smc102+     #x124)
(defconstant +mb-esr-smc103+     #x128)
(defconstant +mb-esr-smc104+     #x12C)
(defconstant +mb-esr-smc106+     #x130)
(defconstant +mb-smc-phase-done+ #x134) ; 0..4 cores finished normal SMCs
(defconstant +mb-sec-cnt-mirror+ #x138) ; mirror of TZRAM +sec-counter+
(defconstant +mb-el3-fiq-cnt+    #x13C)
(defconstant +mb-el3-fiq-iar+    #x140)
(defconstant +mb-el3-fiq-tpidr+  #x144)
(defconstant +mb-el1-smd-cnt+    #x148)
(defconstant +mb-el1-smd-esr+    #x14C)
(defconstant +mb-el2-smd-cnt+    #x150)
(defconstant +mb-el2-smd-esr+    #x154)
(defconstant +mb-hvc236-cnt+     #x158)
(defconstant +mb-hvc236-esr+     #x15C)
(defconstant +mb-svc-done-cnt+   #x160)
(defconstant +mb-done-flag+      #x164)
(defconstant +mb-unexp-cnt+      #x168)
(defconstant +mb-unexp-esr+      #x16C)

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
(defun a64-hvc (imm16)            (logior #xD4000002 (ash (logand imm16 #xFFFF) 5)))
(defun a64-smc (imm16)            (logior #xD4000003 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-x-x (rd rm)        (logior #xAA0003E0 (ash rm 16) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn im)   (logior #x91000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-x (rd rn rm)       (logior #x8A000000 (ash rm 16) (ash rn 5) rd))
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

;; Stage 2a: 4-Core CCPLEX Secure EL3 Monitor (+tzram+) & VBAR_EL3 (+vbar-el3+)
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
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  ;; Initialize per-core secure context struct and set TPIDR_EL3
  (emit-imm32 22 +sec-ctx-base+)
  (emit (a64-add-x-lsl 22 22 19 8))                     ; + core_id * #x100
  (emit (a64-strw 19 22 +ctx-core-id+))
  (emit-imm32 9 0)
  (emit (a64-strw 9 22 +ctx-smc-cnt+))
  (emit (a64-strw 9 22 +ctx-last-imm+))
  (emit-imm32 9 +sec-tok-base+)
  (emit (a64-orr-x 9 9 19))
  (emit (a64-strw 9 22 +ctx-token+))
  (emit (a64-msr 3 6 13 0 2 22))                        ; TPIDR_EL3 = per-core ctx
  ;; SCR_EL3 = RW | HCE | FIQ | NS (SMD=0)
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))
  ;; Core 0 configures GICv2 (PPI 29 CNTPS = Group 0 FIQ) and releases Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 #xDFFFFFFF)                           ; bit 29 = 0 (Group 0 Secure)
    (emit (a64-strw 9 8 #x080))                         ; GICD_IGROUPR0
    (emit-imm32 9 3)                                    ; EnableGrp0 | EnableGrp1
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR
    (emit-imm32 9 (ash 1 29))                           ; enable PPI 29 (CNTPS)
    (emit (a64-strw 9 8 #x100))                         ; GICD_ISENABLER0
    (emit-imm32 8 +gicc+)
    (emit-imm32 9 #xFF)
    (emit (a64-strw 9 8 #x004))                         ; GICC_PMR
    (emit-imm32 9 #x0B)                                 ; FIQEn(3)|EnableGrp1(1)|EnableGrp0(0)
    (emit (a64-strw 9 8 #x000))                         ; GICC_CTLR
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
  (emit (a64-eret))

  ;; VBAR_EL3 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x480 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-vec-branch +vbar-el3+ #x400 +el3-sync+)
  (emit-vec-branch +vbar-el3+ #x500 +el3-fiq+)

  ;; EL3 unexpected handler
  (emit-unexp-handler +el3-unexp+ 6)

  ;; EL3 Lower-EL AArch64 Sync handler (SMC dispatch)
  ;; Uses X24..X29; leaves X4..X23 untouched; returns X0..X3.
  (emit-at +el3-sync+)
  (emit (a64-mrs 3 6 13 0 2 24))                        ; X24 = TPIDR_EL3 (per-core ctx)
  (emit (a64-mrs 3 6 5 2 0 25))                         ; X25 = ESR_EL3
  (emit-imm32 26 #xFFFF)
  (emit (a64-and-x 26 25 26))                           ; X26 = imm16
  ;; Update per-core secure context (smc_cnt++, last_imm = imm16)
  (emit (a64-ldrw 27 24 +ctx-smc-cnt+))
  (emit (a64-add-w-imm 27 27 1))
  (emit (a64-strw 27 24 +ctx-smc-cnt+))
  (emit (a64-strw 26 24 +ctx-last-imm+))
  (emit-imm32 28 +shared+)

  ;; Dispatch SMC #0x101 (get-config from EL2)
  (emit (a64-cmp-w-imm 26 +smc-imm-cfg+))
  (let ((b-not-101 *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 28 +mb-esr-smc101+))
    ;; Record SPSR_EL3 and ELR_EL3==X4 check per core
    (emit (a64-ldrw 27 24 +ctx-core-id+))
    (emit (a64-add-x-lsl 29 28 27 2))
    (emit (a64-mrs 3 6 4 0 0 25))                       ; SPSR_EL3
    (emit (a64-strw 25 29 +mb-el2-spsr3+))
    (emit (a64-mrs 3 6 4 0 1 25))                       ; ELR_EL3
    (emit (a64-cmp-x 25 4))
    (let ((b-elr-bad *emit-pc*))
      (emit 0)
      (emit-imm32 25 1)
      (emit (a64-strw 25 29 +mb-el2-elr-ok+))
      (let ((lbl-ok *emit-pc*))
        (patch32 b-elr-bad (a64-b-ne (ash (- lbl-ok b-elr-bad) -2)))))
    (emit-imm32 0 0)                                    ; X0 = SM_OK
    (emit (a64-ldrw 1 24 +ctx-token+))                  ; X1 = secure token from TPIDR_EL3
    (emit-imm32 2 +smc-cfg-magic+)                      ; X2 = config magic
    (emit (a64-ldrw 3 24 +ctx-core-id+))                ; X3 = core_id
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-101 (a64-b-ne (ash (- lbl b-not-101) -2)))))

  ;; Dispatch SMC #0x102 (atomic secure counter inc from EL1h)
  (emit (a64-cmp-w-imm 26 +smc-imm-inc+))
  (let ((b-not-102 *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 28 +mb-esr-smc102+))
    (emit-imm32 27 +sec-counter+)
    (emit-atomic-inc 27 3 29)                           ; X3 = new counter value (1..4)
    (emit (a64-strw 3 28 +mb-sec-cnt-mirror+))
    ;; Record SPSR_EL3 and ELR_EL3==X4 check per core
    (emit (a64-ldrw 27 24 +ctx-core-id+))
    (emit (a64-add-x-lsl 29 28 27 2))
    (emit (a64-mrs 3 6 4 0 0 25))
    (emit (a64-strw 25 29 +mb-el1-spsr3+))
    (emit (a64-mrs 3 6 4 0 1 25))
    (emit (a64-cmp-x 25 4))
    (let ((b-elr-bad *emit-pc*))
      (emit 0)
      (emit-imm32 25 1)
      (emit (a64-strw 25 29 +mb-el1-elr-ok+))
      (let ((lbl-ok *emit-pc*))
        (patch32 b-elr-bad (a64-b-ne (ash (- lbl-ok b-elr-bad) -2)))))
    (emit-imm32 0 0)                                    ; X0 = SM_OK
    (emit (a64-ldrw 1 24 +ctx-token+))                  ; X1 = token
    (emit-imm32 2 +smc-cfg-magic+)                      ; X2 = magic
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-102 (a64-b-ne (ash (- lbl b-not-102) -2)))))

  ;; Dispatch SMC #0x103 (secure random/derived token from EL1h)
  (emit (a64-cmp-w-imm 26 +smc-imm-rnd+))
  (let ((b-not-103 *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 28 +mb-esr-smc103+))
    (emit-imm32 0 0)                                    ; X0 = SM_OK
    (emit (a64-ldrw 27 24 +ctx-token+))
    (emit-imm32 2 +smc-rnd-magic+)
    (emit (a64-eor-x 1 27 2))                           ; X1 = token ^ rnd_magic
    (emit (a64-ldrw 3 24 +ctx-core-id+))                ; X3 = core_id
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-103 (a64-b-ne (ash (- lbl b-not-103) -2)))))

  ;; Dispatch SMC #0x106 (arm CNTPS secure timer PPI 29 for FIQ test)
  (emit (a64-cmp-w-imm 26 +smc-imm-arm+))
  (let ((b-not-106 *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 28 +mb-esr-smc106+))
    (emit-imm32 27 10)
    (emit (a64-msr 3 7 14 2 0 27))                      ; CNTPS_TVAL_EL1 = 10
    (emit-imm32 27 1)
    (emit (a64-msr 3 7 14 2 1 27))                      ; CNTPS_CTL_EL1 = ENABLE
    (emit-imm32 0 0)
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-106 (a64-b-ne (ash (- lbl b-not-106) -2)))))

  ;; Dispatch SMC #0x104 (set SCR_EL3.SMD = 1)
  (emit (a64-cmp-w-imm 26 +smc-imm-smd+))
  (let ((b-not-104 *emit-pc*))
    (emit 0)
    (emit (a64-strw 25 28 +mb-esr-smc104+))
    (emit (a64-mrs 3 6 1 1 0 27))                       ; SCR_EL3
    (emit-imm32 29 +scr-smd-bit+)
    (emit (a64-orr-x 27 27 29))                         ; |= SMD(7)
    (emit (a64-msr 3 6 1 1 0 27))
    (emit (a64-isb))
    (emit-imm32 0 0)
    (emit (a64-eret))
    (let ((lbl *emit-pc*))
      (patch32 b-not-104 (a64-b-ne (ash (- lbl b-not-104) -2)))))

  ;; Unknown SMC -> unexpected fault
  (emit-imm32 24 (+ +shared+ +mb-unexp-cnt+))
  (emit-atomic-inc 24 27 29)
  (emit (a64-strw 25 28 +mb-unexp-esr+))
  (emit (a64-eret))

  ;; EL3 Lower-EL AArch64 FIQ handler (SCR_EL3.FIQ=1, Group 0 CNTPS PPI 29)
  (emit-at +el3-fiq+)
  (emit-imm32 25 +gicc+)
  (emit (a64-ldrw 26 25 #x00C))                         ; GICC_IAR (read before clearing level PPI)
  (emit-imm32 24 0)
  (emit (a64-msr 3 7 14 2 1 24))                        ; CNTPS_CTL_EL1 = 0
  (emit (a64-strw 26 25 #x010))                         ; GICC_EOIR
  (emit-imm32 24 (+ +shared+ +mb-el3-fiq-cnt+))
  (emit-atomic-inc 24 27 28)
  (emit-imm32 24 +shared+)
  (emit (a64-strw 26 24 +mb-el3-fiq-iar+))
  (emit (a64-mrs 3 6 13 0 2 27))                        ; TPIDR_EL3
  (emit (a64-strw 27 24 +mb-el3-fiq-tpidr+))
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
  ;; All 4 cores issue SMC #0x101 (get-config) from EL2
  (emit-imm32 0 +smc-fn-cfg+)
  (emit (a64-mov-x-x 1 19))
  (emit (a64-adr 4 8))                                  ; X4 = PC + 8 (after_smc_el2)
  (emit (a64-smc +smc-imm-cfg+))
  ;; after_smc_el2: save X0..X3
  (emit (a64-strw 0 21 +mb-el2-r0+))
  (emit (a64-strw 1 21 +mb-el2-r1+))
  (emit (a64-strw 2 21 +mb-el2-r2+))
  (emit (a64-strw 3 21 +mb-el2-r3+))
  ;; ERET to EL1h
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h (DAIF masked)
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  ;; VBAR_EL2 vectors
  (dolist (off '(#x000 #x080 #x100 #x180 #x280 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-vec-branch +vbar-el2+ #x200 +el2-sync-el2h+)
  (emit-vec-branch +vbar-el2+ #x400 +el2-sync-el1h+)

  (emit-unexp-handler +el2-unexp+ 4)

  ;; EL2h Sync handler: catches SMC #0x105 UNDEF when SCR_EL3.SMD=1
  (emit-at +el2-sync-el2h+)
  (emit (a64-mrs 3 4 5 2 0 25))                         ; ESR_EL2
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-el2-smd-esr+))
  (emit-imm32 24 (+ +shared+ +mb-el2-smd-cnt+))
  (emit-atomic-inc 24 26 27)
  (emit (a64-mrs 3 4 4 0 1 25))                         ; ELR_EL2
  (emit (a64-add-x-imm 25 25 4))                        ; skip trapped SMC
  (emit (a64-msr 3 4 4 0 1 25))
  (emit (a64-eret))

  ;; EL1h -> EL2 Sync handler: catches HVC #0x236, tests blocked SMC at EL2
  (emit-at +el2-sync-el1h+)
  (emit (a64-mrs 3 4 5 2 0 25))                         ; ESR_EL2
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-hvc236-esr+))
  (emit-imm32 24 (+ +shared+ +mb-hvc236-cnt+))
  (emit-atomic-inc 24 26 27)
  ;; Preserve ELR_EL2 and SPSR_EL2 across the self-trapping SMC #0x105
  (emit (a64-mrs 3 4 4 0 1 22))                         ; save ELR_EL2
  (emit (a64-mrs 3 4 4 0 0 23))                         ; save SPSR_EL2
  (emit (a64-smc +smc-imm-blk+))                        ; traps to +el2-sync-el2h+
  (emit (a64-msr 3 4 4 0 1 22))                         ; restore ELR_EL2
  (emit (a64-msr 3 4 4 0 0 23))                         ; restore SPSR_EL2
  (emit (a64-eret)))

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

  ;; All 4 cores call SMC #0x102 (atomic secure counter increment)
  (emit-imm32 0 +smc-fn-inc+)
  (emit (a64-adr 4 8))                                  ; X4 = PC + 8 (after_smc_inc)
  (emit (a64-smc +smc-imm-inc+))
  (emit (a64-strw 0 21 +mb-el1-r0+))
  (emit (a64-strw 3 21 +mb-el1-r3+))                    ; unique seq 1..4

  ;; All 4 cores call SMC #0x103 (secure random/derived token)
  (emit-imm32 0 +smc-fn-rnd+)
  (emit (a64-smc +smc-imm-rnd+))
  (emit (a64-strw 1 21 +mb-el1-r1+))
  (emit (a64-strw 2 21 +mb-el1-r2+))

  ;; Signal normal SMC phase done
  (emit-imm32 8 (+ +shared+ +mb-smc-phase-done+))
  (emit-atomic-inc 8 9 10)
  (emit-wait-eq 20 +mb-smc-phase-done+ 4)

  ;; Core 0 only: CNTPS FIQ test + SCR_EL3.SMD=1 trap tests at EL1h and EL2h
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    ;; 1) Arm CNTPS PPI 29 via EL3 SMC #0x106, wait for VBAR_EL3+0x500 FIQ
    (emit-imm32 0 +smc-fn-arm+)
    (emit (a64-smc +smc-imm-arm+))
    (emit-wait-eq 20 +mb-el3-fiq-cnt+ 1)
    ;; 2) Set SCR_EL3.SMD=1 via EL3 SMC #0x104
    (emit-imm32 0 +smc-fn-smd+)
    (emit (a64-smc +smc-imm-smd+))
    ;; 3) Trapped SMC at EL1h -> VBAR_EL1+0x200 with EC=#x00
    (emit (a64-smc +smc-imm-blk+))
    ;; 4) Trapped SMC at EL2h via HVC #0x236 -> VBAR_EL2+0x200 with EC=#x00
    (emit (a64-hvc +hvc-smd-el2+))
    (let ((lbl *emit-pc*))
      (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))

  ;; ERET to EL0t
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

  (emit-unexp-handler +el1-unexp+ 0)

  ;; EL1h Sync handler: catches SMC #0x105 UNDEF when SCR_EL3.SMD=1
  (emit-at +el1-sync-el1h+)
  (emit (a64-mrs 3 0 5 2 0 25))                         ; ESR_EL1
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-el1-smd-esr+))
  (emit-imm32 24 (+ +shared+ +mb-el1-smd-cnt+))
  (emit-atomic-inc 24 26 27)
  (emit (a64-mrs 3 0 4 0 1 25))                         ; ELR_EL1
  (emit (a64-add-x-imm 25 25 4))                        ; skip trapped SMC
  (emit (a64-msr 3 0 4 0 1 25))
  (emit (a64-eret))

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
    (emit (a64-strw 27 24 #x060))                       ; PMC_SCRATCH4 = #xD2360000
    (emit-imm32 27 1)
    (emit (a64-strw 27 25 +mb-done-flag+))
    (let ((lbl *emit-pc*))
      (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
  (emit (a64-b 0)))

;; Stage 4: 4-Core EL0t (+el0-entry+, X19 already holds core_id from EL1h)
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
  (w32 +sec-counter+ 0)
  ;; Sentinels so EL0t SPSR == 0 is proven written live by SVC #0x7F
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el1)
  (emit-ccplex-el0)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 20000)
  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))
  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t with TPIDR_EL3 contexts"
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
               (r32 (+ +sec-ctx-base+ #x000 +ctx-core-id+))
               (r32 (+ +sec-ctx-base+ #x100 +ctx-core-id+))
               (r32 (+ +sec-ctx-base+ #x200 +ctx-core-id+))
               (r32 (+ +sec-ctx-base+ #x300 +ctx-core-id+))
               (r32 (+ +sec-ctx-base+ #x000 +ctx-smc-cnt+))
               (r32 (+ +sec-ctx-base+ #x100 +ctx-smc-cnt+))
               (r32 (+ +sec-ctx-base+ #x200 +ctx-smc-cnt+))
               (r32 (+ +sec-ctx-base+ #x300 +ctx-smc-cnt+))
               (r32 (+ +sec-ctx-base+ #x000 +ctx-last-imm+))
               (r32 (+ +sec-ctx-base+ #x100 +ctx-last-imm+))
               (r32 (+ +sec-ctx-base+ #x200 +ctx-last-imm+))
               (r32 (+ +sec-ctx-base+ #x300 +ctx-last-imm+)))
         '(12 12 12 12
           8 8 8 8
           4 4 4 4
           1 1 1 1
           0 1 2 3
           5 3 3 3
           #x104 #x103 #x103 #x103))
  (check "EL2 & EL1h SMC dispatch: ESR_EL3, ELR_EL3, SPSR_EL3, X0..X3 returns"
         (list (r32 (+ +shared+ +mb-el2-r0+ 0))
               (r32 (+ +shared+ +mb-el2-r0+ 4))
               (r32 (+ +shared+ +mb-el2-r0+ 8))
               (r32 (+ +shared+ +mb-el2-r0+ 12))
               (r32 (+ +shared+ +mb-el2-r1+ 0))
               (r32 (+ +shared+ +mb-el2-r1+ 4))
               (r32 (+ +shared+ +mb-el2-r1+ 8))
               (r32 (+ +shared+ +mb-el2-r1+ 12))
               (r32 (+ +shared+ +mb-el2-r2+ 0))
               (r32 (+ +shared+ +mb-el2-r2+ 4))
               (r32 (+ +shared+ +mb-el2-r2+ 8))
               (r32 (+ +shared+ +mb-el2-r2+ 12))
               (r32 (+ +shared+ +mb-el2-r3+ 0))
               (r32 (+ +shared+ +mb-el2-r3+ 4))
               (r32 (+ +shared+ +mb-el2-r3+ 8))
               (r32 (+ +shared+ +mb-el2-r3+ 12))
               (r32 (+ +shared+ +mb-el1-r0+ 0))
               (r32 (+ +shared+ +mb-el1-r0+ 4))
               (r32 (+ +shared+ +mb-el1-r0+ 8))
               (r32 (+ +shared+ +mb-el1-r0+ 12))
               (r32 (+ +shared+ +mb-el1-r1+ 0))
               (r32 (+ +shared+ +mb-el1-r1+ 4))
               (r32 (+ +shared+ +mb-el1-r1+ 8))
               (r32 (+ +shared+ +mb-el1-r1+ 12))
               (r32 (+ +shared+ +mb-el1-r2+ 0))
               (r32 (+ +shared+ +mb-el1-r2+ 4))
               (r32 (+ +shared+ +mb-el1-r2+ 8))
               (r32 (+ +shared+ +mb-el1-r2+ 12))
               (r32 (+ +shared+ +mb-el2-elr-ok+ 0))
               (r32 (+ +shared+ +mb-el2-elr-ok+ 4))
               (r32 (+ +shared+ +mb-el2-elr-ok+ 8))
               (r32 (+ +shared+ +mb-el2-elr-ok+ 12))
               (r32 (+ +shared+ +mb-el1-elr-ok+ 0))
               (r32 (+ +shared+ +mb-el1-elr-ok+ 4))
               (r32 (+ +shared+ +mb-el1-elr-ok+ 8))
               (r32 (+ +shared+ +mb-el1-elr-ok+ 12))
               (r32 (+ +shared+ +mb-el2-spsr3+ 0))
               (r32 (+ +shared+ +mb-el2-spsr3+ 4))
               (r32 (+ +shared+ +mb-el2-spsr3+ 8))
               (r32 (+ +shared+ +mb-el2-spsr3+ 12))
               (r32 (+ +shared+ +mb-el1-spsr3+ 0))
               (r32 (+ +shared+ +mb-el1-spsr3+ 4))
               (r32 (+ +shared+ +mb-el1-spsr3+ 8))
               (r32 (+ +shared+ +mb-el1-spsr3+ 12))
               (r32 (+ +shared+ +mb-esr-smc101+))
               (r32 (+ +shared+ +mb-esr-smc102+))
               (r32 (+ +shared+ +mb-esr-smc103+))
               (r32 (+ +shared+ +mb-esr-smc104+))
               (r32 (+ +shared+ +mb-esr-smc106+))
               (r32 +sec-counter+)
               (r32 (+ +shared+ +mb-sec-cnt-mirror+))
               (r32 (+ +shared+ +mb-smc-phase-done+)))
         (list 0 0 0 0
               (+ +sec-tok-base+ 0) (+ +sec-tok-base+ 1)
               (+ +sec-tok-base+ 2) (+ +sec-tok-base+ 3)
               +smc-cfg-magic+ +smc-cfg-magic+ +smc-cfg-magic+ +smc-cfg-magic+
               0 1 2 3
               0 0 0 0
               (logxor (+ +sec-tok-base+ 0) +smc-rnd-magic+)
               (logxor (+ +sec-tok-base+ 1) +smc-rnd-magic+)
               (logxor (+ +sec-tok-base+ 2) +smc-rnd-magic+)
               (logxor (+ +sec-tok-base+ 3) +smc-rnd-magic+)
               +smc-rnd-magic+ +smc-rnd-magic+ +smc-rnd-magic+ +smc-rnd-magic+
               1 1 1 1
               1 1 1 1
               #x3C9 #x3C9 #x3C9 #x3C9
               #x3C5 #x3C5 #x3C5 #x3C5
               +esr-smc-101+ +esr-smc-102+ +esr-smc-103+ +esr-smc-104+ +esr-smc-106+
               4 4 4))
  (check "SCR_EL3.FIQ=1 routed Group 0 CNTPS PPI 29 to VBAR_EL3+0x500"
         (list (r32 (+ +shared+ +mb-el3-fiq-cnt+))
               (r32 (+ +shared+ +mb-el3-fiq-iar+))
               (r32 (+ +shared+ +mb-el3-fiq-tpidr+)))
         (list 1 29 +sec-ctx-base+))
  (check "SCR_EL3.SMD=1 trapped SMC as UNDEF (EC=#x00) at EL1h and EL2h"
         (list (r32 (+ +shared+ +mb-el1-smd-cnt+))
               (r32 (+ +shared+ +mb-el1-smd-esr+))
               (r32 (+ +shared+ +mb-hvc236-cnt+))
               (r32 (+ +shared+ +mb-hvc236-esr+))
               (r32 (+ +shared+ +mb-el2-smd-cnt+))
               (r32 (+ +shared+ +mb-el2-smd-esr+)))
         (list 1 +esr-undef+ 1 +esr-hvc-236+ 1 +esr-undef+))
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
  (format t "nx_coldboot_smp4_el3_smc_monitor_slice236: all passed~%"))

(run-test)
