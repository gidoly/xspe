;;;; coldboot_smp4_soc_tsec_emc_kfuse_sysctr_slice243.lisp - Switch/NX LLE Slice 243:
;;;;   Live 4-Core SMP Tegra X1 Security/Boot/Fabric SoC Units probe from CCPLEX EL1h
;;;;   after cold-boot (BPMP -> EL3 -> EL2 -> EL1h -> EL0t):
;;;;   - Pillar 1 (Core 0): TSEC Falcon (#x54500000) & GIC SPI 69 (INTID 101)
;;;;       FALCON_IDLESTATE, MAILBOX0, BOOTVEC, DMATRFCMD IDLE, IRQMSET/IRQMASK,
;;;;       STARTCPU -> HALTED + IRQSTAT -> GICD_ISPENDR[3] bit 5 -> IRQCLR -> cleared.
;;;;   - Pillar 2 (Core 1): EMC Broadcast/Ch0/Ch1 (#x7001B000/#x7001E000/#x7001F000) & GIC SPI 78
;;;;       EMC_STATUS/DIG_DLL_STATUS, MRR MR6 broadcast -> ch0 status bit 20 -> ch1 read/clear,
;;;;       INTMASK + TIMING_CONTROL -> CLKCHANGE_COMPLETE -> GICD_ISPENDR[3] bit 14 -> clear.
;;;;   - Pillar 3 (Core 2): FUSE (#x7000F800), KFUSE (#x7000FC00),
;;;;       SYSCTR0/1 (#x700F0000/#x70100000) & MSELECT (#x50060000)
;;;;       FUSE bypass/write/READ cmd/PRIVATEKEYDISABLE/WRITE_ACCESS_SW sticky lock,
;;;;       KFUSE STATE/ERRCOUNT/KEYADDR auto-increment readback of seeded key words,
;;;;       SYSCTR0 CNTCV0/1 -> SYSCTR1 RO mirror, and MSELECT CONFIG_0/ERROR_STATUS_0.
;;;;   - Pillar 4 (Core 3): SE Keyslot Lock/Sticky/NS Gating (#x70012000)
;;;;       SE_SE_SECURITY/TZRAM_SECURITY/CRYPTO_SECURITY_PERKEY/RSA_SECURITY_PERKEY NS immutability,
;;;;       SE_CRYPTO_KEYTABLE_ACCESS[5] sticky-0 locking (slot 4 R/W vs slot 5 blocked),
;;;;       and SE_RSA_KEYTABLE_ACCESS[1] sticky-0 locking.
;;;;   - Completion:
;;;;       All 4 cores drop to EL0t (core ID passed in X19, never reads
;;;;       MPIDR_EL1 from EL0), return via SVC #0x7F (SPSR_EL1 masked with
;;;;       #x0FFFFFFF), write PMC_SCRATCH3=4, PMC_SCRATCH4=#xD2430000,
;;;;       mb-unexp-cnt=0, sys.nx.soc::*soc-unmapped*=0.
;;;;
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-coldboot-smp4-soc-tsec-emc-kfuse-sysctr-slice243
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-soc-tsec-emc-kfuse-sysctr-slice243)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~a~%" label)
      (progn (format t "FAIL ~a: got ~s want ~s~%" label got want) (fail))))

;; Hardware addresses
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +mselect+       #x50060000)
(defconstant +tsec+          #x54500000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +fuse+          #x7000F800)
(defconstant +kfuse+         #x7000FC00)
(defconstant +se+            #x70012000)
(defconstant +emc-bcast+     #x7001B000)
(defconstant +emc0+          #x7001E000)
(defconstant +emc1+          #x7001F000)
(defconstant +sysctr+        #x700F0000)
(defconstant +sysctr1+       #x70100000)

;; TZRAM Secure EL3 layout
(defconstant +tzram+         #x7C010000)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011C80)
(defconstant +sp3-base+      #x7C013000)

;; DRAM layout
(defconstant +el1-entry+     #x80010000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Control / protocol constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2430004)
(defconstant +done-mark+     #xD2430000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; Falcon TSEC offsets (verified in src/dev/soc/tegra/tsec.lisp)
(defconstant +tsec-irqclr+     #x1004)
(defconstant +tsec-irqstat+    #x1008)
(defconstant +tsec-irqmset+    #x1010)
(defconstant +tsec-irqmask+    #x1018)
(defconstant +tsec-mb0+        #x1040)
(defconstant +tsec-idlestate+  #x104C)
(defconstant +tsec-cpuctl+     #x1100)
(defconstant +tsec-bootvec+    #x1104)
(defconstant +tsec-dmatrfcmd+  #x1118)

;; Shared mailbox offsets (+shared+)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el0-seen+       #x030) ; 4 words
(defconstant +mb-el0-spsr+       #x040) ; 4 words
(defconstant +mb-done-esr+       #x050) ; 4 words
(defconstant +mb-el1-ready+      #x060)
(defconstant +mb-p0-done+        #x064)
(defconstant +mb-p1-done+        #x068)
(defconstant +mb-p2-done+        #x06C)
(defconstant +mb-p3-done+        #x070)
(defconstant +mb-svc-done-cnt+   #x078)
(defconstant +mb-done-flag+      #x07C)
(defconstant +mb-unexp-cnt+      #x080)
(defconstant +mb-unexp-esr+      #x084)

;; Pillar 1: TSEC Falcon + GIC SPI 69 (INTID 101)
(defconstant +mb-tsec-idle+      #x090)
(defconstant +mb-tsec-mb0+       #x094)
(defconstant +mb-tsec-bootvec+   #x098)
(defconstant +mb-tsec-dmacmd+    #x09C)
(defconstant +mb-tsec-irqmask+   #x0A0)
(defconstant +mb-tsec-cpuctl+    #x0A4)
(defconstant +mb-tsec-irqstat-h+ #x0A8)
(defconstant +mb-tsec-gic-hit+   #x0AC)
(defconstant +mb-tsec-irqstat-c+ #x0B0)
(defconstant +mb-tsec-gic-clr+   #x0B4)

;; Pillar 2: EMC Broadcast/Ch0/Ch1 + GIC SPI 78 (INTID 110)
(defconstant +mb-emc-stat0+      #x0C0)
(defconstant +mb-emc-dll+        #x0C4)
(defconstant +mb-emc0-stat-mr+   #x0C8)
(defconstant +mb-emc1-mrr+       #x0CC)
(defconstant +mb-emc1-stat-clr+  #x0D0)
(defconstant +mb-emc-gic-hit+    #x0D4)
(defconstant +mb-emc-gic-clr+    #x0D8)

;; Pillar 3: FUSE + KFUSE + SYSCTR0/1 + MSELECT
(defconstant +mb-fuse-ctrl+      #x0E0)
(defconstant +mb-fuse-opt0+      #x0E4)
(defconstant +mb-fuse-rdata+     #x0E8)
(defconstant +mb-fuse-pk0+       #x0EC)
(defconstant +mb-fuse-wacc+      #x0F0)
(defconstant +mb-fuse-locked+    #x0F4)
(defconstant +mb-kfuse-state+    #x0F8)
(defconstant +mb-kfuse-err+      #x0FC)
(defconstant +mb-kfuse-k0+       #x100)
(defconstant +mb-kfuse-k1+       #x104)
(defconstant +mb-kfuse-kaddr+    #x108)
(defconstant +mb-sysctr0-hi+     #x10C)
(defconstant +mb-sysctr1-lo+     #x110)
(defconstant +mb-sysctr1-hi+     #x114)
(defconstant +mb-msel-cfg+       #x118)
(defconstant +mb-msel-err+       #x11C)

;; Pillar 4: SE keyslot lock / sticky / NS gating
(defconstant +mb-se-sec+         #x130)
(defconstant +mb-se-tzram-sec+   #x134)
(defconstant +mb-se-key-sec+     #x138)
(defconstant +mb-se-rsa-sec+     #x13C)
(defconstant +mb-se-acc5-init+   #x140)
(defconstant +mb-se-acc5-lock+   #x144)
(defconstant +mb-se-acc5-retry+  #x148)
(defconstant +mb-se-slot4-val+   #x14C)
(defconstant +mb-se-slot5-val+   #x150)
(defconstant +mb-se-rsa1-lock+   #x154)
(defconstant +mb-se-rsa1-retry+  #x158)

;; Memory helpers
(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

(defun r32-range (base n)
  (loop for i below n collect (r32 (+ base (* i 4)))))

;; ARM32 (BPMP) helpers
(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defconstant +arm-b-self+ #xEAFFFFFE)

;; AArch64 instruction encoders
(defun a64-nop ()                 #xD503201F)
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-svc (imm16)            (logior #xD4000001 (ash (logand imm16 #xFFFF) 5)))
(defun a64-b (off-words)          (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-b-ne (off-words)       (logior #x54000001 (ash (logand off-words #x7FFFF) 5)))
(defun a64-cbnz-w (rt off-w)      (logior #x35000000 (ash (logand off-w #x7FFFF) 5) rt))
(defun a64-movz (rd imm16 hw)     (logior #xD2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)     (logior #xF2800000 (ash (logand hw 3) 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-mov-sp-x (rn)          (logior #x91000000 (ash rn 5) 31))
(defun a64-add-x-lsl (rd rn rm s) (logior #x8B000000 (ash rm 16) (ash (logand s 63) 10) (ash rn 5) rd))
(defun a64-add-w-imm (rd rn im)   (logior #x11000000 (ash (logand im #xFFF) 10) (ash rn 5) rd))
(defun a64-and-w-3 (rd rn)        (logior #x12000400 (ash rn 5) rd))
(defun a64-and-w (rd rn rm)       (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-cmp-w-imm (rn imm)     (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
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

;; Emitter state & helpers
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

(defun emit-read-mb (addr mb-off)
  (emit-imm32 23 addr)
  (emit (a64-ldrw 9 23 0))
  (emit (a64-strw 9 20 mb-off)))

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
  (emit (a64-mrs 3 esr-op1 5 2 0 25))
  (emit-imm32 24 +shared+)
  (emit (a64-strw 25 24 +mb-unexp-esr+))
  (emit (a64-b 0)))

;; Stage 1: BPMP cold-boot program (exact Slice 241/242 sequence)
(defun emit-bpmp-program ()
  (put-bpmp-lits (list (+ +pmc+ #x050)                  ; 0: PMC_SCRATCH0
                       +boot-seed+                      ; 1: boot seed
                       (+ +flow+ #x40)                  ; 2: FLOW_CTLR_RAM_REPAIR
                       1                                ; 3: 1
                       +pmc-toggle+                     ; 4: PMC_PWRGATE_TOGGLE (+pmc+ #x030)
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

;; Stage 2a: 4-Core CCPLEX EL3 (+tzram+)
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
  (emit-imm32 9 19200000)
  (emit (a64-msr 3 3 14 0 0 9))                         ; CNTFRQ_EL0
  (emit-imm32 9 3)
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
  ;; Core 0 configures GICv2 (IGROUPR3 = Group 1 NS for SPI 69 TSEC & SPI 78 EMC) & wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x08C))                         ; GICD_IGROUPR3 (INTID 96..127 -> Group 1 NS)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR
    (emit-imm32 8 +gicc+)
    (emit-imm32 9 #xFF)
    (emit (a64-strw 9 8 #x004))                         ; GICC_PMR
    (emit-imm32 9 #x0B)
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

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el3+ off +el3-unexp+))
  (emit-unexp-handler +el3-unexp+ 6))

;; Stage 2b: 4-Core CCPLEX EL2 (+el2-entry+)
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
  (emit-imm32 9 #x80000000)
  (emit (a64-msr 3 4 1 1 0 9))                          ; HCR_EL2.RW = 1
  (emit-imm32 9 0)
  (emit (a64-msr 3 4 1 1 2 9))                          ; CPTR_EL2 = 0
  (emit-imm32 9 #x3C5)
  (emit (a64-msr 3 4 4 0 0 9))                          ; SPSR_EL2 = EL1h
  (emit-imm32 9 +el1-entry+)
  (emit (a64-msr 3 4 4 0 1 9))                          ; ELR_EL2 = +el1-entry+
  (emit (a64-isb))
  (emit (a64-eret))

  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x280 #x300 #x380 #x400 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el2+ off +el2-unexp+))
  (emit-unexp-handler +el2-unexp+ 4))

;; Stage 2c: EL0t entry (never reads MPIDR_EL1; core_id arrives in X19)
(defun emit-ccplex-el0 ()
  (emit-at +el0-entry+)
  (emit-imm32 20 +shared+)
  (emit (a64-add-x-lsl 21 20 19 2))
  (emit-imm32 9 1)
  (emit (a64-strw 9 21 +mb-el0-seen+))
  (emit (a64-svc +svc-imm-done+))
  (emit (a64-b 0)))

;; Stage 2d: 4-Core CCPLEX EL1h (+el1-entry+) — Live Tegra X1 Security/Boot/Fabric Probe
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

  ;; Barrier: wait for all 4 cores at EL1h
  (emit-imm32 22 (+ +shared+ +mb-el1-ready+))
  (emit-atomic-inc 22 9 10)
  (emit-wait-eq 20 +mb-el1-ready+ 4)

  ;; Pillar 1: Core 0 probes TSEC Falcon (#x54500000) & GIC SPI 69 (INTID 101)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +tsec+)
    (emit-imm32 24 +gicd+)
    (emit (a64-ldrw 9 23 +tsec-idlestate+))
    (emit (a64-strw 9 20 +mb-tsec-idle+))
    (emit-imm32 9 #x24301040)
    (emit (a64-strw 9 23 +tsec-mb0+))
    (emit (a64-ldrw 9 23 +tsec-mb0+))
    (emit (a64-strw 9 20 +mb-tsec-mb0+))
    (emit-imm32 9 #x00000200)
    (emit (a64-strw 9 23 +tsec-bootvec+))
    (emit (a64-ldrw 9 23 +tsec-bootvec+))
    (emit (a64-strw 9 20 +mb-tsec-bootvec+))
    (emit (a64-ldrw 9 23 +tsec-dmatrfcmd+))
    (emit (a64-strw 9 20 +mb-tsec-dmacmd+))
    (emit-imm32 9 #x10)
    (emit (a64-strw 9 23 +tsec-irqmset+))
    (emit (a64-ldrw 10 23 +tsec-irqmask+))
    (emit (a64-strw 10 20 +mb-tsec-irqmask+))
    (emit-imm32 9 2)                                    ; STARTCPU -> HALTED (bit 4) + IRQSTAT bit 4
    (emit (a64-strw 9 23 +tsec-cpuctl+))
    (emit (a64-ldrw 10 23 +tsec-cpuctl+))
    (emit (a64-strw 10 20 +mb-tsec-cpuctl+))
    (emit (a64-ldrw 10 23 +tsec-irqstat+))
    (emit (a64-strw 10 20 +mb-tsec-irqstat-h+))
    (emit (a64-ldrw 10 24 #x20C))                       ; GICD_ISPENDR[3]
    (emit-imm32 11 #x20)                                ; bit 5 = INTID 101 (SPI 69)
    (emit (a64-and-w 10 10 11))
    (emit (a64-strw 10 20 +mb-tsec-gic-hit+))
    (emit-imm32 9 #x10)
    (emit (a64-strw 9 23 +tsec-irqclr+))
    (emit (a64-ldrw 10 23 +tsec-irqstat+))
    (emit (a64-strw 10 20 +mb-tsec-irqstat-c+))
    (emit (a64-ldrw 10 24 #x20C))                       ; GICD_ISPENDR[3]
    (emit (a64-and-w 10 10 11))
    (emit (a64-strw 10 20 +mb-tsec-gic-clr+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p0-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))

  ;; Pillar 2: Core 1 probes EMC broadcast/ch0/ch1 (#x7001B000/#x7001E000/#x7001F000) & GIC SPI 78
  (emit (a64-cmp-w-imm 19 1))
  (let ((b-not1 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +emc-bcast+)
    (emit-imm32 24 +emc0+)
    (emit-imm32 25 +emc1+)
    (emit-imm32 26 +gicd+)
    (emit (a64-ldrw 9 23 #x2B4))                        ; EMC_STATUS
    (emit (a64-strw 9 20 +mb-emc-stat0+))
    (emit (a64-ldrw 9 23 #x2C4))                        ; EMC_DIG_DLL_STATUS
    (emit (a64-strw 9 20 +mb-emc-dll+))
    (emit-imm32 9 #x00060000)                           ; MR6 broadcast read request
    (emit (a64-strw 9 23 #x0EC))
    (emit (a64-ldrw 9 24 #x2B4))                        ; ch0 STATUS has bit 20 pending
    (emit (a64-strw 9 20 +mb-emc0-stat-mr+))
    (emit (a64-ldrw 9 25 #x0EC))                        ; ch1 MRR returns #x00060005 and clears bit 20
    (emit (a64-strw 9 20 +mb-emc1-mrr+))
    (emit (a64-ldrw 9 25 #x2B4))                        ; ch1 STATUS back to 1
    (emit (a64-strw 9 20 +mb-emc1-stat-clr+))
    (emit-imm32 9 #x10)
    (emit (a64-strw 9 23 #x004))                        ; EMC_INTMASK = CLKCHANGE_COMPLETE
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x028))                        ; EMC_TIMING_CONTROL trigger
    (emit (a64-ldrw 10 26 #x20C))                       ; GICD_ISPENDR[3]
    (emit-imm32 11 #x4000)                              ; bit 14 = INTID 110 (SPI 78)
    (emit (a64-and-w 10 10 11))
    (emit (a64-strw 10 20 +mb-emc-gic-hit+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 #x004))                        ; mask off -> clears SPI 78
    (emit (a64-ldrw 10 26 #x20C))                       ; GICD_ISPENDR[3]
    (emit (a64-and-w 10 10 11))
    (emit (a64-strw 10 20 +mb-emc-gic-clr+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p1-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not1 (a64-b-ne (ash (- lbl b-not1) -2)))))

  ;; Pillar 3: Core 2 probes FUSE, KFUSE, SYSCTR0/1 & MSELECT
  (emit (a64-cmp-w-imm 19 2))
  (let ((b-not2 *emit-pc*))
    (emit 0)
    ;; FUSE (#x7000F800)
    (emit-imm32 23 +fuse+)
    (emit (a64-ldrw 9 23 #x000))                        ; FUSE_FUSECTRL = #x00040000
    (emit (a64-strw 9 20 +mb-fuse-ctrl+))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x024))                        ; FUSE_BYPASS = 1
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 #x004))                        ; FUSE_FUSEADDR = 0
    (emit-imm32 9 #x2430BEEF)
    (emit (a64-strw 9 23 #x100))                        ; cached fuse word 0
    (emit (a64-ldrw 9 23 #x100))
    (emit (a64-strw 9 20 +mb-fuse-opt0+))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x000))                        ; FUSECTRL READ cmd
    (emit (a64-ldrw 9 23 #x008))                        ; FUSERDATA
    (emit (a64-strw 9 20 +mb-fuse-rdata+))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x028))                        ; PRIVATEKEYDISABLE sticky-1
    (emit (a64-ldrw 9 23 #x1A4))                        ; PRIVATE_KEY0 reads #xFFFFFFFF
    (emit (a64-strw 9 20 +mb-fuse-pk0+))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x030))                        ; WRITE_ACCESS_SW sticky-1
    (emit (a64-ldrw 9 23 #x030))                        ; reads #x00010001
    (emit (a64-strw 9 20 +mb-fuse-wacc+))
    (emit-imm32 9 #xBAD0BAD0)
    (emit (a64-strw 9 23 #x100))                        ; blocked while locked
    (emit (a64-ldrw 9 23 #x100))
    (emit (a64-strw 9 20 +mb-fuse-locked+))
    ;; KFUSE (#x7000FC00)
    (emit-imm32 23 +kfuse+)
    (emit (a64-ldrw 9 23 #x080))                        ; KFUSE_STATE = #x00030000
    (emit (a64-strw 9 20 +mb-kfuse-state+))
    (emit (a64-ldrw 9 23 #x084))                        ; KFUSE_ERRCOUNT = 0
    (emit (a64-strw 9 20 +mb-kfuse-err+))
    (emit-imm32 9 #x00010000)                           ; auto-inc | addr 0
    (emit (a64-strw 9 23 #x088))
    (emit (a64-ldrw 9 23 #x08C))                        ; key[0]
    (emit (a64-strw 9 20 +mb-kfuse-k0+))
    (emit (a64-ldrw 9 23 #x08C))                        ; key[1]
    (emit (a64-strw 9 20 +mb-kfuse-k1+))
    (emit (a64-ldrw 9 23 #x088))                        ; KEYADDR now #x00010002
    (emit (a64-strw 9 20 +mb-kfuse-kaddr+))
    ;; SYSCTR0 (#x700F0000) -> SYSCTR1 RO mirror (#x70100000)
    (emit-imm32 23 +sysctr+)
    (emit-imm32 24 +sysctr1+)
    (emit-imm32 9 #x24301000)
    (emit (a64-strw 9 23 #x008))                        ; CNTCV0
    (emit-imm32 9 #x00000024)
    (emit (a64-strw 9 23 #x00C))                        ; CNTCV1
    (emit (a64-ldrw 9 23 #x00C))
    (emit (a64-strw 9 20 +mb-sysctr0-hi+))
    (emit (a64-ldrw 9 24 #x000))                        ; SYSCTR1 LO
    (emit (a64-strw 9 20 +mb-sysctr1-lo+))
    (emit (a64-ldrw 9 24 #x004))                        ; SYSCTR1 HI
    (emit (a64-strw 9 20 +mb-sysctr1-hi+))
    ;; MSELECT (#x50060000)
    (emit-imm32 23 +mselect+)
    (emit-imm32 9 #x24300015)
    (emit (a64-strw 9 23 #x000))
    (emit (a64-ldrw 9 23 #x000))
    (emit (a64-strw 9 20 +mb-msel-cfg+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 #x05C))
    (emit (a64-ldrw 9 23 #x05C))
    (emit (a64-strw 9 20 +mb-msel-err+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p2-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not2 (a64-b-ne (ash (- lbl b-not2) -2)))))

  ;; Pillar 4: Core 3 probes SE keyslot lock / sticky / NS gating (#x70012000)
  (emit (a64-cmp-w-imm 19 3))
  (let ((b-not3 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +se+)
    ;; Secure-only registers are immutable from NS EL1h
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 #x000))
    (emit (a64-ldrw 9 23 #x000))                        ; stays #x10005
    (emit (a64-strw 9 20 +mb-se-sec+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 #x004))
    (emit (a64-ldrw 9 23 #x004))                        ; stays 1
    (emit (a64-strw 9 20 +mb-se-tzram-sec+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 #x280))
    (emit (a64-ldrw 9 23 #x280))                        ; stays #xFFFF
    (emit (a64-strw 9 20 +mb-se-key-sec+))
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 #x40C))
    (emit (a64-ldrw 9 23 #x40C))                        ; stays 3
    (emit (a64-strw 9 20 +mb-se-rsa-sec+))
    ;; AES keyslot 5 sticky-0 locking (0x284 + 5*4 = 0x298)
    (emit (a64-ldrw 9 23 #x298))                        ; initial #x7F
    (emit (a64-strw 9 20 +mb-se-acc5-init+))
    (emit-imm32 9 #x7C)                                 ; clear read+write key bits (0,1)
    (emit (a64-strw 9 23 #x298))
    (emit (a64-ldrw 9 23 #x298))                        ; now #x7C
    (emit (a64-strw 9 20 +mb-se-acc5-lock+))
    (emit-imm32 9 #x7F)                                 ; attempt restore -> ignored
    (emit (a64-strw 9 23 #x298))
    (emit (a64-ldrw 9 23 #x298))                        ; stays #x7C
    (emit (a64-strw 9 20 +mb-se-acc5-retry+))
    ;; Slot 4 remains R/W; Slot 5 is blocked
    (emit-imm32 9 #x40)
    (emit (a64-strw 9 23 #x31C))
    (emit-imm32 9 #x2430CAFE)
    (emit (a64-strw 9 23 #x320))
    (emit (a64-ldrw 9 23 #x320))
    (emit (a64-strw 9 20 +mb-se-slot4-val+))
    (emit-imm32 9 #x50)
    (emit (a64-strw 9 23 #x31C))
    (emit-imm32 9 #xBAD0CAFE)
    (emit (a64-strw 9 23 #x320))
    (emit (a64-ldrw 9 23 #x320))                        ; reads 0 (locked)
    (emit (a64-strw 9 20 +mb-se-slot5-val+))
    ;; RSA keyslot 1 sticky-0 locking (0x414)
    (emit-imm32 9 5)                                    ; clear bit 1 (write lock)
    (emit (a64-strw 9 23 #x414))
    (emit (a64-ldrw 9 23 #x414))                        ; now 5
    (emit (a64-strw 9 20 +mb-se-rsa1-lock+))
    (emit-imm32 9 7)                                    ; attempt restore -> ignored
    (emit (a64-strw 9 23 #x414))
    (emit (a64-ldrw 9 23 #x414))                        ; stays 5
    (emit (a64-strw 9 20 +mb-se-rsa1-retry+))
    (emit (a64-dsb-ish))
    (emit-imm32 9 1)
    (emit (a64-strw 9 20 +mb-p3-done+))
    (let ((lbl *emit-pc*)) (patch32 b-not3 (a64-b-ne (ash (- lbl b-not3) -2)))))

  ;; Wait for all 4 pillars before dropping to EL0t
  (emit-wait-eq 20 +mb-p0-done+ 1)
  (emit-wait-eq 20 +mb-p1-done+ 1)
  (emit-wait-eq 20 +mb-p2-done+ 1)
  (emit-wait-eq 20 +mb-p3-done+ 1)

  ;; Drop to EL0t with core_id in X19 (no MPIDR_EL1 read in EL0)
  (emit-imm32 0 +sp0-base+)
  (emit (a64-add-x-lsl 0 0 19 12))
  (emit (a64-msr 3 0 4 1 0 0))                          ; SP_EL0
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

  ;; Lower-EL AArch64 Sync handler: SVC #0x7F completion barrier
  (emit-at +el1-sync-el0t+)
  (emit (a64-mrs 3 0 5 2 0 27))                         ; X27 = ESR_EL1
  (emit-imm32 25 +shared+)
  (emit (a64-add-x-lsl 26 25 19 2))
  (emit (a64-mrs 3 0 4 0 0 29))                         ; X29 = SPSR_EL1
  (emit (a64-strw 29 26 +mb-el0-spsr+))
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
    (emit (a64-strw 27 24 #x060))                       ; PMC_SCRATCH4 = #xD2430000
    (emit-imm32 27 1)
    (emit (a64-strw 27 25 +mb-done-flag+))
    (let ((lbl *emit-pc*)) (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  ;; Seed two KFUSE key words for live auto-increment readback
  (setf (aref sys.nx.soc::*kfuse-keys* 0) #x2430AA01)
  (setf (aref sys.nx.soc::*kfuse-keys* 1) #x2430BB02)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  ;; Sentinels so 0 values are proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD))
  (w32 (+ +shared+ +mb-tsec-idle+)      #xDEAD)
  (w32 (+ +shared+ +mb-tsec-irqstat-c+) #xDEAD)
  (w32 (+ +shared+ +mb-tsec-gic-clr+)   #xDEAD)
  (w32 (+ +shared+ +mb-emc-gic-clr+)    #xDEAD)
  (w32 (+ +shared+ +mb-kfuse-err+)      #xDEAD)
  (w32 (+ +shared+ +mb-msel-err+)       #xDEAD)
  (w32 (+ +shared+ +mb-se-slot5-val+)   #xDEAD)

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 80000)

  (check "BPMP wrote boot seed, woke CCPLEX Core 0, and halted"
         (list (> *bpmp-insns* 0)
               (> (isa.a64::a64-pc (aref *ccplex* 0)) +tzram+)
               (flow-cop-halted-p)
               (r32 (+ +pmc+ #x050)))
         (list t t 1 +boot-seed+))

  (check "All 4 cores booted EL3 -> EL2 -> EL1h -> EL0t and returned via SVC #0x7F"
         (list (r32-range (+ +shared+ +mb-el3-cur+) 4)
               (r32-range (+ +shared+ +mb-el2-cur+) 4)
               (r32-range (+ +shared+ +mb-el1-cur+) 4)
               (r32-range (+ +shared+ +mb-el0-seen+) 4)
               (mapcar (lambda (s) (logand s #x0FFFFFFF))
                       (r32-range (+ +shared+ +mb-el0-spsr+) 4))
               (r32-range (+ +shared+ +mb-done-esr+) 4))
         (list '(12 12 12 12) '(8 8 8 8) '(4 4 4 4) '(1 1 1 1)
               '(0 0 0 0)
               (list +esr-svc-done+ +esr-svc-done+ +esr-svc-done+ +esr-svc-done+)))

  (check "Pillar 1 (TSEC): Falcon idle/mb0/bootvec/DMA, STARTCPU halt, and GIC SPI 69 IRQ/clear"
         (list (r32 (+ +shared+ +mb-tsec-idle+))
               (r32 (+ +shared+ +mb-tsec-mb0+))
               (r32 (+ +shared+ +mb-tsec-bootvec+))
               (r32 (+ +shared+ +mb-tsec-dmacmd+))
               (r32 (+ +shared+ +mb-tsec-irqmask+))
               (r32 (+ +shared+ +mb-tsec-cpuctl+))
               (r32 (+ +shared+ +mb-tsec-irqstat-h+))
               (r32 (+ +shared+ +mb-tsec-gic-hit+))
               (r32 (+ +shared+ +mb-tsec-irqstat-c+))
               (r32 (+ +shared+ +mb-tsec-gic-clr+)))
         (list 0 #x24301040 #x00000200 2 #x10 #x10 #x10 #x20 0 0))

  (check "Pillar 2 (EMC): status/DLL, MR6 broadcast ch0/ch1, and GIC SPI 78 IRQ/clear"
         (list (r32 (+ +shared+ +mb-emc-stat0+))
               (r32 (+ +shared+ +mb-emc-dll+))
               (r32 (+ +shared+ +mb-emc0-stat-mr+))
               (r32 (+ +shared+ +mb-emc1-mrr+))
               (r32 (+ +shared+ +mb-emc1-stat-clr+))
               (r32 (+ +shared+ +mb-emc-gic-hit+))
               (r32 (+ +shared+ +mb-emc-gic-clr+)))
         (list 1 #x28000 #x00100001 #x00060005 1 #x4000 0))

  (check "Pillar 3 (FUSE/KFUSE/SYSCTR/MSELECT): fuse lock, kfuse auto-inc, sysctr1 mirror, mselect"
         (list (r32 (+ +shared+ +mb-fuse-ctrl+))
               (r32 (+ +shared+ +mb-fuse-opt0+))
               (r32 (+ +shared+ +mb-fuse-rdata+))
               (r32 (+ +shared+ +mb-fuse-pk0+))
               (r32 (+ +shared+ +mb-fuse-wacc+))
               (r32 (+ +shared+ +mb-fuse-locked+))
               (r32 (+ +shared+ +mb-kfuse-state+))
               (r32 (+ +shared+ +mb-kfuse-err+))
               (r32 (+ +shared+ +mb-kfuse-k0+))
               (r32 (+ +shared+ +mb-kfuse-k1+))
               (r32 (+ +shared+ +mb-kfuse-kaddr+))
               (r32 (+ +shared+ +mb-sysctr0-hi+))
               (>= (r32 (+ +shared+ +mb-sysctr1-lo+)) #x24301000)
               (r32 (+ +shared+ +mb-sysctr1-hi+))
               (r32 (+ +shared+ +mb-msel-cfg+))
               (r32 (+ +shared+ +mb-msel-err+)))
         (list #x00040000 #x2430BEEF #x2430BEEF #xFFFFFFFF #x00010001 #x2430BEEF
               #x00030000 0 #x2430AA01 #x2430BB02 #x00010002
               #x24 t #x24 #x24300015 0))

  (check "Pillar 4 (SE): NS immutability and AES/RSA keyslot sticky-0 locking"
         (list (r32 (+ +shared+ +mb-se-sec+))
               (r32 (+ +shared+ +mb-se-tzram-sec+))
               (r32 (+ +shared+ +mb-se-key-sec+))
               (r32 (+ +shared+ +mb-se-rsa-sec+))
               (r32 (+ +shared+ +mb-se-acc5-init+))
               (r32 (+ +shared+ +mb-se-acc5-lock+))
               (r32 (+ +shared+ +mb-se-acc5-retry+))
               (r32 (+ +shared+ +mb-se-slot4-val+))
               (r32 (+ +shared+ +mb-se-slot5-val+))
               (r32 (+ +shared+ +mb-se-rsa1-lock+))
               (r32 (+ +shared+ +mb-se-rsa1-retry+)))
         (list #x10005 1 #xFFFF 3 #x7F #x7C #x7C #x2430CAFE 0 5 5))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_soc_tsec_emc_kfuse_sysctr_slice243: all passed~%"))

(run-test)
