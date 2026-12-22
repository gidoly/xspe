;;;; Switch/NX LLE Slice 248:
;;;; Live 4-Core SMP Banked Generic Timer PPIs (CNTP PPI 30 & CNTV PPI 27)
;;;; + GICv2 Running Priority (GICC_RPR) & Active-State (GICD_ISACTIVER0) Inspection.
;;;;
;;;;   Test 1 (All 4): Arm CNTP_TVAL_EL0 = 16 + core_id*8, CNTP_CTL_EL0 = 1 (prio #x20 NS).
;;;;                   Wait for live VBAR_EL1+0x280 IRQ delivery of PPI 30 on all 4 cores.
;;;;                   Inside handler (after GICC_IAR, before disabling timer & GICC_EOIR):
;;;;                   verify GICC_RPR = #x20, GICD_ISACTIVER0 bit 30 set, CNTP_CTL_EL0 = 5.
;;;;                   After GICC_EOIR: verify GICC_RPR = #xFF and GICD_ISACTIVER0 bit 30 = 0.
;;;;   Test 2 (All 4): Arm CNTV_TVAL_EL0 = 16 + core_id*8, CNTV_CTL_EL0 = 1 (prio #x40 NS).
;;;;                   Wait for live VBAR_EL1+0x280 IRQ delivery of PPI 27 on all 4 cores.
;;;;                   Inside handler: verify GICC_RPR = #x40, GICD_ISACTIVER0 bit 27 set,
;;;;                   CNTV_CTL_EL0 = 5. After GICC_EOIR: verify GICC_RPR = #xFF and bit 27 = 0.
;;;;   Drop all 4 cores to EL0t (no MPIDR_EL1 read in EL0), trap via SVC #0x7F, stamp PMC_SCRATCH3/4.

(defpackage :test-nx-coldboot-smp4-timer-ppi-gic-active-slice248
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-timer-ppi-gic-active-slice248)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice248 check failed"))))

;; Physical MMIO bases (Tegra X1)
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

;; CCPLEX addresses (TZRAM / DRAM)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +el3-unexp+     #x7C011800)
(defconstant +sp3-base+      #x7C016800)
(defconstant +el1-entry+     #x80012000)
(defconstant +vbar-el1+      #x80014000)
(defconstant +el1-sync-el0t+ #x80014B00)
(defconstant +el1-irq-el1h+  #x80014C00)
(defconstant +el1-unexp+     #x80015000)
(defconstant +sp1-base+      #x80016800)
(defconstant +shared+        #x80020000)
(defconstant +vbar-el2+      #x80050000)
(defconstant +el2-unexp+     #x80050B00)
(defconstant +el2-entry+     #x80052000)
(defconstant +sp2-base+      #x80054800)
(defconstant +el0-entry+     #x80201000)
(defconstant +sp0-base+      #x80211800)

;; Boot / completion constants
(defconstant +scr-el3-init+  #x505)      ; RW(10) | HCE(8) | FIQ(2) | NS(0)
(defconstant +rel-sec-mask+  #x200E000E) ; NONCPURESET(29) | CORERESET(17..19) | CPURESET(1..3)
(defconstant +boot-seed+     #xB2480004)
(defconstant +done-mark+     #xD2480000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; GICv2 / Generic Timer constants
(defconstant +ppi-cntp+      30)
(defconstant +ppi-cntv+      27)
(defconstant +bit-cntp+      #x40000000) ; 1 << 30
(defconstant +bit-cntv+      #x08000000) ; 1 << 27
(defconstant +isenabler0+    #x48000000) ; PPI 30 | PPI 27
(defconstant +iprio-r6+      #x40000000) ; ID 27 (CNTV) = #x40 (NS -> internal #xA0)
(defconstant +iprio-r7+      #x00200000) ; ID 30 (CNTP) = #x20 (NS -> internal #x90)
(defconstant +rpr-cntp+      #x20)
(defconstant +rpr-cntv+      #x40)
(defconstant +rpr-idle+      #xFF)

;; Mailbox offsets from +shared+ (all < #x200)
(defconstant +mb-el3-cur+        #x000) ; 4 words
(defconstant +mb-el2-cur+        #x010) ; 4 words
(defconstant +mb-el1-cur+        #x020) ; 4 words
(defconstant +mb-el0-seen+       #x030) ; 4 words
(defconstant +mb-el0-spsr+       #x040) ; 4 words
(defconstant +mb-done-esr+       #x050) ; 4 words
(defconstant +mb-el1-ready+      #x060)
(defconstant +mb-svc-done-cnt+   #x064)
(defconstant +mb-done-flag+      #x068)
(defconstant +mb-unexp-cnt+      #x06C)
(defconstant +mb-unexp-esr+      #x070)
(defconstant +mb-b1+             #x074) ; barrier after CNTP test
(defconstant +mb-b2+             #x078) ; barrier after CNTV test
;; CNTP (PPI 30) per-core results (4 words each)
(defconstant +mb-cntp-iar+       #x080)
(defconstant +mb-cntp-cnt+       #x090)
(defconstant +mb-cntp-ctl+       #x0A0)
(defconstant +mb-cntp-rpr-in+    #x0B0)
(defconstant +mb-cntp-act-in+    #x0C0)
(defconstant +mb-cntp-rpr-after+ #x0D0)
(defconstant +mb-cntp-act-after+ #x0E0)
;; CNTV (PPI 27) per-core results (4 words each)
(defconstant +mb-cntv-iar+       #x0F0)
(defconstant +mb-cntv-cnt+       #x100)
(defconstant +mb-cntv-ctl+       #x110)
(defconstant +mb-cntv-rpr-in+    #x120)
(defconstant +mb-cntv-act-in+    #x130)
(defconstant +mb-cntv-rpr-after+ #x140)
(defconstant +mb-cntv-act-after+ #x150)

;; ARM32 (BPMP) helpers
(defconstant +arm-b-self+ #xEAFFFFFE)
(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa (logand v #xFFFFFFFF) +all+))

(defun r32 (pa)
  (declare (type u32 pa))
  (logand (soc-read32 pa) #xFFFFFFFF))

(defun r32-range (base n)
  (let ((acc nil))
    (dotimes (i n (nreverse acc))
      (push (r32 (+ base (* i 4))) acc))))

(defun arm-ldr (rd rn off)
  (logior #xE5900000 (ash rn 16) (ash rd 12) (logand off #xFFF)))
(defun arm-str (rd rn off)
  (logior #xE5800000 (ash rn 16) (ash rd 12) (logand off #xFFF)))

;; AArch64 helpers
(defun a64-dsb-ish ()             #xD5033B9F)
(defun a64-isb ()                 #xD5033FDF)
(defun a64-eret ()                #xD69F03E0)
(defun a64-daifclr-irq ()         #xD50342FF) ; MSR DAIFClr, #2
(defun a64-daifset-irq ()         #xD50342DF) ; MSR DAIFSet, #2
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

(defvar *emit-pc* 0)
(declaim (type u32 *emit-pc*))

(defun emit-at (addr)
  (declare (type u32 addr))
  (setq *emit-pc* addr))

(defun patch32 (addr insn)
  (declare (type u32 addr insn))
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

(defun emit-barrier (mb-off)
  (emit (a64-dsb-ish))
  (emit-imm32 24 (+ +shared+ mb-off))
  (emit-atomic-inc 24 25 26)
  (emit-wait-eq 20 mb-off 4))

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

;; Stage 1: BPMP cold-boot program (exact Slice 247 sequence)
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
  (emit (a64-msr 3 4 14 1 0 9))                         ; CNTHCTL_EL2 = 3 (EL1PCTEN | EL1PCEN)
  (emit (a64-msr 3 0 14 1 0 9))                         ; CNTKCTL_EL1 = 3 (EL0PCTEN | EL0VCTEN)
  (emit-imm32 9 +scr-el3-init+)
  (emit (a64-msr 3 6 1 1 0 9))                          ; SCR_EL3 = RW | HCE | FIQ | NS
  ;; Core 0 configures shared GICD_CTLR, enables SYSCTR, and wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR (EnableGrp0 | EnableGrp1)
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
  ;; Banked per-core GICD PPI config + GICC interface enable on ALL 4 cores in EL3
  (emit-imm32 8 +gicd+)
  (emit-imm32 9 +all+)
  (emit (a64-strw 9 8 #x080))                           ; GICD_IGROUPR0 (banked: SGIs/PPIs -> Group 1 NS)
  (emit-imm32 9 +isenabler0+)
  (emit (a64-strw 9 8 #x100))                           ; GICD_ISENABLER0 (banked: PPI 30 | PPI 27)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = 0xFF
  (emit-imm32 9 #x0B)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = 0x0B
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

;; Stage 2d: 4-Core CCPLEX EL1h (+el1-entry+)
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
  (emit (a64-isb))

  ;; Enable per-core banked GICC interface (NS view: EnableGrp1 = bit 0)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = 1

  ;; Set distinct per-core banked PPI priorities (NS view) so GICC_RPR is non-zero & distinct
  (emit-imm32 23 +gicd+)
  (emit-imm32 9 +iprio-r6+)
  (emit (a64-strw 9 23 #x418))                          ; GICD_IPRIORITYR6: PPI 27 (CNTV) = #x40
  (emit-imm32 9 +iprio-r7+)
  (emit (a64-strw 9 23 #x41C))                          ; GICD_IPRIORITYR7: PPI 30 (CNTP) = #x20

  ;; 4-core entry barrier
  (emit-barrier +mb-el1-ready+)

  ;; --- Test 1 (All 4 cores in parallel): CNTP (PPI 30) ---
  (emit-imm32 9 16)
  (emit (a64-add-x-lsl 9 9 19 3))                       ; X9 = 16 + core_id * 8
  (emit (a64-msr 3 3 14 2 0 9))                         ; CNTP_TVAL_EL0 = X9
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 14 2 1 9))                         ; CNTP_CTL_EL0 = ENABLE=1, IMASK=0
  (emit (a64-isb))
  (emit (a64-daifclr-irq))
  (emit-wait-eq 21 +mb-cntp-cnt+ 1)
  (emit (a64-daifset-irq))
  ;; Verify post-EOIR GICC_RPR returned to idle (#xFF) and GICD_ISACTIVER0 bit 30 cleared to 0
  (emit-imm32 8 +gicc+)
  (emit (a64-ldrw 9 8 #x014))                           ; GICC_RPR
  (emit (a64-strw 9 21 +mb-cntp-rpr-after+))
  (emit-imm32 23 +gicd+)
  (emit (a64-ldrw 9 23 #x300))                          ; GICD_ISACTIVER0
  (emit-imm32 10 +bit-cntp+)
  (emit (a64-and-w 9 9 10))
  (emit (a64-strw 9 21 +mb-cntp-act-after+))
  (emit-barrier +mb-b1+)

  ;; --- Test 2 (All 4 cores in parallel): CNTV (PPI 27) ---
  (emit-imm32 9 16)
  (emit (a64-add-x-lsl 9 9 19 3))                       ; X9 = 16 + core_id * 8
  (emit (a64-msr 3 3 14 3 0 9))                         ; CNTV_TVAL_EL0 = X9
  (emit-imm32 9 1)
  (emit (a64-msr 3 3 14 3 1 9))                         ; CNTV_CTL_EL0 = ENABLE=1, IMASK=0
  (emit (a64-isb))
  (emit (a64-daifclr-irq))
  (emit-wait-eq 21 +mb-cntv-cnt+ 1)
  (emit (a64-daifset-irq))
  ;; Verify post-EOIR GICC_RPR returned to idle (#xFF) and GICD_ISACTIVER0 bit 27 cleared to 0
  (emit-imm32 8 +gicc+)
  (emit (a64-ldrw 9 8 #x014))                           ; GICC_RPR
  (emit (a64-strw 9 21 +mb-cntv-rpr-after+))
  (emit-imm32 23 +gicd+)
  (emit (a64-ldrw 9 23 #x300))                          ; GICD_ISACTIVER0
  (emit-imm32 10 +bit-cntv+)
  (emit (a64-and-w 9 9 10))
  (emit (a64-strw 9 21 +mb-cntv-act-after+))
  (emit-barrier +mb-b2+)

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
  (dolist (off '(#x000 #x080 #x100 #x180 #x200 #x300 #x380 #x480 #x500 #x580))
    (emit-vec-branch +vbar-el1+ off +el1-unexp+))
  (emit-vec-branch +vbar-el1+ #x280 +el1-irq-el1h+)
  (emit-vec-branch +vbar-el1+ #x400 +el1-sync-el0t+)
  (emit-unexp-handler +el1-unexp+ 0)

  ;; Live VBAR_EL1+0x280 IRQ handler (uses X10..X16; preserves X19, X20, X21, X23, X24)
  (emit-at +el1-irq-el1h+)
  (emit-imm32 10 +gicc+)
  (emit (a64-ldrw 11 10 #x00C))                         ; w11 = GICC_IAR (read FIRST!)
  (emit-imm32 14 #x3FF)
  (emit (a64-and-w 14 11 14))                           ; w14 = INTID
  (emit-imm32 12 +shared+)
  (emit (a64-add-x-lsl 15 12 19 2))                     ; x15 = +shared+ + core*4
  ;; Sample live GICC_RPR & GICD_ISACTIVER0 while active (before EOIR)
  (emit (a64-ldrw 16 10 #x014))                         ; w16 = GICC_RPR
  (emit-imm32 13 +gicd+)
  (emit (a64-ldrw 13 13 #x300))                         ; w13 = GICD_ISACTIVER0

  (let ((b-eoirs nil))
    ;; CNTP: PPI 30
    (emit (a64-cmp-w-imm 14 +ppi-cntp+))
    (let ((b-next *emit-pc*))
      (emit 0)
      (emit (a64-strw 11 15 +mb-cntp-iar+))
      (emit (a64-strw 16 15 +mb-cntp-rpr-in+))
      (emit (a64-strw 13 15 +mb-cntp-act-in+))
      (emit (a64-mrs 3 3 14 2 1 13))                    ; CNTP_CTL_EL0 (expect 5: ENABLE|ISTATUS)
      (emit (a64-strw 13 15 +mb-cntp-ctl+))
      (emit-imm32 13 0)
      (emit (a64-msr 3 3 14 2 1 13))                    ; Disable CNTP_CTL_EL0 = 0
      (emit (a64-ldrw 13 15 +mb-cntp-cnt+))
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 15 +mb-cntp-cnt+))
      (push *emit-pc* b-eoirs)
      (emit 0)
      (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

    ;; CNTV: PPI 27
    (emit (a64-cmp-w-imm 14 +ppi-cntv+))
    (let ((b-next *emit-pc*))
      (emit 0)
      (emit (a64-strw 11 15 +mb-cntv-iar+))
      (emit (a64-strw 16 15 +mb-cntv-rpr-in+))
      (emit (a64-strw 13 15 +mb-cntv-act-in+))
      (emit (a64-mrs 3 3 14 3 1 13))                    ; CNTV_CTL_EL0 (expect 5: ENABLE|ISTATUS)
      (emit (a64-strw 13 15 +mb-cntv-ctl+))
      (emit-imm32 13 0)
      (emit (a64-msr 3 3 14 3 1 13))                    ; Disable CNTV_CTL_EL0 = 0
      (emit (a64-ldrw 13 15 +mb-cntv-cnt+))
      (emit (a64-add-w-imm 13 13 1))
      (emit (a64-strw 13 15 +mb-cntv-cnt+))
      (push *emit-pc* b-eoirs)
      (emit 0)
      (let ((lbl *emit-pc*)) (patch32 b-next (a64-b-ne (ash (- lbl b-next) -2)))))

    ;; Unexpected INTID
    (emit-imm32 13 (+ +shared+ +mb-unexp-cnt+))
    (emit-atomic-inc 13 15 16)
    (emit (a64-strw 11 12 +mb-unexp-esr+))

    ;; Common EOIR + ERET
    (let ((eoir-lbl *emit-pc*))
      (dolist (b b-eoirs)
        (patch32 b (a64-b (ash (- eoir-lbl b) -2))))
      (emit (a64-dsb-ish))
      (emit (a64-strw 11 10 #x010))                     ; GICC_EOIR = w11
      (emit (a64-eret))))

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
    (emit (a64-strw 27 24 #x060))                       ; PMC_SCRATCH4 = #xD2480000
    (emit-imm32 27 1)
    (emit (a64-strw 27 25 +mb-done-flag+))
    (let ((lbl *emit-pc*)) (patch32 b-not4 (a64-b-ne (ash (- lbl b-not4) -2)))))
  (emit (a64-b 0)))

(defun run-test ()
  (soc-reset)
  (setq sys.nx.soc::*soc-unmapped* 0)
  (dotimes (i 128) (w32 (+ +shared+ (* i 4)) 0))
  ;; Sentinels so zero values are proven written live
  (dotimes (c 4)
    (w32 (+ +shared+ +mb-el0-spsr+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-cntp-act-after+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-cntv-act-after+ (* c 4)) #xDEAD))

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 240000)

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

  (check "Per-core CNTP (PPI 30) fired on all 4 cores with ISTATUS=1, RPR=#x20, ISACTIVER0 bit 30"
         (list (r32-range (+ +shared+ +mb-cntp-iar+) 4)
               (r32-range (+ +shared+ +mb-cntp-cnt+) 4)
               (r32-range (+ +shared+ +mb-cntp-ctl+) 4)
               (r32-range (+ +shared+ +mb-cntp-rpr-in+) 4)
               (r32-range (+ +shared+ +mb-cntp-act-in+) 4))
         (list (list +ppi-cntp+ +ppi-cntp+ +ppi-cntp+ +ppi-cntp+)
               '(1 1 1 1)
               '(5 5 5 5)
               (list +rpr-cntp+ +rpr-cntp+ +rpr-cntp+ +rpr-cntp+)
               (list +bit-cntp+ +bit-cntp+ +bit-cntp+ +bit-cntp+)))

  (check "Per-core CNTV (PPI 27) fired on all 4 cores with ISTATUS=1, RPR=#x40, ISACTIVER0 bit 27"
         (list (r32-range (+ +shared+ +mb-cntv-iar+) 4)
               (r32-range (+ +shared+ +mb-cntv-cnt+) 4)
               (r32-range (+ +shared+ +mb-cntv-ctl+) 4)
               (r32-range (+ +shared+ +mb-cntv-rpr-in+) 4)
               (r32-range (+ +shared+ +mb-cntv-act-in+) 4))
         (list (list +ppi-cntv+ +ppi-cntv+ +ppi-cntv+ +ppi-cntv+)
               '(1 1 1 1)
               '(5 5 5 5)
               (list +rpr-cntv+ +rpr-cntv+ +rpr-cntv+ +rpr-cntv+)
               (list +bit-cntv+ +bit-cntv+ +bit-cntv+ +bit-cntv+)))

  (check "GICC_RPR returned to idle (#xFF) and GICD_ISACTIVER0 cleared to 0 after EOIR"
         (list (r32-range (+ +shared+ +mb-cntp-rpr-after+) 4)
               (r32-range (+ +shared+ +mb-cntp-act-after+) 4)
               (r32-range (+ +shared+ +mb-cntv-rpr-after+) 4)
               (r32-range (+ +shared+ +mb-cntv-act-after+) 4))
         (list (list +rpr-idle+ +rpr-idle+ +rpr-idle+ +rpr-idle+)
               '(0 0 0 0)
               (list +rpr-idle+ +rpr-idle+ +rpr-idle+ +rpr-idle+)
               '(0 0 0 0)))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_timer_ppi_gic_active_slice248: all passed~%"))

(run-test)
