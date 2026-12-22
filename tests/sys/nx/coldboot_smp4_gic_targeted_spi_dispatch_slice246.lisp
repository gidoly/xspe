;;;; Switch/NX LLE Slice 246:
;;;; Live 4-Core SMP GICv2 Targeted SPI Interrupt Dispatch Across All 4 CCPLEX Cores
;;;; (GICD_ITARGETSR + VBAR_EL1+0x280 Live IRQ Handlers + GICC_IAR/GICC_EOIR).
;;;;
;;;;   Core 0: HOST1X syncpoint threshold SPI 65 (INTID  97) -> ITARGETSR24 (0x01)
;;;;   Core 1: EMC timing/MRR             SPI 78 (INTID 110) -> ITARGETSR27 (0x02)
;;;;   Core 2: SPI3 transfer-ready        SPI 83 (INTID 115) -> ITARGETSR28 (0x04)
;;;;   Core 3: RTC alarm                  SPI  2 (INTID  34) -> ITARGETSR8  (0x08)
;;;;
;;;; Cold-boots all 4 cores BPMP -> EL3 -> EL2 -> EL1h -> EL0t.
;;;; Each core unmasks IRQ (DAIFClr #2) at EL1h, triggers its assigned Tegra X1
;;;; hardware device, spins for its own VBAR_EL1+0x280 IRQ handler to execute:
;;;;   1. read GICC_IAR BEFORE clearing the level-sensitive device source,
;;;;   2. record iar, core_id, and irq_cnt,
;;;;   3. clear the device interrupt source,
;;;;   4. write GICC_EOIR and ERET.
;;;; Verifies exact INTIDs (97, 110, 115, 34), core IDs (0, 1, 2, 3), IRQ counts
;;;; (1, 1, 1, 1), deasserted GICD_ISPENDR bits, PMC_SCRATCH3=4,
;;;; PMC_SCRATCH4=#xD2460000, mb-unexp-cnt=0, and *soc-unmapped*=0.

(defpackage :test-nx-coldboot-smp4-gic-targeted-spi-dispatch-slice246
  (:use :cl :core :lib :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex :sys.nx.bpmp))
(in-package :test-nx-coldboot-smp4-gic-targeted-spi-dispatch-slice246)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (progn (format t "FAIL ~A: got ~S want ~S~%" label got want)
             (error "slice246 check failed"))))

;; Physical MMIO bases (Tegra X1)
(defconstant +all+           #xFFFFFFFF)
(defconstant +iram-code+     #x40010000)
(defconstant +iram-lit+      #x40010800)
(defconstant +host1x+        #x50000000)
(defconstant +gicd+          #x50041000)
(defconstant +gicc+          #x50042000)
(defconstant +car+           #x60006000)
(defconstant +flow+          #x60007000)
(defconstant +sb+            #x6000C200)
(defconstant +spi3+          #x7000D800)
(defconstant +rtc+           #x7000E000)
(defconstant +pmc+           #x7000E400)
(defconstant +pmc-toggle+    #x7000E430)
(defconstant +emc-bcast+     #x7001B000)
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
(defconstant +boot-seed+     #xB2460004)
(defconstant +done-mark+     #xD2460000)
(defconstant +svc-imm-done+  #x7F)
(defconstant +esr-svc-done+  #x5600007F)

;; HOST1X register offsets
(defconstant +h1x-cpu0-stat0+ #x2F80)
(defconstant +h1x-int-en0+    #x3020)
(defconstant +h1x-cpu-incr0+  #x3060)
(defconstant +h1x-syncpt10+   #x30A8)
(defconstant +h1x-thresh10+   #x33A8)
(defconstant +h1x-spt10-bit+  #x0400)

;; GICv2 targeted SPI definitions
(defconstant +intid-host1x+  97)  ; SPI 65 -> bank 3 bit  1 (#x00000002), ITARGETSR24 (#x860)
(defconstant +intid-emc+     110) ; SPI 78 -> bank 3 bit 14 (#x00004000), ITARGETSR27 (#x86C)
(defconstant +intid-spi3+    115) ; SPI 83 -> bank 3 bit 19 (#x00080000), ITARGETSR28 (#x870)
(defconstant +intid-rtc+     34)  ; SPI  2 -> bank 1 bit  2 (#x00000004), ITARGETSR8  (#x820)

(defconstant +itarget-host1x+ #x00000100) ; INTID  97 -> Core 0 (0x01)
(defconstant +itarget-emc+    #x00020000) ; INTID 110 -> Core 1 (0x02)
(defconstant +itarget-spi3+   #x04000000) ; INTID 115 -> Core 2 (0x04)
(defconstant +itarget-rtc+    #x00080000) ; INTID  34 -> Core 3 (0x08)

(defconstant +isenabler1-val+ #x00000004) ; INTID 34
(defconstant +isenabler3-val+ #x00084002) ; INTIDs 97 | 110 | 115

;; Mailbox offsets from +shared+
(defconstant +mb-el3-cur+      #x000) ; 4 words
(defconstant +mb-el2-cur+      #x010) ; 4 words
(defconstant +mb-el1-cur+      #x020) ; 4 words
(defconstant +mb-el0-seen+     #x030) ; 4 words
(defconstant +mb-el0-spsr+     #x040) ; 4 words
(defconstant +mb-done-esr+     #x050) ; 4 words
(defconstant +mb-el1-ready+    #x060)
(defconstant +mb-svc-done-cnt+ #x064)
(defconstant +mb-done-flag+    #x068)
(defconstant +mb-unexp-cnt+    #x06C)
(defconstant +mb-unexp-esr+    #x070)
(defconstant +mb-irq-done-cnt+ #x074)
(defconstant +mb-irq-iar+      #x080) ; 4 words: expected (97 110 115 34)
(defconstant +mb-irq-core+     #x090) ; 4 words: expected (0 1 2 3)
(defconstant +mb-irq-cnt+      #x0A0) ; 4 words: expected (1 1 1 1)
(defconstant +mb-itarget-rd+   #x0B0) ; 4 words: readbacks of ITARGETSR24/27/28/8
(defconstant +mb-gic-clr+      #x0C0) ; 4 words: post-IRQ ISPENDR masked values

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
(defun a64-b-eq (off-words)       (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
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

(defun emit-read-mask-mb (addr mask mb-off)
  (emit-imm32 23 addr)
  (emit (a64-ldrw 9 23 0))
  (emit-imm32 10 mask)
  (emit (a64-and-w 9 9 10))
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

;; Stage 1: BPMP cold-boot program (exact Slice 245 sequence)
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
  ;; Core 0 configures GICv2 (IGROUPR1/3 = Group 1 NS, ITARGETSR, ISENABLER) & wakes Cores 1..3
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-sec *emit-pc*))
    (emit 0)
    (emit-imm32 8 +gicd+)
    (emit-imm32 9 +all+)
    (emit (a64-strw 9 8 #x084))                         ; GICD_IGROUPR1 (INTID 32..63 -> Group 1 NS)
    (emit (a64-strw 9 8 #x08C))                         ; GICD_IGROUPR3 (INTID 96..127 -> Group 1 NS)
    ;; Route the 4 SPIs to distinct CCPLEX cores via GICD_ITARGETSR
    (emit-imm32 9 +itarget-host1x+)
    (emit (a64-strw 9 8 #x860))                         ; ITARGETSR24: INTID  97 (SPI 65) -> Core 0
    (emit-imm32 9 +itarget-emc+)
    (emit (a64-strw 9 8 #x86C))                         ; ITARGETSR27: INTID 110 (SPI 78) -> Core 1
    (emit-imm32 9 +itarget-spi3+)
    (emit (a64-strw 9 8 #x870))                         ; ITARGETSR28: INTID 115 (SPI 83) -> Core 2
    (emit-imm32 9 +itarget-rtc+)
    (emit (a64-strw 9 8 #x820))                         ; ITARGETSR8:  INTID  34 (SPI  2) -> Core 3
    ;; Enable the 4 SPIs in GICD_ISENABLER1/3
    (emit-imm32 9 +isenabler1-val+)
    (emit (a64-strw 9 8 #x104))                         ; GICD_ISENABLER1 (INTID 34)
    (emit-imm32 9 +isenabler3-val+)
    (emit (a64-strw 9 8 #x10C))                         ; GICD_ISENABLER3 (INTIDs 97, 110, 115)
    ;; Enable GICD Group 0 & Group 1 forwarding
    (emit-imm32 9 3)
    (emit (a64-strw 9 8 #x000))                         ; GICD_CTLR
    ;; Enable SYSCTR and wake Cores 1..3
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
  ;; Enable per-core banked GICC interface in EL3 on ALL 4 cores
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR
  (emit-imm32 9 #x0B)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR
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

;; Stage 2d: 4-Core CCPLEX EL1h (+el1-entry+) — Live Targeted SPI Dispatch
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

  ;; Enable per-core banked GICC CPU interface (NS view: EnableGrp1 = bit 0)
  (emit-imm32 8 +gicc+)
  (emit-imm32 9 #xFF)
  (emit (a64-strw 9 8 #x004))                           ; GICC_PMR = 0xFF
  (emit-imm32 9 1)
  (emit (a64-strw 9 8 #x000))                           ; GICC_CTLR = 1 (EnableGrp1)

  ;; 4-core entry barrier before triggering targeted SPIs
  (emit-imm32 24 (+ +shared+ +mb-el1-ready+))
  (emit-atomic-inc 24 25 26)
  (emit-wait-eq 20 +mb-el1-ready+ 4)

  ;; Core 0 records GICD_ITARGETSR readbacks to verify routing configuration
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +gicd+)
    (emit (a64-ldrw 9 23 #x860))
    (emit (a64-strw 9 20 (+ +mb-itarget-rd+ 0)))
    (emit (a64-ldrw 9 23 #x86C))
    (emit (a64-strw 9 20 (+ +mb-itarget-rd+ 4)))
    (emit (a64-ldrw 9 23 #x870))
    (emit (a64-strw 9 20 (+ +mb-itarget-rd+ 8)))
    (emit (a64-ldrw 9 23 #x820))
    (emit (a64-strw 9 20 (+ +mb-itarget-rd+ 12)))
    (let ((lbl *emit-pc*)) (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))

  ;; Unmask IRQ (DAIF.I = 0) at EL1h on every core
  (emit (a64-daifclr-irq))

  ;; Core 0 triggers HOST1X syncpoint threshold SPI 65 (INTID 97 -> Core 0)
  (emit (a64-cmp-w-imm 19 0))
  (let ((b-not0 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +host1x+)
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 +h1x-syncpt10+))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 +h1x-thresh10+))
    (emit-imm32 9 +h1x-spt10-bit+)
    (emit (a64-strw 9 23 +h1x-int-en0+))
    (emit (a64-strw 9 23 +h1x-cpu-incr0+))
    (emit-wait-eq 21 +mb-irq-cnt+ 1)
    (emit-read-mask-mb (+ +gicd+ #x20C) #x00000002 (+ +mb-gic-clr+ 0))
    (let ((lbl *emit-pc*)) (patch32 b-not0 (a64-b-ne (ash (- lbl b-not0) -2)))))

  ;; Core 1 triggers EMC timing/MRR SPI 78 (INTID 110 -> Core 1)
  (emit (a64-cmp-w-imm 19 1))
  (let ((b-not1 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +emc-bcast+)
    (emit-imm32 9 #x10)
    (emit (a64-strw 9 23 #x004))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x028))
    (emit-wait-eq 21 +mb-irq-cnt+ 1)
    (emit-read-mask-mb (+ +gicd+ #x20C) #x00004000 (+ +mb-gic-clr+ 4))
    (let ((lbl *emit-pc*)) (patch32 b-not1 (a64-b-ne (ash (- lbl b-not1) -2)))))

  ;; Core 2 triggers SPI3 transfer-ready SPI 83 (INTID 115 -> Core 2)
  (emit (a64-cmp-w-imm 19 2))
  (let ((b-not2 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +spi3+)
    (emit-imm32 9 0)
    (emit (a64-strw 9 23 #x24))
    (emit-imm32 9 #x10000000)
    (emit (a64-strw 9 23 #x20))
    (emit-imm32 9 #xA5)
    (emit (a64-strw 9 23 #x108))
    (emit-imm32 9 #xC0001807)
    (emit (a64-strw 9 23 #x00))
    (emit-wait-eq 21 +mb-irq-cnt+ 1)
    (emit-read-mask-mb (+ +gicd+ #x20C) #x00080000 (+ +mb-gic-clr+ 8))
    (let ((lbl *emit-pc*)) (patch32 b-not2 (a64-b-ne (ash (- lbl b-not2) -2)))))

  ;; Core 3 triggers RTC alarm SPI 2 (INTID 34 -> Core 3)
  (emit (a64-cmp-w-imm 19 3))
  (let ((b-not3 *emit-pc*))
    (emit 0)
    (emit-imm32 23 +rtc+)
    (emit-imm32 9 #x1000)
    (emit (a64-strw 9 23 #x08))
    (emit-imm32 9 1)
    (emit (a64-strw 9 23 #x28))
    (emit-imm32 9 #x1000)
    (emit (a64-strw 9 23 #x14))
    (emit-wait-eq 21 +mb-irq-cnt+ 1)
    (emit-read-mask-mb (+ +gicd+ #x204) #x00000004 (+ +mb-gic-clr+ 12))
    (let ((lbl *emit-pc*)) (patch32 b-not3 (a64-b-ne (ash (- lbl b-not3) -2)))))

  ;; Re-mask IRQ after handling and wait for all 4 cores
  (emit (a64-daifset-irq))
  (emit (a64-dsb-ish))
  (emit-imm32 24 (+ +shared+ +mb-irq-done-cnt+))
  (emit-atomic-inc 24 25 26)
  (emit-wait-eq 20 +mb-irq-done-cnt+ 4)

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

  ;; Live VBAR_EL1+0x280 IRQ handler (uses X10..X14; preserves X9, X19, X20, X21)
  (emit-at +el1-irq-el1h+)
  ;; 1. Read GICC_IAR FIRST before clearing level-sensitive device interrupt source
  (emit-imm32 10 +gicc+)
  (emit (a64-ldrw 11 10 #x00C))                         ; w11 = GICC_IAR
  ;; 2. Record iar, core_id, and increment irq_cnt
  (emit-imm32 12 +shared+)
  (emit (a64-add-x-lsl 12 12 19 2))
  (emit (a64-strw 11 12 +mb-irq-iar+))
  (emit (a64-strw 19 12 +mb-irq-core+))
  (emit (a64-ldrw 13 12 +mb-irq-cnt+))
  (emit (a64-add-w-imm 13 13 1))
  (emit (a64-strw 13 12 +mb-irq-cnt+))
  ;; 3. Clear this core's assigned Tegra X1 hardware interrupt source
  (emit (a64-cmp-w-imm 19 0))
  (let ((b0 *emit-pc*))
    (emit 0)
    (emit-imm32 13 +host1x+)
    (emit-imm32 14 +h1x-spt10-bit+)
    (emit (a64-strw 14 13 +h1x-cpu0-stat0+))
    (let ((lbl *emit-pc*)) (patch32 b0 (a64-b-ne (ash (- lbl b0) -2)))))
  (emit (a64-cmp-w-imm 19 1))
  (let ((b1 *emit-pc*))
    (emit 0)
    (emit-imm32 13 +emc-bcast+)
    (emit-imm32 14 0)
    (emit (a64-strw 14 13 #x004))
    (let ((lbl *emit-pc*)) (patch32 b1 (a64-b-ne (ash (- lbl b1) -2)))))
  (emit (a64-cmp-w-imm 19 2))
  (let ((b2 *emit-pc*))
    (emit 0)
    (emit-imm32 13 +spi3+)
    (emit-imm32 14 #x40000000)
    (emit (a64-strw 14 13 #x10))
    (let ((lbl *emit-pc*)) (patch32 b2 (a64-b-ne (ash (- lbl b2) -2)))))
  (emit (a64-cmp-w-imm 19 3))
  (let ((b3 *emit-pc*))
    (emit 0)
    (emit-imm32 13 +rtc+)
    (emit-imm32 14 1)
    (emit (a64-strw 14 13 #x2C))
    (let ((lbl *emit-pc*)) (patch32 b3 (a64-b-ne (ash (- lbl b3) -2)))))
  ;; 4. Write GICC_EOIR and ERET
  (emit (a64-dsb-ish))
  (emit (a64-strw 11 10 #x010))                         ; GICC_EOIR = w11
  (emit (a64-eret))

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
    (emit (a64-strw 27 24 #x060))                       ; PMC_SCRATCH4 = #xD2460000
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
    (w32 (+ +shared+ +mb-irq-core+ (* c 4)) #xDEAD)
    (w32 (+ +shared+ +mb-gic-clr+  (* c 4)) #xDEAD))

  (emit-bpmp-program)
  (emit-ccplex-el3)
  (emit-ccplex-el2)
  (emit-ccplex-el0)
  (emit-ccplex-el1)
  (nx-cpu-direct-reset)
  (bpmp-run-frame 160000)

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

  (check "GICD_ITARGETSR routed SPIs 65/78/83/2 (INTIDs 97/110/115/34) to Cores 0/1/2/3"
         (r32-range (+ +shared+ +mb-itarget-rd+) 4)
         (list +itarget-host1x+ +itarget-emc+ +itarget-spi3+ +itarget-rtc+))

  (check "All 4 cores took live VBAR_EL1+0x280 IRQs, acked GICC_IAR, cleared sources, and EOIRed"
         (list (r32-range (+ +shared+ +mb-irq-iar+) 4)
               (r32-range (+ +shared+ +mb-irq-core+) 4)
               (r32-range (+ +shared+ +mb-irq-cnt+) 4)
               (r32-range (+ +shared+ +mb-gic-clr+) 4))
         (list (list +intid-host1x+ +intid-emc+ +intid-spi3+ +intid-rtc+)
               '(0 1 2 3)
               '(1 1 1 1)
               '(0 0 0 0)))

  (check "PMC_SCRATCH3/4 completion marker, zero unexpected faults, and no unmapped SoC"
         (list (r32 (+ +shared+ +mb-done-flag+))
               (r32 (+ +pmc+ #x05C))
               (r32 (+ +pmc+ #x060))
               (r32 (+ +shared+ +mb-unexp-cnt+))
               sys.nx.soc::*soc-unmapped*)
         (list 1 4 +done-mark+ 0 0))

  (format t "nx_coldboot_smp4_gic_targeted_spi_dispatch_slice246: all passed~%"))

(run-test)
