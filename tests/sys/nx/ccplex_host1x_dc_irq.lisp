;;;; ccplex_host1x_dc_irq.lisp - Slice 124: CCPLEX Live Tegra X1 Host1x Syncpoint
;;;;   Threshold IRQ (SPI 65 / INTID 97) + Display Controller A VBlank IRQ
;;;;   (SPI 73 / INTID 105) delivered via GICv2:
;;;;   - Core 0 boots in Secure EL3 at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Configures GICv2 (GICD/GICC) for Host1x syncpoint CPU0 IRQ
;;;;        (SPI 65 -> INTID 97) and DC-A VBlank IRQ (SPI 73 -> INTID 105)
;;;;        targeting Core 0 as Group 1 (GICD_CTLR=3, GICC_PMR=#xFF, GICC_CTLR=3).
;;;;     2. Sets HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501, and ERETs to NS EL1h.
;;;;   - In NS EL1h (+el1-code+ = #x80010000):
;;;;     1. Installs VBAR_EL1 (+vbar-el1+) and SP_EL1 (+sp-el1+), unmasks IRQ.
;;;;     2. Programs Host1x (#x50000000) syncpoint 0 threshold = 3, enables
;;;;        CPU0 threshold IRQ (SYNCPT_THRESH_INT_ENABLE_CPU0_0 #x3020), and
;;;;        increments syncpoint 0 three times (0 -> 1 -> 2 -> 3) via
;;;;        SYNCPT_CPU_INCR_0 (#x3060). Spins on [shared+14] until the live
;;;;        Host1x SPI 65 fires into VBAR_EL1+0x280, which W1Cs #x2F80 and EOIs.
;;;;        Captures final SYNCPT_0 value (3) and post-W1C status (0).
;;;;     3. Enables DC-A (#x54200000) V_BLANK interrupt (INT_ENABLE #x0E4 = #x4)
;;;;        and starts continuous display mode (DISPLAY_COMMAND #x0C8 = #x20).
;;;;        Signals ready ([shared+28] = 1); host calls (soc-advance 17000)
;;;;        (~1 frame > +frame-us+ = 16667 us). Spins on [shared+1C] until live
;;;;        DC-A SPI 73 fires into VBAR_EL1+0x280, which W1Cs INT_STATUS #x0DC
;;;;        and EOIs. Captures post-W1C INT_STATUS (0).
;;;;     4. Writes completion marker (+done-mark+) and halts in WFI.
;;;;   - Zero unexpected EL1 faults, GIC IRQ line deasserted, *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+       #xFFFFFFFF)
(defconstant +host1x+    #x50000000)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +dc+        #x54200000)
(defconstant +car+       #x60006000)
(defconstant +flow+      #x60007000)
(defconstant +sb+        #x6000C000)
(defconstant +pmc+       #x7000E400)
(defconstant +tzram+     #x7C010000)

;; DRAM layout
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-el1+  #x80011000)
(defconstant +irq-stub+  #x80011800)
(defconstant +sp-el1+    #x80018000)
(defconstant +shared+    #x80020000)

;; Host1x register offsets
(defconstant +h1x-cpu0-stat0+ #x2F80)
(defconstant +h1x-int-en0+    #x3020)
(defconstant +h1x-cpu-incr0+  #x3060)
(defconstant +h1x-syncpt0+    #x3080)
(defconstant +h1x-thresh0+    #x3380)

;; DC-A register byte offsets (word * 4)
(defconstant +dc-cmd+         #x00C8) ; 0x32 * 4: DISPLAY_COMMAND (bits 6:5 = 1 C_DISPLAY)
(defconstant +dc-int-status+  #x00DC) ; 0x37 * 4: INT_STATUS (W1C: FRAME_END=2, V_BLANK=4)
(defconstant +dc-int-enable+  #x00E4) ; 0x39 * 4: INT_ENABLE

(defconstant +host1x-intid+   97)     ; SPI 65 -> GIC INTID 32 + 65
(defconstant +dc-intid+       105)    ; SPI 73 -> GIC INTID 32 + 73
(defconstant +done-mark+      #xCAFE1240)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm)
  (declare (type u32 rn imm))
  (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b (imm26)
  (declare (type (signed-byte 32) imm26))
  (logior #x14000000 (logand imm26 #x3FFFFFF)))
(defun a64-bne (imm19)
  (declare (type (signed-byte 32) imm19))
  (logior #x54000001 (ash (logand imm19 #x7FFFF) 5)))
(defun a64-cbz (rt imm19)
  (declare (type u32 rt) (type (signed-byte 32) imm19))
  (logior #x34000000 (ash (logand imm19 #x7FFFF) 5) rt))
(defun a64-msr-vbar-el1 (rt)
  (declare (type u32 rt))
  (logior #xD518C000 rt))
(defun a64-msr-hcr-el2 (rt)
  (declare (type u32 rt))
  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4020 rt))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))

(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)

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
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

(defun emit-irq-stub ()
  ;; Dispatches Host1x (INTID 97) and DC-A VBlank (INTID 105) from VBAR_EL1+0x280
  (let ((br-dc-addr 0)
        (br-unexp-addr 0)
        (br-eoir1-addr 0)
        (br-eoir2-addr 0)
        (dc-label 0)
        (unexp-label 0)
        (eoir-label 0))
    (declare (type u64 br-dc-addr br-unexp-addr br-eoir1-addr br-eoir2-addr
                   dc-label unexp-label eoir-label))
    (emit-at +irq-stub+)
    (emit-imm32 28 +gicc+)
    (emit-imm32 29 +shared+)
    (emit (a64-ldrw 27 28 #x0C))                ; w27 = GICC_IAR
    ;; Check Host1x INTID 97
    (emit (a64-cmpw-imm 27 +host1x-intid+))
    (setq br-dc-addr *emit-pc*)
    (emit 0)                                    ; placeholder B.NE dc_label
    (emit (a64-strw 27 29 #x10))                ; [shared+10] = 97
    (emit (a64-ldrw 26 29 #x14))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 #x14))                ; [shared+14] = host1x irq count
    (emit-imm32 26 +host1x+)
    (emit-imm32 25 1)
    (emit (a64-strw 25 26 +h1x-cpu0-stat0+))    ; W1C SYNCPT_THRESH_CPU0_INT_STATUS_0 bit 0
    (setq br-eoir1-addr *emit-pc*)
    (emit 0)                                    ; placeholder B eoir_label
    ;; Check DC-A INTID 105
    (setq dc-label *emit-pc*)
    (emit (a64-cmpw-imm 27 +dc-intid+))
    (setq br-unexp-addr *emit-pc*)
    (emit 0)                                    ; placeholder B.NE unexp_label
    (emit (a64-strw 27 29 #x18))                ; [shared+18] = 105
    (emit (a64-ldrw 26 29 #x1C))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 #x1C))                ; [shared+1C] = dc irq count
    (emit-imm32 26 +dc+)
    (emit-imm32 25 #x6)
    (emit (a64-strw 25 26 +dc-int-status+))     ; W1C FRAME_END | V_BLANK
    (setq br-eoir2-addr *emit-pc*)
    (emit 0)                                    ; placeholder B eoir_label
    ;; Unexpected INTID
    (setq unexp-label *emit-pc*)
    (emit (a64-ldrw 26 29 #x04))
    (emit (a64-addw-imm 26 26 1))
    (emit (a64-strw 26 29 #x04))
    ;; EOI + ERET
    (setq eoir-label *emit-pc*)
    (emit (a64-strw 27 28 #x10))                ; GICC_EOIR
    (emit +insn-eret+)
    ;; Patch branches
    (w32 br-dc-addr (a64-bne (ash (- dc-label br-dc-addr) -2)))
    (w32 br-unexp-addr (a64-bne (ash (- unexp-label br-unexp-addr) -2)))
    (w32 br-eoir1-addr (a64-b (ash (- eoir-label br-eoir1-addr) -2)))
    (w32 br-eoir2-addr (a64-b (ash (- eoir-label br-eoir2-addr) -2)))))

(defun emit-el1-vectors ()
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 16) do
      (let ((slot (+ +vbar-el1+ (* i #x80))))
        (declare (type u64 slot))
        (emit-at slot)
        (if (= i 5)
            ;; VBAR_EL1 + 0x280: Current EL SPx IRQ -> branch to +irq-stub+
            (emit (a64-b (ash (- +irq-stub+ slot) -2)))
            ;; Unexpected fault/interrupt vector: increment [shared+04] and halt
            (progn
              (emit-imm32 28 +shared+)
              (emit (a64-ldrw 29 28 #x04))
              (emit (a64-addw-imm 29 29 1))
              (emit (a64-strw 29 28 #x04))
              (emit +insn-wfi+))))
      (setq i (+ i 1))))
  (emit-irq-stub))

(defun emit-el3-entry ()
  ;; x20 = +shared+, x21 = +gicd+, x22 = +gicc+
  (emit-at +tzram+)
  (emit-imm32 20 +shared+)
  (emit-imm32 21 +gicd+)
  (emit-imm32 22 +gicc+)

  ;; Configure GICv2 for Host1x SPI 65 (INTID 97) and DC-A SPI 73 (INTID 105)
  ;; Both sit in bank 3 (INTIDs 96..127): bit 1 (97) and bit 9 (105) = #x00000202.
  (emit-mmio-w32 21 #x08C #xFFFFFFFF)  ; GICD_IGROUPR3 = all Group 1
  (emit-mmio-w32 21 #x10C #x00000202)  ; GICD_ISENABLER3 = INTID 97 | INTID 105
  (emit-mmio-w32 21 #x860 #x00000100)  ; GICD_ITARGETSR24 (byte 1 = INTID 97) = CPU 0
  (emit-mmio-w32 21 #x868 #x00000100)  ; GICD_ITARGETSR26 (byte 1 = INTID 105) = CPU 0
  (emit-mmio-w32 21 #x000 #x00000003)  ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 22 #x004 #x000000FF)  ; GICC_PMR = 0xFF
  (emit-mmio-w32 22 #x000 #x00000003)  ; GICC_CTLR = EnableGrp0 | EnableGrp1 (Secure view)

  ;; Set HCR_EL2.RW=1 and drop to NS EL1h at +el1-code+
  (emit-imm32 1 #x80000000)
  (emit (a64-msr-hcr-el2 1))
  (emit-imm32 1 #x501)                 ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 1))
  (emit-imm32 1 #x3C5)                 ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 1))
  (emit-imm32 1 +el1-code+)
  (emit (a64-msr-elr-el3 1))
  (emit +insn-eret+))

(defun emit-el1-code ()
  (emit-at +el1-code+)
  (emit-imm32 1 +vbar-el1+)
  (emit (a64-msr-vbar-el1 1))
  (emit-imm32 1 +sp-el1+)
  (emit (a64-mov-sp 1))
  (emit +insn-daifclr+)

  ;; 1) Host1x syncpoint 0 threshold = 3, enable CPU0 IRQ, increment 3 times (0->1->2->3)
  (emit-imm32 23 +host1x+)
  (emit-mmio-w32 23 +h1x-thresh0+ 3)
  (emit-mmio-w32 23 +h1x-int-en0+ 1)
  (emit-mmio-w32 23 +h1x-cpu-incr0+ 1) ; 0 -> 1
  (emit-mmio-w32 23 +h1x-cpu-incr0+ 1) ; 1 -> 2
  (emit-mmio-w32 23 +h1x-cpu-incr0+ 1) ; 2 -> 3 (triggers SPI 65 / INTID 97)
  ;; Spin until VBAR_EL1+0x280 records Host1x IRQ in [shared+14]
  (emit (a64-ldrw 2 20 #x14))
  (emit (a64-cbz 2 -1))
  ;; Capture final syncpoint 0 value and cleared CPU0 threshold status
  (emit (a64-ldrw 2 23 +h1x-syncpt0+))
  (emit (a64-strw 2 20 #x08))          ; [shared+08] = 3
  (emit (a64-ldrw 2 23 +h1x-cpu0-stat0+))
  (emit (a64-strw 2 20 #x20))          ; [shared+20] = 0

  ;; 2) DC-A enable V_BLANK IRQ and start continuous display mode
  (emit-imm32 24 +dc+)
  (emit-mmio-w32 24 +dc-int-enable+ #x04) ; V_BLANK interrupt enable
  (emit-mmio-w32 24 +dc-cmd+ #x20)        ; C_DISPLAY (mode bits 6:5 = 1)
  ;; Signal host to call (soc-advance 17000) and spin on [shared+1C] (no WFI race!)
  (emit-mmio-w32 20 #x28 1)
  (emit (a64-ldrw 2 20 #x1C))
  (emit (a64-cbz 2 -1))
  ;; Capture cleared DC-A INT_STATUS
  (emit (a64-ldrw 2 24 +dc-int-status+))
  (emit (a64-strw 2 20 #x24))          ; [shared+24] = 0

  ;; 3) Completion marker and halt
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))          ; [shared+00] = +done-mark+
  (emit +insn-wfi+))

(defun test-host1x-dc-irq ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  (emit-el3-entry)
  (emit-el1-vectors)
  (emit-el1-code)

  ;; Power on Core 0 at +tzram+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Run Core 0 through Host1x threshold IRQ until DC-A ready flag [shared+28] == 1
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (= (r32 (+ +shared+ #x28)) 0)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  ;; Advance SoC time by ~1 frame (17000 us > +frame-us+ = 16667 us) to fire DC-A VBlank
  (soc-advance 17000)

  ;; Run Core 0 through DC-A VBlank IRQ handler until completion marker
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (/= (r32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared+) (r32 (+ +shared+ #x04)))
         (list +done-mark+ 0))

  (check "Host1x syncpoint 0 threshold 3 fired SPI 65 (INTID 97) and cleared"
         (list (r32 (+ +shared+ #x08))
               (r32 (+ +shared+ #x10))
               (r32 (+ +shared+ #x14))
               (r32 (+ +shared+ #x20)))
         '(3 97 1 0))

  (check "DC-A VBlank fired SPI 73 (INTID 105) after 1 frame and cleared"
         (list (r32 (+ +shared+ #x18))
               (r32 (+ +shared+ #x1C))
               (r32 (+ +shared+ #x24))
               (gic-irq sys.nx.soc::*gic* 0))
         '(105 1 0 0))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-host1x-dc-irq)
(format t "nx_ccplex_host1x_dc_irq: all passed~%")
