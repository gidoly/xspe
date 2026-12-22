;;;; ccplex_tmr4_9_0_irq.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying remaining T210 hardware timers TMR4 (SPI 42 / INTID 74),
;;;; TMR5..TMR9 (SPI 121..125 / INTIDs 153..157), and TMR0 (SPI 156 / INTID 188,
;;;; LIC bank 4 bit 28, GICD_ISENABLER5 bit 28) one-shot expiry, GIC-400 Group 1
;;;; delivery into VBAR_EL1+0x280, PCR bit 30 W1C clearing, and GICC_EOIR completion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+   #xFFFFFFFF)
(defconstant +car+   #x60006000)
(defconstant +flow+  #x60007000)
(defconstant +sb+    #x6000C000)
(defconstant +lic+   #x60004000)
(defconstant +tmr+   #x60005000)
(defconstant +pmc+   #x7000E400)
(defconstant +gicd+  #x50041000)
(defconstant +gicc+  #x50042000)
(defconstant +tzram+ #x7C010000)

;; DRAM layout (NS EL1h code, VBAR_EL1, SP_EL1, shared state, IRQ log)
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +irq-log+   #x80020100)

;; GIC-400 SPI INTIDs (32 + T210 SPI number; UNVERIFIED live boot)
(defconstant +irq-tmr4+  74)  ; SPI 42,  LIC bank 1 bit 10
(defconstant +irq-tmr5+  153) ; SPI 121, LIC bank 3 bit 25
(defconstant +irq-tmr6+  154) ; SPI 122, LIC bank 3 bit 26
(defconstant +irq-tmr7+  155) ; SPI 123, LIC bank 3 bit 27
(defconstant +irq-tmr8+  156) ; SPI 124, LIC bank 3 bit 28
(defconstant +irq-tmr9+  157) ; SPI 125, LIC bank 3 bit 29
(defconstant +irq-tmr0+  188) ; SPI 156, LIC bank 4 bit 28

(defconstant +done-mark+ #xCAFE0074)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa) (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-strw-idx (rt rn rm)
  ;; STR Wt, [Xn, Xm, LSL #2]
  (logior #xB8207800 (ash rm 16) (ash rn 5) rt))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))
(defun a64-mov-sp (rt)       (logior #x9100001F (ash rt 5)))
(defun a64-and-imm3ff (rd rn) (logior #x12002400 (ash rn 5) rd))
(defun a64-add-imm (rd rn i) (logior #x11000000 (ash (logand i #xFFF) 10) (ash rn 5) rd))
(defun a64-cmp-imm (rn i)    (logior #x7100001F (ash (logand i #xFFF) 10) (ash rn 5)))
(defun a64-bcond (cond off)  (logior #x54000000 (ash (logand off #x7FFFF) 5) (logand cond #xF)))
(defun a64-b (off)           (logior #x14000000 (logand off #x3FFFFFF)))

(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFClr, #2 (unmask IRQ)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun patch-dram (addr insn)
  (dev-dma-write32 addr insn))

(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base off val)
  (emit-imm32 0 base)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 in Secure EL3 BEFORE setting SCR_EL3.NS=1
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; GICD_CTLR = EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x088 #x00000400) ; GICD_IGROUPR2: INTID 74 (TMR4)
  (emit-mmio-w32 +gicd+ #x090 #x3E000000) ; GICD_IGROUPR4: INTID 153..157 (TMR5..9)
  (emit-mmio-w32 +gicd+ #x094 #x10000000) ; GICD_IGROUPR5: INTID 188 (TMR0)
  (emit-mmio-w32 +gicd+ #x108 #x00000400) ; GICD_ISENABLER2: INTID 74
  (emit-mmio-w32 +gicd+ #x110 #x3E000000) ; GICD_ISENABLER4: INTID 153..157
  (emit-mmio-w32 +gicd+ #x114 #x10000000) ; GICD_ISENABLER5: INTID 188
  (emit-mmio-w32 +gicd+ #x848 #x00010000) ; GICD_ITARGETSR18 byte 2 -> INTID 74 (Core 0)
  (emit-mmio-w32 +gicd+ #x898 #x01010100) ; GICD_ITARGETSR38 bytes 1..3 -> INTID 153..155
  (emit-mmio-w32 +gicd+ #x89C #x00000101) ; GICD_ITARGETSR39 bytes 0..1 -> INTID 156..157
  (emit-mmio-w32 +gicd+ #x8BC #x00000001) ; GICD_ITARGETSR47 byte 0 -> INTID 188 (Core 0)
  (emit-mmio-w32 +gicc+ #x004 #x000000FF) ; GICC_PMR = 0xFF
  (emit-mmio-w32 +gicc+ #x000 #x00000003) ; GICC_CTLR = EnableGrp0 | EnableGrp1
  ;; Drop Secure EL3 -> Non-Secure EL1h in DRAM
  (emit-imm32 0 #x80000000)
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)                    ; SCR_EL3.RW | SCR_EL3.NS
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x3C5)                    ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-tmr-w1c-case (intid pcr-off)
  (emit (a64-cmp-imm 1 intid))
  (let ((br-skip *emit-pc*))
    (emit 0)
    (emit-imm32 5 +tmr+)
    (emit-imm32 6 #x40000000)             ; PCR bit 30 W1C (INTR_CLR)
    (emit (a64-strw 6 5 pcr-off))
    (patch-dram br-skip (a64-bcond 1 (ash (- *emit-pc* br-skip) -2)))))

(defun emit-vbar-irq-handler ()
  ;; Current EL SPx IRQ vector at VBAR_EL1 + 0x280 -> branch to handler body at +0x900
  (let ((body (+ +vbar-base+ #x900)))
    (emit-at (+ +vbar-base+ #x280) t)
    (emit (a64-b (ash (- body (+ +vbar-base+ #x280)) -2)))
    (emit-at body t)
    ;; Uses x0..x6 only (main loop keeps state in x20..x24)
    (emit-imm32 4 +gicc+)
    (emit (a64-ldrw 0 4 #x00C))          ; w0 = GICC_IAR
    (emit (a64-and-imm3ff 1 0))          ; w1 = INTID
    (emit-imm32 2 +shared+)
    (emit (a64-ldrw 3 2 #x004))          ; w3 = irq_count
    (emit-imm32 5 +irq-log+)
    (emit (a64-strw-idx 1 5 3))          ; irq_log[irq_count] = INTID
    ;; W1C matching timer PCR bit 30
    (emit-tmr-w1c-case +irq-tmr4+ #x5C)
    (emit-tmr-w1c-case +irq-tmr5+ #x64)
    (emit-tmr-w1c-case +irq-tmr6+ #x6C)
    (emit-tmr-w1c-case +irq-tmr7+ #x74)
    (emit-tmr-w1c-case +irq-tmr8+ #x7C)
    (emit-tmr-w1c-case +irq-tmr9+ #x84)
    (emit-tmr-w1c-case +irq-tmr0+ #x8C)
    ;; Increment irq_count and EOIR
    (emit (a64-add-imm 3 3 1))
    (emit (a64-strw 3 2 #x004))
    (emit (a64-strw 0 4 #x010))          ; GICC_EOIR = IAR
    (emit +insn-eret+)))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 20 +sp-base+)
  (emit (a64-mov-sp 20))
  (emit-imm32 20 +vbar-base+)
  (emit (a64-msr-vbar-el1 20))
  (emit +insn-isb+)

  ;; Snapshot TMR_IRQ reset value
  (emit-imm32 20 +tmr+)
  (emit-imm32 21 +shared+)
  (emit (a64-ldrw 22 20 #x1A0))
  (emit (a64-strw 22 21 #x008))          ; shared[0x08] = initial TMR_IRQ

  ;; Program TMR4..TMR9 and TMR0 as staggered one-shot timers (EN=1, PER=0)
  (emit-imm32 22 (logior #x80000000 10))  (emit (a64-strw 22 20 #x58)) ; TMR4
  (emit-imm32 22 (logior #x80000000 30))  (emit (a64-strw 22 20 #x60)) ; TMR5
  (emit-imm32 22 (logior #x80000000 50))  (emit (a64-strw 22 20 #x68)) ; TMR6
  (emit-imm32 22 (logior #x80000000 70))  (emit (a64-strw 22 20 #x70)) ; TMR7
  (emit-imm32 22 (logior #x80000000 90))  (emit (a64-strw 22 20 #x78)) ; TMR8
  (emit-imm32 22 (logior #x80000000 110)) (emit (a64-strw 22 20 #x80)) ; TMR9
  (emit-imm32 22 (logior #x80000000 130)) (emit (a64-strw 22 20 #x88)) ; TMR0

  ;; Signal host that timers are armed, unmask IRQ, wait for all 7 IRQs
  (emit-imm32 22 1)
  (emit (a64-strw 22 21 #x000))          ; shared[0x00] = 1 (armed)
  (emit +insn-daifclr+)
  (emit +insn-nop+)

  (let ((poll-pc *emit-pc*))
    (emit (a64-ldrw 22 21 #x004))        ; w22 = irq_count
    (emit (a64-cmp-imm 22 7))
    (emit (a64-bcond 1 (ash (- poll-pc *emit-pc*) -2)))) ; b.ne poll

  ;; Snapshot TMR_IRQ after all 7 handlers cleared PCR bit 30
  (emit (a64-ldrw 22 20 #x1A0))
  (emit (a64-strw 22 21 #x00C))          ; shared[0x0C] = final TMR_IRQ

  ;; Exit
  (emit-imm32 22 +done-mark+)
  (emit (a64-strw 22 21 #x000))
  (emit #xD503207F))                      ; WFI

(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 128) (dev-dma-write32 (+ +shared+ (* i 4)) 0))

  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)

  ;; Power on Core 0 and release from reset at TZRAM (Secure EL3)
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((c0 (aref *ccplex* 0))
        (advances 0))
    (dotimes (i 4000)
      (declare (ignore i))
      (let ((st (dev-dma-read32 (+ +shared+ #x00)))
            (cnt (dev-dma-read32 (+ +shared+ #x04))))
        (when (and (= st 1) (< advances 7) (= cnt advances))
          (soc-advance 20)
          (setq advances (+ advances 1)))
        (when (and (= st +done-mark+) (/= (a64-wait c0) 0))
          (return)))
      (ccplex-step)))

  (check "initial TMR_IRQ reset value" (dev-dma-read32 (+ +shared+ #x08)) 0)
  (check "completion marker" (dev-dma-read32 (+ +shared+ #x00)) +done-mark+)
  (check "IRQ count (TMR4..TMR9 + TMR0)" (dev-dma-read32 (+ +shared+ #x04)) 7)
  (check "IRQ 0 was TMR4 SPI 42 (INTID 74)" (dev-dma-read32 (+ +irq-log+ #x00)) +irq-tmr4+)
  (check "IRQ 1 was TMR5 SPI 121 (INTID 153)" (dev-dma-read32 (+ +irq-log+ #x04)) +irq-tmr5+)
  (check "IRQ 2 was TMR6 SPI 122 (INTID 154)" (dev-dma-read32 (+ +irq-log+ #x08)) +irq-tmr6+)
  (check "IRQ 3 was TMR7 SPI 123 (INTID 155)" (dev-dma-read32 (+ +irq-log+ #x0C)) +irq-tmr7+)
  (check "IRQ 4 was TMR8 SPI 124 (INTID 156)" (dev-dma-read32 (+ +irq-log+ #x10)) +irq-tmr8+)
  (check "IRQ 5 was TMR9 SPI 125 (INTID 157)" (dev-dma-read32 (+ +irq-log+ #x14)) +irq-tmr9+)
  (check "IRQ 6 was TMR0 SPI 156 (INTID 188)" (dev-dma-read32 (+ +irq-log+ #x18)) +irq-tmr0+)
  (check "final TMR_IRQ cleared by PCR W1C" (dev-dma-read32 (+ +shared+ #x0C)) 0)
  (check "one-shot PTV EN cleared on TMR4..TMR9 and TMR0"
         (loop for off in '(#x58 #x60 #x68 #x70 #x78 #x80 #x88)
               collect (ldb (byte 1 31) (r32-mmio (+ +tmr+ off))))
         '(0 0 0 0 0 0 0))
  (check "LIC banks 1, 3, and 4 ISR cleared"
         (list (r32-mmio (+ +lic+ #x110))
               (r32-mmio (+ +lic+ #x310))
               (r32-mmio (+ +lic+ #x410)))
         '(0 0 0))
  (check "GICD_ISPENDR2/4/5 cleared"
         (list (logand (r32-mmio (+ +gicd+ #x208)) #x00000400)
               (logand (r32-mmio (+ +gicd+ #x210)) #x3E000000)
               (logand (r32-mmio (+ +gicd+ #x214)) #x10000000))
         '(0 0 0))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_tmr4_9_0_irq: all passed~%"))

(run-test)
