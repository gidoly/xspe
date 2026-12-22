;;;; ccplex_apbdma_uart_spi_gpio_irq.lisp - T210 CCPLEX A57 EL1 exercising
;;;; APB-DMA ch 0 transfer + EOC IRQ (SPI 104 / IRQ 136 / LIC bank 3 bit 8),
;;;; UART-A loopback TX/RX FIFO status + RHR IRQ (SPI 36 / IRQ 68),
;;;; SPI1 master PIO transfer + RDY IRQ (SPI 59 / IRQ 91), and
;;;; GPIO bank 0 port A rising-edge IRQ (SPI 32 / IRQ 64 / LIC bank 1 bit 0),
;;;; all dispatched through GIC-400 into a single EL1h IRQ handler via a
;;;; VBAR_EL1+0x280 trampoline with GICC_IAR, device W1C/clear, and GICC_EOIR.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +gicd+ #x50041000)
(defconstant +gicc+ #x50042000)
(defconstant +car+ #x60006000)
(defconstant +flow+ #x60007000)
(defconstant +sb+ #x6000C000)
(defconstant +gpio+ #x6000D000)
(defconstant +apbdma+ #x60020000)
(defconstant +uarta+ #x70006000)
(defconstant +spi1+ #x7000D400)
(defconstant +pmc+ #x7000E400)
(defconstant +tzram+ #x7C010000)
(defconstant +vbar+ #x7C010800)
(defconstant +irq-body+ #x7C011000)
(defconstant +dma-buf+ #x80100000)
(defconstant +scratch+ #x80002000)

(defun r32 (pa) (soc-read32 pa))
(defun w32 (pa v) (soc-write32 pa v +all+))

;; Minimal AArch64 encoders.
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm12)
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-addx-imm (rd rn imm12)
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm12)
  (logior #x71000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) 31))
(defun a64-b (from to)
  (logior #x14000000 (logand (ash (- to from) -2) #x3FFFFFF)))
(defun a64-bne (from to)
  (logior #x54000001 (ash (logand (ash (- to from) -2) #x7FFFF) 5)))

(defvar *emit-pc* 0)

(defun emit-at (pa) (setq *emit-pc* pa))
(defun emit (insn)
  (let ((pc *emit-pc*))
    (w32 pc insn)
    (setq *emit-pc* (+ pc 4))
    pc))
(defun patch-bne (pc target) (w32 pc (a64-bne pc target)))
(defun patch-b (pc target) (w32 pc (a64-b pc target)))

(defun emit-imm32 (rd val)
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-w32 (rn off val)
  (emit-imm32 1 val)
  (emit (a64-strw 1 rn off)))

(defun power-on-parts (parts)
  (dolist (p parts) (w32 (+ +pmc+ #x30) (logior #x100 p))))

(defun release-core0 ()
  (power-on-parts '(0 15 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun step-until-pc (c target limit)
  (let ((steps 0))
    (loop while (and (< steps limit) (/= (a64-pc c) target))
          do (ccplex-step)
             (setq steps (+ steps 1)))
    steps))

(defun emit-irq-dispatcher ()
  ;; 1-insn trampoline at VBAR_EL1+0x280 -> +irq-body+
  (emit-at (+ +vbar+ #x280))
  (emit (a64-b (+ +vbar+ #x280) +irq-body+))
  ;; Full dispatcher at +irq-body+ (no 32-insn slot limit)
  (emit-at +irq-body+)
  (emit-imm32 3 +gicc+)
  (emit (a64-ldrw 1 3 #x0C))      ; w1 = GICC_IAR
  (emit-imm32 5 +scratch+)
  (emit (a64-strw 1 5 #x30))      ; save last IAR
  (emit (a64-ldrw 6 5 #x34))
  (emit (a64-addw-imm 6 6 1))
  (emit (a64-strw 6 5 #x34))      ; irq_count++

  ;; Case 1: APB-DMA ch 0 (GIC IRQ 136)
  (emit (a64-cmpw-imm 1 136))
  (let ((skip1 (emit 0)))
    (emit-imm32 4 +apbdma+)
    (emit-imm32 2 #x40000000)     ; W1C ISE_EOC
    (emit (a64-strw 2 4 #x1004))
    (let ((b1 (emit 0)))
      (patch-bne skip1 *emit-pc*)

      ;; Case 2: UART-A (GIC IRQ 68)
      (emit (a64-cmpw-imm 1 68))
      (let ((skip2 (emit 0)))
        (emit-imm32 4 +uarta+)
        (emit (a64-ldrw 2 4 #x00)) ; read RBR clears RHR IRQ
        (emit (a64-strw 2 5 #x38)) ; save received byte
        (let ((b2 (emit 0)))
          (patch-bne skip2 *emit-pc*)

          ;; Case 3: SPI1 (GIC IRQ 91)
          (emit (a64-cmpw-imm 1 91))
          (let ((skip3 (emit 0)))
            (emit-imm32 4 +spi1+)
            (emit-imm32 2 #x40000000) ; W1C RDY
            (emit (a64-strw 2 4 #x10))
            (let ((b3 (emit 0)))
              (patch-bne skip3 *emit-pc*)

              ;; Case 4: GPIO bank 0 (GIC IRQ 64)
              (emit (a64-cmpw-imm 1 64))
              (let ((skip4 (emit 0)))
                (emit-imm32 4 +gpio+)
                (emit-imm32 2 1)
                (emit (a64-strw 2 4 #x70)) ; INT_CLR pin 0
                (patch-bne skip4 *emit-pc*))

              (let ((eoi-pc *emit-pc*))
                (patch-b b1 eoi-pc)
                (patch-b b2 eoi-pc)
                (patch-b b3 eoi-pc)
                (emit-imm32 3 +gicc+)
                (emit (a64-strw 1 3 #x10)) ; GICC_EOIR = w1
                (emit #xD69F03E0)))))))))  ; eret

(defun emit-spin ()
  (let ((pc *emit-pc*))
    (emit (a64-addx-imm 20 20 1))
    (emit #x17FFFFFF)
    pc))

(defun test-apbdma-uart-spi-gpio-el1-irqs ()
  (soc-reset)
  (ccplex-reset)
  (setq *soc-cpu* 0 *soc-ns* 0)
  (dotimes (i 16) (w32 (+ +scratch+ (* i 4)) 0))
  ;; Source bytes for APB-DMA -> UART-A TX loopback
  (w32 +dma-buf+ #x44332211)
  ;; Enable GIC-400 Distributor, CPU interface, and SPIs:
  ;;   GPIO bank 0: SPI 32 (IRQ 64 -> ISENABLER2 bit 0)
  ;;   UART-A:      SPI 36 (IRQ 68 -> ISENABLER2 bit 4)
  ;;   SPI1:        SPI 59 (IRQ 91 -> ISENABLER2 bit 27)
  ;;   APB-DMA ch0: SPI 104 (IRQ 136 -> ISENABLER4 bit 8)
  (w32 (+ +gicd+ #x000) 1)
  (w32 (+ +gicc+ #x000) 1)
  (w32 (+ +gicc+ #x004) #xF0)
  (w32 (+ +gicd+ #x108) (logior (ash 1 0) (ash 1 4) (ash 1 27)))
  (w32 (+ +gicd+ #x110) (ash 1 8))
  (w32 (+ +gicd+ #x840) (ash 1 0))  ; ITARGETSR[64]  (GPIO bank 0) = CPU 0
  (w32 (+ +gicd+ #x844) (ash 1 0))  ; ITARGETSR[68]  (UART-A)      = CPU 0
  (w32 (+ +gicd+ #x858) (ash 1 24)) ; ITARGETSR[91]  (SPI1)        = CPU 0
  (w32 (+ +gicd+ #x888) (ash 1 0))  ; ITARGETSR[136] (APB-DMA ch0) = CPU 0

  ;; EL3 entry at +tzram+: drop to EL1h with SCR_EL3.RW=1, NS=0
  (emit-at +tzram+)
  (emit-imm32 0 #x400)
  (emit #xD51E1100)           ; msr scr_el3, x0
  (emit-imm32 0 #x345)        ; EL1h, IRQ unmasked
  (emit #xD51E4000)           ; msr spsr_el3, x0
  (emit-imm32 0 (+ +tzram+ #x24))
  (emit #xD51E4020)           ; msr elr_el3, x0
  (emit #xD5033FDF)           ; isb
  (emit #xD69F03E0)           ; eret

  (emit-irq-dispatcher)

  ;; EL1 program at +tzram+ + #x24
  (emit-at (+ +tzram+ #x24))
  (emit-imm32 0 +vbar+)
  (emit #xD518C000)           ; msr vbar_el1, x0
  (emit-imm32 0 #x80008000)
  (emit #x9100001F)           ; mov sp, x0
  (emit-imm32 5 +scratch+)

  ;; Phase 1: UART-A FIFO + DMA + loopback, APB-DMA ch 0 4-byte transfer
  (emit-imm32 0 +uarta+)
  (emit-w32 0 #x0C #x03)      ; LCR 8n1
  (emit-w32 0 #x08 #x09)      ; FCR EN_FIFO | DMA
  (emit-w32 0 #x10 #x10)      ; MCR LOOPBK
  (emit-imm32 0 +apbdma+)
  (emit-w32 0 #x00 #x80000000) ; COMMAND.GEN
  (emit-w32 0 #x20 1)          ; IRQ_MASK_SET ch 0
  (emit-w32 0 #x1010 +dma-buf+) ; CH0_AHB_PTR
  (emit-w32 0 #x1014 #x86000000) ; CH0_AHB_SEQ INTR_ENB=1 (CPU)
  (emit-w32 0 #x1018 +uarta+)  ; CH0_APB_PTR = UART-A THR
  (emit-w32 0 #x101C #x00010000) ; CH0_APB_SEQ byte width, wrap=1
  (emit-w32 0 #x1020 0)        ; CH0_WCOUNT = 0 -> 4 bytes
  (emit-w32 0 #x1000 #xD8280000) ; ENB|IE_EOC|DIR|ONCE|FLOW|REQ_SEL=8
  (let ((spin1 (emit-spin)))

    (release-core0)
    (let ((c (aref *ccplex* 0)))
      ;; Wait for APB-DMA setup to finish
      (step-until-pc c spin1 120)
      (sys.nx.soc::soc-apbdma-run)
      (sys.nx.soc::soc-irqs)
      (check "APB-DMA ch0 moved 4 bytes to UART-A loopback and asserted SPI 104"
             (list (ldb (byte 1 30) (r32 (+ +apbdma+ #x1004)))
                   (r32 (+ +apbdma+ #x1008))
                   (ldb (byte 6 16) (r32 (+ +uarta+ #x2C)))
                   (ldb (byte 1 8) (r32 (+ +gicd+ #x210)))
                   (ldb (byte 1 8) (aref sys.nx.soc::*lic-isr* 3))
                   (gic-irq *gic* 0))
             '(1 4 4 1 1 1))
      ;; Trap into IRQ handler for APB-DMA ch 0 (IRQ 136)
      (ccplex-step)
      (step-until-pc c spin1 64)
      (sys.nx.soc::soc-irqs)
      (check "EL1h IRQ handler acked APB-DMA IAR 136, W1C cleared EOC, and issued EOIR"
             (list (r32 (+ +scratch+ #x30))
                   (r32 (+ +scratch+ #x34))
                   (ldb (byte 1 30) (r32 (+ +apbdma+ #x1004)))
                   (ldb (byte 1 8) (r32 (+ +gicd+ #x210)))
                   (ldb (byte 1 8) (aref sys.nx.soc::*lic-isr* 3))
                   (gic-irq *gic* 0))
             '(136 1 0 0 0 0))

      ;; Phase 2: drain UART-A RX FIFO (4 bytes) + verify LSR + trigger RHR IRQ with #x5A
      (let ((p2-pc (+ spin1 8)))
        (emit-at p2-pc)
        (emit #xD50342DF)           ; msr daifset, #2 (mask IRQ while reading IIR)
        (emit-imm32 0 +uarta+)
        (emit (a64-ldrw 2 0 #x00)) (emit (a64-strw 2 5 #x00)) ; #x11
        (emit (a64-ldrw 2 0 #x00)) (emit (a64-strw 2 5 #x04)) ; #x22
        (emit (a64-ldrw 2 0 #x00)) (emit (a64-strw 2 5 #x08)) ; #x33
        (emit (a64-ldrw 2 0 #x00)) (emit (a64-strw 2 5 #x0C)) ; #x44
        (emit (a64-ldrw 2 0 #x14)) (emit (a64-strw 2 5 #x10)) ; LSR = #x260
        (emit-w32 0 #x04 #x01)     ; IER.IE_RHR = 1
        (emit-w32 0 #x00 #x5A)     ; THR = #x5A -> loopback RHR IRQ
        (emit (a64-ldrw 2 0 #x08)) (emit (a64-strw 2 5 #x14)) ; IIR = #x44
        (let ((spin2 (emit-spin)))
          ;; Redirect core 0 to Phase 2
          (setf (a64-pc c) p2-pc)
          (step-until-pc c spin2 120)
          (sys.nx.soc::soc-irqs)
          (check "UART-A loopback drained 4 bytes, LSR empty, and #x5A asserted SPI 36"
                 (list (r32 (+ +scratch+ #x00))
                       (r32 (+ +scratch+ #x04))
                       (r32 (+ +scratch+ #x08))
                       (r32 (+ +scratch+ #x0C))
                       (r32 (+ +scratch+ #x10))
                       (r32 (+ +scratch+ #x14))
                       (ldb (byte 1 4) (r32 (+ +gicd+ #x208)))
                       (gic-irq *gic* 0))
                 '(#x11 #x22 #x33 #x44 #x260 #x44 1 1))
          (let ((p2-irq (+ spin2 8)))
            (emit-at p2-irq)
            (emit #xD50342FF)       ; msr daifclr, #2 (unmask IRQ)
            (let ((spin2-done (emit-spin)))
              (setf (a64-pc c) p2-irq)
              (ccplex-step)         ; execute msr daifclr, #2
              (ccplex-step)         ; take IRQ 68
              (step-until-pc c spin2-done 64)
              (sys.nx.soc::soc-irqs)
              (check "EL1h IRQ handler acked UART-A IAR 68, read #x5A, and cleared SPI 36"
                     (list (r32 (+ +scratch+ #x30))
                           (r32 (+ +scratch+ #x34))
                           (r32 (+ +scratch+ #x38))
                           (ldb (byte 1 4) (r32 (+ +gicd+ #x208)))
                           (gic-irq *gic* 0))
                     '(68 2 #x5A 0 0))

              ;; Phase 3: SPI1 master PIO transfer (2x 8-bit packets) + RDY IRQ (SPI 59 / IRQ 91)
              (let ((p3-pc (+ spin2-done 8)))
                (emit-at p3-pc)
                (emit #xD50342DF)       ; msr daifset, #2 (mask IRQ while reading status)
                (emit-imm32 0 +spi1+)
                (emit-w32 0 #x18C 0)          ; INTR_MASK = 0 (unmask all)
                (emit-w32 0 #x20 #x30000000)  ; DMA_CTL IE_RX | IE_TX
                (emit-w32 0 #x24 1)           ; DMA_BLK_SIZE = 1 (2 packets)
                (emit-w32 0 #x108 #xAB)       ; TX_FIFO packet 0
                (emit-w32 0 #x108 #xCD)       ; TX_FIFO packet 1
                (emit-w32 0 #x00 #xC0001807)  ; COMMAND: PIO|M/S|RX|TX|BIT_LEN=7
                (emit (a64-ldrw 2 0 #x10)) (emit (a64-strw 2 5 #x18)) ; TRANSFER_STATUS
                (emit (a64-ldrw 2 0 #x14)) (emit (a64-strw 2 5 #x1C)) ; FIFO_STATUS
                (let ((spin3 (emit-spin)))
                  (setf (a64-pc c) p3-pc)
                  (step-until-pc c spin3 120)
                  (sys.nx.soc::soc-irqs)
                  (check "SPI1 PIO transfer moved 2 packets and asserted RDY / SPI 59"
                         (list (ldb (byte 1 30) (r32 (+ +scratch+ #x18)))
                               (ldb (byte 16 0) (r32 (+ +scratch+ #x18)))
                               (ldb (byte 7 23) (r32 (+ +scratch+ #x1C)))
                               (ldb (byte 1 2) (r32 (+ +scratch+ #x1C)))
                               (ldb (byte 1 27) (r32 (+ +gicd+ #x208)))
                               (gic-irq *gic* 0))
                         '(1 2 2 1 1 1))
                  (let ((p3-irq (+ spin3 8)))
                    (emit-at p3-irq)
                    (emit #xD50342FF)   ; msr daifclr, #2 (unmask IRQ)
                    (let ((spin3-done (emit-spin)))
                      (setf (a64-pc c) p3-irq)
                      (ccplex-step)     ; execute msr daifclr, #2
                      (ccplex-step)     ; take IRQ 91
                      (step-until-pc c spin3-done 64)
                      (sys.nx.soc::soc-irqs)
                      (check "EL1h IRQ handler acked SPI1 IAR 91, W1C cleared RDY, and cleared SPI 59"
                             (list (r32 (+ +scratch+ #x30))
                                   (r32 (+ +scratch+ #x34))
                                   (ldb (byte 1 30) (r32 (+ +spi1+ #x10)))
                                   (ldb (byte 1 27) (r32 (+ +gicd+ #x208)))
                                   (gic-irq *gic* 0))
                             '(91 3 0 0 0))

                      ;; Phase 4: GPIO bank 0 port A rising-edge IRQ (SPI 32 / IRQ 64 / LIC bank 1 bit 0)
                      (let ((p4-pc (+ spin3-done 8)))
                        (emit-at p4-pc)
                        (emit-imm32 0 +gpio+)
                        (emit-w32 0 #x00 1)      ; CNF pin 0 = GPIO
                        (emit-w32 0 #x10 0)      ; OE pin 0 = input
                        (emit-w32 0 #x60 #x101)  ; INT_LVL rising edge on pin 0
                        (emit-w32 0 #x50 1)      ; INT_ENB pin 0
                        (let ((spin4 (emit-spin)))
                          (setf (a64-pc c) p4-pc)
                          (step-until-pc c spin4 120)
                          (dev.soc.tegra:tgpio-drive sys.nx.soc::*gpio* 0 1 1)
                          (sys.nx.soc::soc-irqs)
                          (check "GPIO port A pin 0 rising edge latched INT_STA and asserted SPI 32"
                                 (list (logand (r32 (+ +gpio+ #x30)) 1)
                                       (logand (r32 (+ +gpio+ #x40)) 1)
                                       (ldb (byte 1 0) (r32 (+ +gicd+ #x208)))
                                       (ldb (byte 1 0) (aref sys.nx.soc::*lic-isr* 1))
                                       (gic-irq *gic* 0))
                                 '(1 1 1 1 1))
                          (ccplex-step)
                          (step-until-pc c spin4 64)
                          (sys.nx.soc::soc-irqs)
                          (check "EL1h IRQ handler acked GPIO IAR 64, cleared INT_CLR, and cleared SPI 32"
                                 (list (r32 (+ +scratch+ #x30))
                                       (r32 (+ +scratch+ #x34))
                                       (logand (r32 (+ +gpio+ #x40)) 1)
                                       (ldb (byte 1 0) (r32 (+ +gicd+ #x208)))
                                       (ldb (byte 1 0) (aref sys.nx.soc::*lic-isr* 1))
                                       (gic-irq *gic* 0))
                                 '(64 4 0 0 0 0)))))))))))))))

(test-apbdma-uart-spi-gpio-el1-irqs)
(check "no unmapped SoC accesses" *soc-unmapped* 0)
(format t "nx_ccplex_apbdma_uart_spi_gpio_irq: all passed~%")
