;;;; i2c_gpio.lisp - tests for T210 GPIO (6000_D000h), I2C5 (7000_D000h, MAX77620),
;;;; UART-A (7000_6000h), and SPI1 (7000_D400h) MMIO and IRQ propagation to GIC + LIC
;;;; (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +gpio+ #x6000D000)
(defconstant +i2c5+ #x7000D000)
(defconstant +uarta+ #x70006000)
(defconstant +spi1+ #x7000D400)
(defconstant +gicd-ctlr+ #x50041000)
(defconstant +gicd-isenabler2+ #x50041108)
(defconstant +gicd-ispendr2+ #x50041208)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun i2c5-pkt-write (addr data-list &key rep-start)
  (let ((n (length data-list))
        (hdr (logior (ash addr 1) (if rep-start #x10000 0))))
    (w32 (+ +i2c5+ #x50) 4)
    (w32 (+ +i2c5+ #x50) (- n 1))
    (w32 (+ +i2c5+ #x50) hdr)
    (loop while data-list do
      (let ((w 0))
        (dotimes (k 4)
          (when data-list
            (setq w (logior w (ash (car data-list) (* 8 k))))
            (setq data-list (cdr data-list))))
        (w32 (+ +i2c5+ #x50) w)))))

(defun i2c5-pkt-read-byte (addr reg)
  (i2c5-pkt-write addr (list reg) :rep-start t)
  (w32 (+ +i2c5+ #x50) 4)
  (w32 (+ +i2c5+ #x50) 0)
  (w32 (+ +i2c5+ #x50) (logior (ash addr 1) #x80000))
  (logand (r32 (+ +i2c5+ #x54)) #xFF))

(defun test-gpio ()
  ;; Bank 0 port 0 pin 0: GPIO mode (CNF), input (OE=0), rising-edge high (INT_LVL=#x0101), enable IRQ (INT_ENB=1)
  (w32 (+ +gpio+ #x00) 1)
  (w32 (+ +gpio+ #x10) 0)
  (w32 (+ +gpio+ #x60) #x0101)
  (w32 (+ +gpio+ #x50) 1)
  ;; Drive pin 0 high via board helper
  (tgpio-drive *gpio* 0 1 1)
  (soc-irqs)
  (check "GPIO rising edge sets INT_STA, GIC SPI 32, and LIC bank 1 bit 0"
         (list (logand (r32 (+ +gpio+ #x40)) 1)
               (logbitp 0 (r32 +gicd-ispendr2+))
               (logbitp 0 (aref *lic-isr* 1)))
         '(1 t t))
  ;; Clear INT_CLR (W1C) and lower pin
  (w32 (+ +gpio+ #x70) 1)
  (tgpio-drive *gpio* 0 1 0)
  (soc-irqs)
  (check "GPIO INT_CLR deasserts INT_STA, GIC SPI 32, and LIC bank 1 bit 0"
         (list (logand (r32 (+ +gpio+ #x40)) 1)
               (logbitp 0 (r32 +gicd-ispendr2+))
               (logbitp 0 (aref *lic-isr* 1)))
         '(0 nil nil))
  ;; Output mode readback: OE=1, OUT=1 -> OUT and IN both 1; OUT=0 -> 0
  (w32 (+ +gpio+ #x50) 0)
  (w32 (+ +gpio+ #x10) 1)
  (w32 (+ +gpio+ #x20) 1)
  (let ((hi (list (logand (r32 (+ +gpio+ #x20)) 1)
                  (logand (r32 (+ +gpio+ #x30)) 1))))
    (w32 (+ +gpio+ #x20) 0)
    (check "GPIO output mode OUT/IN readback"
           (list hi
                 (logand (r32 (+ +gpio+ #x20)) 1)
                 (logand (r32 (+ +gpio+ #x30)) 1))
           '((1 1) 0 0))))

(defun test-i2c5 ()
  ;; Enable packet mode with NEW_MASTER_FSM
  (w32 (+ +i2c5+ #x00) #xC00)
  ;; Enable packet-complete interrupt bits (7:6 = #xC0)
  (w32 (+ +i2c5+ #x64) #xC0)
  ;; Read MAX77620 (3Ch) CID4 (5Ch) -> expected 35h, NOACK = 0
  (let ((cid4 (i2c5-pkt-read-byte #x3C #x5C)))
    (soc-irqs)
    (check "I2C5 packet read MAX77620 CID4 = 35h with NOACK=0"
           (list cid4 (logand (r32 (+ +i2c5+ #x1C)) #xF))
           '(#x35 0))
    (check "I2C5 packet complete asserts INT_STATUS, GIC SPI 53, and LIC bank 1 bit 21"
           (list (logand (r32 (+ +i2c5+ #x68)) #xC0)
                 (logbitp 21 (r32 +gicd-ispendr2+))
                 (logbitp 21 (aref *lic-isr* 1)))
           '(#xC0 t t)))
  ;; W1C clear INT_STATUS bits 7:6
  (w32 (+ +i2c5+ #x68) #xC0)
  (soc-irqs)
  (check "I2C5 INT_STATUS W1C deasserts GIC SPI 53 and LIC bank 1 bit 21"
         (list (logand (r32 (+ +i2c5+ #x68)) #xC0)
               (logbitp 21 (r32 +gicd-ispendr2+))
               (logbitp 21 (aref *lic-isr* 1)))
         '(0 nil nil))
  ;; Write & read back MAX77620 LDO0_CFG2 (24h)
  (i2c5-pkt-write #x3C '(#x24 #x5A))
  (let ((val (i2c5-pkt-read-byte #x3C #x24)))
    (check "I2C5 write/readback MAX77620 LDO0_CFG2 = 5Ah with NOACK=0"
           (list val (logand (r32 (+ +i2c5+ #x1C)) #xF))
           '(#x5A 0)))
  (w32 (+ +i2c5+ #x68) #xC0)
  (soc-irqs))

(defun test-uarta-spi1 ()
  ;; UART-A (7000_6000h): scratch register + LSR reset idle + THRE IRQ -> GIC SPI 36 / LIC bank 1 bit 4
  (w32 (+ +uarta+ #x1C) #xA5)
  (check "UART-A SPR readback and LSR idle flags"
         (list (logand (r32 (+ +uarta+ #x1C)) #xFF)
               (logand (r32 (+ +uarta+ #x14)) #x260))
         '(#xA5 #x260))
  (w32 (+ +uarta+ #x04) #x02)
  (soc-irqs)
  (check "UART-A IE_THR asserts GIC SPI 36 and LIC bank 1 bit 4"
         (list (logbitp 4 (r32 +gicd-ispendr2+))
               (logbitp 4 (aref *lic-isr* 1)))
         '(t t))
  (let ((iir (logand (r32 (+ +uarta+ #x08)) #xF)))
    (soc-irqs)
    (check "UART-A IIR read clears THRE and deasserts GIC SPI 36 and LIC bank 1 bit 4"
           (list iir
                 (logbitp 4 (r32 +gicd-ispendr2+))
                 (logbitp 4 (aref *lic-isr* 1)))
           '(2 nil nil)))
  ;; SPI1 (7000_D400h): reset values + RX_FIFO_UNR IRQ -> GIC SPI 59 / LIC bank 1 bit 27
  (check "SPI1 reset COMMAND and TIMING_REG2"
         (list (r32 (+ +spi1+ #x00)) (r32 (+ +spi1+ #x0C)))
         '(#x43D00000 #x20202020))
  (w32 (+ +spi1+ #x20) (ash 1 28))
  (w32 (+ +spi1+ #x18C) 0)
  (r32 (+ +spi1+ #x188))
  (soc-irqs)
  (check "SPI1 RX_FIFO_UNR asserts GIC SPI 59 and LIC bank 1 bit 27"
         (list (logbitp 4 (r32 (+ +spi1+ #x14)))
               (logbitp 27 (r32 +gicd-ispendr2+))
               (logbitp 27 (aref *lic-isr* 1)))
         '(t t t))
  (w32 (+ +spi1+ #x14) #x110)
  (soc-irqs)
  (check "SPI1 FIFO_STATUS W1C deasserts GIC SPI 59 and LIC bank 1 bit 27"
         (list (logbitp 4 (r32 (+ +spi1+ #x14)))
               (logbitp 27 (r32 +gicd-ispendr2+))
               (logbitp 27 (aref *lic-isr* 1)))
         '(nil nil nil)))

(soc-reset)
;; Enable GIC distributor + SPIs 32 (GPIO0), 36 (UART-A), 53 (I2C5), 59 (SPI1) in ISENABLER2
(w32 +gicd-ctlr+ 1)
(w32 +gicd-isenabler2+ (logior (ash 1 0) (ash 1 4) (ash 1 21) (ash 1 27)))
(test-gpio)
(test-i2c5)
(test-uarta-spi1)
(check "zero unmapped accesses" *soc-unmapped* 0)
