;;;; uart.lisp - tests of Tegra's UART (src/dev/soc/tegra/uart.lisp) on a serial line (src/dev/io/serial), no device behind it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No CPU: a UART reached through its read and write functions with byte
;;;; offsets, the far end of its line driven by hand (SERIAL-DEV-PUT,
;;;; SERIAL-DEV-TAKE, the device's lines). The first sequence is the one
;;;; Horizon's Bus sysmodule makes on UART-D when the bluetooth sysmodule
;;;; opens its port (seen in its accesses). Expected values from the
;;;; documents, not from the model: the reset values of [T210TRM] 36.2.21
;;;; and 36.3, the IIR codes of Table 232, the trigger levels of 36.3.3 and
;;;; the RTS rule of 36.3.5; MSR's lines from 36.1.3 (DSR and DCD tied
;;;; active, RI inactive).

(in-package :dev.soc.tegra)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun uw (u off v) (tuart-write u off v #xFFFFFFFF))
(defun ur (u off) (tuart-read u off))

(defun uart-new ()
  (let ((u (make-tegra-uart))) (tuart-reset u) u))

(defun horizon-open (u)
  "Bus's accesses on UART-D at OpenPort: the divisor 1, 8N1, RTS and CTS flow control, the FIFOs on, cleared,
   DMA mode 1, RX trigger 4; IrDA's inversions off; then IER RHR, RX_TIMEOUT and EORD"
  (uw u #x0C #x80) (uw u #x00 1) (uw u #x04 0) (uw u #x0C 0) (uw u #x28 0) (uw u #x0C 3) (uw u #x10 #x60)
  (uw u #x08 #x4F) (uw u #x20 0) (uw u #x04 #x31))

(defun test-reset ()
  (let ((u (uart-new)))
    (check "uart reset: IER, IIR, LCR, MCR, LSR, SPR, RX_FIFO_CFG ([T210TRM] 36.2.21, 36.3)"
           (mapcar (lambda (o) (ur u o)) '(#x04 #x08 #x0C #x10 #x14 #x1C #x24))
           '(0 1 0 0 #x260 0 1))
    (check "uart reset: MSR: CD and DSR active, RI not, CTS from the idle device; no change" (ur u #x18) #xB0)
    (check "uart reset: VENDOR_STATUS: both FIFOs empty, idle" (ur u #x2C) 3)
    (check "uart reset: the line down" (dev-irq u) 0)))

(defun test-horizon-tx ()
  (let* ((u (uart-new)) (l (tuart-link u)))
    (horizon-open u)
    (check "Horizon's open: DLL 1 and DLM 0 behind DLAB; LCR 3" (progn (uw u #x0C #x83)
                                                                (prog1 (list (ur u 0) (ur u 4)) (uw u #x0C 3)))
           '(1 0))
    (check "the FIFOs on, nothing pending: IIR 41h; RTS asserted (RX FIFO below 4)" (list (ur u #x08) (sl-rts l))
           '(#x41 1))
    (uw u #x04 #x33)
    (check "IE_THR with the TX FIFO empty: the line up, IIR 42h (THR empty)" (list (dev-irq u) (ur u #x08))
           '(1 #x42))
    (check "the IIR read that reported THR empty cleared it" (ur u #x08) #x41)
    (dolist (b '(1 3 #x0C 0)) (uw u 0 b))
    (check "HCI_Reset's 4 bytes on the line, the FIFO empty again: THRE and TMTY" (list (sl-down-n l) (ur u #x14))
           '(4 #x260))
    (check "the device takes them in order" (loop repeat 4 collect (serial-dev-take l)) '(1 3 #x0C 0))
    (check "the write's bytes left the FIFO: THR empty again" (ur u #x08) #x42)
    (uw u #x04 #x31)
    (check "IE_THR cleared: no interrupt" (list (ur u #x08) (dev-irq u)) '(#x41 0))))

(defun test-rx-flow ()
  (let* ((u (uart-new)) (l (tuart-link u)))
    (horizon-open u)
    (dolist (b '(4 #x0E 4 1 3)) (serial-dev-put l b))
    (tuart-pump u)
    (check "RTS_EN: 4 bytes taken (the trigger), then RTS drops; 1 waits on the device"
           (list (sl-rts l) (sl-up-n l) (ldb (byte 6 16) (ur u #x2C))) '(0 1 4))
    (check "RX data at the trigger: IIR 44h, LSR RDR, RX FIFO not empty" (list (ur u #x08) (ur u #x14)) '(#x44 #x61))
    (check "the 4 bytes read" (loop repeat 4 collect (ur u 0)) '(4 #x0E 4 1))
    (check "RTS up again, the 5th byte in, below the trigger: no RX data interrupt" (list (sl-up-n l) (ur u #x08))
           '(0 #x41))
    (tuart-tick u 9)
    (check "9 µs of quiet: no timeout yet" (ur u #x08) #x41)
    (tuart-tick u 1)
    (check "10 µs: RX_TIMEOUT (IIR 4Ch) before EORD" (list (ur u #x08) (dev-irq u)) '(#x4C 1))
    (check "the byte read" (ur u 0) 3)
    (check "RX_TIMEOUT cleared by the read: EORD (IIR 48h)" (ur u #x08) #x48)
    (uw u #x04 #x11)
    (check "IE_EORD cleared: EORD cleared" (list (ur u #x08) (dev-irq u)) '(#x41 0))
    (uw u #x04 #x31)
    (check "IE_EORD set again: no old EORD" (ur u #x08) #x41)
    (check "an empty RBR read: 0, RX_UNDERRUN in VENDOR_STATUS, cleared by its read"
           (list (ur u 0) (logand (ur u #x2C) 4) (logand (ur u #x2C) 4)) '(0 4 0))
    ;; RX_FIFO_CFG's trigger in place of RX_TRIG
    (uw u #x24 #x82)
    (dolist (b '(7 8 9)) (serial-dev-put l b))
    (tuart-pump u)
    (check "EN_RX_FIFO_TRIG with 2: two bytes in, RX data" (list (tuart-rxn u) (ur u #x08) (sl-up-n l)) '(2 #x44 1))
    (uw u #x08 #x43)
    (check "FCR RX_CLR: the RX FIFO empty, the third byte in" (list (ur u #x14) (ur u 0)) '(#x61 9))))

(defun test-cts ()
  (let* ((u (uart-new)) (l (tuart-link u)))
    (horizon-open u)
    (ur u #x18)
    (setf (sl-cts l) 0)
    (tuart-pump u)
    (check "the device drops its RTS: MSR CTS 0, DCTS" (ur u #x18) #xA1)
    (check "DCTS cleared by the read" (ur u #x18) #xA0)
    (dolist (b '(#x11 #x22 #x33)) (uw u 0 b))
    (check "CTS_EN with CTS off: the bytes wait; THRE, TMTY 0; TX count 3"
           (list (sl-down-n l) (logand (ur u #x14) #x60) (ldb (byte 6 24) (ur u #x2C))) '(0 0 3))
    (dotimes (i 29) (uw u 0 i))
    (check "32 bytes: TX_FIFO_FULL" (logand (ur u #x14) #x100) #x100)
    (uw u 0 #xFF)
    (check "a 33rd: dropped, TX_OVERRUN" (list (logand (ur u #x2C) 8) (ldb (byte 6 24) (ur u #x2C))) '(8 32))
    (setf (sl-cts l) 1)
    (tuart-pump u)
    (check "CTS on: the 32 bytes go, in order" (list (sl-down-n l) (serial-dev-take l) (serial-dev-take l)) '(32 #x11 #x22))
    (uw u #x10 #x40)
    (setf (sl-cts l) 0)
    (uw u 0 #x44)
    (check "without CTS_EN the transmitter does not wait" (sl-down-n l) 31)
    (check "the modem interrupt: IE_MSI with DCTS: IIR 40h" (progn (uw u #x04 8) (ur u #x08)) #x40)))

(defun test-loop-and-modes ()
  (let* ((u (uart-new)) (l (tuart-link u)))
    (uw u #x10 #x12)
    (uw u 0 #x41)
    (check "loopback: the byte comes back, none on the line; MSR CTS is MCR's RTS"
           (list (sl-down-n l) (ur u 0) (logand (ur u #x18) #x10)) '(0 #x41 #x10))
    (uw u #x10 0)
    (check "16450 mode: MCR's RTS lets a byte in; it is the RX trigger: IIR 04h (EN_FIFO 0)"
           (progn (serial-dev-put l #x5A) (uw u #x10 2) (uw u #x04 1)
                  (list (sl-rts l) (ur u #x08)))
           '(1 #x04))
    (check "MCR RTS without RTS_EN: RTS as written" (progn (ur u 0) (uw u #x10 0) (sl-rts l)) 0)
    (uw u #x20 8)
    (check "INVERT_RTS flips the pin" (sl-rts l) 1)
    ;; Loopback break (LCR SET_B) -> IIR=6 (RLS), LSR.BRK|RDR, LSR read clears BRK
    (let ((ub (uart-new)))
      (uw ub #x08 #x07)
      (uw ub #x10 #x10)
      (uw ub #x04 #x04)
      (uw ub #x0C #x43)
      (check "loopback LCR SET_B raises RLS IRQ (IIR 6) and sets LSR BRK|RDR"
             (list (logand (ur ub #x08) #x0F) (dev-irq ub) (logand (ur ub #x14) #x11))
             '(6 1 #x11))
      (check "reading LSR clears BRK and drops IRQ while RBR holds break byte 0"
             (list (dev-irq ub) (logand (ur ub #x14) #x11) (ur ub 0))
             '(0 1 0))
      (uw ub #x0C #x03)
      (uw ub #x10 0)
      (uw ub #x0C #x43)
      (check "non-loopback LCR SET_B does not latch LSR.BRK or refuse"
             (list (logand (ur ub #x14) #x10) (dev-refused ub))
             '(0 0)))
    ;; IRDA_CSR INVERT_TXD / INVERT_RXD in loopback (UNVERIFIED framing bit inversion)
    (let ((ui (uart-new)))
      (uw ui #x10 #x10)
      (uw ui #x20 1)
      (uw ui 0 #x5A)
      (check "IRDA_CSR INVERT_TXD only inverts byte in loopback"
             (list (ur ui 0) (dev-refused ui))
             '(#xA5 0))
      (uw ui #x20 3)
      (uw ui 0 #x5A)
      (check "IRDA_CSR INVERT_TXD|INVERT_RXD cancels back to original byte"
             (list (ur ui 0) (dev-refused ui))
             '(#x5A 0))
      (uw ui #x3C #x80000001)
      (check "ASR autobaud BUSY resolves to VALID with divisor preserved"
             (list (ur ui #x3C) (dev-refused ui))
             '(#x40000001 0)))))

(defun uart-main ()
  (test-reset) (test-horizon-tx) (test-rx-flow) (test-cts) (test-loop-and-modes)
  nil)

(uart-main)
