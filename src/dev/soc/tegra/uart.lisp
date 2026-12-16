;;;; uart.lisp - Tegra's UART: a 16550 with Tegra's FIFO levels, RX timeout, end-of-data and vendor registers, on a serial line.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The registers as [T210TRM] 36.3 gives them (byte offset, reset value):
;;;;
;;;;   00h THR (write) / RBR (read); DLL while LCR's DLAB (7) is set
;;;;   04h IER (0): IE_EORD (5), IE_RX_TIMEOUT (4), IE_MSI (3), IE_RXS (2),
;;;;       IE_THR (1), IE_RHR (0); DLM while DLAB
;;;;   08h FCR (write): RX_TRIG (7:6: 1, 4, 8 or 16 bytes), TX_TRIG (5:4:
;;;;       16, 8, 4 or 1 empty slots), DMA (3: mode 1), TX_CLR (2), RX_CLR
;;;;       (1), FCR_EN_FIFO (0); IIR (read, 1): EN_FIFO (7:6, 01 with the
;;;;       FIFOs on), the interrupt (3:0, below)
;;;;   0Ch LCR (0): DLAB (7), SET_B (6), parity (5:3), STOP (2), WD_SIZE (1:0)
;;;;   10h MCR (0): RTS_EN (6), CTS_EN (5), LOOPBK (4), OUT2 (3), OUT1 (2),
;;;;       RTS (1: 1 asserts RTS, the pin low), DTR (0)
;;;;   14h LSR (260h): RX_FIFO_EMPTY (9), TX_FIFO_FULL (8), FIFOE (7), TMTY
;;;;       (6), THRE (5), BRK (4), FERR (3), PERR (2), OVRF (1), RDR (0)
;;;;   18h MSR: CD (7), RI (6), DSR (5), CTS (4), their changes DCD (3),
;;;;       DRI (2), DDSR (1), DCTS (0), the changes cleared by the read
;;;;   1Ch SPR (0)
;;;;   20h IRDA_CSR (0): SIR_A (7), PWT_A (6), INVERT_RTS (3), INVERT_CTS
;;;;       (2), INVERT_TXD (1), INVERT_RXD (0)
;;;;   24h RX_FIFO_CFG (1): EN_RX_FIFO_TRIG (7), RX_FIFO_TRIG (5:0, 1-32):
;;;;       the RX trigger in bytes, in place of RX_TRIG when enabled
;;;;   28h MIE, the modem interrupt enables ([AMS] uart_registers.hpp names
;;;;       the word; the TRM names the register in 36.2.19 and gives no
;;;;       layout): kept, not used: IE_MSI alone enables the modem interrupt
;;;;   2Ch VENDOR_STATUS (read): TX_FIFO_COUNTER (29:24), RX_FIFO_COUNTER
;;;;       (21:16), TX_OVERRUN (3) and RX_UNDERRUN (2), each set by a write
;;;;       to a full TX FIFO or a read of an empty RX FIFO and cleared by
;;;;       the read; RX_IDLE (1) and TX_IDLE (0) as [AMS] names them
;;;;       (UartVendorStatus; the TRM says "Reserved"): the receiver and the
;;;;       transmitter idle, which in the model they always are between
;;;;       accesses *(unverified)*
;;;;   3Ch ASR (0): autobaud
;;;;
;;;; The FIFOs: 32 bytes each way ([LINUXSERTEGRA] TEGRA_UART_FIFO_SIZE, and
;;;; RX_FIFO_TRIG's range "1 thru 32"; the TRM's feature list says 36 deep:
;;;; the two disagree, 32 taken). With FCR_EN_FIFO clear the UART is a
;;;; 16450: a FIFO of one byte each way. Changing FCR_EN_FIFO empties both.
;;;;
;;;; The line (src/dev/io/serial): the transmitter moves the TX FIFO's bytes to
;;;; the line while the device's RTS lets it (CTS_EN: the UART's CTS, after
;;;; INVERT_CTS; without CTS_EN at once); in loopback (LOOPBK) to its own
;;;; receiver instead (36.2.12). No time passes on the line: a byte written
;;;; is gone at the next look, so THRE and TMTY read 1 unless CTS holds the
;;;; bytes. The receiver takes the device's bytes while the FIFO has room and
;;;; the UART's RTS is asserted: with RTS_EN, while the RX FIFO holds fewer
;;;; bytes than its trigger level ("the RTS pin automatically removes the
;;;; Request-To-Send when the FIFO reaches the trigger level", 36.3.5);
;;;; without, as MCR's RTS says; INVERT_RTS flips it. The model takes no byte
;;;; the FIFO has no room for, so OVRF never sets *(the model's choice: a
;;;; byte held by the device, not lost)*. DTR follows MCR's DTR.
;;;;
;;;; Time (TUART-TICK): 4 character times of quiet are 10 µs in the model
;;;; (+TUART-QUIET-US+: 4 characters of 10 bits at 4 Mbaud) *(the model's
;;;; value: the baud clock's source is the CAR's, not followed)*. Quiet is
;;;; time with no byte received and no RBR read. After it, RX_TIMEOUT holds
;;;; while the RX FIFO is not empty and below its trigger ("data has been
;;;; sitting in RX_FIFO for more than 4 character times"), until RBR is read;
;;;; EORD sets once at the end of each stream of received bytes, and clears
;;;; only when IE_EORD is cleared (36.2.19, 36.3.2).
;;;;
;;;; The interrupt (IIR 3:0, highest first, 36.2.19 and Table 232), each
;;;; only while its enable is set ("status registers are also masked with
;;;; corresponding IE bits"):
;;;;   6 a receive error (IE_RXS): never, no error happens in the model;
;;;;   4 received data (IE_RHR): the RX FIFO at its trigger level or above
;;;;     (any byte in 16450 mode);
;;;;   C the RX timeout (IE_RX_TIMEOUT);
;;;;   8 the end of received data (IE_EORD);
;;;;   2 THR empty (IE_THR): latched when the TX FIFO has as many empty slots
;;;;     as TX_TRIG asks (empty, in 16450 mode) after a THR write or an IER
;;;;     write with IE_THR set, and cleared by the IIR read that reports it
;;;;     or by a THR write ("IIR read or write to buffer data register will
;;;;     clear this interrupt");
;;;;   0 a modem line changed (IE_MSI): MSR's DCTS, DDSR, DRI or DCD;
;;;;   1 none.
;;;; DEV-IRQ bit 0 is the interrupt line: up while IIR is not 1.
;;;;
;;;; The modem inputs: DSR and DCD tied active and RI tied inactive on every
;;;; UART (36.1.3), CTS the device's RTS (in loopback MCR's RTS, DTR, OUT1
;;;; and OUT2 are CTS, DSR, RI and DCD). The TRM's MSR POR value F0h has RI
;;;; set, which 36.1.3's tie does not: the tie is taken *(unverified)*.
;;;;
;;;; FCR's DMA mode gives the APB DMA its requests (apbdma.lisp; the board
;;;; links them): TX while the TX FIFO has room, RX while the RX FIFO holds
;;;; its trigger *(the exact levels unverified: the TRM's 36.1 says only that
;;;; the FIFOs raise DMA requests)*; the FIFOs still work by PIO as well.
;;;; Not modelled, each refused once by name: SIR (IrDA) coding, INVERT_TXD
;;;; and INVERT_RXD, autobaud (ASR never says VALID), a break (SET_B).

(in-package :dev.soc.tegra)

(defconstant +tuart-fifo+ 32)
(defconstant +tuart-quiet-us+ 10)

(defstruct (tegra-uart (:include dev) (:conc-name tuart-))
  (link (make-serial-link) :type serial-link)
  (tx (make-array +tuart-fifo+ :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (txr 0 :type (unsigned-byte 32))
  (txn 0 :type (unsigned-byte 32))
  (rx (make-array +tuart-fifo+ :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (32)))
  (rxr 0 :type (unsigned-byte 32))
  (rxn 0 :type (unsigned-byte 32))
  (ier 0 :type (unsigned-byte 32))
  (fcr 0 :type (unsigned-byte 32))       ; FCR as written, without TX_CLR and RX_CLR
  (dll 0 :type (unsigned-byte 32))
  (dlm 0 :type (unsigned-byte 32))
  (deltas 0 :type (unsigned-byte 32))    ; MSR 3:0
  (lines 0 :type (unsigned-byte 32))     ; MSR 7:4 as last seen
  (thre 0 :type (unsigned-byte 32))      ; the THR interrupt latched
  (timeout 0 :type (unsigned-byte 32))   ; RX_TIMEOUT
  (eord 0 :type (unsigned-byte 32))      ; EORD
  (stream 0 :type (unsigned-byte 32))    ; 1 while bytes come in (an EORD to come at their end)
  (quiet 0 :type (unsigned-byte 64))     ; µs with no byte received and no RBR read
  (vstat 0 :type (unsigned-byte 32))     ; VENDOR_STATUS's TX_OVERRUN and RX_UNDERRUN
  (brk 0 :type (unsigned-byte 32))       ; 1 when break (LCR SET_B) received in loopback (UNVERIFIED timing)
  (sent 0 :type (unsigned-byte 32))      ; bytes written to THR since the last look (for the THR latch)
  (moved 0 :type (unsigned-byte 64))     ; bytes the transmitter put on the line
  (taken 0 :type (unsigned-byte 64)))    ; bytes the receiver took from it

(defmacro tuart-r (u off) `(dev-reg ,u ,off))

(defun tuart-reset (u)
  "the UART at its reset values ([T210TRM] 36.2.21, 36.3), both FIFOs empty, the line idle"
  (declare (type tegra-uart u))
  (dev-reset u)
  (setf (tuart-r u #x24) 1)
  (setf (tuart-txr u) 0 (tuart-txn u) 0 (tuart-rxr u) 0 (tuart-rxn u) 0 (tuart-ier u) 0 (tuart-fcr u) 0
        (tuart-dll u) 0 (tuart-dlm u) 0 (tuart-deltas u) 0 (tuart-thre u) 0 (tuart-timeout u) 0 (tuart-eord u) 0
        (tuart-stream u) 0 (tuart-quiet u) 0 (tuart-vstat u) 0 (tuart-brk u) 0 (tuart-sent u) 0 (tuart-moved u) 0 (tuart-taken u) 0)
  (serial-reset (tuart-link u))
  (setf (tuart-lines u) (tuart-msr-lines u))
  (tuart-line u)
  nil)

(defun tuart-fifo-p (u)
  (declare (type tegra-uart u))
  (logbitp 0 (tuart-fcr u)))

(defun tuart-depth (u)
  (declare (type tegra-uart u))
  (if (tuart-fifo-p u) +tuart-fifo+ 1))

(defun tuart-rx-trig (u)
  "the RX trigger level in bytes: RX_FIFO_CFG's when enabled, else RX_TRIG's; 1 in 16450 mode"
  (declare (type tegra-uart u))
  (let ((cfg (tuart-r u #x24)) (code (ldb (byte 2 6) (tuart-fcr u))))
    (cond ((not (tuart-fifo-p u)) 1)
          ((logbitp 7 cfg) (max 1 (min +tuart-fifo+ (ldb (byte 6 0) cfg))))
          ((= code 0) 1) ((= code 1) 4) ((= code 2) 8) (t 16))))

(defun tuart-tx-trig (u)
  "the empty TX slots the THR interrupt waits for: TX_TRIG's; the whole FIFO (one byte) in 16450 mode"
  (declare (type tegra-uart u))
  (let ((code (ldb (byte 2 4) (tuart-fcr u))))
    (cond ((not (tuart-fifo-p u)) 1)
          ((= code 0) 16) ((= code 1) 8) ((= code 2) 4) (t 1))))

(defun tuart-loop-p (u)
  (declare (type tegra-uart u))
  (logbitp 4 (tuart-r u #x10)))

(defun tuart-rts (u)
  "1 when the UART asserts RTS: with RTS_EN while the RX FIFO is below its trigger, else MCR's RTS; INVERT_RTS
   flips the pin"
  (declare (type tegra-uart u))
  (let* ((mcr (tuart-r u #x10))
         (on (if (logbitp 6 mcr) (if (< (tuart-rxn u) (tuart-rx-trig u)) 1 0) (if (logbitp 1 mcr) 1 0))))
    (if (logbitp 3 (tuart-r u #x20)) (logxor on 1) on)))

(defun tuart-cts-in (u)
  "the CTS input: the device's RTS (INVERT_CTS flips it); in loopback MCR's RTS"
  (declare (type tegra-uart u))
  (if (tuart-loop-p u)
      (if (logbitp 1 (tuart-r u #x10)) 1 0)
      (let ((c (sl-cts (tuart-link u))))
        (if (logbitp 2 (tuart-r u #x20)) (logxor c 1) c))))

(defun tuart-msr-lines (u)
  "MSR 7:4: CD, RI, DSR, CTS (in loopback OUT2, OUT1, DTR, RTS)"
  (declare (type tegra-uart u))
  (let ((mcr (tuart-r u #x10)))
    (if (tuart-loop-p u)
        (logior (ash (ldb (byte 1 3) mcr) 7) (ash (ldb (byte 1 2) mcr) 6) (ash (ldb (byte 1 0) mcr) 5)
                (ash (ldb (byte 1 1) mcr) 4))
        (let ((l (tuart-link u)))
          (logior (ash (sl-dcd l) 7) (ash (sl-ri l) 6) (ash (sl-dsr l) 5) (ash (tuart-cts-in u) 4))))))

(defun tuart-rx-push (u b)
  (declare (type tegra-uart u) (type u32 b))
  (let ((in (if (logbitp 1 (tuart-r u #x20)) (logxor b #xFF) b)))
    (setf (aref (tuart-rx u) (mod (+ (tuart-rxr u) (tuart-rxn u)) +tuart-fifo+)) in
          (tuart-rxn u) (+ (tuart-rxn u) 1) (tuart-stream u) 1 (tuart-quiet u) 0
          (tuart-taken u) (+ (tuart-taken u) 1)))
  nil)

(defun tuart-pump (u)
  "the line moved: the TX FIFO's bytes out while CTS lets them, the device's bytes in while RTS and room let
   them; the modem lines seen; the interrupt"
  (declare (type tegra-uart u))
  (let ((l (tuart-link u)) (cts-en (logbitp 5 (tuart-r u #x10))) (lp (tuart-loop-p u)))
    ;; the transmitter
    (loop while (and (> (tuart-txn u) 0) (or (not cts-en) (= (tuart-cts-in u) 1))
                     (or (not lp) (< (tuart-rxn u) (tuart-depth u)))) do
      (let* ((b (aref (tuart-tx u) (tuart-txr u)))
             (out (if (logbitp 0 (tuart-r u #x20)) (logxor b #xFF) b)))
        (setf (tuart-txr u) (mod (+ (tuart-txr u) 1) +tuart-fifo+) (tuart-txn u) (- (tuart-txn u) 1)
              (tuart-moved u) (+ (tuart-moved u) 1))
        (if lp (tuart-rx-push u out) (serial-host-put l out))))
    ;; the lines the UART drives
    (setf (sl-dtr l) (if (and (not lp) (logbitp 0 (tuart-r u #x10))) 1 0))
    ;; the receiver
    (unless lp
      (setf (sl-rts l) (tuart-rts u))
      (loop while (and (< (tuart-rxn u) (tuart-depth u)) (= (serial-host-ready l) 1)) do
        (tuart-rx-push u (serial-host-take l))
        (setf (sl-rts l) (tuart-rts u))))
    ;; THR empty: latched when a write's bytes leave room enough
    (when (and (> (tuart-sent u) 0) (>= (- (tuart-depth u) (tuart-txn u)) (tuart-tx-trig u)))
      (setf (tuart-thre u) 1 (tuart-sent u) 0))
    ;; the modem lines' changes
    (let* ((now (tuart-msr-lines u)) (ch (ldb (byte 4 4) (logxor now (tuart-lines u)))))
      ;; DCTS, DDSR, DCD on any change; DRI when RI goes inactive (the 16550's trailing edge)
      (setf (tuart-deltas u) (logior (tuart-deltas u) (logand ch #b1011)
                                     (if (and (logbitp 2 ch) (not (logbitp 6 now))) 4 0))
            (tuart-lines u) now)))
  (tuart-line u)
  nil)

(defun tuart-iir-id (u)
  "IIR 3:0: the highest interrupt pending and enabled, 1 for none"
  (declare (type tegra-uart u))
  (let ((ier (tuart-ier u)) (n (tuart-rxn u)))
    (cond ((and (logbitp 2 ier) (= (tuart-brk u) 1)) 6)
          ((and (logbitp 0 ier) (> n 0) (>= n (tuart-rx-trig u))) 4)
          ((and (logbitp 4 ier) (= (tuart-timeout u) 1) (> n 0)) #xC)
          ((and (logbitp 5 ier) (= (tuart-eord u) 1)) 8)
          ((and (logbitp 1 ier) (= (tuart-thre u) 1)) 2)
          ((and (logbitp 3 ier) (/= (tuart-deltas u) 0)) 0)
          (t 1))))

(defun tuart-line (u)
  (declare (type tegra-uart u))
  (setf (dev-irq u) (if (= (tuart-iir-id u) 1) 0 1))
  nil)

(defun tuart-tick (u us)
  "US microseconds pass: quiet on the receiver brings the RX timeout and the end of the data"
  (declare (type tegra-uart u) (type u64 us))
  (when (or (> (tuart-txn u) 0) (> (sl-up-n (tuart-link u)) 0)) (tuart-pump u))
  (when (or (> (tuart-rxn u) 0) (= (tuart-stream u) 1))
    (setf (tuart-quiet u) (+ (tuart-quiet u) us))
    (when (>= (tuart-quiet u) +tuart-quiet-us+)
      (when (and (> (tuart-rxn u) 0) (< (tuart-rxn u) (tuart-rx-trig u))) (setf (tuart-timeout u) 1))
      (when (= (tuart-stream u) 1) (setf (tuart-eord u) 1 (tuart-stream u) 0)))
    (tuart-line u))
  nil)

(defun tuart-lsr (u)
  (declare (type tegra-uart u))
  (let ((tx (tuart-txn u)) (rx (tuart-rxn u)))
    (logior (if (= rx 0) #x200 0) (if (= tx (tuart-depth u)) #x100 0) (if (= tx 0) #x60 0)
            (if (= (tuart-brk u) 1) #x10 0) (if (> rx 0) 1 0))))

(defun tuart-read (u off)
  (declare (type tegra-uart u) (type u32 off))
  (let* ((dlab (logbitp 7 (tuart-r u #x0C)))
         (r (cond ((and (= off #x00) dlab) (tuart-dll u))
                  ((= off #x00)
                   (if (= (tuart-rxn u) 0)
                       (progn (setf (tuart-vstat u) (logior (tuart-vstat u) 4)) 0)
                       (let ((b (aref (tuart-rx u) (tuart-rxr u))))
                         (setf (tuart-rxr u) (mod (+ (tuart-rxr u) 1) +tuart-fifo+) (tuart-rxn u) (- (tuart-rxn u) 1)
                               (tuart-timeout u) 0 (tuart-quiet u) 0)
                         (tuart-pump u)
                         b)))
                  ((and (= off #x04) dlab) (tuart-dlm u))
                  ((= off #x04) (tuart-ier u))
                  ((= off #x08)
                   (let ((id (tuart-iir-id u)))
                     (when (= id 2) (setf (tuart-thre u) 0))
                     (logior id (if (tuart-fifo-p u) #x40 0))))
                  ((= off #x14)
                   (let ((v (tuart-lsr u)))
                     (setf (tuart-brk u) 0)
                     v))
                  ((= off #x18)
                   (let ((v (logior (tuart-lines u) (tuart-deltas u))))
                     (setf (tuart-deltas u) 0)
                     v))
                  ((= off #x2C)
                   (let ((v (logior (ash (tuart-txn u) 24) (ash (tuart-rxn u) 16) (tuart-vstat u) 3)))
                     (setf (tuart-vstat u) 0)
                     v))
                  (t (dev-read u off)))))
    (tuart-line u)
    r))

(defun tuart-write (u off v mask)
  (declare (type tegra-uart u) (type u32 off v mask))
  (let ((dlab (logbitp 7 (tuart-r u #x0C))) (w (dev-merge 0 v mask)))
    (cond ((and (= off #x00) dlab) (setf (tuart-dll u) (logand w #xFF)))
          ((= off #x00)
           (when (/= (logand mask #xFF) 0)
             (if (>= (tuart-txn u) (tuart-depth u))
                 (setf (tuart-vstat u) (logior (tuart-vstat u) 8))
                 (setf (aref (tuart-tx u) (mod (+ (tuart-txr u) (tuart-txn u)) +tuart-fifo+)) (logand w #xFF)
                       (tuart-txn u) (+ (tuart-txn u) 1)))
             (setf (tuart-thre u) 0 (tuart-sent u) (+ (tuart-sent u) 1))))
          ((and (= off #x04) dlab) (setf (tuart-dlm u) (logand w #xFF)))
          ((= off #x04)
           (let ((ier (logand (dev-merge (tuart-ier u) v mask) #x3F)))
             (setf (tuart-ier u) ier)
             (unless (logbitp 5 ier) (setf (tuart-eord u) 0))
             (when (and (logbitp 1 ier) (>= (- (tuart-depth u) (tuart-txn u)) (tuart-tx-trig u)))
               (setf (tuart-thre u) 1))))
          ((= off #x08)
           (when (/= (logand mask #xFF) 0)
             (let ((was (ldb (byte 1 0) (tuart-fcr u))))
               (setf (tuart-fcr u) (logand w #xF9))
               (when (or (logbitp 1 w) (/= was (ldb (byte 1 0) w)))
                 (setf (tuart-rxn u) 0 (tuart-rxr u) 0 (tuart-timeout u) 0))
               (when (or (logbitp 2 w) (/= was (ldb (byte 1 0) w)))
                 (setf (tuart-txn u) 0 (tuart-txr u) 0))
)))
          ((= off #x0C)
           (let ((was-brk (logbitp 6 (tuart-r u off))))
             (dev-store u off v mask)
             (when (and (not was-brk) (logbitp 6 (tuart-r u off)) (tuart-loop-p u))
               (when (< (tuart-rxn u) (tuart-depth u)) (tuart-rx-push u 0))
               (setf (tuart-brk u) 1))))
          ((= off #x20)
           (dev-store u off v mask)
           (when (logbitp 7 (tuart-r u off))
             (dev-refuse u 2 "tegra uart: SIR coding is not modelled")))
          ((= off #x3C)
           ;; ASR autobaud status latch: BUSY (bit 31) resolves immediately to VALID (bit 30) (UNVERIFIED)
           (let ((w (dev-merge (tuart-r u off) v mask)))
             (setf (tuart-r u off) (if (logbitp 31 w) (logior (logand w #x3FFFFFFF) #x40000000) (logand w #x7FFFFFFF)))))
          ((or (= off #x14) (= off #x2C)) nil)              ; read only
          ((= off #x18) (dev-store u off v mask))
          (t (dev-store u off v mask))))
  (tuart-pump u)
  nil)

(defun tuart-tx-dreq (u)
  "the request to the APB DMA for TX: FCR's DMA mode and room in the TX FIFO"
  (declare (type tegra-uart u))
  (and (logbitp 3 (tuart-fcr u)) (< (tuart-txn u) (tuart-depth u))))

(defun tuart-rx-dreq (u)
  "the request to the APB DMA for RX: FCR's DMA mode and the RX FIFO at its trigger"
  (declare (type tegra-uart u))
  (and (logbitp 3 (tuart-fcr u)) (> (tuart-rxn u) 0) (>= (tuart-rxn u) (tuart-rx-trig u))))

(defun tuart-reg-msr (u)
  "MSR without its read's side effect (for a test or a report)"
  (declare (type tegra-uart u))
  (logior (tuart-lines u) (tuart-deltas u)))
