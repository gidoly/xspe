;;;; spi.lisp - Tegra's SPI controller (SBC, the "spi-tegra114" layout) in master PIO mode, driving an SPI bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The registers as [T210TRM] 37.3 gives them (offset, reset value):
;;;;
;;;;   00h COMMAND (43D0_0000h): PIO (31, GO; the hardware clears it when the
;;;;       transfer is done), M/S (30, master), MODE (29:28), CS_SEL (27:26),
;;;;       CS_POL_INACTIVE (25:22, one a chip select: its inactive level),
;;;;       CS_SW_HW (21, 1 the chip select driven with CS_SW_VAL (20)),
;;;;       IDLE_SDA (19:18), BIDIR (17), En_LE_Bit (16), En_LE_Byte (15),
;;;;       BOTH_EN_BIT (14), Rx_EN (12), Tx_EN (11), PACKED (5), BIT_LEN (4:0,
;;;;       the packet's bits less one)
;;;;   04h COMMAND2 (0), 08h TIMING_REG1 (0): tap delays, CS setup and hold
;;;;   0Ch TIMING_REG2 (2020_2020h): CS_ACTIVE_BETWEEN_PACKETS of chip select
;;;;       n at bit 5 + 8n, the cycles between packets below it
;;;;   10h TRANSFER_STATUS (00FF_0000h): RDY (30, set at the end of every
;;;;       transfer, write one to clear), SLV_IDLE_COUNT (23:16), BLOCK_COUNT
;;;;       (15:0, the packets of the transaction)
;;;;   14h FIFO_STATUS (0040_0005h): CS_INACTIVE (31), FRAME_END (30),
;;;;       RX_FIFO_FULL_COUNT (29:23), TX_FIFO_EMPTY_COUNT (22:16),
;;;;       RX_FIFO_FLUSH (15), TX_FIFO_FLUSH (14), ERR (8), TX_FIFO_OVF (7),
;;;;       TX_FIFO_UNR (6), RX_FIFO_OVF (5), RX_FIFO_UNR (4): write one to
;;;;       clear; TX_FIFO_FULL (3), TX_FIFO_EMPTY (2), RX_FIFO_FULL (1),
;;;;       RX_FIFO_EMPTY (0)
;;;;   18h TX_DATA, 1Ch RX_DATA: the last packet sent and received
;;;;   20h DMA_CTL (0): DMA (31), CONT (30), RX_TRIG (20:19), TX_TRIG (16:15);
;;;;       IE_TX (28) and IE_RX (29), which 37.2.3 names "IE.TX" and "IE.RX"
;;;;       and the register table leaves out, at [LINUXSPI]'s positions
;;;;   24h DMA_BLK_SIZE (0): BLOCK_SIZE (15:0), the packets less one
;;;;   108h TX_FIFO, 188h RX_FIFO: 64 words each
;;;;   18Ch INTR_MASK (0): RDY (29), TX_FIFO_OVF (28), TX_FIFO_UNF (27),
;;;;       RX_FIFO_OVF (26), RX_FIFO_UNF (25), CS (31), FRAME_END (30)
;;;;   190h SPARE_CTLR (0FFF_0000h)
;;;;
;;;; RX_FIFO_FULL_COUNT is the words the RX FIFO holds and
;;;; TX_FIFO_EMPTY_COUNT the words the TX FIFO has room for, as [LINUXSPI]
;;;; reads them (tegra_spi_read_rx_fifo_to_client_rxbuf); the TRM's words
;;;; for them ("slots remaining") say less. A flush is done at once: its bit
;;;; reads 0 at the next read, the FIFO empty.
;;;;
;;;; A transfer (37.2.2, PIO mode): software sets COMMAND, TIMING, DMA_CTL
;;;; and BLOCK_SIZE, fills the TX FIFO, then writes PIO; BLOCK_SIZE + 1
;;;; packets of BIT_LEN + 1 bits are moved, each one taken from the TX FIFO
;;;; (Tx_EN; else the idle level IDLE_SDA drives: all ones for 1, zeros
;;;; otherwise) and each one received put in the RX FIFO (Rx_EN). Unpacked,
;;;; a FIFO word holds one packet in its low bits; packed (PACKED, BIT_LEN
;;;; 7, 15 or 31), 32 / (BIT_LEN + 1) packets, the first in the low bits
;;;; (37.2.1: "packet 0 in byte 0 of the FIFO"). A packet's bytes go out
;;;; byte 0 first with En_LE_Byte clear and its top byte first with it set,
;;;; each byte its most significant bit first with En_LE_Bit clear and its
;;;; least with it set (37.1.2.7, Step 1 and Step 2) *(the byte order is
;;;; that section's text, read literally: unverified on a part)*. The
;;;; master pauses when the TX FIFO is empty or the RX FIFO full (37.2.4,
;;;; "Error Conditions", the note: it "will pause ... whenever the FIFOs are
;;;; full/empty") and goes on when software fills or empties them. At its
;;;; last packet the transfer is done: PIO clears, RDY sets, BLOCK_COUNT
;;;; holds the packets moved. Clearing PIO stops a transfer, a packed word
;;;; begun put in the RX FIFO. A transfer moves in the access that starts
;;;; it (or lets it go on): no time passes on the bus.
;;;;
;;;; The chip select: with CS_SW_HW, CS_SEL's chip select is active while
;;;; CS_SW_VAL differs from its CS_POL_INACTIVE, from the write of COMMAND
;;;; that makes it so (37.3.1); without, the hardware holds CS_SEL's chip
;;;; select active during the transfer, and between two packets only when
;;;; TIMING_REG2's CS_ACTIVE_BETWEEN_PACKETS is set for it.
;;;;
;;;; The interrupt line (DEV-IRQ bit 0, 37.2.3): RDY or an error bit of
;;;; FIFO_STATUS (4-7) while DMA_CTL's IE_TX or IE_RX is set and INTR_MASK
;;;; does not mask it; a mask bit set disables its interrupt, as [LINUXSPI]
;;;; clears them to enable them (tegra_spi_setup) *(the TRM's table gives
;;;; both readings)*. A software read of an empty RX FIFO sets RX_FIFO_UNR,
;;;; a write to a full TX FIFO TX_FIFO_OVF, each with ERR.
;;;;
;;;; Not modelled, each refused by name once: DMA mode (DMA_CTL's DMA: the
;;;; APB DMA is not modelled), slave mode, a packet that is not whole
;;;; bytes, BOTH_EN_BIT and BIDIR.

(in-package :dev.soc.tegra)

(defconstant +tspi-fifo+ 64)

(defstruct (tegra-spi (:include dev) (:conc-name tspi-))
  (bus (make-spi-bus) :type spi-bus)
  (tx (make-array +tspi-fifo+ :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (txr 0 :type (unsigned-byte 32))       ; the next TX word
  (txn 0 :type (unsigned-byte 32))       ; TX words held
  (rx (make-array +tspi-fifo+ :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (rxr 0 :type (unsigned-byte 32))
  (rxn 0 :type (unsigned-byte 32))
  (err 0 :type (unsigned-byte 32))       ; FIFO_STATUS's latched bits: 31, 30, 8-4
  (running 0 :type (unsigned-byte 32))   ; 1 while a transfer has packets left
  (left 0 :type (unsigned-byte 32))      ; its packets left
  (done 0 :type (unsigned-byte 32))      ; its packets moved
  (txw 0 :type (unsigned-byte 32))       ; the TX word being sent (packed)
  (txk 0 :type (unsigned-byte 32))       ; its packets not yet sent
  (rxw 0 :type (unsigned-byte 32))       ; the RX word being filled (packed)
  (rxk 0 :type (unsigned-byte 32)))      ; its packets received

(defmacro tspi-r (c off) `(dev-reg ,c ,off))

(defun tspi-reset (c)
  "the controller at its reset values ([T210TRM] 37.3), the FIFOs empty, no chip select active"
  (declare (type tegra-spi c))
  (dev-reset c)
  (setf (tspi-r c #x00) #x43D00000 (tspi-r c #x0C) #x20202020 (tspi-r c #x10) #x00FF0000
        (tspi-r c #x190) #x0FFF0000)
  (setf (tspi-txr c) 0 (tspi-txn c) 0 (tspi-rxr c) 0 (tspi-rxn c) 0 (tspi-err c) 0 (tspi-running c) 0
        (tspi-left c) 0 (tspi-done c) 0 (tspi-txw c) 0 (tspi-txk c) 0 (tspi-rxk c) 0 (tspi-rxw c) 0)
  (spi-deselect (tspi-bus c))
  nil)

(defun tspi-bits (c)
  "BIT_LEN + 1"
  (declare (type tegra-spi c))
  (+ (ldb (byte 5 0) (tspi-r c 0)) 1))

(defun tspi-per-word (c)
  "the packets a FIFO word holds: 32 / bits packed, else 1"
  (declare (type tegra-spi c))
  (let ((bits (tspi-bits c)))
    (if (and (logbitp 5 (tspi-r c 0)) (or (= bits 8) (= bits 16) (= bits 32))) (floor 32 bits) 1)))

(defun tspi-cs-update (c)
  "the chip select as COMMAND and the transfer drive it, told to the bus"
  (declare (type tegra-spi c))
  (let* ((cmd (tspi-r c 0)) (cs (ldb (byte 2 26) cmd)))
    (if (logbitp 21 cmd)
        (if (/= (if (logbitp 20 cmd) 1 0) (if (logbitp (+ 22 cs) cmd) 1 0))
            (spi-select (tspi-bus c) cs)
            (spi-deselect (tspi-bus c)))
        (if (= (tspi-running c) 1)
            (spi-select (tspi-bus c) cs)
            (spi-deselect (tspi-bus c)))))
  nil)

(defun tspi-rev8 (b)
  "the 8 bits of B in the other order"
  (declare (type u32 b))
  (let ((r 0))
    (dotimes (k 8) (when (logbitp k b) (setq r (logior r (ash 1 (- 7 k))))))
    r))

(defun tspi-exchange (c p)
  "packet P out on the bus, a byte at a time in COMMAND's order -> the packet in"
  (declare (type tegra-spi c) (type u32 p))
  (let* ((cmd (tspi-r c 0)) (n (floor (tspi-bits c) 8)) (r 0)
         (le-bit (logbitp 16 cmd)) (le-byte (logbitp 15 cmd)))
    (declare (type u32 r))
    (dotimes (k n)
      (let* ((j (if le-byte (- n 1 k) k))
             (out (ldb (byte 8 (* 8 j)) p))
             (in (spi-xfer (tspi-bus c) (if le-bit (tspi-rev8 out) out))))
        (setq r (logior r (ash (if le-bit (tspi-rev8 in) in) (* 8 j))))))
    r))

(defun tspi-rx-push (c w)
  (declare (type tegra-spi c) (type u32 w))
  (if (< (tspi-rxn c) +tspi-fifo+)
      (setf (aref (tspi-rx c) (mod (+ (tspi-rxr c) (tspi-rxn c)) +tspi-fifo+)) w (tspi-rxn c) (+ (tspi-rxn c) 1))
      (setf (tspi-err c) (logior (tspi-err c) #x120)))
  nil)

(defun tspi-rx-close (c)
  "a packed RX word begun put in the RX FIFO"
  (declare (type tegra-spi c))
  (when (> (tspi-rxk c) 0)
    (tspi-rx-push c (tspi-rxw c))
    (setf (tspi-rxw c) 0 (tspi-rxk c) 0))
  nil)

(defun tspi-end (c ready)
  "the transfer ends: PIO and DMA cleared; READY 1 when it moved all its packets"
  (declare (type tegra-spi c) (type u32 ready))
  (tspi-rx-close c)
  (setf (tspi-running c) 0 (tspi-txk c) 0)
  (dev-clear-bits c #x00 #x80000000)
  (dev-clear-bits c #x20 #x80000000)
  (when (= ready 1)
    (setf (tspi-r c #x10) (logior (logand (tspi-r c #x10) #x00FF0000) #x40000000 (ldb (byte 16 0) (tspi-done c)))
          ;; FRAME_END (bit 30) and CS_INACTIVE (bit 31, when HW CS deasserts; UNVERIFIED)
          (tspi-err c) (logior (tspi-err c) #x40000000 (if (not (logbitp 21 (tspi-r c 0))) #x80000000 0))))
  (tspi-cs-update c)
  nil)

(defun tspi-run (c)
  "the transfer's packets moved while the FIFOs let it; its end at its last"
  (declare (type tegra-spi c))
  (let* ((cmd (tspi-r c 0)) (bits (tspi-bits c)) (per (tspi-per-word c))
         (mask (if (= bits 32) #xFFFFFFFF (- (ash 1 bits) 1)))
         (tx-en (logbitp 11 cmd)) (rx-en (logbitp 12 cmd)) (cs (ldb (byte 2 26) cmd))
         (hwcs (not (logbitp 21 cmd))) (between (logbitp (+ 5 (* 8 cs)) (tspi-r c #x0C))) (go t))
    (loop while (and go (> (tspi-left c) 0)) do
      (if (or (and tx-en (= (tspi-txk c) 0) (= (tspi-txn c) 0))
              (and rx-en (= (tspi-rxn c) +tspi-fifo+)))
          (setq go nil)                                 ; paused for the FIFOs
          (let ((p (if (logbitp 18 cmd) mask 0)))
            (when tx-en
              (when (= (tspi-txk c) 0)
                (setf (tspi-txw c) (aref (tspi-tx c) (tspi-txr c)) (tspi-txk c) per
                      (tspi-txr c) (mod (+ (tspi-txr c) 1) +tspi-fifo+) (tspi-txn c) (- (tspi-txn c) 1)))
              (setq p (logand (ash (tspi-txw c) (- (* bits (- per (tspi-txk c))))) mask))
              (setf (tspi-txk c) (- (tspi-txk c) 1)))
            (when (and hwcs (not between) (> (tspi-done c) 0))
              (spi-deselect (tspi-bus c))
              (spi-select (tspi-bus c) cs))
            (let ((in (logand (tspi-exchange c p) mask)))
              (setf (tspi-r c #x18) p (tspi-r c #x1C) in)
              (when rx-en
                (if (= per 1)
                    (tspi-rx-push c in)
                    (progn
                      (setf (tspi-rxw c) (logior (tspi-rxw c) (wrap 32 (ash in (* bits (tspi-rxk c)))))
                            (tspi-rxk c) (+ (tspi-rxk c) 1))
                      (when (= (tspi-rxk c) per) (tspi-rx-close c))))))
            (setf (tspi-left c) (- (tspi-left c) 1) (tspi-done c) (+ (tspi-done c) 1)))))
    (when (= (tspi-left c) 0) (tspi-end c 1)))
  nil)

(defun tspi-start (c)
  "PIO or DMA written: a transfer of BLOCK_SIZE + 1 packets"
  (declare (type tegra-spi c))
  (let ((cmd (tspi-r c 0)))
    (cond ((not (logbitp 30 cmd))
           (dev-refuse c 1 "tegra spi: slave mode is not modelled")
           (dev-clear-bits c #x00 #x80000000)
           (dev-clear-bits c #x20 #x80000000))
          ((/= (logand (tspi-bits c) 7) 0)
           (dev-refuse c 2 "tegra spi: a packet of " (udec (tspi-bits c)) " bits is not modelled (whole bytes only)")
           (dev-clear-bits c #x00 #x80000000)
           (dev-clear-bits c #x20 #x80000000))
          (t
           (when (/= (logand cmd #x24000) 0)
             (dev-refuse c 3 "tegra spi: BOTH_EN_BIT and BIDIR are not modelled: a plain transfer made"))
           (setf (tspi-running c) 1 (tspi-left c) (+ (ldb (byte 16 0) (tspi-r c #x24)) 1) (tspi-done c) 0
                 (tspi-txk c) 0 (tspi-rxk c) 0 (tspi-rxw c) 0)
           (tspi-cs-update c)
           (tspi-run c))))
  nil)

(defun tspi-fifo-status (c)
  (declare (type tegra-spi c))
  (logior (tspi-err c)
          (ash (tspi-rxn c) 23) (ash (- +tspi-fifo+ (tspi-txn c)) 16)
          (if (= (tspi-txn c) +tspi-fifo+) 8 0) (if (= (tspi-txn c) 0) 4 0)
          (if (= (tspi-rxn c) +tspi-fifo+) 2 0) (if (= (tspi-rxn c) 0) 1 0)))

(defun tspi-line (c)
  "the interrupt line: RDY or a FIFO error (4-7), enabled by IE_TX or IE_RX, not masked"
  (declare (type tegra-spi c))
  (let ((m (tspi-r c #x18C)) (e (tspi-err c)))
    (setf (dev-irq c)
          (if (and (/= (logand (tspi-r c #x20) #x30000000) 0)
                   (or (and (logbitp 30 (tspi-r c #x10)) (not (logbitp 29 m)))
                       (and (logbitp 7 e) (not (logbitp 28 m))) (and (logbitp 6 e) (not (logbitp 27 m)))
                       (and (logbitp 5 e) (not (logbitp 26 m))) (and (logbitp 4 e) (not (logbitp 25 m)))))
              1 0)))
  nil)

(defun tspi-read (c off)
  (declare (type tegra-spi c) (type u32 off))
  (let ((r (cond ((= off #x14) (tspi-fifo-status c))
                 ((= off #x108) 0)
                 ((= off #x188)
                  (if (= (tspi-rxn c) 0)
                      (progn (setf (tspi-err c) (logior (tspi-err c) #x110)) 0)
                      (let ((w (aref (tspi-rx c) (tspi-rxr c))))
                        (setf (tspi-rxr c) (mod (+ (tspi-rxr c) 1) +tspi-fifo+) (tspi-rxn c) (- (tspi-rxn c) 1))
                        (when (= (tspi-running c) 1) (tspi-run c))
                        w)))
                 (t (dev-read c off)))))
    (tspi-line c)
    r))

(defun tspi-write (c off v mask)
  (declare (type tegra-spi c) (type u32 off v mask))
  (cond ((= off #x00)
         (let ((was-pio (logbitp 31 (tspi-r c #x00)))
               (was (tspi-running c)))
           (dev-store c off v mask)
           (let ((now-pio (logbitp 31 (tspi-r c #x00))))
             (cond ((and was-pio (not now-pio) (= was 1)) (tspi-end c 0))
                   ((and (not was-pio) now-pio)
                    (if (= was 0)
                        (tspi-start c)
                        (dev-clear-bits c #x00 #x80000000))) ; DMA already active, UNVERIFIED
                   (t (tspi-cs-update c))))))
        ((= off #x10)
         ;; RDY write one to clear; SLV_IDLE_COUNT written; BLOCK_COUNT read only
         (let ((old (tspi-r c off)) (w (logand v mask)))
           (setf (tspi-r c off) (logior (logand old (if (logbitp 30 w) #xFFFF #x4000FFFF))
                                        (logand (dev-merge old v mask) #x00FF0000)))))
        ((= off #x14)
         (setf (tspi-err c) (logand (tspi-err c) (wrap 32 (lognot (logand v mask #xC00001F0)))))
         (when (logbitp 15 (logand v mask))
           (setf (tspi-rxn c) 0 (tspi-rxr c) 0 (tspi-rxk c) 0 (tspi-rxw c) 0)
           (when (= (tspi-running c) 1) (tspi-run c)))
         (when (logbitp 14 (logand v mask)) (setf (tspi-txn c) 0 (tspi-txr c) 0 (tspi-txk c) 0)))
        ((= off #x20)
         ;; DMA_CTL: start/abort DMA transfer (UNVERIFIED against hardware APB-DMA pacing)
         (let ((was-dma (logbitp 31 (tspi-r c #x20)))
               (was (tspi-running c)))
           (dev-store c off v mask)
           (let ((now-dma (logbitp 31 (tspi-r c #x20))))
             (cond ((and was-dma (not now-dma) (= was 1)) (tspi-end c 0))
                   ((and (not was-dma) now-dma)
                    (if (= was 0)
                        (tspi-start c)
                        (dev-clear-bits c #x20 #x80000000))))))) ; PIO already active, UNVERIFIED
        ((= off #x108)
         (if (= (tspi-txn c) +tspi-fifo+)
             (setf (tspi-err c) (logior (tspi-err c) #x180))
             (setf (aref (tspi-tx c) (mod (+ (tspi-txr c) (tspi-txn c)) +tspi-fifo+)) (dev-merge 0 v mask)
                   (tspi-txn c) (+ (tspi-txn c) 1)))
         (when (= (tspi-running c) 1) (tspi-run c)))
        ((or (= off #x18) (= off #x1C) (= off #x188)) nil)  ; read only
        (t (dev-store c off v mask)))
  (tspi-line c)
  nil)
