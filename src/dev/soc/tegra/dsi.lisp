;;;; dsi.lisp - Tegra's DSI host: packets out to the panel, its replies after a bus turnaround; the panel's identity.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [HEKATE] bdk/display/di.c and di.h (the T210 TRM "DSI" and MIPI DSI,
;;;; neither read here: *unverified* beyond that use). Registers by word:
;;;;
;;;;   09h RD_DATA: the RX FIFO's next word
;;;;   0Ah WR_DATA: a word into the TX FIFO
;;;;   0Fh HOST_CONTROL: IMM_BTA (3) hands the bus to the panel for its
;;;;       reply and reads 1 until the reply is in (here: at once)
;;;;   13h TRIGGER: HOST (1) sends the TX FIFO's packets, VIDEO (0); both
;;;;       clear themselves when sent (here: at once)
;;;;   15h STATUS: the RX FIFO's words (4:0)
;;;;
;;;; A packet's first word is its data type (5:0) and two bytes (15:8,
;;;; 23:16); a long packet's two bytes are its payload's length and the
;;;; payload follows. The panel takes SET_MAXIMUM_RETURN_PACKET_SIZE (37h)
;;;; and DCS reads (06h) and answers a DCS read at the next IMM_BTA: an
;;;; acknowledge-and-escape word (87h), then a DCS long read response (1Ch,
;;;; the length in 23:8) and the bytes. Every other packet (the panel's
;;;; init and power sequences) is taken without effect.
;;;;
;;;; The panel's identity (DCS 04h GET_DISPLAY_ID, or DAh-DCh a byte each):
;;;; the manufacturer, the version, the module. The model's panel: JDI
;;;; LAM062M109A, which [HEKATE] decodes from manufacturer 10h and module
;;;; 09h (id 0910h); the version byte is the model's, 00h.

(in-package :dev.soc.tegra)

(defconstant +panel-id1+ #x10)
(defconstant +panel-id2+ #x00)
(defconstant +panel-id3+ #x09)

(defstruct (tegra-dsi (:include dev) (:conc-name tdsi-))
  (tx (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (64)))
  (txn 0 :type (unsigned-byte 32))
  (rx (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (rxn 0 :type (unsigned-byte 32))
  (rxr 0 :type (unsigned-byte 32))
  (maxret 1 :type (unsigned-byte 32))     ; the reply size the host allows
  (pending 0 :type (unsigned-byte 32))    ; the DCS command a reply is owed for, #x100 + it; 0 none
  ;; UNVERIFIED panel DCS power/mode/pixel-format/address-mode state
  (sleep 1 :type (unsigned-byte 8))
  (disp 0 :type (unsigned-byte 8))
  (tear 0 :type (unsigned-byte 8))
  (addr-mode 0 :type (unsigned-byte 8))
  (pixfmt #x77 :type (unsigned-byte 8))
  ;; UNVERIFIED against silicon/JDI datasheet
  (brightness 0 :type (unsigned-byte 8))
  (ctrld 0 :type (unsigned-byte 8))
  (cabc 0 :type (unsigned-byte 8))
  (invert 0 :type (unsigned-byte 8)))

(defun tdsi-panel-reset (s)
  "reset all panel DCS state to power-on defaults (UNVERIFIED)"
  (declare (type tegra-dsi s))
  (setf (tdsi-sleep s) 1 (tdsi-disp s) 0 (tdsi-tear s) 0
        (tdsi-addr-mode s) 0 (tdsi-pixfmt s) #x77
        (tdsi-brightness s) 0 (tdsi-ctrld s) 0 (tdsi-cabc s) 0 (tdsi-invert s) 0)
  nil)

(defun tdsi-reset (s)
  (declare (type tegra-dsi s))
  (dev-reset s)
  (dotimes (i 64) (setf (aref (tdsi-tx s) i) 0))
  (dotimes (i 32) (setf (aref (tdsi-rx s) i) 0))
  (setf (tdsi-txn s) 0 (tdsi-rxn s) 0 (tdsi-rxr s) 0
        (tdsi-maxret s) 1 (tdsi-pending s) 0)
  (tdsi-panel-reset s)
  nil)

(defun tdsi-panel-byte (s cmd k)
  "byte K of the panel's reply to DCS read CMD"
  (declare (type tegra-dsi s) (type u32 cmd k))
  (cond ((= cmd #x04) (cond ((= k 0) +panel-id1+) ((= k 1) +panel-id2+) ((= k 2) +panel-id3+) (t 0)))
        ((and (= cmd #x0A) (= k 0))
         (logior #x80 (if (= (tdsi-sleep s) 0) #x18 0) (if (= (tdsi-disp s) 1) #x04 0)))
        ((and (= cmd #x0B) (= k 0)) (tdsi-addr-mode s))
        ((and (= cmd #x0C) (= k 0)) (tdsi-pixfmt s))
        ((and (= cmd #x0D) (= k 0))
         (logior (if (= (tdsi-invert s) 1) #x20 0) (if (= (tdsi-tear s) 1) 1 0)))
        ((and (= cmd #x52) (= k 0)) (tdsi-brightness s))
        ((and (= cmd #x54) (= k 0)) (tdsi-ctrld s))
        ((and (= cmd #x56) (= k 0)) (tdsi-cabc s))
        ((and (= cmd #xDA) (= k 0)) +panel-id1+)
        ((and (= cmd #xDB) (= k 0)) +panel-id2+)
        ((and (= cmd #xDC) (= k 0)) +panel-id3+)
        (t 0)))

(defun tdsi-dcs-write (s dcs arg)
  "apply a short DCS write command to the panel state (UNVERIFIED)"
  (declare (type tegra-dsi s) (type u32 dcs arg))
  (cond ((= dcs #x01) (tdsi-panel-reset s))
        ((= dcs #x10) (setf (tdsi-sleep s) 1))
        ((= dcs #x11) (setf (tdsi-sleep s) 0))
        ((= dcs #x20) (setf (tdsi-invert s) 0))
        ((= dcs #x21) (setf (tdsi-invert s) 1))
        ((= dcs #x28) (setf (tdsi-disp s) 0))
        ((= dcs #x29) (setf (tdsi-disp s) 1))
        ((= dcs #x34) (setf (tdsi-tear s) 0))
        ((= dcs #x35) (setf (tdsi-tear s) 1))
        ((= dcs #x36) (setf (tdsi-addr-mode s) (logand arg #xFF)))
        ((= dcs #x3A) (setf (tdsi-pixfmt s) (logand arg #xFF)))
        ((= dcs #x51) (setf (tdsi-brightness s) (logand arg #xFF)))
        ((= dcs #x53) (setf (tdsi-ctrld s) (logand arg #xFF)))
        ((= dcs #x55) (setf (tdsi-cabc s) (logand arg #xFF))))
  nil)

(defun tdsi-send (s)
  "the TX FIFO's packets to the panel"
  (declare (type tegra-dsi s))
  (let ((i 0))
    (loop while (< i (tdsi-txn s)) do
      (let* ((w (aref (tdsi-tx s) i)) (type (ldb (byte 6 0) w)) (b0 (ldb (byte 8 8) w))
             (b1 (ldb (byte 8 16) w)) (len (ldb (byte 16 8) w)))
        (setq i (+ i 1))
        (cond ((= type #x37) (setf (tdsi-maxret s) (max 1 b0)))
              ((= type #x06) (setf (tdsi-pending s) (+ #x100 b0)))
              ((or (= type #x05) (= type #x15)) (tdsi-dcs-write s b0 b1))
              ;; a long packet (data types x9h, xCh-xEh: MIPI DSI *unverified*): its payload skipped
              ((let ((lo (ldb (byte 4 0) type))) (or (= lo 9) (= lo #xC) (= lo #xD) (= lo #xE)))
               (when (and (= type #x39) (> len 0) (< i (tdsi-txn s)))
                 (let ((pw (aref (tdsi-tx s) i)))
                   (tdsi-dcs-write s (ldb (byte 8 0) pw) (ldb (byte 8 8) pw))))
               (setq i (+ i (floor (+ len 3) 4))))))))
  (setf (tdsi-txn s) 0)
  nil)

(defun tdsi-reply (s)
  "the bus turned around: the panel's reply to the DCS read owed, into the RX FIFO"
  (declare (type tegra-dsi s))
  (when (/= (tdsi-pending s) 0)
    (let ((cmd (- (tdsi-pending s) #x100)) (n (tdsi-maxret s)) (w 0))
      (setf (tdsi-rxn s) 0 (tdsi-rxr s) 0)
      (setf (aref (tdsi-rx s) 0) #x87 (aref (tdsi-rx s) 1) (logior #x1C (ash n 8)) (tdsi-rxn s) 2)
      (dotimes (k n)
        (setq w (logior w (ash (tdsi-panel-byte s cmd k) (* 8 (mod k 4)))))
        (when (or (= (mod k 4) 3) (= k (- n 1)))
          (when (< (tdsi-rxn s) 32)
            (setf (aref (tdsi-rx s) (tdsi-rxn s)) w (tdsi-rxn s) (+ (tdsi-rxn s) 1)))
          (setq w 0)))
      (setf (tdsi-pending s) 0)))
  nil)

(defun tdsi-read (s off)
  (declare (type tegra-dsi s) (type u32 off))
  (let ((n (ash off -2)))
    (cond ((= n #x09)
           (if (>= (tdsi-rxr s) (tdsi-rxn s))
               0
               (let ((w (aref (tdsi-rx s) (tdsi-rxr s))))
                 (setf (tdsi-rxr s) (+ (tdsi-rxr s) 1))
                 w)))
          ((= n #x15) (logand (- (tdsi-rxn s) (tdsi-rxr s)) #x1F))
          ((= n #x13) 0)
          (t (dev-read s off)))))

(defun tdsi-write (s off v mask)
  (declare (type tegra-dsi s) (type u32 off v mask))
  (let ((n (ash off -2)))
    (cond ((= n #x0A)
           (if (< (tdsi-txn s) 64)
               (setf (aref (tdsi-tx s) (tdsi-txn s)) v (tdsi-txn s) (+ (tdsi-txn s) 1))
               (dev-refuse s 0 "tegra dsi: TX FIFO overflow (> 64 words) dropped")))
          ((= n #x13)
           (let ((w (dev-merge 0 v mask)))
             (when (logbitp 1 w) (tdsi-send s))
             (dev-store s off (logand w (lognot 3)) mask)))
          ((= n #x0F)
           (dev-store s off v mask)
           (when (logbitp 7 (dev-reg s off))
             ;; PERIPH_RESET (bit 7) resets panel DCS state and self-clears (UNVERIFIED)
             (setf (tdsi-txn s) 0 (tdsi-rxn s) 0 (tdsi-rxr s) 0 (tdsi-maxret s) 1 (tdsi-pending s) 0)
             (tdsi-panel-reset s)
             (dev-clear-bits s off #x80))
           (when (logbitp 3 (dev-reg s off))
             (tdsi-reply s)
             (dev-clear-bits s off 8)))
          (t (dev-store s off v mask))))
  nil)
