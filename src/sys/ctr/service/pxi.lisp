;;;; pxi.lisp - pxi:dev, 3DS PXI Device / ARM9 bridge service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("PXI Services#pxi:dev"), libctru's pxidev.h, and Azahar's
;;;; core/hle/service/pxi/dev.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Maintains a 64-word HostIO register bank, a 16-word PXI FIFO queue,
;;;;     a 256-byte PXI transfer buffer, synthetic CTR card header/seed state,
;;;;     SPI transfer counter, and ARM9 power state.
;;;;   * Implements ReadHostIO (#x01), WriteHostIO (#x02), StartReceive (#x03),
;;;;     GetReceiveBuffer (#x04), Receive (#x05), Send (#x06), GetStatus (#x07),
;;;;     SendBuffer (#x08), ReceiveBuffer (#x09), ReadCard (#x0A),
;;;;     GetCardHeader (#x0B), GetCardSeed (#x0C), SPIMultiWriteRead (#x0D),
;;;;     and SetPowerState (#x0E).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::pxi-dev" :services ("pxi:dev") :commands ())

(declaim (type (simple-array u32 (64)) *pxi-hostio*)
         (type (simple-array u32 (16)) *pxi-fifo*)
         (type (simple-array u8 (256)) *pxi-buf*)
         (type u32 *pxi-fifo-head* *pxi-fifo-tail* *pxi-fifo-count*
               *pxi-buf-len* *pxi-recv-armed* *pxi-spi-xfers* *pxi-power-state*))

(defparameter *pxi-hostio* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *pxi-fifo* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *pxi-buf* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *pxi-fifo-head* 0)
(defparameter *pxi-fifo-tail* 0)
(defparameter *pxi-fifo-count* 0)
(defparameter *pxi-buf-len* 0)
(defparameter *pxi-recv-armed* 0)
(defparameter *pxi-spi-xfers* 0)
(defparameter *pxi-power-state* 1)

(defun pxi-reset ()
  (dotimes (i 64) (setf (aref *pxi-hostio* i) 0))
  (dotimes (i 16) (setf (aref *pxi-fifo* i) 0))
  (dotimes (i 256) (setf (aref *pxi-buf* i) 0))
  (setq *pxi-fifo-head* 0
        *pxi-fifo-tail* 0
        *pxi-fifo-count* 0
        *pxi-buf-len* 0
        *pxi-recv-armed* 0
        *pxi-spi-xfers* 0
        *pxi-power-state* 1)
  nil)

(defun pxi-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun pxi-fifo-push (w)
  (declare (type u32 w))
  (when (< *pxi-fifo-count* 16)
    (setf (aref *pxi-fifo* *pxi-fifo-tail*) w)
    (setq *pxi-fifo-tail* (logand (+ *pxi-fifo-tail* 1) 15)
          *pxi-fifo-count* (+ *pxi-fifo-count* 1)))
  nil)

(defun pxi-fifo-pop ()
  (if (= *pxi-fifo-count* 0)
      0
      (let ((w (aref *pxi-fifo* *pxi-fifo-head*)))
        (declare (type u32 w))
        (setq *pxi-fifo-head* (logand (+ *pxi-fifo-head* 1) 15)
              *pxi-fifo-count* (- *pxi-fifo-count* 1))
        w)))

(defun pxi-cmd-send-buf ()
  ;; SendBuffer (#x08): (in 1)=size, (in 2)=desc, (in 3)=in_ea
  (let ((sz (min (in 1) 256))
        (ea (in 3)))
    (declare (type u32 sz ea))
    (setq *pxi-buf-len* sz)
    (unless (or (= ea 0) (= sz 0))
      (dotimes (i sz)
        (setf (aref *pxi-buf* i) (rd8 (+ ea i)))))
    (pxi-reply 1 0))
  nil)

(defun pxi-cmd-recv-buf ()
  ;; GetReceiveBuffer (#x04) / ReceiveBuffer (#x09): (in 1)=size, (in 2)=desc, (in 3)=out_ea -> (out 2)=copied
  (let ((n (min (in 1) *pxi-buf-len*))
        (ea (in 3)))
    (declare (type u32 n ea))
    (unless (or (= ea 0) (= n 0))
      (dotimes (i n)
        (wr8 (+ ea i) (aref *pxi-buf* i))))
    (pxi-reply 2 0)
    (out 2 n))
  nil)

(defun pxi-cmd-read-card ()
  ;; ReadCard (#x0A): (in 1)=offset, (in 2)=size, (in 3)=desc, (in 4)=out_ea
  (let ((sz (min (in 2) #x1000))
        (ea (in 4)))
    (declare (type u32 sz ea))
    (unless (or (= ea 0) (= sz 0))
      (host-mem-zero ea sz))
    (pxi-reply 2 0)
    (out 2 sz))
  nil)

(defun pxi-cmd-card-header ()
  ;; GetCardHeader (#x0B): (in 1)=size, (in 2)=desc, (in 3)=out_ea
  ;; Writes synthetic CTR NCSD header ("NCSD" magic at offset 0)
  (let ((sz (min (in 1) #x200))
        (ea (in 3)))
    (declare (type u32 sz ea))
    (unless (or (= ea 0) (= sz 0))
      (host-mem-zero ea sz)
      (when (>= sz 4)
        (wr8 ea #x4E) (wr8 (+ ea 1) #x43) (wr8 (+ ea 2) #x53) (wr8 (+ ea 3) #x44)))
    (pxi-reply 1 0))
  nil)

(defun pxi-cmd-card-seed ()
  ;; GetCardSeed (#x0C): (in 1)=size, (in 2)=desc, (in 3)=out_ea
  (let ((sz (min (in 1) 16))
        (ea (in 3)))
    (declare (type u32 sz ea))
    (unless (or (= ea 0) (= sz 0))
      (dotimes (i sz)
        (wr8 (+ ea i) (logand (+ #xA0 i) #xFF))))
    (pxi-reply 1 0))
  nil)

(defun pxi-run ()
  (case *ipc-cmd*
    (#x01 (let ((idx (logand (in 1) 63)))                     ; ReadHostIO
            (declare (type u32 idx))
            (pxi-reply 2 0)
            (out 2 (aref *pxi-hostio* idx))))
    (#x02 (let ((idx (logand (in 1) 63))                      ; WriteHostIO
                (val (in 2)))
            (declare (type u32 idx val))
            (setf (aref *pxi-hostio* idx) val)
            (pxi-reply 1 0)))
    (#x03 (setq *pxi-recv-armed* 1) (pxi-reply 1 0))          ; StartReceive
    (#x04 (pxi-cmd-recv-buf))                                 ; GetReceiveBuffer
    (#x05 (let ((w (pxi-fifo-pop)))                           ; Receive
            (declare (type u32 w))
            (pxi-reply 2 0)
            (out 2 w)))
    (#x06 (pxi-fifo-push (in 1)) (pxi-reply 1 0))             ; Send
    (#x07 (let ((st (logior (if (> *pxi-fifo-count* 0) 3 0)   ; GetStatus
                            (ash *pxi-recv-armed* 2)
                            8)))
            (declare (type u32 st))
            (pxi-reply 2 0)
            (out 2 st)))
    (#x08 (pxi-cmd-send-buf))                                 ; SendBuffer
    (#x09 (pxi-cmd-recv-buf))                                 ; ReceiveBuffer
    (#x0A (pxi-cmd-read-card))                                ; ReadCard
    (#x0B (pxi-cmd-card-header))                              ; GetCardHeader
    (#x0C (pxi-cmd-card-seed))                                ; GetCardSeed
    (#x0D (setq *pxi-spi-xfers* (+ *pxi-spi-xfers* 1))        ; SPIMultiWriteRead
          (pxi-reply 1 0))
    (#x0E (setq *pxi-power-state* (in 1)) (pxi-reply 1 0))    ; SetPowerState
    (t (ipc-unknown (iface-of "xspe::ctr::pxi-dev") *ipc-cmd*)))
  nil)

(defun ipc-pxi-dev () (pxi-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E))
    (ctr-body-add "xspe::ctr::pxi-dev" c 'ipc-pxi-dev)))
