;;;; ir_u.lisp - ir:u, 3DS Raw Infrared Transceiver (IRDA) service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("IR Services#ir:u"), libctru's iru.h, and Azahar's
;;;; core/hle/service/ir/ir_u.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Distinct from ir:USER (Circle Pad Pro) and ir:rst (New3DS C-stick):
;;;;     ir:u exposes raw IRDA send/receive buffers, bitrate control, and
;;;;     IR LED receiver state.
;;;;   * Implements InitializeIrNop (#x01), FinalizeIrNop (#x02),
;;;;     ClearReceiveBuffer (#x03), ClearSendBuffer (#x04), WaitConnection (#x05),
;;;;     RequireConnection (#x06), AutoConnection (#x07), AnyConnection (#x08),
;;;;     Disconnect (#x09), GetReceiveEvent (#x0A), GetSendEvent (#x0B),
;;;;     GetConnectionStatusEvent (#x0C), SendIrNop (#x0D), ReceiveIrnop (#x0F),
;;;;     GetLatestReceiveErrorResult (#x11), GetLatestSendErrorResult (#x12),
;;;;     GetConnectionStatus (#x13), GetTryingToConnectStatus (#x14),
;;;;     GetReceiveSizeFreeAndUsed (#x15), GetSendSizeFreeAndUsed (#x16),
;;;;     GetConnectionRole (#x17), SetBitRate (#x18), GetBitRate (#x19),
;;;;     SetIRLEDRecvState (#x1A), and GetIRLEDRecvState (#x1B).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::ir-u" :services ("ir:u") :commands ())

(declaim (type (simple-array u8 (256)) *iru-rx-buf* *iru-tx-buf*)
         (type u32 *iru-init* *iru-conn-status* *iru-trying* *iru-role*
               *iru-bitrate* *iru-led-recv* *iru-rx-used* *iru-tx-used*
               *iru-rx-event* *iru-tx-event* *iru-status-event*))

(defparameter *iru-rx-buf* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *iru-tx-buf* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *iru-init* 0)
(defparameter *iru-conn-status* 0)
(defparameter *iru-trying* 0)
(defparameter *iru-role* 0)
(defparameter *iru-bitrate* 3)          ; 3 = 115200 bps
(defparameter *iru-led-recv* 0)
(defparameter *iru-rx-used* 0)
(defparameter *iru-tx-used* 0)
(defparameter *iru-rx-event* 0)
(defparameter *iru-tx-event* 0)
(defparameter *iru-status-event* 0)

(defun iru-reset ()
  (dotimes (i 256)
    (setf (aref *iru-rx-buf* i) 0
          (aref *iru-tx-buf* i) 0))
  (setq *iru-init* 0
        *iru-conn-status* 0
        *iru-trying* 0
        *iru-role* 0
        *iru-bitrate* 3
        *iru-led-recv* 0
        *iru-rx-used* 0
        *iru-tx-used* 0
        *iru-rx-event* 0
        *iru-tx-event* 0
        *iru-status-event* 0)
  nil)

(defun iru-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun iru-get-event (which)
  (declare (type u32 which))
  (let ((o (case which (0 *iru-rx-event*) (1 *iru-tx-event*) (t *iru-status-event*))))
    (declare (type u32 o))
    (when (= o 0)
      (setq o (event-new 0))
      (case which
        (0 (setq *iru-rx-event* o))
        (1 (setq *iru-tx-event* o))
        (t (setq *iru-status-event* o))))
    (let ((h (copy-handle o)))
      (declare (type u32 h))
      (if (= h 0)
          (ipc-error +r-out-of-handles+)
          (progn (iru-reply 1 2) (out 2 0) (out 3 h)))))
  nil)

(defun iru-cmd-send ()
  ;; SendIrNop (#x0D): (in 1)=size, (in 2)=desc, (in 3)=in_ea
  (let ((sz (min (in 1) 256))
        (ea (in 3)))
    (declare (type u32 sz ea))
    (setq *iru-tx-used* sz)
    (unless (or (= ea 0) (= sz 0))
      (dotimes (i sz)
        (setf (aref *iru-tx-buf* i) (rd8 (+ ea i)))))
    (unless (= *iru-tx-event* 0) (signal-obj *iru-tx-event*))
    (iru-reply 1 0))
  nil)

(defun iru-cmd-recv ()
  ;; ReceiveIrnop (#x0F): (in 1)=size, (in 2)=desc, (in 3)=out_ea -> (out 2)=transfer_count
  (let ((n (min (in 1) *iru-rx-used*))
        (ea (in 3)))
    (declare (type u32 n ea))
    (unless (or (= ea 0) (= n 0))
      (dotimes (i n)
        (wr8 (+ ea i) (aref *iru-rx-buf* i))))
    (setq *iru-rx-used* 0)
    (iru-reply 2 0)
    (out 2 n))
  nil)

(defun iru-run ()
  (case *ipc-cmd*
    (#x01 (setq *iru-init* 1 *iru-rx-used* 0 *iru-tx-used* 0) (iru-reply 1 0))     ; InitializeIrNop
    (#x02 (setq *iru-init* 0 *iru-conn-status* 0 *iru-trying* 0) (iru-reply 1 0))  ; FinalizeIrNop
    (#x03 (setq *iru-rx-used* 0) (iru-reply 1 0))                                  ; ClearReceiveBuffer
    (#x04 (setq *iru-tx-used* 0) (iru-reply 1 0))                                  ; ClearSendBuffer
    (#x05 (setq *iru-trying* 1 *iru-role* 2) (iru-reply 1 0))                      ; WaitConnection
    (#x06 (setq *iru-trying* 1 *iru-role* 1) (iru-reply 1 0))                      ; RequireConnection
    (#x07 (setq *iru-trying* 1 *iru-role* 1) (iru-reply 1 0))                      ; AutoConnection
    (#x08 (setq *iru-trying* 1 *iru-role* 0) (iru-reply 1 0))                      ; AnyConnection
    (#x09 (setq *iru-conn-status* 0 *iru-trying* 0 *iru-role* 0) (iru-reply 1 0))  ; Disconnect
    (#x0A (iru-get-event 0))                                                       ; GetReceiveEvent
    (#x0B (iru-get-event 1))                                                       ; GetSendEvent
    (#x0C (iru-get-event 2))                                                       ; GetConnectionStatusEvent
    (#x0D (iru-cmd-send))                                                          ; SendIrNop
    (#x0F (iru-cmd-recv))                                                          ; ReceiveIrnop
    (#x11 (iru-reply 2 0) (out 2 +ok+))                                            ; GetLatestReceiveErrorResult
    (#x12 (iru-reply 2 0) (out 2 +ok+))                                            ; GetLatestSendErrorResult
    (#x13 (iru-reply 2 0) (out 2 *iru-conn-status*))                               ; GetConnectionStatus
    (#x14 (iru-reply 2 0) (out 2 *iru-trying*))                                    ; GetTryingToConnectStatus
    (#x15 (iru-reply 3 0) (out 2 (- 256 *iru-rx-used*)) (out 3 *iru-rx-used*))     ; GetReceiveSizeFreeAndUsed
    (#x16 (iru-reply 3 0) (out 2 (- 256 *iru-tx-used*)) (out 3 *iru-tx-used*))     ; GetSendSizeFreeAndUsed
    (#x17 (iru-reply 2 0) (out 2 *iru-role*))                                      ; GetConnectionRole
    (#x18 (setq *iru-bitrate* (in 1)) (iru-reply 1 0))                             ; SetBitRate
    (#x19 (iru-reply 2 0) (out 2 *iru-bitrate*))                                   ; GetBitRate
    (#x1A (setq *iru-led-recv* (logand (in 1) 1)) (iru-reply 1 0))                 ; SetIRLEDRecvState
    (#x1B (iru-reply 2 0) (out 2 *iru-led-recv*))                                  ; GetIRLEDRecvState
    (t (ipc-unknown (iface-of "xspe::ctr::ir-u") *ipc-cmd*)))
  nil)

(defun ipc-iru () (iru-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0F
               #x11 #x12 #x13 #x14 #x15 #x16 #x17 #x18 #x19 #x1A #x1B))
    (ctr-body-add "xspe::ctr::ir-u" c 'ipc-iru)))
