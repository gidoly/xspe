;;;; ovln.lisp - Horizon ovln IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful 8x128B overlay notification FIFO and persistent receive event for ovln.

(in-package :os.horizon.service)

(defconstant +ovln-max+ 8)
(defconstant +ovln-msg-bytes+ 128)
(declaim (type (simple-array (unsigned-byte 8) (1024)) *ovln-q*)
         (type (unsigned-byte 32) *ovln-head* *ovln-tail* *ovln-cnt* *ovln-ev*))
(defparameter *ovln-q* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ovln-head* 0)
(defparameter *ovln-tail* 0)
(defparameter *ovln-cnt* 0)
(defparameter *ovln-ev* event-max)

(defun ovln-reset ()
  "reset ovln HLE notification FIFO and event at boot (services-reset, hooks.lisp)"
  (setq *ovln-head* 0 *ovln-tail* 0 *ovln-cnt* 0 *ovln-ev* event-max)
  (dotimes (i 1024) (setf (aref *ovln-q* i) 0))
  nil)

(defipc-command "nn::ovln::ISenderService" 0 "OpenSender"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::ovln::ISender"))
  (sysmisc-give out-obj0 "nn::ovln::ISender"))

(defipc-command "nn::ovln::ISender" 0 "Send"
  :args ((in-raw (bytes #x88 8)))
  (when (< *ovln-cnt* +ovln-max+)
    (let ((base (* *ovln-tail* +ovln-msg-bytes+)))
      (declare (type (unsigned-byte 32) base))
      (dotimes (i +ovln-msg-bytes+)
        (setf (aref *ovln-q* (+ base i)) (wr8 (+ in-raw i))))
      (setq *ovln-tail* (logand (+ *ovln-tail* 1) 7)
            *ovln-cnt* (+ *ovln-cnt* 1))
      (when (< *ovln-ev* event-max) (event-signal *ovln-ev*))))
  rc-ok)

(defipc-command "nn::ovln::ISender" 1 "GetUnreceivedMessageCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *ovln-cnt*) rc-ok)

(defipc-command "nn::ovln::IReceiverService" 0 "OpenReceiver"
  :out-objects ((out-obj0 "nn::ovln::IReceiver"))
  (sysmisc-give out-obj0 "nn::ovln::IReceiver"))

(defipc-command "nn::ovln::IReceiver" 0 "AddSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ovln::IReceiver" 1 "RemoveSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ovln::IReceiver" 2 "GetReceiveEventHandle"
  :out-handles ((out-handle0 copy))
  (when (= *ovln-ev* event-max) (setq *ovln-ev* (event-new (if (> *ovln-cnt* 0) 1 0))))
  (if (= *ovln-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *ovln-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defun ovln-pop (out-raw)
  (declare (type (unsigned-byte 32) out-raw))
  (sysg-zero-out out-raw 128)
  (when (> *ovln-cnt* 0)
    (let ((base (* *ovln-head* +ovln-msg-bytes+)))
      (declare (type (unsigned-byte 32) base))
      (dotimes (i +ovln-msg-bytes+)
        (out-put (+ out-raw i) 1 (aref *ovln-q* (+ base i))))
      (setq *ovln-head* (logand (+ *ovln-head* 1) 7)
            *ovln-cnt* (- *ovln-cnt* 1))
      (when (and (= *ovln-cnt* 0) (< *ovln-ev* event-max))
        (event-clear *ovln-ev*))))
  nil)

(defipc-command "nn::ovln::IReceiver" 3 "Receive"
  :outs ((out-raw (bytes #x80 8)))
  (ovln-pop out-raw)
  rc-ok)

(defipc-command "nn::ovln::IReceiver" 4 "ReceiveWithTick"
  :outs ((out-raw (bytes #x88 8)))
  (ovln-pop out-raw)
  (out-put (+ out-raw +ovln-msg-bytes+) 8 (time-wall-seconds))
  rc-ok)
