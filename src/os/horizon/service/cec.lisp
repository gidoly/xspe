;;;; cec.lisp - Horizon cec IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful callback registration and system-event signaling for cec.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 32) *cec-ev* *cec-cb-id* *cec-sys-ev*))
(defparameter *cec-ev* event-max)
(defparameter *cec-cb-id* 0)
(defparameter *cec-sys-ev* 0)

(defun cec-reset ()
  "reset cec HLE callback event state at boot (services-reset, hooks.lisp)"
  (setq *cec-ev* event-max *cec-cb-id* 0 *cec-sys-ev* 0)
  nil)

(defipc-command "nn::cec::ICecManager" 0 "RegisterCallback"
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (when (= *cec-ev* event-max) (setq *cec-ev* (event-new 0)))
  (if (= *cec-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *cec-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0)
            rc-out-of-handles
            (progn
              (setq *cec-cb-id* (+ *cec-cb-id* 1))
              (out-put out-raw 8 *cec-cb-id*)
              (setq out-handle0 h)
              rc-ok)))))

(defipc-command "nn::cec::ICecManager" 1 "UnregisterCallback"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::cec::ICecManager" 2 "TriggerSystemEvent"
  :args ((in-raw (bytes #x4 4)))
  (setq *cec-sys-ev* (wr32 in-raw))
  (when (< *cec-ev* event-max) (event-signal *cec-ev*))
  rc-ok)

(defipc-command "nn::cec::ICecManager" 3 "PerformAction"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 4 "QueryState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x18 8)))
  (sysg-zero-out out-raw 24)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 5 "OnSystemEvent"
  :outs ((out-raw (bytes #x20 8)))
  (sysg-zero-out out-raw 32)
  (out-put out-raw 4 *cec-sys-ev*)
  (when (< *cec-ev* event-max) (event-clear *cec-ev*))
  rc-ok)

(defipc-command "nn::cec::ICecManager" 6 "CancelCurrentCall"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 100 "GetHdcpServiceObject"
  :out-objects ((out-obj0 "nn::hdcp::detail::IHdcpController"))
  (sysmisc-give out-obj0 "nn::hdcp::detail::IHdcpController"))
