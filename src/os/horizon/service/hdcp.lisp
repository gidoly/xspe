;;;; hdcp.lisp - Horizon hdcp IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for hdcp promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *sg-hdcp-mode* *hdcp-state-ev*)
)

(defparameter *sg-hdcp-mode* 0)
(defparameter *hdcp-state-ev* event-max)

(defun hdcp-reset ()
  "reset hdcp batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-hdcp-mode* 0 *hdcp-state-ev* event-max)
  nil)

(defmacro hdcp-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::hdcp::detail::IHdcpController" 0 "GetHdcpStateTransitionEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (hdcp-give-event *hdcp-state-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::hdcp::detail::IHdcpController" 1 "GetHdcpAuthenticationState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1) rc-ok)

(defipc-command "nn::hdcp::detail::IHdcpController" 2 "SetCurrentHdcpMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-hdcp-mode* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hdcp::detail::IHdcpController" 3 "GetCurrentHdcpMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-hdcp-mode*) rc-ok)
