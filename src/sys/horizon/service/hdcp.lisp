;;;; hdcp.lisp - Horizon hdcp IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for hdcp promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 32) *sg-hdcp-mode*)
)

(defparameter *sg-hdcp-mode* 0)

(defun hdcp-reset ()
  "reset hdcp batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-hdcp-mode* 0)
  nil)

(defipc-command "nn::hdcp::detail::IHdcpController" 0 "GetHdcpStateTransitionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hdcp::detail::IHdcpController" 1 "GetHdcpAuthenticationState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1) rc-ok)

(defipc-command "nn::hdcp::detail::IHdcpController" 2 "SetCurrentHdcpMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-hdcp-mode* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hdcp::detail::IHdcpController" 3 "GetCurrentHdcpMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-hdcp-mode*) rc-ok)
