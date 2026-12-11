;;;; capmtp.lisp - Horizon capmtp IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for capmtp promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 8) *capmtp-connected* *capmtp-enabled*)
)

(defparameter *capmtp-connected* 0)
(defparameter *capmtp-enabled* 0)

(defun capmtp-reset ()
  "reset capmtp batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *capmtp-connected* 0 *capmtp-enabled* 0)
  nil)

(defipc-command "nn::capmtp::ICapmtpRootSession" 0 "CreateInterface"
  :out-objects ((out-obj0 "nn::capmtp::ICapmtpInterface"))
  (sysmisc-give out-obj0 "nn::capmtp::ICapmtpInterface"))

(defipc-command "nn::capmtp::ICapmtpInterface" 0 "Initialize"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 1 "Finalize"
  (setq *capmtp-enabled* 0) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 2 "Enable"
  (setq *capmtp-enabled* 1) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 3 "Disable"
  (setq *capmtp-enabled* 0) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 6 "IsConnected"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *capmtp-connected*) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 7 "GetUpdatedErrorEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::capmtp::ICapmtpInterface" 8 "GetLastError"
  rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 4 "GetConnectionStateChangeEvent"
  :outs ((out-raw (bytes #x1 1)))
  (sysg-zero-out out-raw 1)
  rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 5 "IsEnabled"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))
