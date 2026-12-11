;;;; pwm.lisp - Horizon pwm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pwm promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 64) *sg-pwm-duty* *sg-pwm-period*)
  (type (unsigned-byte 8) *sg-pwm-enabled*)
)

(defparameter *sg-pwm-duty* 0)
(defparameter *sg-pwm-enabled* 0)
(defparameter *sg-pwm-period* 0)

(defun pwm-reset ()
  "reset pwm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-pwm-duty* 0 *sg-pwm-enabled* 0 *sg-pwm-period* 0)
  nil)

(defipc-command "nn::pwm::IChannelSession" 0 "SetPeriod"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-pwm-period* (wr64 in-raw)) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 1 "GetPeriod"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-pwm-period*) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 2 "SetDuty"
  rc-ok)

(defipc-command "nn::pwm::IChannelSession" 3 "GetDuty"
  rc-ok)

(defipc-command "nn::pwm::IChannelSession" 4 "SetEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-pwm-enabled* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 5 "GetEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-pwm-enabled*) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 6 "SetDutyCycle"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-pwm-duty* (wr64 in-raw)) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 7 "GetDutyCycle"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-pwm-duty*) rc-ok)

(defipc-command "nn::pwm::IManager" 0 "OpenSessionForDev"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::pwm::IChannelSession"))
  (sysmisc-give out-obj0 "nn::pwm::IChannelSession"))

(defipc-command "nn::pwm::IManager" 1 "OpenSession"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::pwm::IChannelSession"))
  (sysmisc-give out-obj0 "nn::pwm::IChannelSession"))

(defipc-command "nn::pwm::IManager" 2 "OpenSession2_3"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::pwm::IChannelSession"))
  (sysmisc-give out-obj0 "nn::pwm::IChannelSession"))
