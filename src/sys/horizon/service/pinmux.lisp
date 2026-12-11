;;;; pinmux.lisp - Horizon pinmux IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pinmux promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 32) *sg-pin-11* *sg-pin-assign* *sg-pin-pm* *sg-pin-pull*)
  (type (unsigned-byte 8) *sg-pin-inen* *sg-pin-sfio*)
)

(defparameter *sg-pin-11* 0)
(defparameter *sg-pin-assign* 0)
(defparameter *sg-pin-inen* 0)
(defparameter *sg-pin-pm* 0)
(defparameter *sg-pin-pull* 0)
(defparameter *sg-pin-sfio* 0)

(defun pinmux-reset ()
  "reset pinmux batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-pin-11* 0 *sg-pin-assign* 0 *sg-pin-inen* 0 *sg-pin-pm* 0 *sg-pin-pull* 0 *sg-pin-sfio* 0)
  nil)

(defipc-command "nn::pinmux::IManager" 0 "OpenSession_3"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::pinmux::ISession"))
  (sysmisc-give out-obj0 "nn::pinmux::ISession"))

(defipc-command "nn::pinmux::ISession" 0 "SetPinAssignment"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-pin-assign* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 1 "GetPinAssignment"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-pin-assign*) rc-ok)

(defipc-command "nn::pinmux::ISession" 2 "SetPinAssignmentForHardwareTest"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pinmux::ISession" 3 "SetSfioConfiguration"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-pin-sfio* (wr8 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 4 "GetSfioConfiguration"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-pin-sfio*) rc-ok)

(defipc-command "nn::pinmux::ISession" 5 "SetInputEnableConfiguration"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-pin-inen* (wr8 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 6 "GetInputEnableConfiguration"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-pin-inen*) rc-ok)

(defipc-command "nn::pinmux::ISession" 7 "SetPullConfiguration"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-pin-pull* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 8 "GetPullConfiguration"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-pin-pull*) rc-ok)

(defipc-command "nn::pinmux::ISession" 9 "SetPmConfiguration"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-pin-pm* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 10 "GetPmConfiguration"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-pin-pm*) rc-ok)

(defipc-command "nn::pinmux::ISession" 11 "Cmd11"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-pin-11* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 12 "Cmd12"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-pin-11*) rc-ok)
