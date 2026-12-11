;;;; fan.lisp - Horizon fan IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for fan promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim (type (unsigned-byte 32) *fan-speed*))

(defparameter *fan-speed* 0)

(declaim
  (type (unsigned-byte 8) *sg-fan-enabled*)
)

(defparameter *sg-fan-enabled* 1)

(defun fan-reset ()
  "reset fan batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-fan-enabled* 1)
  (setq *fan-speed* 0)
  nil)

(defipc-command "nn::fan::detail::IController" 2 "GetActualRotationSpeedLevel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (/= *sg-fan-enabled* 0) *fan-speed* 0))
  rc-ok)

(defipc-command "nn::fan::detail::IController" 3 "EnableFan"
  (setq *sg-fan-enabled* 1) rc-ok)

(defipc-command "nn::fan::detail::IController" 4 "DisableFan"
  (setq *sg-fan-enabled* 0) rc-ok)

(defipc-command "nn::fan::detail::IController" 5 "EnableFan_5"
  (setq *sg-fan-enabled* 1) rc-ok)

(defipc-command "nn::fan::detail::IController" 6 "DisableFan_6"
  (setq *sg-fan-enabled* 0) rc-ok)

(defipc-command "nn::fan::detail::IController" 7 "GetActualRotationSpeedLevel_7"
  rc-ok)

(defipc-command "nn::fan::detail::IManager" 1 "GetRpm"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (/= *sg-fan-enabled* 0) 3000 0)) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::fan::detail::IManager" 0 "OpenController"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fan::detail::IController"))
  (misc-give out-obj0 "nn::fan::detail::IController"))

(defipc-command "nn::fan::detail::IController" 0 "SetRotationSpeedLevel"
  :args ((in-raw (bytes #x4 4)))
  (setq *fan-speed* (wr32 in-raw))
  rc-ok)

(defipc-command "nn::fan::detail::IController" 1 "GetRotationSpeedLevel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *fan-speed*)
  rc-ok)
