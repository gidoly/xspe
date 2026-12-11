;;;; led.lisp - Horizon led IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for led promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 32) *sg-led-bright* *sg-led-pulse-cnt*)
  (type (unsigned-byte 64) *sg-led-breath* *sg-led-fall* *sg-led-peak* *sg-led-pulse-int* *sg-led-rise*)
  (type (unsigned-byte 8) *sg-led-mode* *sg-led-on*)
)

(defparameter *sg-led-breath* 0)
(defparameter *sg-led-bright* 100)
(defparameter *sg-led-fall* 0)
(defparameter *sg-led-mode* 0)
(defparameter *sg-led-on* 0)
(defparameter *sg-led-peak* 0)
(defparameter *sg-led-pulse-cnt* 0)
(defparameter *sg-led-pulse-int* 0)
(defparameter *sg-led-rise* 0)

(defun led-reset ()
  "reset led batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-led-breath* 0 *sg-led-bright* 100 *sg-led-fall* 0 *sg-led-mode* 0 *sg-led-on* 0 *sg-led-peak* 0 *sg-led-pulse-cnt* 0 *sg-led-pulse-int* 0 *sg-led-rise* 0)
  nil)

(defipc-command "nn::led::detail::IController" 0 "StartLighting"
  (setq *sg-led-on* 1) rc-ok)

(defipc-command "nn::led::detail::IController" 1 "StopLighting"
  (setq *sg-led-on* 0) rc-ok)

(defipc-command "nn::led::detail::IController" 2 "SetLightingMode"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-led-mode* (wr8 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 3 "GetLightingMode"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-led-mode*) rc-ok)

(defipc-command "nn::led::detail::IController" 4 "IsLighting"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-led-on*) rc-ok)

(defipc-command "nn::led::detail::IController" 5 "SetRisingTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-rise* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 6 "GetRisingTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-rise*) rc-ok)

(defipc-command "nn::led::detail::IController" 7 "SetFallingTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-fall* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 8 "GetFallingTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-fall*) rc-ok)

(defipc-command "nn::led::detail::IController" 9 "SetPeakTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-peak* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 10 "GetPeakTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-peak*) rc-ok)

(defipc-command "nn::led::detail::IController" 11 "SetPulseInterval"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-pulse-int* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 12 "GetPulseInterval"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-pulse-int*) rc-ok)

(defipc-command "nn::led::detail::IController" 13 "SetPulseCount"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-led-pulse-cnt* (wr32 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 14 "GetPulseCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-led-pulse-cnt*) rc-ok)

(defipc-command "nn::led::detail::IController" 15 "GetMaxPulseCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 255) rc-ok)

(defipc-command "nn::led::detail::IController" 16 "SetBreathInterval"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-breath* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 17 "GetBreathInterval"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-breath*) rc-ok)

(defipc-command "nn::led::detail::IController" 18 "SetConstantBrightness"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-led-bright* (wr32 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 19 "GetConstantBrightness"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-led-bright*) rc-ok)

(defipc-command "nn::led::detail::IController" 20 "GetBreathingStatus"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-led-on*) rc-ok)

(defipc-command "nn::led::detail::IController" 21 "UnregisterPwmChannel"
  rc-ok)

(defipc-command "nn::led::detail::IManager" 0 "OpenController"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::led::detail::IController"))
  (sysmisc-give out-obj0 "nn::led::detail::IController"))
