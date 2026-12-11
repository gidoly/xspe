;;;; gpio.lisp - Horizon gpio IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for gpio promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 32) *si-gpio-dir* *si-kv-10* *si-kv-12* *si-kv-13*)
  (type (unsigned-byte 8) *si-kv-11* *si-kv-9*)
)

(defparameter *si-gpio-dir* 0)
(defparameter *si-kv-10* 0)
(defparameter *si-kv-11* 0)
(defparameter *si-kv-12* 0)
(defparameter *si-kv-13* 0)
(defparameter *si-kv-9* 0)

(defun gpio-reset ()
  "reset gpio batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-gpio-dir* 0 *si-kv-10* 0 *si-kv-11* 0 *si-kv-12* 0 *si-kv-13* 0 *si-kv-9* 0)
  nil)

(defipc-interface "nn::gpio::IManager" :prefix "si-gpio-imanager" :fallback "stub_ok")
(defipc-interface "nn::gpio::IPadSession" :prefix "si-gpio-ipadsessio" :fallback "stub_ok")

(defipc-command "nn::gpio::IManager" 0 "OpenSessionForDevDeprecated"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::gpio::IPadSession"))
  (sysmisc-give out-obj0 "nn::gpio::IPadSession"))

(defipc-command "nn::gpio::IManager" 1 "OpenSessionDeprecated"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::gpio::IPadSession"))
  (sysmisc-give out-obj0 "nn::gpio::IPadSession"))

(defipc-command "nn::gpio::IManager" 2 "OpenSessionForTestDeprecated"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::gpio::IPadSession"))
  (sysmisc-give out-obj0 "nn::gpio::IPadSession"))

(defipc-command "nn::gpio::IManager" 6 "SetWakePinDebugMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::gpio::IManager" 7 "OpenSession"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::gpio::IPadSession"))
  (sysmisc-give out-obj0 "nn::gpio::IPadSession"))

(defipc-command "nn::gpio::IManager" 8 "IsWakeEventActive"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::gpio::IManager" 9 "SetWakeEventActiveFlagSetForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::gpio::IManager" 10 "DumpStateForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::gpio::IPadSession" 0 "SetDirectionDeprecated"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-gpio-dir* (wr32 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 1 "GetDirection"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-gpio-dir*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 2 "SetInterruptMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-12* (wr32 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 3 "GetInterruptMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-12*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 4 "SetInterruptEnable"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-11* (wr8 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 5 "GetInterruptEnable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-11*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 8 "SetValue"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-13* (wr32 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 9 "GetValue"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-13*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 10 "BindInterrupt"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::gpio::IPadSession" 11 "UnbindInterrupt"
  rc-ok)

(defipc-command "nn::gpio::IPadSession" 12 "SetDebounceEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-9* (wr8 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 13 "GetDebounceEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-9*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 14 "SetDebounceTime"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-10* (wr32 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 15 "GetDebounceTime"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-10*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 16 "SetValueForSleepState"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::gpio::IPadSession" 17 "GetMaxDebounceTime"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 255) rc-ok)

(defipc-command "nn::gpio::IPadSession" 18 "SetDirectionInput"
  (setq *si-gpio-dir* 0) rc-ok)

(defipc-command "nn::gpio::IPadSession" 19 "SetDirectionOutput"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-gpio-dir* 1) rc-ok)
