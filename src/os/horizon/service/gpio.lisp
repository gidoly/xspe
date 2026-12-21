;;;; gpio.lisp - Horizon gpio IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for gpio promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 64) *si-gpio-wake-flags*)
  (type (unsigned-byte 32) *si-gpio-dir* *si-gpio-int-status* *si-kv-10* *si-kv-12* *si-kv-13* *gpio-bind-ev*)
  (type (unsigned-byte 8) *si-kv-11* *si-kv-9*)
)

(defparameter *si-gpio-dir* 0)
(defparameter *si-gpio-int-status* 0)
(defparameter *si-gpio-wake-flags* 0)
(defparameter *si-kv-10* 0)
(defparameter *si-kv-11* 0)
(defparameter *si-kv-12* 0)
(defparameter *si-kv-13* 0)
(defparameter *si-kv-9* 0)
(defparameter *gpio-bind-ev* event-max)

(defun gpio-reset ()
  "reset gpio batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-gpio-dir* 0 *si-gpio-int-status* 0 *si-gpio-wake-flags* 0 *si-kv-10* 0 *si-kv-11* 0 *si-kv-12* 0 *si-kv-13* 0 *si-kv-9* 0
        *gpio-bind-ev* event-max)
  nil)

(defmacro gpio-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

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
  ;; UNVERIFIED: persistent event handle
  (let ((h (gpio-give-event *gpio-bind-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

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

(defipc-command "nn::gpio::IManager" 3 "IsWakeEventActiveDeprecated"
  :args ((pin u32))
  :outs ((active b8))
  (setq active (if (and (< pin 64) (logbitp pin *si-gpio-wake-flags*)) 1 0)) rc-ok)

(defipc-command "nn::gpio::IManager" 4 "GetWakeEventActiveFlagSetDeprecated"
  :outs ((flags u64))
  (setq flags *si-gpio-wake-flags*) rc-ok)

(defipc-command "nn::gpio::IManager" 5 "SetWakeEventActiveFlagSetForDebugDeprecated"
  :args ((pin u32) (enabled b8))
  (when (< pin 64)
    (let ((bit (ash 1 pin)))
      (declare (type (unsigned-byte 64) bit))
      (setq *si-gpio-wake-flags*
            (if (/= enabled 0)
                (logior *si-gpio-wake-flags* bit)
                (logand *si-gpio-wake-flags* (lognot bit))))))
  rc-ok)

(defipc-command "nn::gpio::IPadSession" 6 "GetInterruptStatus"
  :outs ((status u32))
  (setq status *si-gpio-int-status*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 7 "ClearInterruptStatus"
  (setq *si-gpio-int-status* 0) rc-ok)
