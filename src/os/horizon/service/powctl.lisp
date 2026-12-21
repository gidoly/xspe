;;;; powctl.lisp - Horizon powctl IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for powctl promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *sh-pow-alert-st* *sh-pow-chg-cur* *sh-pow-chg-type* *sh-pow-chg-volt* *sh-pow-vbat*
        *powctl-alert-ev*)
  (type (unsigned-byte 8) *sh-pow-alert-en* *sh-pow-hiz* *sh-pow-wd-en*)
)

(defparameter *sh-pow-alert-en* 0)
(defparameter *sh-pow-alert-st* 0)
(defparameter *sh-pow-chg-cur* 2000)
(defparameter *sh-pow-chg-type* 0)
(defparameter *sh-pow-chg-volt* 4208)
(defparameter *sh-pow-hiz* 0)
(defparameter *sh-pow-vbat* 4100)
(defparameter *sh-pow-wd-en* 0)
(defparameter *powctl-alert-ev* event-max)

(defun powctl-reset ()
  "reset powctl batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-pow-alert-en* 0 *sh-pow-alert-st* 0 *sh-pow-chg-cur* 2000 *sh-pow-chg-type* 0
        *sh-pow-chg-volt* 4208 *sh-pow-hiz* 0 *sh-pow-vbat* 4100 *sh-pow-wd-en* 0
        *powctl-alert-ev* event-max)
  nil)

(defmacro powctl-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-interface "nn::powctl::IPowctlManager" :prefix "powctl-mgr" :fallback "stub_ok")
(defipc-interface "nn::powctl::IPowctlSession" :prefix "powctl-ses" :fallback "stub_ok")

(defipc-command "nn::powctl::IPowctlManager" 0 "OpenSession_3"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::powctl::IPowctlSession"))
  (sysmisc-give out-obj0 "nn::powctl::IPowctlSession"))

(defipc-command "nn::powctl::IPowctlSession" 0 "GetAlertEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (powctl-give-event *powctl-alert-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::powctl::IPowctlSession" 1 "SetAlertEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-pow-alert-en* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 2 "GetAlertStatus"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-alert-st*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 3 "ClearAlertStatus"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-pow-alert-st* (logand *sh-pow-alert-st* (lognot (wr32 in-raw)))) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 4 "Cmd4"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 5 "Cmd5"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 6 "Cmd6"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 7 "Cmd7"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 8 "Cmd8"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 9 "Cmd9"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 10 "Cmd10"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 11 "GetChargeType"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-chg-type*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 12 "SetChargeType"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-pow-chg-type* (wr32 in-raw)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 13 "SetChargeCurrentLimitInMilliAmpere"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-pow-chg-cur* (wr32 in-raw)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 14 "GetChargeVoltageLimitInMilliVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-chg-volt*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 15 "SetChargeVoltageLimitInMilliVolt"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-pow-chg-volt* (wr32 in-raw)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 16 "SetChargeConfig"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 17 "GetHiZ"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-pow-hiz*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 18 "SetHiZ"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-pow-hiz* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 19 "GetAverageChargeCurrentInMilliAmpere"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1500) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 20 "GetChargeCurrentInMilliAmpere"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1500) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 21 "Cmd21"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 22 "Cmd22"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 23 "Cmd23"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 24 "Cmd24"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 25 "GetParameter"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 26 "SetParameter"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 27 "Cmd27"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 28 "Cmd28"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 29 "Cmd29"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 30 "Cmd30"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 31 "Cmd31"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 32 "Cmd32"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 33 "Cmd33"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 34 "Cmd34"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 35 "Cmd35"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 36 "Cmd36"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 37 "Cmd37"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 38 "Cmd38"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 39 "Cmd39"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 40 "GetAverageBatteryVoltageInMilliVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-vbat*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 41 "SetBatteryVoltageAlertMinInMilliVolt"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 42 "SetBatteryVoltageAlertMaxInMilliVolt"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 43 "GetWatchdogTimerEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-pow-wd-en*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 44 "SetWatchdogTimerEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-pow-wd-en* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 45 "SetWatchdogTimerPeriod"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 46 "ResetWatchdogTimer"
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 47 "Cmd47"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 48 "Cmd48"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 49 "GetBatteryVoltageInMilliVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-vbat*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 50 "GetAverageVoltageTimeConstant"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 51 "GetChargeCurrentLimitInMilliAmpere"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-chg-cur*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 52 "Cmd52"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 53 "Cmd53"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 54 "GetVfOcvInMilliVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-vbat*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 55 "Cmd55"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 56 "Cmd56"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)
