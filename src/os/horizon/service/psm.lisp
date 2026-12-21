;;;; psm.lisp - Horizon psm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for psm promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant psm-charger-regular 1)

(declaim
  (type (unsigned-byte 8) *si-psm-charging-en* *si-psm-fast-chg* *si-psm-power-emu* *si-psm-vdd50-en* *si-psm-vdd50-state*)
  (type (unsigned-byte 32) *si-psm-ctrl-power-refs* *psm-info-ev* *psm-cal-ev*)
  (type (simple-array (unsigned-byte 32) (128)) *psm-ses-ev*)
  (type (simple-array (unsigned-byte 8) (128)) *psm-ses-charger-en* *psm-ses-supply-en* *psm-ses-volt-en* *psm-ses-cmd5-en*)
)

(defparameter *si-psm-charging-en* 1)
(defparameter *si-psm-fast-chg* 1)
(defparameter *si-psm-power-emu* 0)
(defparameter *si-psm-vdd50-en* 0)
(defparameter *si-psm-vdd50-state* 0)
(defparameter *si-psm-ctrl-power-refs* 0)
(defparameter *psm-info-ev* event-max)
(defparameter *psm-cal-ev* event-max)
(defparameter *psm-ses-ev* (make-array 128 :element-type '(unsigned-byte 32) :initial-element event-max))
(defparameter *psm-ses-charger-en* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *psm-ses-supply-en* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *psm-ses-volt-en* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *psm-ses-cmd5-en* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))

(defun psm-reset ()
  "reset psm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-psm-charging-en* 1 *si-psm-fast-chg* 1 *si-psm-power-emu* 0
        *si-psm-vdd50-en* 0 *si-psm-vdd50-state* 0 *si-psm-ctrl-power-refs* 0
        *psm-info-ev* event-max *psm-cal-ev* event-max)
  (dotimes (i obj-max)
    (setf (aref *psm-ses-ev* i) event-max
          (aref *psm-ses-charger-en* i) 0 (aref *psm-ses-supply-en* i) 0
          (aref *psm-ses-volt-en* i) 0 (aref *psm-ses-cmd5-en* i) 0))
  nil)

(defmacro psm-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defun psm-notify-supply-change ()
  "signal info event and any IPsmSession subscribed to power-supply changes"
  (when (< *psm-info-ev* event-max)
    (event-signal *psm-info-ev*))
  (dotimes (i obj-max)
    (let ((ev (aref *psm-ses-ev* i)))
      (declare (type (unsigned-byte 32) ev))
      (when (and (< ev event-max) (/= (aref *obj-refs* i) 0) (/= (aref *psm-ses-supply-en* i) 0))
        (event-signal ev))))
  nil)

(defun psm-ses-gc ()
  "release bound events on IPsmSession objects whose last reference went"
  (dotimes (i obj-max)
    (let ((ev (aref *psm-ses-ev* i)))
      (declare (type (unsigned-byte 32) ev))
      (when (and (< ev event-max) (= (aref *obj-refs* i) 0))
        (event-unref ev)
        (setf (aref *psm-ses-ev* i) event-max
              (aref *psm-ses-charger-en* i) 0 (aref *psm-ses-supply-en* i) 0
              (aref *psm-ses-volt-en* i) 0 (aref *psm-ses-cmd5-en* i) 0))))
  nil)

(defipc-command "nn::psm::IPsmServer" 2 "EnableBatteryCharging"
  (when (= *si-psm-charging-en* 0)
    (setq *si-psm-charging-en* 1)
    (psm-notify-supply-change))
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 3 "DisableBatteryCharging"
  (when (/= *si-psm-charging-en* 0)
    (setq *si-psm-charging-en* 0)
    (psm-notify-supply-change))
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 8 "EnableEnoughPowerChargeEmulation"
  (when (= *si-psm-power-emu* 0)
    (setq *si-psm-power-emu* 1)
    (psm-notify-supply-change))
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 9 "DisableEnoughPowerChargeEmulation"
  (when (/= *si-psm-power-emu* 0)
    (setq *si-psm-power-emu* 0)
    (psm-notify-supply-change))
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 10 "EnableFastBatteryCharging"
  (setq *si-psm-fast-chg* 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 11 "DisableFastBatteryCharging"
  (setq *si-psm-fast-chg* 0) rc-ok)

(defipc-command "nn::psm::IPsmServer" 13 "GetRawBatteryChargePercentage"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x4059000000000000) rc-ok)

(defipc-command "nn::psm::IPsmServer" 15 "GetBatteryAgePercentage"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x4059000000000000) rc-ok)

(defipc-command "nn::psm::IPsmServer" 17 "GetBatteryChargeInfoFields"
  :outs ((out-raw (bytes #x54 4)))
  (sysh-zero-out out-raw 84)
  (out-put out-raw 4 100000)
  (out-put (+ out-raw 16) 4 (if (/= *si-psm-charging-en* 0) psm-charger-regular 0))
  (out-put (+ out-raw 24) 4 25000)
  (out-put (+ out-raw 28) 4 4200)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 18 "GetBatteryChargeCalibratedEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (psm-give-event *psm-cal-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::psm::IPsmServer" 19 "Cmd19"
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 20 "Cmd20"
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 22 "Cmd22"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 23 "Cmd23"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 24 "Cmd24"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::psm::IPsmServer" 25 "Cmd25"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::psm::IPsmServer" 26 "Cmd26"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 27 "Cmd27"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::psm::IPsmSession" 1 "UnbindStateChangeEvent"
  (let ((ev (aref *psm-ses-ev* self)))
    (declare (type (unsigned-byte 32) ev))
    (when (< ev event-max)
      (event-unref ev)
      (setf (aref *psm-ses-ev* self) event-max)))
  (setf (aref *psm-ses-charger-en* self) 0 (aref *psm-ses-supply-en* self) 0
        (aref *psm-ses-volt-en* self) 0 (aref *psm-ses-cmd5-en* self) 0)
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 2 "SetChargerTypeChangeEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setf (aref *psm-ses-charger-en* self) (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 3 "SetPowerSupplyChangeEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setf (aref *psm-ses-supply-en* self) (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 4 "SetBatteryVoltageStateChangeEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setf (aref *psm-ses-volt-en* self) (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 5 "Cmd5"
  :args ((in-raw (bytes #x1 1)))
  (setf (aref *psm-ses-cmd5-en* self) (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::psm::IPsmServer" 0 "GetBatteryChargePercentage"
  :outs ((percentage u32))
  (setq percentage 100)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 1 "GetChargerType"
  :outs ((charger-type "nn::psm::ChargerType"))
  (setq charger-type psm-charger-regular)
  rc-ok)

;; UNVERIFIED: full regular-charger power/battery defaults
(defipc-command "nn::psm::IPsmServer" 4 "IsBatteryChargingEnabled"
  :outs ((enabled b8))
  (setq enabled *si-psm-charging-en*)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 5 "AcquireControllerPowerSupply"
  (setq *si-psm-ctrl-power-refs* (wrap 32 (+ *si-psm-ctrl-power-refs* 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 6 "ReleaseControllerPowerSupply"
  (when (> *si-psm-ctrl-power-refs* 0)
    (setq *si-psm-ctrl-power-refs* (- *si-psm-ctrl-power-refs* 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 7 "OpenSession"
  :out-objects ((session "nn::psm::IPsmSession"))
  (psm-ses-gc)
  (let ((o (obj-new (iface-of "nn::psm::IPsmSession") (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max)
        rc-out-of-handles
        (progn
          (setf (aref *obj-data* o) 0
                (aref *psm-ses-ev* o) event-max
                (aref *psm-ses-charger-en* o) 0 (aref *psm-ses-supply-en* o) 0
                (aref *psm-ses-volt-en* o) 0 (aref *psm-ses-cmd5-en* o) 0)
          (setq session (+ o 1))
          rc-ok))))

(defipc-command "nn::psm::IPsmServer" 12 "GetBatteryVoltageState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 14 "IsEnoughPowerSupplied"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 16 "GetBatteryChargeInfoEvent"
  :out-handles ((out-handle0 copy))
  (when (= *psm-info-ev* event-max)
    (setq *psm-info-ev* (event-new 0)))
  (if (= *psm-info-ev* event-max)
      rc-out-of-handles
      (progn
        (setq out-handle0 (event-new-handle *psm-info-ev*))
        (if (= out-handle0 0) rc-out-of-handles rc-ok))))

(defipc-command "nn::psm::IPsmSession" 0 "BindStateChangeEvent"
  :out-handles ((event copy))
  (when (= (aref *psm-ses-ev* self) event-max)
    (setf (aref *psm-ses-ev* self) (event-new 0)))
  (let ((ev (aref *psm-ses-ev* self)))
    (declare (type (unsigned-byte 32) ev))
    (if (= ev event-max)
        rc-out-of-handles
        (progn
          (setq event (event-new-handle ev))
          (if (= event 0) rc-out-of-handles rc-ok)))))

;; UNVERIFIED: psm:manu commands promoted from stubs/psm.lisp
(defipc-interface "nn::psm::IPsmManufactureServer" :prefix "psmmanu" :services ("psm:manu") :fallback "stub_ok")

(defipc-command "nn::psm::IPsmManufactureServer" 0 "EnableVdd50StateControl"
  (setq *si-psm-vdd50-en* 1)
  rc-ok)

(defipc-command "nn::psm::IPsmManufactureServer" 1 "DisableVdd50StateControl"
  (setq *si-psm-vdd50-en* 0)
  rc-ok)

(defipc-command "nn::psm::IPsmManufactureServer" 2 "SetVdd50State"
  :args ((state u8))
  (setq *si-psm-vdd50-state* (if (/= state 0) 1 0))
  rc-ok)
