;;;; psm.lisp - Horizon psm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for psm promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant psm-charger-regular 1)

(declaim
  (type (unsigned-byte 8) *si-psm-charging-en* *si-psm-fast-chg* *si-psm-power-emu* *si-psm-vdd50-en* *si-psm-vdd50-state*)
)

(defparameter *si-psm-charging-en* 1)
(defparameter *si-psm-fast-chg* 1)
(defparameter *si-psm-power-emu* 0)
(defparameter *si-psm-vdd50-en* 0)
(defparameter *si-psm-vdd50-state* 0)

(defun psm-reset ()
  "reset psm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-psm-charging-en* 1 *si-psm-fast-chg* 1 *si-psm-power-emu* 0
        *si-psm-vdd50-en* 0 *si-psm-vdd50-state* 0)
  nil)

(defipc-command "nn::psm::IPsmServer" 2 "EnableBatteryCharging"
  (setq *si-psm-charging-en* 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 3 "DisableBatteryCharging"
  (setq *si-psm-charging-en* 0) rc-ok)

(defipc-command "nn::psm::IPsmServer" 8 "EnableEnoughPowerChargeEmulation"
  (setq *si-psm-power-emu* 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 9 "DisableEnoughPowerChargeEmulation"
  (setq *si-psm-power-emu* 0) rc-ok)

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
  (sysh-zero-out out-raw 84) (out-put out-raw 4 100000) (out-put (+ out-raw 16) 4 1) (out-put (+ out-raw 24) 4 25000) (out-put (+ out-raw 28) 4 4200) rc-ok)

(defipc-command "nn::psm::IPsmServer" 18 "GetBatteryChargeCalibratedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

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
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 2 "SetChargerTypeChangeEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 3 "SetPowerSupplyChangeEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 4 "SetBatteryVoltageStateChangeEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 5 "Cmd5"
  :args ((in-raw (bytes #x1 1)))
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
  (setq enabled 1)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 5 "AcquireControllerPowerSupply"
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 6 "ReleaseControllerPowerSupply"
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 7 "OpenSession"
  :out-objects ((session "nn::psm::IPsmSession"))
  (misc-give session "nn::psm::IPsmSession"))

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
  (misc-event out-handle0))

(defipc-command "nn::psm::IPsmSession" 0 "BindStateChangeEvent"
  :out-handles ((event copy))
  (misc-event event))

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
