;;;; hshl.lisp - Horizon hshl IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for hshl promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *sh-hshl-abn-temp* *sh-hshl-chg-type* *sh-hshl-pct* *sh-hshl-raw-pct* *sh-hshl-volt-lvl*
        *hshl-br-ev* *hshl-chg-ev* *hshl-clk-ev* *hshl-thm-ev* *hshl-vsys-ev*)
  (type (unsigned-byte 64) *sh-hshl-clk-rate*)
  (type (unsigned-byte 8) *sh-hshl-bridge-pwr*)
)

(defparameter *sh-hshl-abn-temp* 0)
(defparameter *sh-hshl-bridge-pwr* 0)
(defparameter *sh-hshl-chg-type* 1)
(defparameter *sh-hshl-clk-rate* 0)
(defparameter *sh-hshl-pct* 100)
(defparameter *sh-hshl-raw-pct* 100000)
(defparameter *sh-hshl-volt-lvl* 4100)
(defparameter *hshl-br-ev* event-max)
(defparameter *hshl-chg-ev* event-max)
(defparameter *hshl-clk-ev* event-max)
(defparameter *hshl-thm-ev* event-max)
(defparameter *hshl-vsys-ev* event-max)

(defun hshl-reset ()
  "reset hshl batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-hshl-abn-temp* 0 *sh-hshl-bridge-pwr* 0 *sh-hshl-chg-type* 1 *sh-hshl-clk-rate* 0 *sh-hshl-pct* 100 *sh-hshl-raw-pct* 100000 *sh-hshl-volt-lvl* 4100
        *hshl-br-ev* event-max *hshl-chg-ev* event-max *hshl-clk-ev* event-max
        *hshl-thm-ev* event-max *hshl-vsys-ev* event-max)
  nil)

(defipc-interface "nn::hshl::IBridgeSession" :prefix "hshl-br" :fallback "stub_ok")
(defipc-interface "nn::hshl::IChargeSession" :prefix "hshl-chg" :fallback "stub_ok")
(defipc-interface "nn::hshl::IChargeSetterSession" :prefix "hshl-chgs" :fallback "stub_ok")
(defipc-interface "nn::hshl::IClockSession" :prefix "hshl-clk" :fallback "stub_ok")
(defipc-interface "nn::hshl::IManager" :prefix "hshl-mgr" :services ("hshl:sys") :fallback "stub_ok")
(defipc-interface "nn::hshl::ISetterManager" :prefix "hshl-smgr" :services ("hshl:set") :fallback "stub_ok")
(defipc-interface "nn::hshl::IThermalSession" :prefix "hshl-thm" :fallback "stub_ok")
(defipc-interface "nn::hshl::IThermalSetterSession" :prefix "hshl-thms" :fallback "stub_ok")
(defipc-interface "nn::hshl::IVsysVoltageSession" :prefix "hshl-vsys" :fallback "stub_ok")

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::hshl::IBridgeSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *hshl-br-ev* event-max) (setq *hshl-br-ev* (event-new 0)))
  (if (= *hshl-br-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *hshl-br-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::hshl::IChargeSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *hshl-chg-ev* event-max) (setq *hshl-chg-ev* (event-new 0)))
  (if (= *hshl-chg-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *hshl-chg-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::hshl::IChargeSession" 1 "SetStateChangeSet"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 0 "SetBatteryPercentage"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-hshl-pct* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 1 "SetRawBatteryPercentage"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-hshl-raw-pct* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 2 "SetChargerType"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-hshl-chg-type* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 3 "SetBatteryVoltageLevel"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-hshl-volt-lvl* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 4 "Cmd4"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 5 "Cmd5"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 6 "Cmd6"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 7 "Cmd7"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::hshl::IClockSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *hshl-clk-ev* event-max) (setq *hshl-clk-ev* (event-new 0)))
  (if (= *hshl-clk-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *hshl-clk-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::hshl::IManager" 0 "GetBatteryPercentage"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-pct*) rc-ok)

(defipc-command "nn::hshl::IManager" 1 "GetChargerType"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-chg-type*) rc-ok)

(defipc-command "nn::hshl::IManager" 2 "OpenChargeSession"
  :out-objects ((out-obj0 "nn::hshl::IChargeSession"))
  (sysmisc-give out-obj0 "nn::hshl::IChargeSession"))

(defipc-command "nn::hshl::IManager" 3 "GetRawBatteryPercentage"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-raw-pct*) rc-ok)

(defipc-command "nn::hshl::IManager" 4 "GetBatteryVoltageLevel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-volt-lvl*) rc-ok)

(defipc-command "nn::hshl::IManager" 5 "OpenThermalSession"
  :out-objects ((out-obj0 "nn::hshl::IThermalSession"))
  (sysmisc-give out-obj0 "nn::hshl::IThermalSession"))

(defipc-command "nn::hshl::IManager" 6 "GetAbnormalTemperatureSet"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-abn-temp*) rc-ok)

(defipc-command "nn::hshl::IManager" 7 "OpenClockSession"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::hshl::IClockSession"))
  (sysmisc-give out-obj0 "nn::hshl::IClockSession"))

(defipc-command "nn::hshl::IManager" 8 "GetClockRate"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-hshl-clk-rate*) rc-ok)

(defipc-command "nn::hshl::IManager" 9 "OpenBridgeSession"
  :out-objects ((out-obj0 "nn::hshl::IBridgeSession"))
  (sysmisc-give out-obj0 "nn::hshl::IBridgeSession"))

(defipc-command "nn::hshl::IManager" 10 "GetBridgePowerSupply"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-hshl-bridge-pwr*) rc-ok)

(defipc-command "nn::hshl::IManager" 11 "OpenVsysVoltageSession"
  :out-objects ((out-obj0 "nn::hshl::IVsysVoltageSession"))
  (sysmisc-give out-obj0 "nn::hshl::IVsysVoltageSession"))

(defipc-command "nn::hshl::IManager" 12 "GetIsBatteryEnoughForFullAwake"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::hshl::IManager" 13 "GetIsCharging"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::hshl::IManager" 14 "Cmd14"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hshl::IManager" 15 "Cmd15"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hshl::ISetterManager" 0 "OpenChargeSession_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::hshl::IChargeSetterSession"))
  (sysmisc-give out-obj0 "nn::hshl::IChargeSetterSession"))

(defipc-command "nn::hshl::ISetterManager" 1 "OpenThermalSession_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::hshl::IThermalSetterSession"))
  (sysmisc-give out-obj0 "nn::hshl::IThermalSetterSession"))

(defipc-command "nn::hshl::ISetterManager" 2 "SetClockRate"
  :args ((in-raw (bytes #x10 8)))
  (setq *sh-hshl-clk-rate* (wr64 (+ in-raw 8))) rc-ok)

(defipc-command "nn::hshl::ISetterManager" 3 "SetBridgePowerSupply"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-hshl-bridge-pwr* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::hshl::ISetterManager" 4 "Cmd4"
  rc-ok)

(defipc-command "nn::hshl::ISetterManager" 5 "Cmd5"
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::hshl::IThermalSession" 0 "GetAbnormalTemperatureEvent"
  :out-handles ((out-handle0 copy))
  (when (= *hshl-thm-ev* event-max) (setq *hshl-thm-ev* (event-new 0)))
  (if (= *hshl-thm-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *hshl-thm-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::hshl::IThermalSession" 1 "SetAbnormalTemperatureEventMask"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hshl::IThermalSetterSession" 0 "SetAbnormalTemperatureSet"
  :args ((in-raw (bytes #x8 8)))
  (setq *sh-hshl-abn-temp* (wr32 (+ in-raw 4))) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::hshl::IVsysVoltageSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *hshl-vsys-ev* event-max) (setq *hshl-vsys-ev* (event-new 0)))
  (if (= *hshl-vsys-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *hshl-vsys-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))
