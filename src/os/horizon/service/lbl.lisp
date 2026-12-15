;;;; lbl.lisp - Horizon lbl IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for lbl promoted from service/stubs.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 32) *lbl-brightness* *lbl-applied-brightness* *lbl-saved-brightness*))

(declaim (type (unsigned-byte 8) *lbl-backlight-on* *lbl-dimming* *lbl-auto*
               *lbl-saved-backlight-on* *lbl-saved-dimming* *lbl-saved-auto*))

(defparameter *lbl-brightness* #x3F000000)

(defparameter *lbl-applied-brightness* #x3F000000)

(defparameter *lbl-saved-brightness* #x3F000000)

(defparameter *lbl-backlight-on* 1)

(defparameter *lbl-saved-backlight-on* 1)

(defparameter *lbl-dimming* 1)

(defparameter *lbl-saved-dimming* 1)

(defparameter *lbl-auto* 0)

(defparameter *lbl-saved-auto* 0)

(declaim
  (type (unsigned-byte 32) *sh-lbl-als* *sh-lbl-amap0* *sh-lbl-amap1* *sh-lbl-amap2* *sh-lbl-delay0* *sh-lbl-delay1* *sh-lbl-map0* *sh-lbl-map1* *sh-lbl-map2* *sh-lbl-vr-bright*)
  (type (unsigned-byte 8) *sh-lbl-vr-on*)
)

(defparameter *sh-lbl-als* 0)
(defparameter *sh-lbl-amap0* 0)
(defparameter *sh-lbl-amap1* 0)
(defparameter *sh-lbl-amap2* 0)
(defparameter *sh-lbl-delay0* 0)
(defparameter *sh-lbl-delay1* 0)
(defparameter *sh-lbl-map0* 0)
(defparameter *sh-lbl-map1* 0)
(defparameter *sh-lbl-map2* 0)
(defparameter *sh-lbl-vr-bright* #x3F000000)
(defparameter *sh-lbl-vr-on* 0)

(defun lbl-reset ()
  "reset lbl batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-lbl-als* 0 *sh-lbl-amap0* 0 *sh-lbl-amap1* 0 *sh-lbl-amap2* 0 *sh-lbl-delay0* 0 *sh-lbl-delay1* 0 *sh-lbl-map0* 0 *sh-lbl-map1* 0 *sh-lbl-map2* 0 *sh-lbl-vr-bright* #x3F000000 *sh-lbl-vr-on* 0)
  (setq *lbl-brightness* #x3F000000 *lbl-applied-brightness* #x3F000000
        *lbl-saved-brightness* #x3F000000
        *lbl-backlight-on* 1 *lbl-saved-backlight-on* 1
        *lbl-dimming* 1 *lbl-saved-dimming* 1
        *lbl-auto* 0 *lbl-saved-auto* 0)
  nil)

(defipc-command "nn::lbl::detail::ILblController" 0 "SaveCurrentSetting"
  (setq *lbl-saved-brightness* *lbl-brightness*
        *lbl-saved-backlight-on* *lbl-backlight-on*
        *lbl-saved-dimming* *lbl-dimming*
        *lbl-saved-auto* *lbl-auto*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 1 "LoadCurrentSetting"
  (setq *lbl-brightness* *lbl-saved-brightness*
        *lbl-backlight-on* *lbl-saved-backlight-on*
        *lbl-dimming* *lbl-saved-dimming*
        *lbl-auto* *lbl-saved-auto*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 9 "EnableDimming"
  (setq *lbl-dimming* 1) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 10 "DisableDimming"
  (setq *lbl-dimming* 0) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 12 "EnableAutoBrightnessControl"
  (setq *lbl-auto* 1) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 13 "DisableAutoBrightnessControl"
  (setq *lbl-auto* 0) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 15 "SetAmbientLightSensorValue"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-lbl-als* (wr32 in-raw)) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 16 "GetAmbientLightSensorValue"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 4 *sh-lbl-als*) (out-put (+ out-raw 4) 4 0) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 17 "SetBrightnessReflectionDelayLevel"
  :args ((in-raw (bytes #x8 8)))
  (setq *sh-lbl-delay0* (wr32 in-raw) *sh-lbl-delay1* (wr32 (+ in-raw 4))) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 18 "GetBrightnessReflectionDelayLevel"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((kind (wr32 in-raw)))
    (declare (type (unsigned-byte 32) kind))
    (out-put out-raw 4 (if (= kind 1) *sh-lbl-delay1* *sh-lbl-delay0*)))
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 19 "SetCurrentBrightnessMapping"
  :args ((in-raw (bytes #xC 4)))
  (setq *sh-lbl-map0* (wr32 in-raw) *sh-lbl-map1* (wr32 (+ in-raw 4)) *sh-lbl-map2* (wr32 (+ in-raw 8))) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 20 "GetCurrentBrightnessMapping"
  :outs ((out-raw (bytes #xC 4)))
  (out-put out-raw 4 *sh-lbl-map0*) (out-put (+ out-raw 4) 4 *sh-lbl-map1*) (out-put (+ out-raw 8) 4 *sh-lbl-map2*) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 21 "SetCurrentAmbientLightSensorMapping"
  :args ((in-raw (bytes #xC 4)))
  (setq *sh-lbl-amap0* (wr32 in-raw) *sh-lbl-amap1* (wr32 (+ in-raw 4)) *sh-lbl-amap2* (wr32 (+ in-raw 8))) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 22 "GetCurrentAmbientLightSensorMapping"
  :outs ((out-raw (bytes #xC 4)))
  (out-put out-raw 4 *sh-lbl-amap0*) (out-put (+ out-raw 4) 4 *sh-lbl-amap1*) (out-put (+ out-raw 8) 4 *sh-lbl-amap2*) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 23 "IsAmbientLightSensorAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 24 "SetCurrentBrightnessSettingForVrMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-lbl-vr-bright* (wr32 in-raw)) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 25 "GetCurrentBrightnessSettingForVrMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-lbl-vr-bright*) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 26 "EnableVrMode"
  (setq *sh-lbl-vr-on* 1) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 27 "DisableVrMode"
  (setq *sh-lbl-vr-on* 0) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 28 "IsVrModeEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-lbl-vr-on*) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 29 "IsAutoBrightnessControlSupported"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::lbl::detail::ILblController" 2 "SetCurrentBrightnessSetting"
  :args ((in-raw (bytes #x4 4)))
  (setq *lbl-brightness* (wr32 in-raw))
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 3 "GetCurrentBrightnessSetting"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *lbl-brightness*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 4 "ApplyCurrentBrightnessSettingToBacklight"
  (setq *lbl-applied-brightness* *lbl-brightness*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 5 "GetBrightnessSettingAppliedToBacklight"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *lbl-applied-brightness*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 6 "SwitchBacklightOn"
  :args ((in-raw (bytes #x8 8)))
  (setq *lbl-backlight-on* 1)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 7 "SwitchBacklightOff"
  :args ((in-raw (bytes #x8 8)))
  (setq *lbl-backlight-on* 0)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 8 "GetBacklightSwitchStatus"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *lbl-backlight-on*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 11 "IsDimmingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *lbl-dimming*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 14 "IsAutoBrightnessControlEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *lbl-auto*)
  rc-ok)
