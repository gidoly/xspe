;;;; omm.lisp - Horizon omm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for omm promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 8) *si-kv-17* *si-omm-op-mode*)
  (type (unsigned-byte 32) *omm-cradle-fw-ev* *omm-res-ev* *omm-hdcp-fail-ev*
        *omm-hdcp-state-ev* *omm-awake-ev* *omm-cradle-ev*)
)

(defparameter *si-kv-17* 0)
(defparameter *si-omm-op-mode* 0)
(defparameter *omm-cradle-fw-ev* event-max)
(defparameter *omm-res-ev* event-max)
(defparameter *omm-hdcp-fail-ev* event-max)
(defparameter *omm-hdcp-state-ev* event-max)
(defparameter *omm-awake-ev* event-max)
(defparameter *omm-cradle-ev* event-max)

(defun omm-reset ()
  "reset omm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-kv-17* 0 *si-omm-op-mode* 0
        *omm-cradle-fw-ev* event-max *omm-res-ev* event-max *omm-hdcp-fail-ev* event-max
        *omm-hdcp-state-ev* event-max *omm-awake-ev* event-max *omm-cradle-ev* event-max)
  nil)

(defipc-interface "nn::omm::detail::ICradleFirmwareUpdater" :prefix "si-omm-icradlefir" :fallback "stub_ok")
(defipc-interface "nn::omm::srv::IDisplayLayerControl" :prefix "si-omm-idisplayla" :fallback "stub_ok")

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 0 "Start"
  rc-ok)

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 1 "Finish"
  rc-ok)

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 2 "GetUpdateDeviceStatus"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 3 "GetUpdateProgress"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 4 "GetUpdateDeviceStatusChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *omm-cradle-fw-ev* event-max) (setq *omm-cradle-fw-ev* (event-new 0)))
  (if (= *omm-cradle-fw-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *omm-cradle-fw-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 5 "GetUpdateProgress2"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 2 "EnableAudioVisual"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 3 "DisableAudioVisual"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 4 "EnterSleepAndWait"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 6 "FadeInDisplay"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 7 "FadeOutDisplay"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 8 "GetCradleFwVersion"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 9 "NotifyCecSettingsChanged"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 10 "SetOperationModePolicy"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::omm::detail::IOperationModeManager" 12 "GetDefaultDisplayResolutionChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *omm-res-ev* event-max) (setq *omm-res-ev* (event-new 0)))
  (if (= *omm-res-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *omm-res-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::omm::detail::IOperationModeManager" 13 "UpdateDefaultDisplayResolution"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 14 "ShouldSleepOnBoot"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 15 "NotifyHdcpApplicationExecutionStarted"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 16 "NotifyHdcpApplicationExecutionFinished"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 17 "NotifyHdcpApplicationDrawingStarted"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 18 "NotifyHdcpApplicationDrawingFinished"
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::omm::detail::IOperationModeManager" 19 "GetHdcpAuthenticationFailedEvent"
  :out-handles ((out-handle0 copy))
  (when (= *omm-hdcp-fail-ev* event-max) (setq *omm-hdcp-fail-ev* (event-new 0)))
  (if (= *omm-hdcp-fail-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *omm-hdcp-fail-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::omm::detail::IOperationModeManager" 20 "GetHdcpAuthenticationFailedEmulationEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 21 "SetHdcpAuthenticationFailedEmulation"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::omm::detail::IOperationModeManager" 22 "GetHdcpStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *omm-hdcp-state-ev* event-max) (setq *omm-hdcp-state-ev* (event-new 0)))
  (if (= *omm-hdcp-state-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *omm-hdcp-state-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::omm::detail::IOperationModeManager" 23 "GetHdcpState"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 24 "ShowCardUpdateProcessing"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 25 "SetApplicationCecSettingsAndNotifyChanged"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 26 "GetOperationModeSystemInfo"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::omm::detail::IOperationModeManager" 27 "GetAppletFullAwakingSystemEvent"
  :out-handles ((out-handle0 copy))
  (when (= *omm-awake-ev* event-max) (setq *omm-awake-ev* (event-new 0)))
  (if (= *omm-awake-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *omm-awake-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::omm::detail::IOperationModeManager" 28 "CreateCradleFirmwareUpdater"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::omm::detail::ICradleFirmwareUpdater"))
  (sysmisc-give out-obj0 "nn::omm::detail::ICradleFirmwareUpdater"))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::omm::detail::IOperationModeManager" 29 "GetCradleStatusChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *omm-cradle-ev* event-max) (setq *omm-cradle-ev* (event-new 0)))
  (if (= *omm-cradle-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *omm-cradle-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::omm::detail::IOperationModeManager" 40 "GetAudioMode"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-17*) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 41 "SetAudioMode"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-17* (wr8 in-raw)) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 50 "GetDisplayResolution"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 300 "Cmd300"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 301 "Cmd301"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 500 "LblSwitchBacklightOnForAm"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 501 "LblSwitchBacklightOffForAm"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 900 "HideStartupLogo"
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 100 "CreateIndirectLayer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 101 "DestroyIndirectLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 110 "CreateIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 111 "DestroyIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 200 "Deactivate"
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 210 "Activate"
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 300 "IsActivated"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 301 "CreateLayer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 302 "DestroyLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 303 "GetLayerType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 304 "GetLayerTargetKind"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 305 "GetLayerSourceKind"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 306 "SetLayerType_1"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 307 "SetLayerType_2"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 308 "SetLayerType_3"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 309 "SetLayerType_4"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 310 "SetLayerType_5"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 311 "SetLayerTarget_1"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 312 "SetLayerTarget_3_Value"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 313 "SetLayerTarget_2"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 314 "SetLayerSource_1"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 315 "SetLayerSource_2"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 316 "ImportSharedBuffer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 330 "SetLayerForeground"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 340 "GetLayerManagedLayerId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 341 "GetLayerSubManagedLayerId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 342 "GetLayerIndirectProducerId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 343 "GetLayerSharedLayerId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 344 "SetLayerOrder"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 345 "SetLayerZ"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 346 "SetLayerTransparent"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 350 "SetLayerTransitionPending"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 351 "SetLayerConductor"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 360 "SetLayerOpaqueOnSecondary"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 361 "SetLayerTransparentOnSecondary"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 370 "SetLayerOpaqueOnPrimary"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 371 "SetLayerTransparentOnPrimary"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 400 "SetFillScreenVisible"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 410 "SetFillScreenColor"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 500 "InitializeApplicationCopyrightSharedBuffer"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 501 "FinalizeApplicationCopyrightSharedBuffer"
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 510 "SetApplicationCopyrightImage"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 520 "HasApplicationCopyrightImage"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 540 "SetApplicationCopyrightVisible"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 610 "ProcessScreenShotRequest"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 611 "CancelScreenShotRequest"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 612 "FailScreenShotRequest"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 700 "GetScreenImageSlot"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 701 "IsScreenImageEnabled"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 710 "CaptureForegroundLayer"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 711 "CaptureLayer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 720 "CopyImageFromCaptureBuffer"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 721 "FillScreenImage"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 722 "CopyScreenImage"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 800 "GetFullHdResolution"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 810 "SetDisplayMagnification"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 900 "Cmd900"
  :buffers ((buf0 #x45))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::omm::detail::IOperationModeManager" 0 "GetOperationMode"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *am-docked*)
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 1 "GetOperationModeChangeEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::omm::detail::IOperationModeManager" 5 "GetCradleStatus"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *am-docked*)
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 11 "GetDefaultDisplayResolution"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 4 (if (/= *am-docked* 0) 1920 1280))
  (out-put (+ out-raw 4) 4 (if (/= *am-docked* 0) 1080 720))
  rc-ok)
