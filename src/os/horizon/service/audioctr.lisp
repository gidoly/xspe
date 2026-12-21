;;;; audioctr.lisp - Horizon audioctr IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for audioctr promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (simple-array (unsigned-byte 32) (16)) *audctl-vol*)
  (type (simple-array (unsigned-byte 32) (4)) *audctl-mode*)
  (type (simple-array (unsigned-byte 8) (16)) *audctl-mute*)
  (type (unsigned-byte 64) *audctl-hp-safeguard-rem* *audctl-vol-long-press*)
  (type (unsigned-byte 32) *audctl-default-target* *audctl-hp-level* *audctl-output-target* *audctl-force-mute-policy* *audctl-output-channels* *si-audctl-master-vol* *si-audctl-target*
        *audctl-conn-ev* *audctl-target-ev* *audctl-vol-pr-ev* *audctl-ch-pr-ev* *audctl-tgt-pr-ev* *audctl-ch-pr2-ev*)
  (type (unsigned-byte 8) *audctl-input-force* *audctl-mono* *audctl-hp-safeguard-en* *si-audctl-automute*)
)

(defparameter *audctl-default-target* 1)
(defparameter *audctl-force-mute-policy* 0)
(defparameter *audctl-hp-level* 0)
(defparameter *audctl-hp-safeguard-en* 0)
(defparameter *audctl-hp-safeguard-rem* 0)
(defparameter *audctl-input-force* 0)
(defparameter *audctl-mode* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *audctl-mono* 0)
(defparameter *audctl-mute* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *audctl-output-channels* 2)
(defparameter *audctl-output-target* 1)
(defparameter *audctl-vol* (make-array 16 :element-type '(unsigned-byte 32) :initial-element #x3F800000))
(defparameter *audctl-vol-long-press* 0)
(defparameter *si-audctl-automute* 0)
(defparameter *si-audctl-master-vol* #x3F800000)
(defparameter *si-audctl-target* 1)
(defparameter *audctl-conn-ev* event-max)
(defparameter *audctl-target-ev* event-max)
(defparameter *audctl-vol-pr-ev* event-max)
(defparameter *audctl-ch-pr-ev* event-max)
(defparameter *audctl-tgt-pr-ev* event-max)
(defparameter *audctl-ch-pr2-ev* event-max)

(defun audioctr-reset ()
  "reset audioctr batch HLE state at boot (services-reset, hooks.lisp)"
  (dotimes (i 4) (setf (aref *audctl-mode* i) 1))
  (dotimes (i 16) (setf (aref *audctl-vol* i) #x3F800000 (aref *audctl-mute* i) 0))
  (setq *audctl-default-target* 1 *audctl-force-mute-policy* 0 *audctl-hp-level* 0 *audctl-hp-safeguard-en* 0 *audctl-hp-safeguard-rem* 0 *audctl-input-force* 0 *audctl-mono* 0 *audctl-output-channels* 2 *audctl-output-target* 1 *audctl-vol-long-press* 0 *si-audctl-automute* 0 *si-audctl-master-vol* #x3F800000 *si-audctl-target* 1
        *audctl-conn-ev* event-max *audctl-target-ev* event-max *audctl-vol-pr-ev* event-max
        *audctl-ch-pr-ev* event-max *audctl-tgt-pr-ev* event-max *audctl-ch-pr2-ev* event-max)
  nil)

(defipc-command "nn::audioctrl::detail::IAudioController" 0 "GetTargetVolume"
  :args ((target u32))
  :outs ((volume f32))
  (setq volume (if (< target 16) (aref *audctl-vol* target) #x3F800000)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 1 "SetTargetVolume"
  :args ((target u32) (volume f32))
  (when (< target 16) (setf (aref *audctl-vol* target) volume)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 2 "GetTargetVolumeMin"
  :outs ((volume f32))
  (setq volume 0) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 3 "GetTargetVolumeMax"
  :outs ((volume f32))
  (setq volume #x3F800000) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 4 "IsTargetMute"
  :args ((target u32))
  :outs ((mute b8))
  (setq mute (if (< target 16) (aref *audctl-mute* target) 0)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 5 "SetTargetMute"
  :args ((in-raw (bytes #x8 8)))
  (let ((target (wr32 in-raw)) (mute (wr8 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) target) (type (unsigned-byte 8) mute))
    (when (< target 16) (setf (aref *audctl-mute* target) (if (/= mute 0) 1 0)))
    rc-ok))

(defipc-command "nn::audioctrl::detail::IAudioController" 7 "SetDefaultTarget"
  :args ((in-raw (bytes #x18 8)))
  (setq *audctl-default-target* (wr32 in-raw)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 8 "GetDefaultTarget"
  :outs ((target u32))
  (setq target *audctl-default-target*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 9 "GetAudioOutputMode"
  :args ((target u32))
  :outs ((mode u32))
  (setq mode (if (< target 4) (aref *audctl-mode* target) 1)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 10 "SetAudioOutputMode"
  :args ((in-raw (bytes #x8 8)))
  (let ((target (wr32 in-raw)) (mode (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) target mode))
    (when (< target 4) (setf (aref *audctl-mode* target) mode))
    rc-ok))

(defipc-command "nn::audioctrl::detail::IAudioController" 13 "GetOutputModeSetting"
  :args ((target u32))
  :outs ((mode u32))
  (setq mode (if (< target 4) (aref *audctl-mode* target) 1)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 14 "SetOutputModeSetting"
  :args ((in-raw (bytes #x8 8)))
  (let ((target (wr32 in-raw)) (mode (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) target mode))
    (when (< target 4) (setf (aref *audctl-mode* target) mode))
    rc-ok))

(defipc-command "nn::audioctrl::detail::IAudioController" 15 "SetOutputTarget"
  :args ((target u32))
  (setq *audctl-output-target* target) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 16 "SetInputTargetForceEnabled"
  :args ((enabled b8))
  (setq *audctl-input-force* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 17 "SetHeadphoneOutputLevelMode"
  :args ((mode u32))
  (setq *audctl-hp-level* mode) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 18 "GetHeadphoneOutputLevelMode"
  :outs ((mode u32))
  (setq mode *audctl-hp-level*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 19 "SetForceMonauralOutputModeEnabled"
  :args ((enabled b8))
  (setq *audctl-mono* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 20 "IsForceMonauralOutputModeEnabled"
  :outs ((enabled b8))
  (setq enabled *audctl-mono*) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::audioctrl::detail::IAudioController" 6 "IsTargetConnected"
  :out-handles ((out-handle0 copy))
  (when (= *audctl-conn-ev* event-max) (setq *audctl-conn-ev* (event-new 0)))
  (if (= *audctl-conn-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *audctl-conn-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::audioctrl::detail::IAudioController" 22 "NotifyHeadphoneVolumeWarningDisplayedEvent"
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 23 "SetSystemOutputMasterVolume"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-audctl-master-vol* (wr32 in-raw)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 24 "GetSystemOutputMasterVolume"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-audctl-master-vol*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 25 "GetAudioVolumeDataForPlayReport"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 30 "SetSpeakerAutoMuteEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-audctl-automute* (wr8 in-raw)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 31 "IsSpeakerAutoMuteEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-audctl-automute*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 32 "GetActiveOutputTarget"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-audctl-target*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 33 "GetTargetDeviceInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::audioctrl::detail::IAudioController" 34 "AcquireTargetNotification"
  :out-handles ((out-handle0 copy))
  (when (= *audctl-target-ev* event-max) (setq *audctl-target-ev* (event-new 0)))
  (if (= *audctl-target-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *audctl-target-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::audioctrl::detail::IAudioController" 40 "GetSystemInformationForDebug"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 42 "SetNativeVolumeForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 43 "Cmd43"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 5000 "Cmd5000"
  :out-objects ((out-obj0 "nn::audioctrl::detail::IAudioController"))
  (sysmisc-give out-obj0 "nn::audioctrl::detail::IAudioController"))

(defipc-command "nn::audioctrl::detail::IAudioController" 10100 "GetAudioVolumeDataForPlayReport_10100"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::audioctrl::detail::IAudioController" 10101 "BindAudioVolumeUpdateEventForPlayReport"
  :out-handles ((out-handle0 copy))
  (when (= *audctl-vol-pr-ev* event-max) (setq *audctl-vol-pr-ev* (event-new 0)))
  (if (= *audctl-vol-pr-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *audctl-vol-pr-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::audioctrl::detail::IAudioController" 10200 "Cmd10200"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 50003 "SetForceOverrideExternalDeviceNameForDebug"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 50004 "ClearForceOverrideExternalDeviceNameForDebug"
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 11 "SetForceMutePolicy"
  :args ((policy u32))
  (setq *audctl-force-mute-policy* policy) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 12 "GetForceMutePolicy"
  :outs ((policy u32))
  (setq policy *audctl-force-mute-policy*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 21 "GetAudioOutputTargetForPlayReport"
  :outs ((target u32))
  (setq target *audctl-output-target*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 26 "UpdateHeadphoneSettings"
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 27 "SetVolumeMappingTableForDev"
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 28 "GetAudioOutputChannelCountForPlayReport"
  :outs ((count u32))
  (setq count *audctl-output-channels*) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::audioctrl::detail::IAudioController" 29 "BindAudioOutputChannelCountUpdateEventForPlayReport"
  :out-handles ((out-handle0 copy))
  (when (= *audctl-ch-pr-ev* event-max) (setq *audctl-ch-pr-ev* (event-new 0)))
  (if (= *audctl-ch-pr-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *audctl-ch-pr-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::audioctrl::detail::IAudioController" 35 "SetHearingProtectionSafeguardTimerRemainingTimeForDebug"
  :args ((remaining u64))
  (setq *audctl-hp-safeguard-rem* remaining) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 36 "GetHearingProtectionSafeguardTimerRemainingTimeForDebug"
  :outs ((remaining u64))
  (setq remaining *audctl-hp-safeguard-rem*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 37 "SetHearingProtectionSafeguardEnabled"
  :args ((enabled b8))
  (setq *audctl-hp-safeguard-en* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 38 "IsHearingProtectionSafeguardEnabled"
  :outs ((enabled b8))
  (setq enabled *audctl-hp-safeguard-en*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 39 "IsHearingProtectionSafeguardMonitoringOutputForDebug"
  :outs ((monitoring b8))
  (setq monitoring *audctl-hp-safeguard-en*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 41 "SetVolumeButtonLongPressTime"
  :args ((duration u64))
  (setq *audctl-vol-long-press* duration) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 10000 "NotifyAudioOutputTargetForPlayReport"
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 10001 "NotifyAudioOutputChannelCountForPlayReport"
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 10002 "NotifyUnsupportedUsbOutputDeviceAttachedForPlayReport"
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::audioctrl::detail::IAudioController" 10102 "BindAudioOutputTargetUpdateEventForPlayReport"
  :out-handles ((out-handle0 copy))
  (when (= *audctl-tgt-pr-ev* event-max) (setq *audctl-tgt-pr-ev* (event-new 0)))
  (if (= *audctl-tgt-pr-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *audctl-tgt-pr-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::audioctrl::detail::IAudioController" 10103 "GetAudioOutputTargetForPlayReport_10103"
  :outs ((target u32))
  (setq target *audctl-output-target*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 10104 "GetAudioOutputChannelCountForPlayReport_10104"
  :outs ((count u32))
  (setq count *audctl-output-channels*) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::audioctrl::detail::IAudioController" 10105 "BindAudioOutputChannelCountUpdateEventForPlayReport_10105"
  :out-handles ((out-handle0 copy))
  (when (= *audctl-ch-pr2-ev* event-max) (setq *audctl-ch-pr2-ev* (event-new 0)))
  (if (= *audctl-ch-pr2-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *audctl-ch-pr2-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::audioctrl::detail::IAudioController" 10106 "GetDefaultAudioOutputTargetForPlayReport"
  :outs ((target u32))
  (setq target *audctl-default-target*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 50000 "SetAnalogInputBoostGainForPrototyping"
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 50001 "OverrideDefaultTargetForDebug"
  :args ((target u32))
  (setq *audctl-default-target* target) rc-ok)
