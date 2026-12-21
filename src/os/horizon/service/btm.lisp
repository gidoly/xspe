;;;; btm.lisp - Horizon btm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for btm promoted from service/stubs.

(in-package :os.horizon.service)

(defmacro btm-give-event (success event)
  `(progn (setq ,success 1) (misc-event ,event)))

(defmacro btm-give-ev (out-handle slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles (progn (setq ,out-handle ,h) rc-ok)))))))

(declaim
  (type (unsigned-byte 32) *si-kv-4*
        *btm-dev-cond-ev* *btm-dev-info-ev* *btm-awake-req-ev* *btm-conn-trig-ev*
        *btm-ble-scan-ev* *btm-ble-conn-ev* *btm-ble-pair-ev* *btm-ble-svc-disc-ev*
        *btm-ble-mtu-ev* *btm-ble-conn-param-ev* *btm-audio-conn-ev* *btm-conn-disallow-ev*
        *btm-pair-count-ev* *btm-dbg-disc-ev* *btm-syscore-radio-ev* *btm-syscore-pad-pair-ev*
        *btm-syscore-audio-conn-ev* *btm-syscore-audio-info-ev*)
  (type (unsigned-byte 8) *si-btm-radio-on*)
)

(defparameter *si-btm-radio-on* 1)
(defparameter *si-kv-4* 0)
(defparameter *btm-dev-cond-ev* event-max)
(defparameter *btm-dev-info-ev* event-max)
(defparameter *btm-awake-req-ev* event-max)
(defparameter *btm-conn-trig-ev* event-max)
(defparameter *btm-ble-scan-ev* event-max)
(defparameter *btm-ble-conn-ev* event-max)
(defparameter *btm-ble-pair-ev* event-max)
(defparameter *btm-ble-svc-disc-ev* event-max)
(defparameter *btm-ble-mtu-ev* event-max)
(defparameter *btm-ble-conn-param-ev* event-max)
(defparameter *btm-audio-conn-ev* event-max)
(defparameter *btm-conn-disallow-ev* event-max)
(defparameter *btm-pair-count-ev* event-max)
(defparameter *btm-dbg-disc-ev* event-max)
(defparameter *btm-syscore-radio-ev* event-max)
(defparameter *btm-syscore-pad-pair-ev* event-max)
(defparameter *btm-syscore-audio-conn-ev* event-max)
(defparameter *btm-syscore-audio-info-ev* event-max)

(defun btm-reset ()
  "reset btm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-btm-radio-on* 1 *si-kv-4* 0
        *btm-dev-cond-ev* event-max *btm-dev-info-ev* event-max
        *btm-awake-req-ev* event-max *btm-conn-trig-ev* event-max
        *btm-ble-scan-ev* event-max *btm-ble-conn-ev* event-max
        *btm-ble-pair-ev* event-max *btm-ble-svc-disc-ev* event-max
        *btm-ble-mtu-ev* event-max *btm-ble-conn-param-ev* event-max
        *btm-audio-conn-ev* event-max *btm-conn-disallow-ev* event-max
        *btm-pair-count-ev* event-max *btm-dbg-disc-ev* event-max
        *btm-syscore-radio-ev* event-max *btm-syscore-pad-pair-ev* event-max
        *btm-syscore-audio-conn-ev* event-max *btm-syscore-audio-info-ev* event-max)
  nil)

(defipc-interface "nn::btm::IBtm" :prefix "si-btm-ibtm" :fallback "stub_ok")
(defipc-interface "nn::btm::IBtmDebug" :prefix "si-btm-ibtmdebug" :services ("btm:dbg") :fallback "stub_ok")
(defipc-interface "nn::btm::IBtmSystem" :prefix "si-btm-ibtmsystem" :services ("btm:sys") :fallback "stub_ok")
(defipc-interface "nn::btm::IBtmSystemCore" :prefix "si-btm-ibtmsystem-2" :fallback "stub_ok")

(defipc-command "nn::btm::IBtm" 0 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 1 "GetHostDeviceProperty"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 2 "AcquireDeviceConditionEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-dev-cond-ev*))

(defipc-command "nn::btm::IBtm" 3 "GetDeviceCondition"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 4 "SetBurstMode"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 5 "SetSlotMode"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::btm::IBtm" 7 "SetWlanMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-4* (wr32 in-raw)) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 8 "AcquireDeviceInfoEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-dev-info-ev*))

(defipc-command "nn::btm::IBtm" 9 "GetDeviceInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 10 "AddDeviceInfo"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::btm::IBtm" 11 "RemoveDeviceInfo"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 12 "IncreaseDeviceInfoOrder"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 13 "TriggerConnection"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 14 "EnableRadio"
  rc-ok)

(defipc-command "nn::btm::IBtm" 15 "DisableRadio"
  rc-ok)

(defipc-command "nn::btm::IBtm" 16 "HidDisconnect"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 17 "HidSetRetransmissionMode"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 18 "AcquireAwakeReqEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-awake-req-ev*))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 19 "AcquireConnectionTriggerEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-conn-trig-ev*))

(defipc-command "nn::btm::IBtm" 20 "IsConnectionTriggered"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 21 "EnableSlotSaving"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 22 "ProtectDeviceInfo"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 23 "AcquireBleScanEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-ble-scan-ev*))

(defipc-command "nn::btm::IBtm" 24 "GetBleScanParameterGeneral"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::btm::IBtm" 25 "GetBleScanParameterSmartDevice"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::btm::IBtm" 26 "StartBleScanForGeneral"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 27 "StopBleScanForGeneral"
  rc-ok)

(defipc-command "nn::btm::IBtm" 28 "GetBleScanResultsForGeneral"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 29 "StartBleScanForPairedDevice"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 30 "StopBleScanForPairedDevice"
  rc-ok)

(defipc-command "nn::btm::IBtm" 31 "StartBleScanForSmartDevice"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 32 "StopBleScanForSmartDevice"
  rc-ok)

(defipc-command "nn::btm::IBtm" 33 "GetBleScanResultsForSmartDevice"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 34 "AcquireBleConnectionEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-ble-conn-ev*))

(defipc-command "nn::btm::IBtm" 35 "BleConnect"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 36 "BleOverrideConnection"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 37 "BleDisconnect"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 38 "BleGetConnectionState"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 39 "BleGetGattClientConditionList"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 40 "AcquireBlePairingEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-ble-pair-ev*))

(defipc-command "nn::btm::IBtm" 41 "BlePairDevice"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 42 "BleUnpairDeviceOnBoth"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 43 "BleUnpairDevice"
  :args ((in-raw (bytes #xe 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 44 "BleGetPairedAddresses"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 45 "AcquireBleServiceDiscoveryEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-ble-svc-disc-ev*))

(defipc-command "nn::btm::IBtm" 46 "GetGattServices"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 47 "GetGattService"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 48 "GetGattIncludedServices"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 49 "GetBelongingService"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 50 "GetGattCharacteristics"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 51 "GetGattDescriptors"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 52 "AcquireBleMtuConfigEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-ble-mtu-ev*))

(defipc-command "nn::btm::IBtm" 53 "ConfigureBleMtu"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 54 "GetBleMtu"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::btm::IBtm" 55 "RegisterBleGattDataPath"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 56 "UnregisterBleGattDataPath"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 57 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 58 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 59 "SetAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 60 "AcquireBleConnectionParameterUpdateEvent"
  :out-handles ((out-handle0 copy))
  (btm-give-ev out-handle0 *btm-ble-conn-param-ev*))

(defipc-command "nn::btm::IBtm" 61 "SetCeLength"
  :args ((in-raw (bytes #x44 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 62 "EnsureSlotExpansion"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 63 "IsSlotExpansionEnsured"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 64 "CancelConnectionTrigger"
  rc-ok)

(defipc-command "nn::btm::IBtm" 65 "GetConnectionCapacity"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 66 "GetWlanMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-4*) rc-ok)

(defipc-command "nn::btm::IBtm" 67 "IsSlotSavingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 68 "IsSlotSavingForPairingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 69 "AcquireAudioDeviceConnectionEvent"
  :out-handles ((out-handle0 copy))
  (btm-give-ev out-handle0 *btm-audio-conn-ev*))

(defipc-command "nn::btm::IBtm" 70 "GetConnectedAudioDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 71 "SetAudioSourceVolume"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 72 "GetAudioSourceVolume"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 73 "RequestAudioDeviceConnectionRejection"
  rc-ok)

(defipc-command "nn::btm::IBtm" 74 "CancelAudioDeviceConnectionRejection"
  rc-ok)

(defipc-command "nn::btm::IBtm" 75 "GetPairedAudioDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 76 "SetWlanModeWithOption"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 100 "AcquireConnectionDisallowedEvent"
  :out-handles ((out-handle0 copy))
  (btm-give-ev out-handle0 *btm-conn-disallow-ev*))

(defipc-command "nn::btm::IBtm" 101 "GetUsecaseViolationFactor"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 110 "GetShortenedDeviceInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtm" 111 "AcquirePairingCountUpdateEvent"
  :out-handles ((out-handle0 copy))
  (btm-give-ev out-handle0 *btm-pair-count-ev*))

(defipc-command "nn::btm::IBtm" 114 "IsFirstAudioControlConnection"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 115 "GetShortenedDeviceCondition"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 116 "SetAudioSinkVolume"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 117 "GetAudioSinkVolume"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtmDebug" 0 "AcquireDiscoveryEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-dbg-disc-ev*))

(defipc-command "nn::btm::IBtmDebug" 1 "StartDiscovery"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 2 "CancelDiscovery"
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 3 "IsDiscoveryEnabled"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 4 "CreateBond"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 5 "CancelBond"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 6 "SetTsiMode"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 7 "GeneralTest"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 8 "HidConnect"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 9 "GeneralGet"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 10 "GetGattClientDisconnectionReason"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 11 "GetBleConnectionParameter"
  :args ((in-raw (bytes #xc 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 12 "GetBleConnectionParameterRequest"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 13 "GetDiscoveredDevice"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #xa 2)))
  (sysh-zero-out out-raw 10) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 14 "SleepAwakeLoopTest"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 15 "SleepTest"
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 16 "MinimumAwakeTest"
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 17 "ForceEnableBtm"
  rc-ok)

(defipc-command "nn::btm::IBtmSystem" 0 "GetCore"
  :out-objects ((out-obj0 "nn::btm::IBtmSystemCore"))
  (sysmisc-give out-obj0 "nn::btm::IBtmSystemCore"))

(defipc-command "nn::btm::IBtmSystemCore" 0 "StartGamepadPairing"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 1 "CancelGamepadPairing"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 2 "ClearGamepadPairingDatabase"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 3 "GetPairedGamepadCount"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 4 "EnableRadio"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 5 "DisableRadio"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 6 "IsRadioEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-btm-radio-on*) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtmSystemCore" 7 "AcquireRadioEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-syscore-radio-ev*))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtmSystemCore" 8 "AcquireGamepadPairingEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (btm-give-ev out-handle0 *btm-syscore-pad-pair-ev*))

(defipc-command "nn::btm::IBtmSystemCore" 9 "IsGamepadPairingStarted"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 10 "StartAudioDeviceDiscovery"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 11 "StopAudioDeviceDiscovery"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 12 "IsDiscoveryingAudioDevice"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 13 "GetDiscoveredAudioDevice"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtmSystemCore" 14 "AcquireAudioDeviceConnectionEvent"
  :out-handles ((out-handle0 copy))
  (btm-give-ev out-handle0 *btm-syscore-audio-conn-ev*))

(defipc-command "nn::btm::IBtmSystemCore" 15 "ConnectAudioDevice"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 16 "IsConnectingAudioDevice"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 17 "GetConnectedAudioDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 18 "DisconnectAudioDevice"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::btm::IBtmSystemCore" 19 "AcquirePairedAudioDeviceInfoChangedEvent"
  :out-handles ((out-handle0 copy))
  (btm-give-ev out-handle0 *btm-syscore-audio-info-ev*))

(defipc-command "nn::btm::IBtmSystemCore" 20 "GetPairedAudioDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 21 "RemoveAudioDevicePairing"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 22 "RequestAudioDeviceConnectionRejection"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 23 "CancelAudioDeviceConnectionRejection"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 1 "GetBleScanFilterParameter"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 2 "GetBleScanFilterParameter2"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 3 "StartBleScanForGeneral_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 4 "StopBleScanForGeneral_2"
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 5 "GetBleScanResultsForGeneral_2"
  :args ((pid pid))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 6 "StartBleScanForPaired_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 7 "StopBleScanForPaired_2"
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 8 "StartBleScanForSmartDevice_2"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 9 "StopBleScanForSmartDevice_2"
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 10 "GetBleScanResultsForSmartDevice_2"
  :args ((pid pid))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 18 "BleConnect_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 19 "BleDisconnect_2"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 20 "BleGetConnectionState_2"
  :args ((pid pid))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 22 "BlePairDevice_2"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 23 "BleUnPairDevice_2"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 24 "BleUnPairDevice2"
  :args ((in-raw (bytes #xe 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 25 "BleGetPairedDevices"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 27 "GetGattServices_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 28 "GetGattService_2"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 29 "GetGattIncludedServices_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 30 "GetBelongingGattService"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 31 "GetGattCharacteristics_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 32 "GetGattDescriptors_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 34 "ConfigureBleMtu_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 35 "GetBleMtu_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 36 "RegisterBleGattDataPath_2"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 37 "UnregisterBleGattDataPath_2"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::btm::IBtmUser" 0 "GetCore"
  :out-objects ((core "nn::btm::IBtmUserCore"))
  (misc-give core "nn::btm::IBtmUserCore"))

(defipc-command "nn::btm::IBtmUserCore" 0 "AcquireBleScanEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))

(defipc-command "nn::btm::IBtmUserCore" 17 "AcquireBleConnectionEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))

(defipc-command "nn::btm::IBtmUserCore" 21 "AcquireBlePairingEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))

(defipc-command "nn::btm::IBtmUserCore" 26 "AcquireBleServiceDiscoveryEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))

(defipc-command "nn::btm::IBtmUserCore" 33 "AcquireBleMtuConfigEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))
