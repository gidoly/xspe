;;;; bluetoot.lisp - Horizon bluetoot IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for bluetoot promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32)
        *bt-enabled*
        *bluetoot-init-ev*
        *bluetoot-hid-init-ev*
        *bluetoot-hid-report-ev*
        *bluetoot-hid-report-info-ev*
        *bluetoot-ble-init-ev*
        *bluetoot-ble-hid-ev*
        *bluetoot-audio-ev*
        *bluetoot-audio-out-state-ev*
        *bluetoot-audio-out-buf-ev*
        *bluetoot-audio-ctrl-state-ev*
        *bluetoot-audio-vol-local-ev*
        *bluetoot-audio-vol-upd-ev*
        *bluetoot-user-ble-ev*)
)

(defparameter *bt-enabled* 0)
(defparameter *bluetoot-init-ev* event-max)
(defparameter *bluetoot-hid-init-ev* event-max)
(defparameter *bluetoot-hid-report-ev* event-max)
(defparameter *bluetoot-hid-report-info-ev* event-max)
(defparameter *bluetoot-ble-init-ev* event-max)
(defparameter *bluetoot-ble-hid-ev* event-max)
(defparameter *bluetoot-audio-ev* event-max)
(defparameter *bluetoot-audio-out-state-ev* event-max)
(defparameter *bluetoot-audio-out-buf-ev* event-max)
(defparameter *bluetoot-audio-ctrl-state-ev* event-max)
(defparameter *bluetoot-audio-vol-local-ev* event-max)
(defparameter *bluetoot-audio-vol-upd-ev* event-max)
(defparameter *bluetoot-user-ble-ev* event-max)

(defun bluetoot-reset ()
  "reset bluetoot batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *bt-enabled* 0
        *bluetoot-init-ev* event-max
        *bluetoot-hid-init-ev* event-max
        *bluetoot-hid-report-ev* event-max
        *bluetoot-hid-report-info-ev* event-max
        *bluetoot-ble-init-ev* event-max
        *bluetoot-ble-hid-ev* event-max
        *bluetoot-audio-ev* event-max
        *bluetoot-audio-out-state-ev* event-max
        *bluetoot-audio-out-buf-ev* event-max
        *bluetoot-audio-ctrl-state-ev* event-max
        *bluetoot-audio-vol-local-ev* event-max
        *bluetoot-audio-vol-upd-ev* event-max
        *bluetoot-user-ble-ev* event-max)
  nil)

(defmacro bluetoot-give-event (out-handle slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles (progn (setq ,out-handle ,h) rc-ok)))))))

(defipc-interface "nn::bluetooth::IBluetoothUser" :prefix "si-bluet-ibluetooth" :fallback "stub_ok")

(defipc-command "nn::bluetooth::IBluetoothDriver" 0 "InitializeBluetoothDriver"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 1 "InitializeBluetooth"
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-init-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 2 "EnableBluetooth"
  (setq *bt-enabled* 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 3 "DisableBluetooth"
  (setq *bt-enabled* 0) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 4 "FinalizeBluetooth"
  (setq *bt-enabled* 0) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 5 "GetAdapterProperties"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 6 "GetAdapterProperty"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 7 "SetAdapterProperty"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 8 "StartInquiry"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 9 "StopInquiry"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 10 "CreateBond"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 11 "RemoveBond"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 12 "CancelBond"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 13 "RespondToPinRequest"
  :args ((in-raw (bytes #x17 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 14 "RespondToSspRequest"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 15 "GetEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 16 "InitializeHid"
  :args ((in-raw (bytes #x2 2)))
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-hid-init-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 17 "OpenHidConnection"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 18 "CloseHidConnection"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 19 "WriteHidData"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 20 "WriteHidData2"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 21 "SetHidReport"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 22 "GetHidReport"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 23 "TriggerConnection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 24 "AddPairedDeviceInfo"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 25 "GetPairedDeviceInfo"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 26 "FinalizeHid"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 27 "GetHidEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 28 "SetTsi"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 29 "EnableBurstMode"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 30 "SetZeroRetransmission"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 31 "EnableMcMode"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 32 "EnableLlrScan"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 33 "DisableLlrScan"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 34 "EnableRadio"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 35 "SetVisibility"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 36 "EnableTbfcScan"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 37 "RegisterHidReportEvent"
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-hid-report-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 38 "GetHidReportEventInfo"
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-hid-report-info-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 39 "GetLatestPlr"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 40 "GetPendingConnections"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 41 "GetChannelMap"
  :buffers ((buf0 #xa) (buf1 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 42 "EnableTxPowerBoostSetting"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 43 "IsTxPowerBoostSettingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 44 "EnableAfhSetting"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 45 "IsAfhSettingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 46 "InitializeBle"
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-ble-init-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 47 "EnableBle"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 48 "DisableBle"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 49 "FinalizeBle"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 50 "SetBleVisibility"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 51 "SetBleConnectionParameter"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 52 "SetBleDefaultConnectionParameter"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 53 "SetBleAdvertiseData"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 54 "SetBleAdvertiseParameter"
  :args ((in-raw (bytes #xa 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 55 "StartBleScan"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 56 "StopBleScan"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 57 "AddBleScanFilterCondition"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 58 "DeleteBleScanFilterCondition"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 59 "DeleteBleScanFilter"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 60 "ClearBleScanFilters"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 61 "EnableBleScanFilter"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 62 "RegisterGattClient"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 63 "UnregisterGattClient"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 64 "UnregisterAllGattClients"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 65 "ConnectGattServer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 66 "CancelConnectGattServer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 67 "DisconnectGattServer"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 68 "GetGattAttribute"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 69 "GetGattService"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 70 "ConfigureAttMtu"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 71 "RegisterGattServer"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 72 "UnregisterGattServer"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 73 "ConnectGattClient"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 74 "DisconnectGattClient"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 75 "AddGattService"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 76 "EnableGattService"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 77 "AddGattCharacteristic"
  :args ((in-raw (bytes #x2c 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 78 "AddGattDescriptor"
  :args ((in-raw (bytes #x2c 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 79 "GetBleManagedEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 80 "GetGattFirstCharacteristic"
  :args ((in-raw (bytes #x34 4)))
  :outs ((out-raw (bytes #x1c 4)))
  (sysh-zero-out out-raw 28) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 81 "GetGattNextCharacteristic"
  :args ((in-raw (bytes #x4c 4)))
  :outs ((out-raw (bytes #x1c 4)))
  (sysh-zero-out out-raw 28) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 82 "GetGattFirstDescriptor"
  :args ((in-raw (bytes #x4c 4)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 83 "GetGattNextDescriptor"
  :args ((in-raw (bytes #x64 4)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 84 "RegisterGattManagedDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 85 "UnregisterGattManagedDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 86 "RegisterGattHidDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 87 "UnregisterGattHidDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 88 "RegisterGattDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 89 "UnregisterGattDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 90 "ReadGattCharacteristic"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 91 "ReadGattDescriptor"
  :args ((in-raw (bytes #x50 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 92 "WriteGattCharacteristic"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 93 "WriteGattDescriptor"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 94 "RegisterGattNotification"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 95 "UnregisterGattNotification"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 96 "GetLeHidEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 97 "RegisterBleHidEvent"
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-ble-hid-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 98 "SetBleScanParameter"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 99 "MoveToSecondaryPiconet"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 100 "IsBluetoothEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 101 "ForceEnableBluetooth"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 102 "EnableBluetoothStub"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 128 "AcquireAudioEvent"
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-audio-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 129 "GetAudioEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 130 "OpenAudioConnection"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 131 "CloseAudioConnection"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 132 "OpenAudioOut"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 133 "CloseAudioOut"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 134 "AcquireAudioOutStateChangedEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-audio-out-state-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 135 "StartAudioOut"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 136 "StopAudioOut"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 137 "GetAudioOutState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 138 "GetAudioOutFeedingCodec"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 139 "GetAudioOutFeedingParameter"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 140 "AcquireAudioOutBufferAvailableEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-audio-out-buf-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 141 "SendAudioData"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 142 "AcquireAudioControlInputStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-audio-ctrl-state-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 143 "GetAudioControlInputState"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 146 "CloseAudioControlInput"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 147 "RegisterAudioControlNotification"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 148 "SendAudioControlPassthroughCommand"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 149 "SendAudioControlSetAbsoluteVolumeCommand"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 150 "AcquireAudioSinkVolumeLocallyChangedEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-audio-vol-local-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 151 "AcquireAudioSinkVolumeUpdateRequestCompletedEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-audio-vol-upd-ev*))

(defipc-command "nn::bluetooth::IBluetoothDriver" 152 "GetAudioSinkVolume"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 153 "RequestUpdateAudioSinkVolume"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 154 "IsAudioSinkVolumeSupported"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 155 "IsAudioSinkVolumeSupported2"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 256 "IsManufacturingMode"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 257 "EmulateBluetoothCrash"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 258 "GetBleChannelMap"
  :buffers ((buf0 #xa) (buf1 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 0 "LeClientReadCharacteristic"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 1 "LeClientReadDescriptor"
  :args ((pid pid) (in-raw (bytes #x50 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 2 "LeClientWriteCharacteristic"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 3 "LeClientWriteDescriptor"
  :args ((pid pid) (in-raw (bytes #x50 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 4 "LeClientRegisterNotification"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 5 "LeClientDeregisterNotification"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 6 "SetLeResponse"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 7 "LeSendIndication"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 8 "GetLeEventInfo"
  :args ((pid pid))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 9 "RegisterBleEvent"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  (bluetoot-give-event out-handle0 *bluetoot-user-ble-ev*))
