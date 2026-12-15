;;;; wlan.lisp - Horizon wlan IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for wlan promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *si-kv-93* *wlan-state* *wlan-comm-setting*
        *wlan-scan-ev* *wlan-conn-ev* *wlan-conn-comp-ev* *wlan-sta-ev*
        *wlan-rx-mask* *wlan-action-rx-mask*)
  (type (unsigned-byte 8) *wlan-sleep* *wlan-power-save* *wlan-bss-active* *wlan-connected*)
  (type (simple-array (unsigned-byte 8) (6)) *wlan-mac*))

(defparameter *si-kv-93* 0)
(defparameter *wlan-state* 0)
(defparameter *wlan-comm-setting* 0)
(defparameter *wlan-sleep* 0)
(defparameter *wlan-power-save* 0)
(defparameter *wlan-bss-active* 0)
(defparameter *wlan-connected* 0)
(defparameter *wlan-scan-ev* 0)
(defparameter *wlan-conn-ev* 0)
(defparameter *wlan-conn-comp-ev* 0)
(defparameter *wlan-sta-ev* 0)
(defparameter *wlan-rx-mask* 0)
(defparameter *wlan-action-rx-mask* 0)
(defparameter *wlan-mac* (make-array 6 :element-type '(unsigned-byte 8)
                                       :initial-contents '(#x02 #x00 #x00 #x53 #x4E #x58)))

(defun wlan-free-ev (ev)
  (declare (type (unsigned-byte 32) ev))
  (when (and (/= ev 0) (< ev event-max)) (event-unref ev))
  0)

(defun wlan-reset ()
  "reset wlan batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *wlan-scan-ev* (wlan-free-ev *wlan-scan-ev*)
        *wlan-conn-ev* (wlan-free-ev *wlan-conn-ev*)
        *wlan-conn-comp-ev* (wlan-free-ev *wlan-conn-comp-ev*)
        *wlan-sta-ev* (wlan-free-ev *wlan-sta-ev*)
        *si-kv-93* 0 *wlan-state* 0 *wlan-comm-setting* 0
        *wlan-sleep* 0 *wlan-power-save* 0 *wlan-bss-active* 0 *wlan-connected* 0
        *wlan-rx-mask* 0 *wlan-action-rx-mask* 0)
  (setf (aref *wlan-mac* 0) #x02 (aref *wlan-mac* 1) #x00 (aref *wlan-mac* 2) #x00
        (aref *wlan-mac* 3) #x53 (aref *wlan-mac* 4) #x4E (aref *wlan-mac* 5) #x58)
  nil)

(defun wlan-give-ev (cur)
  "allocate (if needed) and duplicate handle for persistent WLAN event CUR -> (handle . new-ev)"
  (declare (type (unsigned-byte 32) cur))
  (let ((ev cur))
    (declare (type (unsigned-byte 32) ev))
    (when (= ev 0)
      (let ((ne (event-new 0)))
        (declare (type (unsigned-byte 32) ne))
        (when (< ne event-max) (setq ev ne))))
    (let ((h (if (and (/= ev 0) (< ev event-max)) (event-new-handle ev) 0)))
      (declare (type (unsigned-byte 32) h))
      (values h ev))))

(defun wlan-signal-ev (ev)
  (declare (type (unsigned-byte 32) ev))
  (when (and (/= ev 0) (< ev event-max)) (event-signal ev))
  nil)

(defipc-interface "nn::wlan::detail::IGeneralServiceCreator" :prefix "si-wlan-igeneralse" :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IPrivateServiceCreator" :prefix "si-wlan-iprivatese" :services ("wlan:p") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IPrivateWirelessCommunicationService" :prefix "si-wlan-iprivatewi" :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IWirelessCommunicationService" :prefix "si-wlan-iwirelessc" :fallback "stub_ok")

(defipc-command "nn::wlan::detail::IGeneralServiceCreator" 0 "CreateWirelessCommunicationService"
  :out-objects ((out-obj0 "nn::wlan::detail::IWirelessCommunicationService"))
  (sysmisc-give out-obj0 "nn::wlan::detail::IWirelessCommunicationService"))

(defipc-command "nn::wlan::detail::IPrivateServiceCreator" 0 "CreateWirelessCommunicationService"
  :out-objects ((out-obj0 "nn::wlan::detail::IWirelessCommunicationService"))
  (sysmisc-give out-obj0 "nn::wlan::detail::IWirelessCommunicationService"))

(defipc-command "nn::wlan::detail::IPrivateServiceCreator" 1 "CreatePrivateWirelessCommunicationService"
  :out-objects ((out-obj0 "nn::wlan::detail::IPrivateWirelessCommunicationService"))
  (sysmisc-give out-obj0 "nn::wlan::detail::IPrivateWirelessCommunicationService"))

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 0 "GetFwVersion"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size)
  (when (>= buf0-size 10)
    (ww8 buf0 #x31) (ww8 (+ buf0 1) #x2E) (ww8 (+ buf0 2) #x30) (ww8 (+ buf0 3) #x2E)
    (ww8 (+ buf0 4) #x30) (ww8 (+ buf0 5) #x2D) (ww8 (+ buf0 6) #x48) (ww8 (+ buf0 7) #x4C)
    (ww8 (+ buf0 8) #x45) (ww8 (+ buf0 9) 0))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 2 "ScanWithScanTime"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  (wlan-signal-ev *wlan-scan-ev*)
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 3 "GetWakeupReasonRaw"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 6 "GetWowlStats"
  :outs ((out-raw (bytes #x5c 4)))
  (sysh-zero-out out-raw 92) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 7 "ClearWowlStats"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 9 "GetChannelStats"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 10 "SetCalibrationTriggerOnScan"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 11 "SetMacAddress"
  :args ((in-raw (bytes #x6 2)))
  (dotimes (i 6) (setf (aref *wlan-mac* i) (wr8 (+ in-raw i))))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 12 "CreateBssNoChannelLimit"
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x32 2)))
  (sysh-zero-out out-raw 50)
  (setq *wlan-bss-active* 1 *wlan-state* 2)
  (wlan-signal-ev *wlan-sta-ev*)
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 13 "EnableTsfTimerFunction"
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 14 "DisableTsfTimerFunction"
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 15 "GetDeltaTimeBetweenSystemAndTsf"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 16 "InitializeWlanProcess"
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 17 "FinalizeWlanProcess"
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 18 "ExecWpaCommand"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 19 "SwitchWlanDevice"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 0 "OpenCommunication"
  :args ((in-raw (bytes #x3 1)))
  (setq *wlan-comm-setting* (logior (wr8 in-raw) (ash (wr8 (+ in-raw 1)) 8) (ash (wr8 (+ in-raw 2)) 16))
        *wlan-state* 1)
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 1 "CloseCommunication"
  :args ((in-raw (bytes #x3 1)))
  (setq *wlan-state* 0 *wlan-bss-active* 0 *wlan-connected* 0)
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 10 "PutActionFrame"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 11 "GetActionFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 12 "CancelGetActionFrame"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 13 "CreateRxEntryForActionFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (let ((slot (dotimes (i 16 16) (when (not (logbitp i *wlan-action-rx-mask*)) (return i)))))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot 16)
        rc-out-of-resource
        (progn
          (setq *wlan-action-rx-mask* (logior *wlan-action-rx-mask* (ash 1 slot)))
          (out-put out-raw 4 (+ slot 1))
          rc-ok))))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 14 "DeleteRxEntryForActionFrame"
  :args ((in-raw (bytes #x4 4)))
  (let ((id (wr32 in-raw)))
    (declare (type (unsigned-byte 32) id))
    (when (and (>= id 1) (<= id 16))
      (setq *wlan-action-rx-mask* (logand *wlan-action-rx-mask* (logxor #xFFFF (ash 1 (- id 1)))))))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 20 "SetActionFrameBssidFilter"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 21 "DeleteActionFrameBssidFilter"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 30 "GetState"
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 *wlan-state*) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 31 "GetCommunicationSetting"
  :outs ((out-raw (bytes #x3 1)))
  (out-put out-raw 3 *wlan-comm-setting*) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 32 "GetStationStatus"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 33 "GetMacAddress"
  :outs ((out-raw (bytes #x6 2)))
  (dotimes (i 6) (out-put (+ out-raw i) 1 (aref *wlan-mac* i)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 40 "PutFrame"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 41 "GetFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 42 "CancelGetFrame"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 43 "CreateRxEntry"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (let ((slot (dotimes (i 16 16) (when (not (logbitp i *wlan-rx-mask*)) (return i)))))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot 16)
        rc-out-of-resource
        (progn
          (setq *wlan-rx-mask* (logior *wlan-rx-mask* (ash 1 slot)))
          (out-put out-raw 4 (+ slot 1))
          rc-ok))))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 44 "DeleteRxEntry"
  :args ((in-raw (bytes #x4 4)))
  (let ((id (wr32 in-raw)))
    (declare (type (unsigned-byte 32) id))
    (when (and (>= id 1) (<= id 16))
      (setq *wlan-rx-mask* (logand *wlan-rx-mask* (logxor #xFFFF (ash 1 (- id 1)))))))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 45 "AddEthertypeToRxEntry"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 46 "DeleteEthertypeFromRxEntry"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 47 "AddMatchingDataToRxEntry"
  :args ((in-raw (bytes #x1c 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 48 "DeleteMatchingDataFromRxEntry"
  :args ((in-raw (bytes #x1c 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 50 "AddVendorSpecificIe"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 51 "DeleteVendorSpecificIe"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 60 "Scan"
  :buffers ((buf0 #x19 u8 769))
  (wlan-signal-ev *wlan-scan-ev*)
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 61 "StopScan"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 62 "GetScanCompleteEvent"
  :out-handles ((out-handle0 copy))
  (multiple-value-bind (h ev) (wlan-give-ev *wlan-scan-ev*)
    (setq *wlan-scan-ev* ev)
    (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 63 "GetScanResults"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 70 "RegisterSharedMemory"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy) (handle1 copy) (handle2 copy) (handle3 copy) (handle4 copy))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 71 "UnregisterSharedMemory"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 72 "EnableSharedMemory"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 80 "RequestSleep"
  (setq *wlan-sleep* 1 *wlan-state* 3) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 81 "RequestWakeUp"
  (setq *wlan-sleep* 0 *wlan-state* (if (or (= *wlan-bss-active* 1) (= *wlan-connected* 1)) 2 1)) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 90 "CreateBss"
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x32 2)))
  (sysh-zero-out out-raw 50)
  (setq *wlan-bss-active* 1 *wlan-state* 2)
  (wlan-signal-ev *wlan-sta-ev*)
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 91 "DestroyBss"
  (setq *wlan-bss-active* 0 *wlan-state* (if (= *wlan-connected* 1) 2 1))
  (wlan-signal-ev *wlan-sta-ev*)
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 92 "Deauthenticate"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 93 "GetStationConnectionEvent"
  :out-handles ((out-handle0 copy))
  (multiple-value-bind (h ev) (wlan-give-ev *wlan-sta-ev*)
    (setq *wlan-sta-ev* ev)
    (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 94 "GetAllowedChannels"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 95 "SetActionFrameWithBeacon"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 96 "StopActionFrameWithBeacon"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 97 "SetMaxAssociationNumber"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 98 "SetShortGiSupport"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 100 "Connect"
  :args ((in-raw (bytes #x7c 4)))
  (setq *wlan-connected* 1 *wlan-state* 2)
  (wlan-signal-ev *wlan-conn-ev*)
  (wlan-signal-ev *wlan-conn-comp-ev*)
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 101 "GetConnectionEvent"
  :out-handles ((out-handle0 copy))
  (multiple-value-bind (h ev) (wlan-give-ev *wlan-conn-ev*)
    (setq *wlan-conn-ev* ev)
    (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 102 "CancelConnect"
  (setq *wlan-connected* 0 *wlan-state* (if (= *wlan-bss-active* 1) 2 1))
  (wlan-signal-ev *wlan-conn-ev*)
  (wlan-signal-ev *wlan-conn-comp-ev*)
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 103 "Disconnect"
  (setq *wlan-connected* 0 *wlan-state* (if (= *wlan-bss-active* 1) 2 1))
  (wlan-signal-ev *wlan-conn-ev*)
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 104 "GetConnectionCompleteEvent"
  :out-handles ((out-handle0 copy))
  (multiple-value-bind (h ev) (wlan-give-ev *wlan-conn-comp-ev*)
    (setq *wlan-conn-comp-ev* ev)
    (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 105 "GetConnectionStatus"
  :outs ((out-raw (bytes #x32 2)))
  (sysh-zero-out out-raw 50)
  (out-put out-raw 1 *wlan-connected*)
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 106 "GetRssiAndSignalLevel"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 107 "SetMulticastFilter"
  :args ((in-raw (bytes #x31 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 108 "SetPowerSaveMode"
  :args ((in-raw (bytes #x1 1)))
  (setq *wlan-power-save* (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 109 "Cmd109"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 110 "GetWakeupReason"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 111 "SetTcpSessionInformation"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 112 "RemoveTcpSessionInformation"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 113 "SetWowlDelayedWakeTime"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 120 "Cmd120"
  :outs ((out-raw (bytes #x2c 4)))
  (sysh-zero-out out-raw 44) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 130 "Cmd130"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 140 "Cmd140"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 200 "SetTxPower"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-93* (wr32 in-raw)) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 201 "ResetTxPower"
  (setq *si-kv-93* 0) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 202 "GetTxPower"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-93*) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 203 "RequestIfUpDown"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 204 "Cmd204"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 900 "Cmd900"
  rc-ok)
