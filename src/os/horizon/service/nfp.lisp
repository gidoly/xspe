;;;; nfp.lisp - Horizon nfp IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for nfp promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant rc-nfp-device-not-found #x8073)

(defconstant rc-nfp-nfc-disabled #xA073)

(declaim (type (unsigned-byte 32) *nfp-avail-ev*))
(defparameter *nfp-avail-ev* event-max)

(defun nfp-reset ()
  "reset nfp persistent availability event at boot (services-reset, hooks.lisp)"
  (setq *nfp-avail-ev* event-max)
  nil)

(defun nfp-device (self)
  "what an nfp command on a device answers: there is none"
  (declare (type (unsigned-byte 32) self))
  (if (/= (aref *obj-data* self) 0) rc-nfp-device-not-found rc-nfp-nfc-disabled))

(defipc-interface "nn::nfp::detail::IDebug" :prefix "si-nfp-idebug" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::IDebugManager" :prefix "si-nfp-idebugmana" :services ("nfp:dbg") :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::ISystem" :prefix "si-nfp-isystem" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::ISystemManager" :prefix "si-nfp-isystemman" :services ("nfp:sys") :fallback "stub_ok")

(defipc-command "nn::nfp::detail::IDebug" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 1 "Finalize"
  (setf (aref *obj-data* self) 0) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 2 "ListDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 3 "StartDetection"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 4 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 5 "Mount"
  :args ((in-raw (bytes #x10 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 6 "Unmount"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 7 "OpenApplicationArea"
  :args ((in-raw (bytes #xc 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 8 "GetApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 9 "SetApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 10 "Flush"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 11 "Restore"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 12 "CreateApplicationArea"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 13 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 14 "GetRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 15 "GetCommonInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 16 "GetModelInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 17 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 18 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 19 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (aref *obj-data* self)) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 20 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 nfc-finalized) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 21 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 22 "GetApplicationAreaSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 23 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::nfp::detail::IDebug" 24 "RecreateApplicationArea"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 100 "Format"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 101 "GetAdminInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 102 "GetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 103 "SetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 104 "DeleteRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 105 "DeleteApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 106 "ExistsApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 200 "GetAll"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 201 "SetAll"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 202 "FlushDebug"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 203 "BreakTag"
  :args ((in-raw (bytes #xc 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 204 "ReadBackupData"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 205 "WriteBackupData"
  :buffers ((buf0 #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 206 "WriteNtf"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 300 "InitializeWithExtendedApplicationArea"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 301 "GetExtendedApplicationAreaInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 302 "GetExtendedApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebug" 303 "SetExtendedApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IDebugManager" 0 "CreateInterface"
  :out-objects ((out-obj0 "nn::nfp::detail::IDebug"))
  (misc-give out-obj0 "nn::nfp::detail::IDebug"))

(defipc-command "nn::nfp::detail::ISystem" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 1 "Finalize"
  (setf (aref *obj-data* self) 0) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 2 "ListDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 3 "StartDetection"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 4 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 5 "Mount"
  :args ((in-raw (bytes #x10 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 6 "Unmount"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 10 "Flush"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 11 "Restore"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 13 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 14 "GetRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 15 "GetCommonInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 16 "GetModelInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 17 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 18 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 19 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (aref *obj-data* self)) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 20 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 nfc-finalized) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 21 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 23 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::nfp::detail::ISystem" 100 "Format"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 101 "GetAdminInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 102 "GetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 103 "SetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 104 "DeleteRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 105 "DeleteApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystem" 106 "ExistsApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::ISystemManager" 0 "CreateInterface"
  :out-objects ((out-obj0 "nn::nfp::detail::ISystem"))
  (misc-give out-obj0 "nn::nfp::detail::ISystem"))

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::nfp::detail::IUserManager" 0 "CreateUserInterface"
  :out-objects ((user "nn::nfp::detail::IUser"))
  (misc-give user "nn::nfp::detail::IUser"))

(defipc-command "nn::nfp::detail::IUser" 0 "Initialize"
  :args ((applet-resource-user-id u64) (pid pid))
  :buffers ((mcu-version-data #x5))
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::nfp::detail::IUser" 1 "Finalize"
  (setf (aref *obj-data* self) 0) rc-ok)

(defipc-command "nn::nfp::detail::IUser" 2 "ListDevices"
  :buffers ((devices #xA (bytes 8)))
  :outs ((count i32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 3 "StartDetection"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 4 "StopDetection"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 5 "Mount"
  :args ((device-handle "nn::nfc::DeviceHandle") (model-type u32) (mount-target u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 6 "Unmount"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 7 "OpenApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle") (access-id u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 8 "GetApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((data #x6))
  :outs ((size u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 9 "SetApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((data #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 10 "Flush"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 11 "Restore"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 12 "CreateApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle") (access-id u32))
  :buffers ((data #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 13 "GetTagInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x58)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 14 "GetRegisterInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x100)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 15 "GetCommonInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x40)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 16 "GetModelInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x40)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 17 "AttachActivateEvent"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :out-handles ((event copy))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 18 "AttachDeactivateEvent"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :out-handles ((event copy))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 19 "GetState"
  :outs ((state u32))
  (setq state (aref *obj-data* self)) rc-ok)

(defipc-command "nn::nfp::detail::IUser" 20 "GetDeviceState"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((state u32))
  (setq state nfc-finalized) rc-ok)

(defipc-command "nn::nfp::detail::IUser" 21 "GetNpadId"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((npad-id u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 22 "GetApplicationAreaSize"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((size u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 23 "AttachAvailabilityChangeEvent"
  :out-handles ((event copy))
  (when (= *nfp-avail-ev* event-max) (setq *nfp-avail-ev* (event-new 0)))
  (if (= *nfp-avail-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *nfp-avail-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq event h) rc-ok)))))

(defipc-command "nn::nfp::detail::IUser" 24 "RecreateApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle") (access-id u32))
  :buffers ((data #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 25 "StartDetectionWithFilter"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))
