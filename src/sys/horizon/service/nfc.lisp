;;;; nfc.lisp - Horizon nfc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for nfc promoted from service/stubs.

(in-package :sys.horizon.service)

(defconstant rc-nfc-device-not-found #x807F)

(defconstant rc-nfc-not-initialized #x9A7F)

(defun nfc-device (self)
  (declare (type (unsigned-byte 32) self))
  (if (/= (aref *obj-data* self) 0) rc-nfc-device-not-found rc-nfc-not-initialized))

(declaim
  (type (unsigned-byte 32) *sh-nfc-mf-state* *sh-nfc-sys-state*)
  (type (unsigned-byte 8) *sh-nfc-sys-en*)
)

(defparameter *sh-nfc-mf-state* 0)
(defparameter *sh-nfc-sys-en* 1)
(defparameter *sh-nfc-sys-state* 0)

(defun nfc-reset ()
  "reset nfc batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-nfc-mf-state* 0 *sh-nfc-sys-en* 1 *sh-nfc-sys-state* 0)
  nil)

(defipc-interface "nn::nfc::am::detail::IAm" :prefix "nfc-am" :fallback "stub_ok")
(defipc-interface "nn::nfc::am::detail::IAmManager" :prefix "nfc-amm" :fallback "stub_ok")
(defipc-interface "nn::nfc::detail::ISystem" :prefix "nfc-sys" :fallback "stub_ok")
(defipc-interface "nn::nfc::detail::ISystemManager" :prefix "nfc-sysm" :services ("nfc:sys") :fallback "stub_ok")
(defipc-interface "nn::nfc::mifare::detail::IUser" :prefix "nfc-mfu" :fallback "stub_ok")
(defipc-interface "nn::nfc::mifare::detail::IUserManager" :prefix "nfc-mfm" :services ("nfc:mf:u") :fallback "stub_ok")

(defipc-command "nn::nfc::am::detail::IAm" 0 "Initialize"
  rc-ok)

(defipc-command "nn::nfc::am::detail::IAm" 1 "Finalize"
  rc-ok)

(defipc-command "nn::nfc::am::detail::IAm" 2 "NotifyForegroundApplet"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::am::detail::IAmManager" 0 "CreateAmInterface"
  :out-objects ((out-obj0 "nn::nfc::am::detail::IAm"))
  (sysmisc-give out-obj0 "nn::nfc::am::detail::IAm"))

(defipc-command "nn::nfc::detail::ISystem" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *sh-nfc-sys-state* 1) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1 "Finalize"
  (setq *sh-nfc-sys-state* 0) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 2 "GetStateOld"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nfc-sys-state*) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 3 "IsNfcEnabledOld"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-nfc-sys-en*) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 100 "SetNfcEnabledOld"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nfc-sys-en* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 400 "Initialize_400"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *sh-nfc-sys-state* 1) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 401 "Finalize_401"
  (setq *sh-nfc-sys-state* 0) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 402 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nfc-sys-state*) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 403 "IsNfcEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-nfc-sys-en*) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 404 "ListDevices"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 405 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 406 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 407 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::detail::ISystem" 408 "StartDetection"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 409 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 410 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 411 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::detail::ISystem" 412 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::detail::ISystem" 500 "SetNfcEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nfc-sys-en* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 510 "OutputTestWave"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1000 "ReadMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1001 "WriteMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1300 "SendCommandByPassThrough"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1301 "KeepPassThroughSession"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1302 "ReleasePassThroughSession"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystemManager" 0 "CreateSystemInterface"
  :out-objects ((out-obj0 "nn::nfc::detail::ISystem"))
  (sysmisc-give out-obj0 "nn::nfc::detail::ISystem"))

(defipc-command "nn::nfc::detail::IUser" 1000 "ReadMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1001 "WriteMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1300 "SendCommandByPassThrough"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1301 "KeepPassThroughSession"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1302 "ReleasePassThroughSession"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *sh-nfc-mf-state* 1) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 1 "Finalize"
  (setq *sh-nfc-mf-state* 0) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 2 "ListDevices"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 3 "StartDetection_2"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 4 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 5 "ReadMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 6 "WriteMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 7 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 8 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::mifare::detail::IUser" 9 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::mifare::detail::IUser" 10 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nfc-mf-state*) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 11 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 12 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 13 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::mifare::detail::IUserManager" 0 "CreateUserInterface"
  :out-objects ((out-obj0 "nn::nfc::mifare::detail::IUser"))
  (sysmisc-give out-obj0 "nn::nfc::mifare::detail::IUser"))

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::nfc::detail::IUserManager" 0 "CreateUserInterface"
  :out-objects ((user "nn::nfc::detail::IUser"))
  (misc-give user "nn::nfc::detail::IUser"))

(defipc-command "nn::nfc::detail::IUser" 0 "InitializeOld"
  :args ((applet-resource-user-id u64) (pid pid))
  :buffers ((mcu-version-data #x5))
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1 "FinalizeOld"
  (setf (aref *obj-data* self) 0) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 2 "GetStateOld"
  :outs ((state u32))
  (setq state (aref *obj-data* self)) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 3 "IsNfcEnabledOld"
  :outs ((enabled b8))
  (setq enabled 1) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 400 "Initialize"
  :args ((applet-resource-user-id u64) (pid pid))
  :buffers ((mcu-version-data #x5))
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 401 "Finalize"
  (setf (aref *obj-data* self) 0) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 402 "GetState"
  :outs ((state u32))
  (setq state (aref *obj-data* self)) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 403 "IsNfcEnabled"
  :outs ((enabled b8))
  (setq enabled 1) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 404 "ListDevices"
  :buffers ((devices #xA (bytes 8)))
  :outs ((count i32))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 405 "GetDeviceState"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((state u32))
  (setq state nfc-finalized) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 406 "GetNpadId"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((npad-id u32))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 407 "AttachAvailabilityChangeEvent"
  :out-handles ((event copy))
  (misc-event event))

(defipc-command "nn::nfc::detail::IUser" 408 "StartDetection"
  :args ((device-handle "nn::nfc::DeviceHandle") (protocol u32))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 409 "StopDetection"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 410 "GetTagInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x58)))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 411 "AttachActivateEvent"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :out-handles ((event copy))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 412 "AttachDeactivateEvent"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :out-handles ((event copy))
  (nfc-device self))
