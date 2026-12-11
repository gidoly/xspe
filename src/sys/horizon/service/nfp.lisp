;;;; nfp.lisp - Horizon nfp IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for nfp promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-interface "nn::nfp::detail::IDebug" :prefix "si-nfp-idebug" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::IDebugManager" :prefix "si-nfp-idebugmana" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::ISystem" :prefix "si-nfp-isystem" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::ISystemManager" :prefix "si-nfp-isystemman" :fallback "stub_ok")

(defipc-command "nn::nfp::detail::IDebug" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 1 "Finalize"
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 2 "ListDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 3 "StartDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 4 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 5 "Mount"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 6 "Unmount"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 7 "OpenApplicationArea"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 8 "GetApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 9 "SetApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 10 "Flush"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 11 "Restore"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 12 "CreateApplicationArea"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 13 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 14 "GetRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 15 "GetCommonInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 16 "GetModelInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 17 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::IDebug" 18 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::IDebug" 19 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 20 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 21 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 22 "GetApplicationAreaSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 23 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::IDebug" 24 "RecreateApplicationArea"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 100 "Format"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 101 "GetAdminInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 102 "GetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 103 "SetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 104 "DeleteRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 105 "DeleteApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 106 "ExistsApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 200 "GetAll"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 201 "SetAll"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 202 "FlushDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 203 "BreakTag"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 204 "ReadBackupData"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 205 "WriteBackupData"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 206 "WriteNtf"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 300 "InitializeWithExtendedApplicationArea"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 301 "GetExtendedApplicationAreaInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 302 "GetExtendedApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 303 "SetExtendedApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebugManager" 0 "CreateInterface"
  :out-objects ((out-obj0 "nn::nfp::detail::IDebug"))
  (sysmisc-give out-obj0 "nn::nfp::detail::IDebug"))

(defipc-command "nn::nfp::detail::ISystem" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 1 "Finalize"
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 2 "ListDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 3 "StartDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 4 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 5 "Mount"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 6 "Unmount"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 10 "Flush"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 11 "Restore"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 13 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 14 "GetRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 15 "GetCommonInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 16 "GetModelInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 17 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::ISystem" 18 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::ISystem" 19 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 20 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 21 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 23 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::ISystem" 100 "Format"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 101 "GetAdminInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 102 "GetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 103 "SetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 104 "DeleteRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 105 "DeleteApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 106 "ExistsApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nfp::detail::ISystemManager" 0 "CreateInterface"
  :out-objects ((out-obj0 "nn::nfp::detail::ISystem"))
  (sysmisc-give out-obj0 "nn::nfp::detail::ISystem"))
