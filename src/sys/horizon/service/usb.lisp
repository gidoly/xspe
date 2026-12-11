;;;; usb.lisp - Horizon usb IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for usb promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-interface "nn::usb::ds::IDsEndpoint" :prefix "si-usb-idsendpoin" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsInterface" :prefix "si-usb-idsinterfa" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsRootSession" :prefix "si-usb-idsrootses" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsService" :prefix "si-usb-idsservice" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientEpSession" :prefix "si-usb-iclienteps" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientIfSession" :prefix "si-usb-iclientifs" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientRootSession" :prefix "si-usb-iclientroo" :services ("usb:hs") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdCradleManager" :prefix "si-usb-ipdcradlem" :services ("usb:pd:c") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdCradleSession" :prefix "si-usb-ipdcradles" :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdManager" :prefix "si-usb-ipdmanager" :services ("usb:pd") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdSession" :prefix "si-usb-ipdsession" :fallback "stub_ok")
(defipc-interface "nn::usb::pm::IPmMainService" :prefix "si-usb-ipmmainser" :fallback "stub_ok")
(defipc-interface "nn::usb::pm::IPmObserverService" :prefix "si-usb-ipmobserve" :services ("usb:obsv") :fallback "stub_ok")
(defipc-interface "nn::usb::qdb::IQdbManager" :prefix "si-usb-iqdbmanage" :services ("usb:qdb") :fallback "stub_ok")

(defipc-command "nn::usb::ds::IDsEndpoint" 0 "PostBufferAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 1 "Cancel"
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 2 "GetCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::ds::IDsEndpoint" 3 "GetUrbReport"
  :outs ((out-raw (bytes #x84 4)))
  (sysh-zero-out out-raw 132) rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 4 "Stall"
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 5 "SetZlt"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 6 "IsStalled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 7 "GetStallClearedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::ds::IDsInterface" 0 "RegisterEndpoint"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::usb::ds::IDsEndpoint"))
  (sysmisc-give out-obj0 "nn::usb::ds::IDsEndpoint"))

(defipc-command "nn::usb::ds::IDsInterface" 1 "GetSetupEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::ds::IDsInterface" 2 "GetSetupPacket"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 3 "CtrlInAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 4 "CtrlOutAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 5 "GetCtrlInCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::ds::IDsInterface" 6 "GetCtrlInUrbReport"
  :outs ((out-raw (bytes #x84 4)))
  (sysh-zero-out out-raw 132) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 7 "GetCtrlOutCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::ds::IDsInterface" 8 "GetCtrlOutUrbReport"
  :outs ((out-raw (bytes #x84 4)))
  (sysh-zero-out out-raw 132) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 9 "CtrlStall"
  rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 10 "AppendConfigurationData"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 11 "SetGuid"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 12 "RegisterTransferMemory"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::ds::IDsRootSession" 0 "CreateDsService"
  :out-objects ((out-obj0 "nn::usb::ds::IDsService"))
  (sysmisc-give out-obj0 "nn::usb::ds::IDsService"))

(defipc-command "nn::usb::ds::IDsService" 0 "Initialize"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 1 "RegisterInterface"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::usb::ds::IDsInterface"))
  (sysmisc-give out-obj0 "nn::usb::ds::IDsInterface"))

(defipc-command "nn::usb::ds::IDsService" 2 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::ds::IDsService" 3 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsService" 4 "ClearDeviceData"
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 5 "AddUsbStringDescriptor"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::usb::ds::IDsService" 6 "DeleteUsbStringDescriptor"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 7 "SetUsbDeviceDescriptor"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 8 "SetBinaryObjectStore"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 9 "EnableDevice"
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 10 "DisableDevice"
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 11 "GetSpeed"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 0 "ReOpen"
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 1 "Close"
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 2 "GetCompletionEvent_2"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::hs::IClientEpSession" 3 "PopulateRing"
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 4 "PostBufferAsync_2"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 5 "GetXferReport"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 6 "BatchBufferAsync"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x21))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 7 "CreateSmmuSpace"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 8 "ShareReportRing"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::hs::IClientIfSession" 1 "SetInterface"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 2 "GetInterface"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 3 "GetAlternateInterface"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 4 "GetCurrentFrame"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 5 "CtrlXferAsync"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 6 "GetCtrlXferCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::hs::IClientIfSession" 7 "GetCtrlXferReport"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 8 "ResetDevice"
  rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 9 "OpenUsbEp"
  :args ((in-raw (bytes #x14 4)))
  :outs ((out-raw (bytes #x7 1)))
  :out-objects ((out-obj0 "nn::usb::hs::IClientEpSession"))
  (sysh-zero-out out-raw 7) (sysmisc-give out-obj0 "nn::usb::hs::IClientEpSession"))

(defipc-command "nn::usb::hs::IClientRootSession" 0 "BindClientProcess_2"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 1 "QueryAllInterfaces"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 2 "QueryAvailableInterfaces"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 3 "QueryAcquiredInterfaces"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 4 "CreateInterfaceAvailableEvent"
  :args ((in-raw (bytes #x12 2)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::hs::IClientRootSession" 5 "DestroyInterfaceAvailableEvent"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 6 "GetInterfaceStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::hs::IClientRootSession" 7 "AcquireUsbIf"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6))
  :out-objects ((out-obj0 "nn::usb::hs::IClientIfSession"))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-give out-obj0 "nn::usb::hs::IClientIfSession"))

(defipc-command "nn::usb::hs::IClientRootSession" 8 "SetTestMode"
  :args ((in-raw (bytes #xc 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleManager" 0 "OpenCradleSession"
  :out-objects ((out-obj0 "nn::usb::pd::detail::IPdCradleSession"))
  (sysmisc-give out-obj0 "nn::usb::pd::detail::IPdCradleSession"))

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 0 "SetCradleVdo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 1 "GetCradleVdo"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 2 "ResetCradleUsbHub"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 3 "GetHostPdcFirmwareType"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 4 "GetHostPdcFirmwareRevision"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 5 "GetHostPdcManufactureId"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 6 "GetHostPdcDeviceId"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 7 "EnableCradleRecovery"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 8 "DisableCradleRecovery"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdManager" 0 "OpenSession"
  :out-objects ((out-obj0 "nn::usb::pd::detail::IPdSession"))
  (sysmisc-give out-obj0 "nn::usb::pd::detail::IPdSession"))

(defipc-command "nn::usb::pd::detail::IPdSession" 0 "BindNoticeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::pd::detail::IPdSession" 1 "UnbindNoticeEvent"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 2 "GetStatus"
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 3 "GetNotice"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 4 "EnablePowerRequestNotice"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 5 "DisablePowerRequestNotice"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 6 "ReplyPowerRequest"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 0 "GetPowerEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::pm::IPmMainService" 1 "GetPowerState"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 2 "GetDataEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::pm::IPmMainService" 3 "GetDataRole"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 4 "SetDiagData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 5 "GetDiagData"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pm::IPmObserverService" 0 "GetTopologyChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::pm::IPmObserverService" 1 "GetFlattenedTopology"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::qdb::IQdbManager" 0 "ImportQuirkDevices"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::qdb::IQdbManager" 1 "HasQuirk"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)
