;;;; pcie.lisp - Horizon pcie IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pcie promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-interface "nn::pcie::detail::ILoggedStateManager" :prefix "pcie-log" :services ("pcie:log") :fallback "stub_ok")
(defipc-interface "nn::pcie::detail::IManager" :prefix "pcie-mgr" :fallback "stub_ok")
(defipc-interface "nn::pcie::detail::ISession" :prefix "pcie-ses" :fallback "stub_ok")

(defipc-command "nn::pcie::detail::ILoggedStateManager" 0 "GetLoggedState"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pcie::detail::ILoggedStateManager" 1 "GetLoggedStateEvent"
  :args ((in-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pcie::detail::IManager" 0 "RegisterClassDriver"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::pcie::detail::ISession"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "nn::pcie::detail::ISession"))

(defipc-command "nn::pcie::detail::IManager" 1 "QueryFunctions"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 0 "QueryFunctions_2"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 1 "AcquireFunction"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pcie::detail::ISession" 2 "ReleaseFunction"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 3 "GetFunctionState"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 4 "GetBarProfile"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 5 "ReadConfig"
  :args ((in-raw (bytes #xC 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 6 "WriteConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 7 "ReadBarRegion"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 8 "WriteBarRegion"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 9 "FindCapability"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 10 "FindExtendedCapability"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 11 "MapDma"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 12 "UnmapDmaByProcVa"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 13 "UnmapDmaByBusAddress"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 14 "GetDmaBusAddress"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 15 "GetDmaBusAddressRange"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 16 "SetDmaEnable"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 17 "AcquireIrq"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 18 "ReleaseIrq"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 19 "SetIrqEnable"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 20 "GetIrqEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pcie::detail::ISession" 21 "SetAspmEnable"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 22 "SetResetUponResumeEnable"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 23 "ResetFunction"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)
