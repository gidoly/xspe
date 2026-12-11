;;;; lp2p.lisp - Horizon lp2p IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for lp2p promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-interface "nn::lp2p::detail::ISfService" :prefix "si-lp2p-isfservice" :fallback "stub_ok")
(defipc-interface "nn::lp2p::detail::ISfServiceCreator" :prefix "si-lp2p-isfservice-2" :fallback "stub_ok")
(defipc-interface "nn::lp2p::detail::ISfServiceMonitor" :prefix "si-lp2p-isfservice-3" :fallback "stub_ok")
(defipc-interface "nn::lp2p::monitor::detail::ISfMonitorService" :prefix "si-lp2p-isfmonitor" :fallback "stub_ok")
(defipc-interface "nn::lp2p::monitor::detail::ISfMonitorServiceCreator" :prefix "si-lp2p-isfmonitor-2" :services ("lp2p:m") :fallback "stub_ok")

(defipc-command "nn::lp2p::detail::ISfService" 0 "Initialize_4"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 512 "Scan_2"
  :buffers ((buf0 #x19 u8 769) (buf1 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 768 "CreateGroup"
  :buffers ((buf0 #x31))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 776 "DestroyGroup"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 784 "SetAdvertiseData"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1536 "SendToOtherGroup"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1544 "RecvFromOtherGroup"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x14 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1552 "AddAcceptableGroupId"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1560 "ClearAcceptableGroupId"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceCreator" 0 "CreateNetworkService"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::lp2p::detail::ISfService"))
  (sysmisc-give out-obj0 "nn::lp2p::detail::ISfService"))

(defipc-command "nn::lp2p::detail::ISfServiceCreator" 8 "CreateNetworkServiceMonitor"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::lp2p::detail::ISfServiceMonitor"))
  (sysmisc-give out-obj0 "nn::lp2p::detail::ISfServiceMonitor"))

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 0 "Initialize_5"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 256 "AttachNetworkInterfaceStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 264 "GetNetworkInterfaceLastError"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 272 "GetRole"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 280 "GetAdvertiseData"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 281 "GetAdvertiseData2"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 288 "GetGroupInfo"
  :buffers ((buf0 #x32))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 296 "GetGroupInfo2"
  :buffers ((buf0 #x32) (buf1 #x31))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 304 "GetGroupOwner"
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 312 "GetIpConfig"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 320 "GetLinkLevel"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 328 "AttachJoinEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 336 "GetMembers"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorService" 0 "Initialize_6"
  rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorService" 288 "GetGroupInfo"
  :buffers ((buf0 #x32))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorService" 320 "GetLinkLevel"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorServiceCreator" 0 "CreateMonitorService"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::lp2p::monitor::detail::ISfMonitorService"))
  (sysmisc-give out-obj0 "nn::lp2p::monitor::detail::ISfMonitorService"))
