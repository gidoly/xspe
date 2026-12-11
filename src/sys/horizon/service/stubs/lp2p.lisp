;;;; lp2p.lisp - the IPC declarations of lp2p's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::lp2p::detail::ISfService" :fallback "stub_ok")
(defipc-interface "nn::lp2p::detail::ISfServiceCreator" :fallback "stub_ok")
(defipc-interface "nn::lp2p::detail::ISfServiceMonitor" :fallback "stub_ok")
(defipc-interface "nn::lp2p::monitor::detail::ISfMonitorService" :fallback "stub_ok")
(defipc-interface "nn::lp2p::monitor::detail::ISfMonitorServiceCreator" :services ("lp2p:m") :fallback "stub_ok")

(defipc-command "nn::lp2p::detail::ISfService" 256 "AttachNetworkInterfaceStateChangeEvent"
  :unserved t :nosig t :firmware "9.0.0-9.0.1")

(defipc-command "nn::lp2p::detail::ISfService" 264 "GetNetworkInterfaceLastError"
  :unserved t :nosig t :firmware "9.0.0-9.0.1")

(defipc-command "nn::lp2p::detail::ISfService" 272 "GetRole"
  :unserved t :nosig t :firmware "9.0.0-9.0.1")

(defipc-command "nn::lp2p::detail::ISfService" 280 "GetAdvertiseData"
  :unserved t :nosig t :firmware "9.0.0-9.0.1")

(defipc-command "nn::lp2p::detail::ISfService" 288 "GetGroupInfo"
  :unserved t :nosig t :firmware "9.0.0-9.0.1")

(defipc-command "nn::lp2p::detail::ISfService" 296 "GetGroupInfo2"
  :unserved t :nosig t :firmware "9.0.0-9.0.1")

(defipc-command "nn::lp2p::detail::ISfService" 304 "GetGroupOwner"
  :unserved t :nosig t :firmware "9.0.0-9.0.1")

(defipc-command "nn::lp2p::detail::ISfService" 312 "GetIpConfig"
  :unserved t :nosig t :firmware "9.0.0-9.0.1")

(defipc-command "nn::lp2p::detail::ISfService" 320 "GetLinkLevel"
  :unserved t :nosig t :firmware "9.0.0-9.0.1")
