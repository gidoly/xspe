;;;; avm.lisp - Horizon avm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for avm promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::avm::srv::IAvmService" 100 "GetHighestAvailableVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 101 "GetHighestRequiredVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 102 "GetVersionListEntry"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 103 "GetVersionListImporter"
  :out-objects ((out-obj0 "nn::avm::srv::IVersionListImporter"))
  (sysmisc-give out-obj0 "nn::avm::srv::IVersionListImporter"))

(defipc-command "nn::avm::srv::IAvmService" 200 "GetLaunchRequiredVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 202 "UpgradeLaunchRequiredVersion"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 203 "Cmd203"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1000 "PushLaunchVersion"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1001 "ListVersionList"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1002 "ListRequiredVersion"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1003 "Cmd1003"
  rc-ok)

(defipc-command "nn::avm::srv::IVersionListImporter" 0 "SetTimestamp"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::avm::srv::IVersionListImporter" 1 "PushEntries"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::avm::srv::IVersionListImporter" 2 "Flush"
  rc-ok)
