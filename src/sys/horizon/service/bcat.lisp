;;;; bcat.lisp - Horizon bcat IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for bcat promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-interface "nn::bcat::ipc::IBcatService" :prefix "si-bcat-ibcatservi" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheDirectoryService" :prefix "si-bcat-ideliveryc" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheFileService" :prefix "si-bcat-ideliveryc-2" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheProgressService" :prefix "si-bcat-ideliveryc-3" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheStorageService" :prefix "si-bcat-ideliveryc-4" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryTaskSuspensionService" :prefix "si-bcat-ideliveryt" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::INotifierService" :prefix "si-bcat-inotifiers" :fallback "stub_ok")

(defipc-command "nn::bcat::ipc::IBcatService" 10100 "RequestSyncDeliveryCache"
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 10101 "RequestSyncDeliveryCacheWithDirectoryName"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 10200 "CancelSyncDeliveryCacheRequest"
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 20100 "RequestSyncDeliveryCacheWithApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 20101 "RequestSyncDeliveryCacheWithApplicationIdAndDirectoryName"
  :args ((in-raw (bytes #x30 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 20300 "GetDeliveryCacheStorageUpdateNotifier"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::INotifierService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::INotifierService"))

(defipc-command "nn::bcat::ipc::IBcatService" 20301 "RequestSuspendDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryTaskSuspensionService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryTaskSuspensionService"))

(defipc-command "nn::bcat::ipc::IBcatService" 20400 "RegisterSystemApplicationDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 20401 "UnregisterSystemApplicationDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 20410 "SetSystemApplicationDeliveryTaskTimer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30100 "SetPassphrase"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30200 "RegisterDeliveryTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30201 "UnregisterDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30202 "BlockDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30203 "UnblockDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30210 "SetDeliveryTaskTimer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30300 "RegisterSystemApplicationDeliveryTasks"
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90100 "GetDeliveryTaskList"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90101 "GetDeliveryTaskListForSystem"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90200 "GetDeliveryList"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90201 "ClearDeliveryCacheStorage"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90202 "ClearDeliveryTaskSubscriptionStatus"
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90300 "GetPushNotificationLog"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90301 "GetDeliveryCacheStorageUsage"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheDirectoryService" 0 "Open"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheDirectoryService" 1 "Read"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheDirectoryService" 2 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 0 "Open"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 1 "Read"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 2 "GetSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 3 "GetDigest"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheProgressService" 0 "GetEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bcat::ipc::IDeliveryCacheProgressService" 1 "GetImpl"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheStorageService" 0 "CreateFileService"
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheFileService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheFileService"))

(defipc-command "nn::bcat::ipc::IDeliveryCacheStorageService" 1 "CreateDirectoryService"
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheDirectoryService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheDirectoryService"))

(defipc-command "nn::bcat::ipc::IDeliveryCacheStorageService" 10 "EnumerateDeliveryCacheDirectory"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryTaskSuspensionService" 0 "GetEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bcat::ipc::INotifierService" 0 "GetEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))
