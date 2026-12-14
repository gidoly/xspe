;;;; bcat.lisp - Horizon bcat IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for bcat promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant rc-bcat-not-found #x47A)

(defconstant bcat-progress-done 9)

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
  rc-bcat-not-found)

(defipc-command "nn::bcat::ipc::IDeliveryCacheDirectoryService" 1 "Read"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheDirectoryService" 2 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 0 "Open"
  :args ((in-raw (bytes #x40 8)))
  rc-bcat-not-found)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 1 "Read"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-bcat-not-found)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 2 "GetSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-bcat-not-found)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 3 "GetDigest"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-bcat-not-found)

(defipc-command "nn::bcat::ipc::IDeliveryCacheProgressService" 0 "GetEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::bcat::ipc::IDeliveryCacheProgressService" 1 "GetImpl"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size)
  (when (and (/= buf0 0) (>= buf0-size 4)) (ww32 buf0 bcat-progress-done))
  rc-ok)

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

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::bcat::detail::ipc::IServiceCreator" 0 "CreateBcatService"
  :args ((pid pid))
  :out-objects ((service "nn::bcat::detail::ipc::IBcatService"))
  (misc-give service "nn::bcat::detail::ipc::IBcatService"))

(defipc-command "nn::bcat::detail::ipc::IServiceCreator" 1 "CreateDeliveryCacheStorageService"
  :args ((pid pid))
  :out-objects ((service "nn::bcat::detail::ipc::IDeliveryCacheStorageService"))
  (misc-give service "nn::bcat::detail::ipc::IDeliveryCacheStorageService"))

(defipc-command "nn::bcat::detail::ipc::IServiceCreator" 2 "CreateDeliveryCacheStorageServiceWithApplicationId"
  :args ((application-id "nn::ApplicationId"))
  :out-objects ((service "nn::bcat::detail::ipc::IDeliveryCacheStorageService"))
  (misc-give service "nn::bcat::detail::ipc::IDeliveryCacheStorageService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 10100 "RequestSyncDeliveryCache"
  :out-objects ((progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))
  (misc-give progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 10101 "RequestSyncDeliveryCacheWithDirectoryName"
  :args ((directory-name "nn::bcat::DirectoryName"))
  :out-objects ((progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))
  (misc-give progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 20100 "RequestSyncDeliveryCacheWithApplicationId"
  :args ((application-id "nn::ApplicationId") (unknown u32))
  :out-objects ((progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))
  (misc-give progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 20101 "RequestSyncDeliveryCacheWithApplicationIdAndDirectoryName"
  :args ((application-id "nn::ApplicationId") (unknown u32) (directory-name "nn::bcat::DirectoryName"))
  :out-objects ((progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))
  (misc-give progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 20300 "GetDeliveryCacheStorageUpdateNotifier"
  :args ((application-id "nn::ApplicationId"))
  :out-objects ((notifier "nn::bcat::detail::ipc::INotifierService"))
  (misc-give notifier "nn::bcat::detail::ipc::INotifierService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 20301 "RequestSuspendDeliveryTask"
  :args ((application-id "nn::ApplicationId"))
  :out-objects ((suspension "nn::bcat::detail::ipc::IDeliveryTaskSuspensionService"))
  (misc-give suspension "nn::bcat::detail::ipc::IDeliveryTaskSuspensionService"))

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheProgressService" 0 "GetEvent"
  :out-handles ((event copy))
  (setq event (event-give 1)) (if (= event 0) rc-out-of-handles rc-ok))

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheProgressService" 1 "GetImpl"
  :buffers ((impl #x1A (bytes #x200)))
  (dotimes (i impl-size) (ww8 (+ impl i) 0))
  (when (>= impl-size 4) (ww32 impl bcat-progress-done))
  rc-ok)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheStorageService" 0 "CreateFileService"
  :out-objects ((file "nn::bcat::detail::ipc::IDeliveryCacheFileService"))
  (misc-give file "nn::bcat::detail::ipc::IDeliveryCacheFileService"))

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheStorageService" 1 "CreateDirectoryService"
  :out-objects ((directory "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService"))
  (misc-give directory "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService"))

;; UNVERIFIED: empty delivery cache enumerations and not-found file reads
(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheStorageService" 10 "EnumerateDeliveryCacheDirectory"
  :buffers ((directories #x6 (bytes #x20)))
  :outs ((count i32))
  (misc-zero-buf directories directories-size)
  (setq count 0)
  rc-ok)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheFileService" 0 "Open"
  :args ((directory-name "nn::bcat::DirectoryName") (file-name "nn::bcat::FileName"))
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheFileService" 1 "Read"
  :args ((offset i64))
  :buffers ((data #x6))
  :outs ((size u64))
  (setq size 0)
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheFileService" 2 "GetSize"
  :outs ((size i64))
  (setq size 0)
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheFileService" 3 "GetDigest"
  :outs ((digest "nn::bcat::Digest"))
  (misc-zero-raw digest 16)
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::INotifierService" 0 "GetEvent"
  :out-handles ((event copy))
  (misc-event event))

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService" 0 "Open"
  :args ((directory-name "nn::bcat::DirectoryName"))
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService" 1 "Read"
  :buffers ((entries #x6 (bytes #x38)))
  :outs ((count i32))
  (misc-zero-buf entries entries-size)
  (setq count 0)
  rc-ok)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService" 2 "GetCount"
  :outs ((count i32))
  (setq count 0)
  rc-ok)
