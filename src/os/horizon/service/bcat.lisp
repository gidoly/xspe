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
(defconstant bcat-tasks-max 16)

(declaim (type (simple-array (unsigned-byte 8) (16)) *bcat-task-used* *bcat-task-sys* *bcat-task-blocked* *bcat-task-pass*)
         (type (simple-array (unsigned-byte 64) (16)) *bcat-task-tid* *bcat-task-timer* *bcat-pass-tid*)
         (type (unsigned-byte 32) *bcat-pass-count* *bcat-susp-ev* *bcat-notif-ev*)
         (type (unsigned-byte 8) *bcat-sync-cancelled*))
(defparameter *bcat-task-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *bcat-task-sys* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *bcat-task-blocked* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *bcat-task-pass* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *bcat-task-tid* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *bcat-task-timer* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *bcat-pass-tid* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *bcat-pass-count* 0)
(defparameter *bcat-susp-ev* event-max)
(defparameter *bcat-notif-ev* event-max)
(defparameter *bcat-sync-cancelled* 0)

(defun bcat-reset ()
  "reset bcat delivery task and passphrase state at boot (services-reset, hooks.lisp)"
  (setq *bcat-pass-count* 0 *bcat-sync-cancelled* 0 *bcat-susp-ev* event-max *bcat-notif-ev* event-max)
  (dotimes (i bcat-tasks-max)
    (setf (aref *bcat-task-used* i) 0 (aref *bcat-task-sys* i) 0
          (aref *bcat-task-blocked* i) 0 (aref *bcat-task-pass* i) 0
          (aref *bcat-task-tid* i) 0 (aref *bcat-task-timer* i) 0
          (aref *bcat-pass-tid* i) 0))
  nil)

(defun bcat-pass-has-p (tid)
  "return 1 if a passphrase was registered for TID, else 0"
  (declare (type (unsigned-byte 64) tid))
  (dotimes (i *bcat-pass-count* 0)
    (when (= (aref *bcat-pass-tid* i) tid) (return 1))))

(defun bcat-pass-record (tid)
  "record a passphrase entry for TID even before its delivery task is registered"
  (declare (type (unsigned-byte 64) tid))
  (when (and (= (bcat-pass-has-p tid) 0) (< *bcat-pass-count* bcat-tasks-max))
    (setf (aref *bcat-pass-tid* *bcat-pass-count*) tid)
    (setq *bcat-pass-count* (+ *bcat-pass-count* 1)))
  (dotimes (i bcat-tasks-max)
    (when (and (= (aref *bcat-task-used* i) 1) (= (aref *bcat-task-tid* i) tid))
      (setf (aref *bcat-task-pass* i) 1)))
  nil)

(defun bcat-find-task (tid sys)
  (declare (type (unsigned-byte 64) tid) (type (unsigned-byte 8) sys))
  (dotimes (i bcat-tasks-max bcat-tasks-max)
    (when (and (= (aref *bcat-task-used* i) 1) (= (aref *bcat-task-tid* i) tid) (= (aref *bcat-task-sys* i) sys))
      (return i))))

(defun bcat-register-task (tid sys)
  (declare (type (unsigned-byte 64) tid) (type (unsigned-byte 8) sys))
  (let ((existing (bcat-find-task tid sys)))
    (if (< existing bcat-tasks-max)
        rc-ok
        (dotimes (i bcat-tasks-max rc-out-of-resource)
          (when (= (aref *bcat-task-used* i) 0)
            (setf (aref *bcat-task-used* i) 1 (aref *bcat-task-sys* i) sys
                  (aref *bcat-task-blocked* i) 0 (aref *bcat-task-pass* i) (bcat-pass-has-p tid)
                  (aref *bcat-task-tid* i) tid (aref *bcat-task-timer* i) 0)
            (return rc-ok))))))

(defun bcat-unregister-task (tid sys)
  (declare (type (unsigned-byte 64) tid) (type (unsigned-byte 8) sys))
  (let ((slot (bcat-find-task tid sys)))
    (if (= slot bcat-tasks-max)
        rc-bcat-not-found
        (progn (setf (aref *bcat-task-used* slot) 0 (aref *bcat-task-blocked* slot) 0
                     (aref *bcat-task-pass* slot) 0 (aref *bcat-task-tid* slot) 0
                     (aref *bcat-task-timer* slot) 0)
               rc-ok))))

(defun bcat-list-tasks (sys buf buf-size out-raw)
  (declare (type (unsigned-byte 8) sys) (type (unsigned-byte 64) buf buf-size) (type (unsigned-byte 32) out-raw))
  (let ((cap (if (= buf 0) 0 (min (floor buf-size 8) bcat-tasks-max))) (written 0))
    (declare (type (unsigned-byte 32) cap written))
    (sysmisc-zero-buf buf buf-size)
    (dotimes (i bcat-tasks-max)
      (when (and (= (aref *bcat-task-used* i) 1) (= (aref *bcat-task-sys* i) sys) (< written cap))
        (ww64 (+ buf (* written 8)) (aref *bcat-task-tid* i))
        (setq written (+ written 1))))
    (out-put out-raw 4 written))
  rc-ok)

(defun bcat-set-blocked (tid sys val)
  (declare (type (unsigned-byte 64) tid) (type (unsigned-byte 8) sys val))
  (let ((slot (bcat-find-task tid sys)))
    (if (= slot bcat-tasks-max)
        rc-bcat-not-found
        (progn (setf (aref *bcat-task-blocked* slot) val) rc-ok))))

(defun bcat-set-timer (tid sys timer)
  (declare (type (unsigned-byte 64) tid timer) (type (unsigned-byte 8) sys))
  (let ((slot (bcat-find-task tid sys)))
    (if (= slot bcat-tasks-max)
        rc-bcat-not-found
        (progn (setf (aref *bcat-task-timer* slot) timer) rc-ok))))

(defipc-interface "nn::bcat::ipc::IBcatService" :prefix "si-bcat-ibcatservi" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheDirectoryService" :prefix "si-bcat-ideliveryc" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheFileService" :prefix "si-bcat-ideliveryc-2" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheProgressService" :prefix "si-bcat-ideliveryc-3" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheStorageService" :prefix "si-bcat-ideliveryc-4" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryTaskSuspensionService" :prefix "si-bcat-ideliveryt" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::INotifierService" :prefix "si-bcat-inotifiers" :fallback "stub_ok")

(defipc-command "nn::bcat::ipc::IBcatService" 10100 "RequestSyncDeliveryCache"
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (setq *bcat-sync-cancelled* 0)
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 10101 "RequestSyncDeliveryCacheWithDirectoryName"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (setq *bcat-sync-cancelled* 0)
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 10200 "CancelSyncDeliveryCacheRequest"
  (setq *bcat-sync-cancelled* 1)
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 20100 "RequestSyncDeliveryCacheWithApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (setq *bcat-sync-cancelled* 0)
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 20101 "RequestSyncDeliveryCacheWithApplicationIdAndDirectoryName"
  :args ((in-raw (bytes #x30 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (setq *bcat-sync-cancelled* 0)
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
  (bcat-register-task (wr64 in-raw) 1))

(defipc-command "nn::bcat::ipc::IBcatService" 20401 "UnregisterSystemApplicationDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  (bcat-unregister-task (wr64 in-raw) 1))

(defipc-command "nn::bcat::ipc::IBcatService" 20410 "SetSystemApplicationDeliveryTaskTimer"
  :args ((in-raw (bytes #x10 8)))
  (let ((slot (bcat-find-task (wr64 in-raw) 1)))
    (if (= slot bcat-tasks-max)
        rc-bcat-not-found
        (progn (setf (aref *bcat-task-timer* slot) (wr64 (+ in-raw 8))) rc-ok))))

(defipc-command "nn::bcat::ipc::IBcatService" 30100 "SetPassphrase"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  (bcat-pass-record (wr64 in-raw))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30200 "RegisterDeliveryTask"
  :args ((in-raw (bytes #x10 8)))
  (bcat-register-task (wr64 in-raw) 0))

(defipc-command "nn::bcat::ipc::IBcatService" 30201 "UnregisterDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  (bcat-unregister-task (wr64 in-raw) 0))

(defipc-command "nn::bcat::ipc::IBcatService" 30202 "BlockDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  (bcat-set-blocked (wr64 in-raw) 0 1))

(defipc-command "nn::bcat::ipc::IBcatService" 30203 "UnblockDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  (bcat-set-blocked (wr64 in-raw) 0 0))

(defipc-command "nn::bcat::ipc::IBcatService" 30210 "SetDeliveryTaskTimer"
  :args ((in-raw (bytes #x10 8)))
  (bcat-set-timer (wr64 in-raw) 0 (wr64 (+ in-raw 8))))

(defipc-command "nn::bcat::ipc::IBcatService" 30300 "RegisterSystemApplicationDeliveryTasks"
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90100 "GetDeliveryTaskList"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (bcat-list-tasks 0 buf0 buf0-size out-raw))

(defipc-command "nn::bcat::ipc::IBcatService" 90101 "GetDeliveryTaskListForSystem"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (bcat-list-tasks 1 buf0 buf0-size out-raw))

(defipc-command "nn::bcat::ipc::IBcatService" 90200 "GetDeliveryList"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90201 "ClearDeliveryCacheStorage"
  :args ((in-raw (bytes #x8 8)))
  (let ((tid (wr64 in-raw)))
    (declare (type (unsigned-byte 64) tid))
    (dotimes (i bcat-tasks-max)
      (when (and (= (aref *bcat-task-used* i) 1) (= (aref *bcat-task-tid* i) tid))
        (setf (aref *bcat-task-used* i) 0 (aref *bcat-task-blocked* i) 0 (aref *bcat-task-pass* i) 0))))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90202 "ClearDeliveryTaskSubscriptionStatus"
  (dotimes (i bcat-tasks-max)
    (setf (aref *bcat-task-blocked* i) 0))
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
  (when (= *bcat-susp-ev* event-max) (setq *bcat-susp-ev* (event-new 0)))
  (if (= *bcat-susp-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *bcat-susp-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::bcat::ipc::INotifierService" 0 "GetEvent"
  :out-handles ((out-handle0 copy))
  (when (= *bcat-notif-ev* event-max) (setq *bcat-notif-ev* (event-new 0)))
  (if (= *bcat-notif-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *bcat-notif-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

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

(defipc-command "nn::bcat::detail::ipc::IBcatService" 30200 "RegisterDeliveryTask"
  :args ((in-raw (bytes #x10 8)))
  (bcat-register-task (wr64 in-raw) 0))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 30201 "UnregisterDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  (bcat-unregister-task (wr64 in-raw) 0))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 30202 "BlockDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  (bcat-set-blocked (wr64 in-raw) 0 1))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 30203 "UnblockDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  (bcat-set-blocked (wr64 in-raw) 0 0))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 30210 "SetDeliveryTaskTimer"
  :args ((in-raw (bytes #x10 8)))
  (bcat-set-timer (wr64 in-raw) 0 (wr64 (+ in-raw 8))))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 90100 "GetDeliveryTaskList"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (bcat-list-tasks 0 buf0 buf0-size out-raw))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 90101 "GetDeliveryTaskListForSystem"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (bcat-list-tasks 1 buf0 buf0-size out-raw))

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
