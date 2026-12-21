;;;; olsc.lisp - Horizon olsc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for olsc promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant rc-olsc-null-argument #xC8B3)

(defconstant rc-olsc-not-initialized #xCAB3)

(defconstant rc-account-membership-required #x27F27C)

(declaim
  (type (unsigned-byte 32) *olsc-native-ev*))

(defparameter *olsc-native-ev* event-max)

(defun olsc-reset ()
  "reset olsc HLE state at boot (services-reset, hooks.lisp)"
  (setq *olsc-native-ev* event-max)
  nil)

(defmacro olsc-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defun olsc-check (self uid)
  "check that session SELF was initialized and UID is non-zero -> rc-ok or error"
  (declare (type (unsigned-byte 32) self) (type (unsigned-byte 64) uid))
  (cond ((= (aref *obj-data* self) 0) rc-olsc-not-initialized)
        ((and (= (wr64 uid) 0) (= (wr64 (+ uid 8)) 0)) rc-olsc-null-argument)
        (t rc-ok)))

(defipc-interface "nn::olsc::srv::IAsyncDataTransferPolicyRequest" :prefix "si-olsc-iasyncdata" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IAsyncListData" :prefix "si-olsc-iasynclist" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IAsyncTransferRequest" :prefix "si-olsc-iasynctran" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IDaemonController" :prefix "si-olsc-idaemoncon" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IForbiddenSaveDataIndication" :prefix "si-olsc-iforbidden" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::INativeHandleHolder" :prefix "si-olsc-inativehan" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IOlscServiceForSystemService" :prefix "si-olsc-iolscservi" :services ("olsc:s") :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IRemoteStorageController" :prefix "si-olsc-iremotesto" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::ITransferTaskListController" :prefix "si-olsc-itransfert" :fallback "stub_ok")

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 0 "GetResult"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 1 "Cancel"
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 2 "IsAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (= (aref *obj-data* self) 0) 1 0)) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 3 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 100 "GetDataTransferPolicy"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 0 "GetResult"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 1 "Cancel"
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 2 "IsAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (= (aref *obj-data* self) 0) 1 0)) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 3 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::olsc::srv::IAsyncListData" 100 "GetDataCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 101 "GetData"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 0 "GetResult"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 1 "Cancel"
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 2 "IsAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (= (aref *obj-data* self) 0) 1 0)) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 3 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 100 "GetOperationProgressInfo"
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 0 "GetApplicationAutoTransferSetting"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 1 "SetApplicationAutoTransferSetting"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 2 "GetGlobalAutoUploadSetting"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 3 "SetGlobalAutoUploadSetting"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 4 "RunTransferTaskAutonomyRegistration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 5 "GetGlobalAutoDownloadSetting"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 6 "SetGlobalAutoDownloadSetting"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 10 "CreateForbiddenSaveDataInidication"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IForbiddenSaveDataIndication"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IForbiddenSaveDataIndication"))

(defipc-command "nn::olsc::srv::IDaemonController" 11 "StopAutonomyTaskExecution"
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::IDaemonController" 12 "GetAutonomyTaskStatus"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 13 "Cmd13"
  :out-objects ((out-obj0 "xspe::stub::IObject") (out-obj1 "xspe::stub::IObject"))
  (si-seq (sysmisc-give out-obj0 "xspe::stub::IObject") (sysmisc-give out-obj1 "xspe::stub::IObject")))

(defipc-command "nn::olsc::srv::IForbiddenSaveDataIndication" 0 "Update"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::olsc::srv::INativeHandleHolder" 0 "GetNativeHandle"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (olsc-give-event *olsc-native-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 15 "SetCustomData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 16 "DeleteSaveDataBackupSetting"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 18 "GetSaveDataBackupInfoCache"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 19 "UpdateSaveDataBackupInfoCacheAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 22 "DeleteSaveDataBackupAsync"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 25 "ListDownloadableSaveDataBackupInfoAsync"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncListData"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncListData"))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 26 "DownloadSaveDataBackupAsync"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncTransferRequest"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncTransferRequest"))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 27 "UploadSaveDataBackupAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncTransferRequest"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncTransferRequest"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 0 "GetTransferTaskListController"
  :out-objects ((out-obj0 "nn::olsc::srv::ITransferTaskListController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::ITransferTaskListController"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1 "GetRemoteStorageController"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 2 "GetDaemonController"
  :out-objects ((out-obj0 "nn::olsc::srv::IDaemonController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IDaemonController"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 10 "PrepareDeleteUserProperty"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 11 "DeleteUserSaveDataProperty"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 12 "InvalidateMountCache"
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 13 "DeleteDeviceSaveDataProperty"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 100 "ListTransferTaskErrorInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 101 "GetTransferTaskErrorInfoCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 102 "RemoveTransferTaskErrorInfo0"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 103 "GetTransferTaskErrorInfo0"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 104 "GetTransferTaskErrorInfoUpdateNativeHandleHolder"
  :out-objects ((out-obj0 "nn::olsc::srv::INativeHandleHolder"))
  (sysmisc-give out-obj0 "nn::olsc::srv::INativeHandleHolder"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 105 "GetTransferTaskErrorInfo"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 200 "GetDataTransferPolicy"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 201 "DeleteDataTransferPolicyCache"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 203 "RequestUpdateDataTransferPolicyCacheAsync"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 204 "ClearDataTransferPolicyCache"
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 205 "RequestGetDataTransferPolicyAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncDataTransferPolicyRequest"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncDataTransferPolicyRequest"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 206 "Cmd206"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 300 "GetUserSaveDataProperty"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 301 "SetUserSaveDataProperty"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 302 "Cmd302"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 400 "CleanupSaveDataBackupContextForSpecificApplications"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 900 "DeleteAllTransferTask"
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 902 "DeleteAllSeriesInfo"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 903 "DeleteAllSdaInfoCache"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 904 "DeleteAllApplicationSetting"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 905 "DeleteAllTransferTaskErrorInfo"
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 906 "RegisterTransferTaskErrorInfo"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 907 "AddSaveDataArchiveInfoCache"
  :args ((in-raw (bytes #x78 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 908 "DeleteSeriesInfo"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 909 "GetSeriesInfo"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 910 "RemoveTransferTaskErrorInfo"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 911 "DeleteAllSeriesInfoForSaveDataBackup"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 912 "DeleteSeriesInfoForSaveDataBackup"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 913 "GetSeriesInfoForSaveDataBackup"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 914 "Cmd914"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1000 "Cmd1000"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1100 "RepairUpdateIssueInfoCacheAync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1110 "RepairGetIssueInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1111 "RepairListIssueInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1112 "RepairListOperationPermissionInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1113 "RepairListDataInfoForRepairedSaveDataDownload"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1114 "RepairListDataInfoForOriginalSaveDataDownload"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1120 "RepairUploadSaveDataAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1121 "RepairUploadSaveDataAsync1"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1122 "RepairDownloadRepairedSaveDataAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1123 "RepairDownloadOriginalSaveDataAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1124 "RepairGetOperationProgressInfo"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 10000 "GetOlscServiceForSystemService"
  :out-objects ((out-obj0 "nn::olsc::srv::IOlscServiceForSystemService"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IOlscServiceForSystemService"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 0 "RegisterUploadSaveDataTransferTask"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 1 "RegisterDownloadSaveDataTransferTask"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 3 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 6 "ClearDataInfoCache"
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 7 "RequestUpdateDataInfoCacheAsync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 8 "RequestUpdateDataInfoCacheOfSpecifiedApplicationAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 9 "DeleteDataInfoCache"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 10 "GetDataNewness"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 11 "RequestDeleteDataAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 12 "RegisterUploadSaveDataTransferTaskDetail"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 13 "RequestRegisterNotificationTokenAsync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 14 "GetDataNewnessByApplicationId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 15 "RegisterUploadSaveDataTransferTaskForAutonomyRegistration"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 16 "RequestCleanupToDeleteSaveDataArchiveAsync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 17 "ListDataInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 18 "GetDataInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 19 "GetDataInfoCacheUpdateNativeHandleHolder"
  :out-objects ((out-obj0 "nn::olsc::srv::INativeHandleHolder"))
  (sysmisc-give out-obj0 "nn::olsc::srv::INativeHandleHolder"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 20 "RequestUpdateSaveDataBackupInfoCacheAsync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 21 "ListLoadedDataInfo"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 22 "GetLoadedDataInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 23 "ApplyLoadedData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 24 "DeleteLoadedData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 25 "RegisterDownloadSaveDataTransferTaskForAutonomyRegistration"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 26 "Cmd26"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 27 "Cmd27"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x38 8)))
  (sysh-zero-out out-raw 56) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 28 "Cmd28"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 29 "Cmd29"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 800 "Cmd800"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 900 "SetLoadedDataMissing"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 901 "Cmd901"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 0 "GetTransferTaskCountForOcean"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 1 "GetTransferTaskInfoForOcean"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 2 "ListTransferTaskInfoForOcean"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 3 "DeleteTransferTaskForOcean"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 4 "RaiseTransferTaskPriorityForOcean"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 5 "GetTransferTaskEndEventNativeHandleHolder"
  :out-objects ((out-obj0 "nn::olsc::srv::INativeHandleHolder"))
  (sysmisc-give out-obj0 "nn::olsc::srv::INativeHandleHolder"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 6 "GetTransferTaskProgressForOcean"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 7 "GetTransferTaskLastResultForOcean"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 8 "StopNextTransferTaskExecution"
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 9 "GetTransferTaskStartEventNativeHandleHolder"
  :out-objects ((out-obj0 "nn::olsc::srv::INativeHandleHolder"))
  (sysmisc-give out-obj0 "nn::olsc::srv::INativeHandleHolder"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 10 "SuspendTransferTaskForOcean"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 11 "GetCurrentTransferTaskInfoForOcean"
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 12 "FindTransferTaskInfoForOcean"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 13 "CancelCurrentRepairTransferTask"
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 14 "GetRepairTransferTaskProgress"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 15 "EnsureExecutableForRepairTransferTask"
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 16 "GetTransferTaskCount"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 17 "GetTransferTaskInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 18 "ListTransferTaskInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 19 "DeleteTransferTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 20 "RaiseTransferTaskPriority"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 21 "GetTransferTaskProgress"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 22 "GetTransferTaskLastResult"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 23 "SuspendTransferTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 24 "GetCurrentTransferTaskInfo"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 25 "FindTransferTaskInfo"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 26 "Cmd26"
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 27 "Cmd27"
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 28 "Cmd28"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 29 "Cmd29"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 30 "Cmd30"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x38 8)))
  (sysh-zero-out out-raw 56) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 0 "Initialize"
  :args ((pid pid))
  (setf (aref *obj-data* self) 1)
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 10 "VerifySaveDataBackupLicenseAsync"
  :args ((uid "nn::account::Uid"))
  :out-objects ((result "nn::olsc::srv::IAsyncResult"))
  (let ((r (olsc-check self uid)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok)
        r
        (progn
          (when (ipc-say-once (logior (ash (+ (iface-of "nn::olsc::srv::IOlscServiceForApplication") 1) 16) 10))
            (ipc-say 1 "olsc: the game checks the license for save data backups, which no online service gives here: it ends with 2124-5113, membership required"))
          (setq r (misc-give result "nn::olsc::srv::IAsyncResult"))
          (when (= r rc-ok)
            (setf (aref *obj-data* (- result 1)) rc-account-membership-required))
          r))))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 13 "GetSaveDataBackupSetting"
  :args ((uid "nn::account::Uid"))
  :outs ((setting "nn::olsc::SaveDataBackupSetting"))
  (setq setting 0)
  (olsc-check self uid))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 14 "SetSaveDataBackupSettingEnabled"
  :args ((uid "nn::account::Uid") (enabled b8))
  (olsc-check self uid))

(defipc-command "nn::olsc::srv::IAsyncResult" 0 "GetResult"
  (aref *obj-data* self))

(defipc-command "nn::olsc::srv::IAsyncResult" 1 "Cancel"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncResult" 2 "IsAvailable"
  :outs ((available b8))
  (setq available 1)
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncResult" 3 "GetSystemEvent"
  :out-handles ((event copy))
  (misc-event event 1))
