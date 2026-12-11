;;;; prepo.lisp - Horizon prepo IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for prepo promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim (type (unsigned-byte 8) *prepo-agreement-check*))

(declaim (type (unsigned-byte 64) *prepo-operation-mode*))

(declaim (type (unsigned-byte 32) *prepo-report-count*))

(defparameter *prepo-agreement-check* 0)

(defparameter *prepo-operation-mode* 0)

(defparameter *prepo-report-count* 0)

(defun prepo-reset ()
  "reset prepo service state to factory defaults"
  (setq *prepo-agreement-check* 0 *prepo-operation-mode* 0 *prepo-report-count* 0)
  nil)

(defun prepo-save-report ()
  "record a play report submission against the fixed counter without allocating"
  (setq *prepo-report-count* (wrap 32 (+ *prepo-report-count* 1)))
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30400 "GetStatistics"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30401 "GetThroughputHistory"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30500 "GetLastUploadError"
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30600 "GetApplicationUploadSummary"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 50100 "ReadAllApplicationReportFiles"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10100 "SaveReportOld"
  :args ((pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10101 "SaveReportWithUserOld"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10102 "SaveReportOld2"
  :args ((pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10103 "SaveReportWithUserOld2"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10104 "SaveReportOld3"
  :args ((pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10105 "SaveReportWithUserOld3"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10106 "SaveReport"
  :args ((pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10107 "SaveReportWithUser"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

;; UNVERIFIED: prepo offline transmission, SendReport (22.0.0+) and storage usage queries
(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10200 "RequestImmediateTransmission"
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10300 "GetTransmissionStatus"
  :outs ((status i32))
  (setq status 0) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10400 "GetSystemSessionId"
  :outs ((id u64))
  (setq id 0) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10500 "SendReportWithUser"
  :args ((flag u8) (memory-size u32) (report-size u32) (uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9))
  :handles ((report copy))
  :out-objects ((context "nn::prepo::detail::ipc::IAsyncContext"))
  (prepo-save-report)
  (misc-give context "nn::prepo::detail::ipc::IAsyncContext"))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10501 "SendReport"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::prepo::detail::ipc::IAsyncContext"))
  :unsorted t
  (prepo-save-report)
  (misc-give out-obj0 "nn::prepo::detail::ipc::IAsyncContext"))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20100 "SaveSystemReportOld"
  :args ((application-id "nn::ApplicationId"))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20101 "SaveSystemReportWithUserOld"
  :args ((uid "nn::account::Uid") (application-id "nn::ApplicationId"))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20102 "SaveSystemReport"
  :args ((application-id "nn::ApplicationId"))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20103 "SaveSystemReportWithUser"
  :args ((uid "nn::account::Uid") (application-id "nn::ApplicationId"))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20200 "SetOperationMode"
  :args ((mode u64))
  (setq *prepo-operation-mode* mode) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30100 "ClearStorage"
  (setq *prepo-report-count* 0) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30200 "ClearStatistics"
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30300 "GetStorageUsage"
  :outs ((out-raw (bytes #x10 8)))
  (misc-zero-raw out-raw 16)
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 40100 "IsUserAgreementCheckEnabled"
  :outs ((enabled b8))
  (setq enabled *prepo-agreement-check*) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 40101 "SetUserAgreementCheckEnabled"
  :args ((enabled b8))
  (setq *prepo-agreement-check* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 90100 "GetStorageUsageOld"
  :outs ((system-used u64) (application-used u64))
  (setq system-used 0 application-used 0)
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IAsyncContext" 0 "GetSystemEvent"
  :out-handles ((event copy))
  (misc-event event 1))

(defipc-command "nn::prepo::detail::ipc::IAsyncContext" 1 "Cancel"
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IAsyncContext" 2 "GetResult"
  rc-ok)
