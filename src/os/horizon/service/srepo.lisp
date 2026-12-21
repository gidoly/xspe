;;;; srepo.lisp - Horizon srepo IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for srepo promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 64) *srepo-wd-id* *srepo-used-bytes*)
  (type (unsigned-byte 32) *srepo-wd-active* *srepo-report-count* *srepo-push-ev* *srepo-syslog-ev*)
)

(defparameter *srepo-wd-id* 0)
(defparameter *srepo-wd-active* 0)
(defparameter *srepo-report-count* 0)
(defparameter *srepo-used-bytes* 0)
(defparameter *srepo-push-ev* event-max)
(defparameter *srepo-syslog-ev* event-max)

(defun srepo-reset ()
  "reset srepo batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *srepo-wd-id* 0 *srepo-wd-active* 0 *srepo-report-count* 0 *srepo-used-bytes* 0
        *srepo-push-ev* event-max *srepo-syslog-ev* event-max)
  nil)

(defmacro srepo-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defun srepo-record-report (bytes)
  (declare (type (unsigned-byte 64) bytes))
  (setq *srepo-report-count* (wrap 32 (+ *srepo-report-count* 1))
        *srepo-used-bytes* (wrap 64 (+ *srepo-used-bytes* (max 64 bytes))))
  rc-ok)

(defipc-interface "nn::srepo::detail::ipc::ISyslogLogger" :prefix "si-srepo-isysloglog" :fallback "stub_ok")

(defipc-command "nn::srepo::detail::ipc::IAsyncContext" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::srepo::detail::ipc::IAsyncContext" 1 "Cancel"
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::IAsyncContext" 2 "GetResult"
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10100 "SaveReport"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  (srepo-record-report (+ buf0-size buf1-size)))

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10101 "SaveReportWithUser"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  (srepo-record-report (+ buf0-size buf1-size)))

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10300 "SendReportWithUser"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x9))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::srepo::detail::ipc::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::srepo::detail::ipc::IAsyncContext"))

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 12000 "RegisterWatchdog"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x8 8)))
  (setq *srepo-wd-id* (+ *srepo-wd-id* 1) *srepo-wd-active* (+ *srepo-wd-active* 1))
  (out-put out-raw 8 *srepo-wd-id*) rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 12001 "UnregisterWatchdog"
  :args ((in-raw (bytes #x8 8)))
  (when (> *srepo-wd-active* 0) (setq *srepo-wd-active* (- *srepo-wd-active* 1)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20200 "GetPushEventReadableHandle"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (srepo-give-event *srepo-push-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10200 "SaveReportForAntiPiracy"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10201 "SaveReportWithUserForAntiPiracy"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11000 "NotifyUserList"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11001 "NotifyUserDeleted"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11002 "NotifyUserRegistered"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11005 "NotifyUserClosedWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11006 "NotifyUserOpenedWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11100 "NotifyCompletedNetworkRequestChanged"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11200 "NotifyFriendPresenceChanged"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11300 "NotifyNotificationConnectivityChanged"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11400 "NotifyDeviceOperationModeChanged"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11500 "NotifySystemPowerStateChanged"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11600 "NotifyAppletLaunched"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11601 "NotifyAppletExited"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11602 "NotifyForegroundAppletChanged"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11700 "NotifyControllerCountChanged"
  :args ((in-raw (bytes #x3 1)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11800 "NotifyAudioInStarted"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11801 "NotifyAudioInStopped"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11810 "NotifyLaunchApplicationStorage"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11811 "NotifyApplicationRightsInfo"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 13000 "GetSyslogLogger"
  :outs ((out-raw (bytes #xc 4)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::srepo::detail::ipc::ISyslogLogger"))
  ;; UNVERIFIED: persistent event handle
  (sysh-zero-out out-raw 12)
  (let ((h (srepo-give-event *srepo-syslog-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles)
        h
        (progn (setq out-handle0 h)
               (sysmisc-give out-obj0 "nn::srepo::detail::ipc::ISyslogLogger")))))

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20100 "PopReport"
  :buffers ((buf0 #xa) (buf1 #x6))
  :outs ((out-raw (bytes #x38 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 56) rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20300 "Shutdown"
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20400 "PopLostByBufferShortageInfo"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20401 "GetBufferUsageInfo"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *srepo-used-bytes*)
  (out-put (+ out-raw 8) 8 *srepo-report-count*)
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20402 "SetDurationReportChatteringDetectionThreshold"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20500 "GetWatchdogStatistics"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *srepo-wd-id*)
  (out-put (+ out-raw 8) 8 *srepo-wd-active*)
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20600 "NotifyForegroundTransmissionResult"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISyslogLogger" 0 "ReallocateBuffer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)
