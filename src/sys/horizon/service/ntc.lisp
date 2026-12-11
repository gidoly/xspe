;;;; ntc.lisp - ntc: the network clock service with no network.

;;;; SPDX-License-Identifier: GPL-3.0-or-later

;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])

;;;; OpenEnsureNetworkClockAvailabilityService returns a completed task with POSIX wall seconds.


(in-package :sys.horizon.service)


(defipc-command "nn::ntc::detail::service::IStaticService" 0 "OpenEnsureNetworkClockAvailabilityService"
  :args ((event-clear-mode u32) (mode u32))
  :out-objects ((service "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService"))
  (misc-give service "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService"))

(defipc-command "nn::ntc::detail::service::IStaticService" 100 "SuspendAutonomicTimeCorrection"
  rc-ok)

(defipc-command "nn::ntc::detail::service::IStaticService" 101 "ResumeAutonomicTimeCorrection"
  rc-ok)

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 0 "StartTask"
  rc-ok)

;; signaled: the task is done the moment it starts
(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 1 "GetFinishNotificationEvent"
  :out-handles ((event copy))
  (misc-event event 1))

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 2 "GetResult"
  rc-ok)

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 3 "Cancel"
  rc-ok)

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 4 "IsProcessing"
  :outs ((processing b8))
  (setq processing 0)
  rc-ok)

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 5 "GetServerTime"
  :outs ((time i64))
  (setq time (time-wall-seconds))
  rc-ok)
