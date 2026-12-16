;;;; bgtc.lisp - Horizon bgtc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for bgtc promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *si-bgtc-task-interval*)
  (type (unsigned-byte 8) *si-bgtc-half-awake* *si-bgtc-sleep-unsup* *si-bgtc-stay-half*)
)

(defparameter *si-bgtc-half-awake* 0)
(defparameter *si-bgtc-sleep-unsup* 0)
(defparameter *si-bgtc-stay-half* 0)
(defparameter *si-bgtc-task-interval* 0)

(defun bgtc-reset ()
  "reset bgtc batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-bgtc-half-awake* 0 *si-bgtc-sleep-unsup* 0 *si-bgtc-stay-half* 0 *si-bgtc-task-interval* 0)
  nil)

(defipc-command "nn::bgtc::IStateControlService" 3 "NotifyEnteringHalfAwake"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-bgtc-half-awake* (wr8 in-raw)) rc-ok)

(defipc-command "nn::bgtc::IStateControlService" 4 "NotifyLeavingHalfAwake"
  (setq *si-bgtc-half-awake* 0) rc-ok)

(defipc-command "nn::bgtc::IStateControlService" 5 "SetIsUsingSleepUnsupportedDevices"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-bgtc-sleep-unsup* (wr8 in-raw)) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 1 "NotifyTaskStarting"
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 2 "NotifyTaskFinished"
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 4 "IsInHalfAwake"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-bgtc-half-awake*) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 5 "NotifyClientName"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 6 "IsInFullAwake"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (= *si-bgtc-half-awake* 0) 1 0)) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 11 "ScheduleTask"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-bgtc-task-interval* (wr32 in-raw)) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 12 "GetScheduledTaskInterval"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-bgtc-task-interval*) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 13 "UnscheduleTask"
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 15 "SchedulePeriodicTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 100 "CreateTaskService"
  :out-objects ((out-obj0 "nn::bgtc::ITaskService"))
  (sysmisc-give out-obj0 "nn::bgtc::ITaskService"))

(defipc-command "nn::bgtc::ITaskService" 16 "ScheduleStrictTask"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 102 "WillDisconnectNetworkWhenEnteringSleep"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 103 "WillStayHalfAwakeInsteadSleep"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-bgtc-stay-half*) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 200 "EnableStayHalfAwake"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-bgtc-stay-half* (wr8 in-raw)) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::bgtc::IStateControlService" 1 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::bgtc::IStateControlService" 2 "GetStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::bgtc::ITaskService" 3 "GetTriggerEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::bgtc::ITaskService" 14 "GetScheduleEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::bgtc::ITaskService" 101 "GetOperationMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *am-docked*)
  rc-ok)
