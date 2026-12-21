;;;; spsm.lisp - Horizon spsm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for spsm promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *sg-spsm-wake-reason* *spsm-sleep-ev*)
  (type (unsigned-byte 64) *sg-spsm-alarm*)
  (type (unsigned-byte 8) *sg-spsm-always-reboot* *sg-spsm-shutdown*)
)

(defparameter *sg-spsm-alarm* 0)
(defparameter *sg-spsm-always-reboot* 0)
(defparameter *sg-spsm-shutdown* 0)
(defparameter *sg-spsm-wake-reason* 0)
(defparameter *spsm-sleep-ev* event-max)

(defun spsm-reset ()
  "reset spsm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-spsm-alarm* 0 *sg-spsm-always-reboot* 0 *sg-spsm-shutdown* 0 *sg-spsm-wake-reason* 0
        *spsm-sleep-ev* event-max)
  nil)

(defmacro spsm-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::spsm::detail::IPowerStateInterface" 1 "EnterSleep"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (spsm-give-event *spsm-sleep-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::spsm::detail::IPowerStateInterface" 2 "GetLastWakeReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-spsm-wake-reason*) rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 3 "Shutdown"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-spsm-shutdown* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 6 "AnalyzeLogForLastSleepWakeSequence"
  :outs ((out-raw (bytes #x50 8)))
  (sysg-zero-out out-raw 80)
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 7 "ResetEventLog"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 8 "AnalyzePerformanceLogForLastSleepWakeSequence"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 9 "ChangeHomeButtonLongPressingTime"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 10 "PutErrorState"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 11 "InvalidateCurrentHomeButtonPressing"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 12 "EmulatePowerButtonPressedBriefly"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 13 "EmulatePowerButtonPressedFor7Sec"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 14 "SetAlwaysRebootFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-spsm-always-reboot* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 15 "SetWakeReasonOverride"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-spsm-wake-reason* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 16 "SetWakeupAlarm"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-spsm-alarm* (wr64 in-raw)) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::spsm::detail::IPowerStateInterface" 0 "GetCurrentState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)                         ; Awake
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 4 "GetNotificationMessageEventHandle"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::spsm::detail::IPowerStateInterface" 5 "ReceiveNotificationMessage"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)
  rc-ok)
