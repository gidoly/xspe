;;;; notifica.lisp - Horizon notifica IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for notifica promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 16) *sh-notif-alarm-id*)
  (type (unsigned-byte 64) *notifa-pid* *sh-notif-pres0* *sh-notif-pres1*)
  (type (unsigned-byte 32) *notifica-sys-ev*)
)

(defparameter *notifa-pid* 0)
(defparameter *sh-notif-alarm-id* 0)
(defparameter *sh-notif-pres0* 0)
(defparameter *sh-notif-pres1* 0)
(defparameter *notifica-sys-ev* event-max)

(defun notifica-reset ()
  "reset notifica batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *notifa-pid* 0 *sh-notif-alarm-id* 0 *sh-notif-pres0* 0 *sh-notif-pres1* 0
        *notifica-sys-ev* event-max)
  nil)

(defmacro notifica-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::notification::server::INotificationSystemEventAccessor" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (notifica-give-event *notifica-sys-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::notification::server::INotificationServices" 520 "ListAlarmSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1000 "GetNotificationCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1010 "ListNotifications"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1030 "ClearNotifications"
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1040 "GetNotificationSendingNotifier"
  :out-objects ((out-obj0 "nn::notification::server::INotificationSystemEventAccessor"))
  (sysmisc-give out-obj0 "nn::notification::server::INotificationSystemEventAccessor"))

(defipc-command "nn::notification::server::INotificationServices" 8999 "GetCurrentTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 (time-wall-seconds)) rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 500 "RegisterAlarmSetting"
  :buffers ((buf0 #x15) (buf1 #x5))
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 1) rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 510 "UpdateAlarmSetting"
  :buffers ((buf0 #x15) (buf1 #x5))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 520 "ListAlarmSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 530 "LoadApplicationParameter"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 540 "DeleteAlarmSetting"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 1000 "Initialize"
  :args ((pid pid))
  (setq *notifa-pid* pid) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 500 "RegisterAlarmSetting"
  :buffers ((buf0 #x15) (buf1 #x5))
  :outs ((out-raw (bytes #x2 2)))
  (setq *sh-notif-alarm-id* (wrap 16 (+ *sh-notif-alarm-id* 1))) (out-put out-raw 2 *sh-notif-alarm-id*) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 510 "UpdateAlarmSetting"
  :buffers ((buf0 #x15) (buf1 #x5))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 530 "LoadApplicationParameter"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 540 "DeleteAlarmSetting"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1020 "DeleteNotification"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1500 "SetNotificationPresentationSetting"
  :args ((in-raw (bytes #x11 1)))
  (setq *sh-notif-pres0* (wr64 (+ in-raw 1)) *sh-notif-pres1* (wr64 (+ in-raw 9))) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1510 "GetNotificationPresentationSetting"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *sh-notif-pres0*) (out-put (+ out-raw 8) 8 *sh-notif-pres1*) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 2000 "GetAlarmSetting"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 2001 "GetAlarmSettingWithApplicationParameter"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x16) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 2010 "SetAlarmSettingIsMuted"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 2020 "IsAlarmSettingDeletable"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 3000 "Cmd3000"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 3010 "Cmd3010"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 8000 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 8010 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 9000 "GetAlarmSettingNextNotificationTime"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)
