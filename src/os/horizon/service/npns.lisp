;;;; npns.lisp - Horizon npns IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for npns promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *npns-state* *npns-recv-ev* *npns-state-ev*
        *npns-future-ev* *npns-sys-nsa-tok-ev* *npns-sys-playrep-ev*
        *npns-state-ho-ev* *npns-drop-ho-ev* *npns-sys-cancel-ev*
        *npns-sub-upd-ev*)
  (type (unsigned-byte 64) *si-kv-16*)
)

(defparameter *npns-state* 0)
(defparameter *npns-recv-ev* event-max)
(defparameter *npns-state-ev* event-max)
(defparameter *npns-future-ev* event-max)
(defparameter *npns-sys-nsa-tok-ev* event-max)
(defparameter *npns-sys-playrep-ev* event-max)
(defparameter *npns-state-ho-ev* event-max)
(defparameter *npns-drop-ho-ev* event-max)
(defparameter *npns-sys-cancel-ev* event-max)
(defparameter *npns-sub-upd-ev* event-max)
(defparameter *si-kv-16* 0)

(defun npns-reset ()
  "reset npns batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *npns-state* 0 *si-kv-16* 0 *npns-recv-ev* event-max *npns-state-ev* event-max
        *npns-future-ev* event-max *npns-sys-nsa-tok-ev* event-max *npns-sys-playrep-ev* event-max
        *npns-state-ho-ev* event-max *npns-drop-ho-ev* event-max *npns-sys-cancel-ev* event-max
        *npns-sub-upd-ev* event-max)
  nil)

(defmacro npns-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-interface "nn::npns::IFuture" :prefix "si-npns-ifuture" :fallback "stub_ok")
(defipc-interface "nn::npns::ISubscriptionUpdateNotifier" :prefix "si-npns-isubscript" :fallback "stub_ok")

(defipc-command "nn::npns::ICreateTokenAsyncContext" 1 "GetFinishEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::npns::ICreateTokenAsyncContext" 2 "Cancel"
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::npns::ICreateTokenAsyncContext" 3 "GetResult"
  rc-ok)

(defipc-command "nn::npns::ICreateTokenAsyncContext" 10 "GetToken"
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 1 "ListenTo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 2 "ListenToMyApplicationId"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 3 "Receive"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 4 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-recv-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsUser" 1 "ListenAll"
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 2 "ListenTo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 3 "Receive"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsUser" 4 "ReceiveRaw"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsUser" 5 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-recv-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsUser" 7 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-state-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsUser" 21 "CreateToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x28 8)))
  :unsorted t
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::npns::INpnsUser" 23 "DestroyToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :unsorted t
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 25 "QueryIsTokenValid"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::npns::INpnsUser" 26 "ListenToMyApplicationId"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 101 "Suspend"
  (setq *npns-state* 1) rc-ok)

(defipc-command "nn::npns::INpnsUser" 102 "Resume"
  (setq *npns-state* 0) rc-ok)

(defipc-command "nn::npns::INpnsUser" 103 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *npns-state*) rc-ok)

(defipc-command "nn::npns::INpnsUser" 120 "CreateNotificationReceiver"
  :out-objects ((out-obj0 "nn::npns::INotificationReceiver"))
  (sysmisc-give out-obj0 "nn::npns::INotificationReceiver"))

(defipc-command "nn::npns::INpnsUser" 154 "CreateTokenAsync"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::npns::ICreateTokenAsyncContext"))
  :unsorted t
  (sysmisc-give out-obj0 "nn::npns::ICreateTokenAsyncContext"))

(defipc-command "nn::npns::INpnsSystem" 1 "ListenAll"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 5 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-recv-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsSystem" 7 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-state-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsSystem" 103 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *npns-state*) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 120 "CreateNotificationReceiver"
  :out-objects ((out-obj0 "nn::npns::INotificationReceiver"))
  (sysmisc-give out-obj0 "nn::npns::INotificationReceiver"))

(defipc-command "nn::npns::IFuture" 1 "Cmd1"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-future-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::IFuture" 2 "Cmd2"
  rc-ok)

(defipc-command "nn::npns::IFuture" 3 "Cmd3"
  rc-ok)

(defipc-command "nn::npns::IFuture" 10 "Cmd10"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 5 "ListenToByName"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 2 "ListenTo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 3 "Receive"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 4 "ReceiveRaw"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 6 "ListenUndelivered"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 8 "ListenToByName"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 11 "SubscribeTopic"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 12 "UnsubscribeTopic"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 14 "SubscribeTopicByAccount"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 15 "UnsubscribeTopicByAccount"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 16 "DownloadSubscriptionList"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 17 "Cmd17"
  :out-objects ((out-obj0 "nn::npns::ISubscriptionUpdateNotifier"))
  (sysmisc-give out-obj0 "nn::npns::ISubscriptionUpdateNotifier"))

(defipc-command "nn::npns::INpnsSystem" 21 "CreateToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 22 "CreateTokenWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 23 "DestroyToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 24 "DestroyTokenWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 25 "QueryIsTokenValid"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 26 "ListenToMyApplicationId"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 27 "DestroyTokenAll"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 28 "CreateTokenWithName"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 29 "DestroyTokenWithName"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 31 "UploadTokenToBaaS"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 32 "DestroyTokenForBaaS"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 33 "CreateTokenForBaas"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 35 "LinkNsaId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 36 "UnlinkNsaId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 37 "RelinkNsaId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 40 "GetNetworkServiceAccountIdTokenRequestEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-sys-nsa-tok-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsSystem" 41 "TryPopNetworkServiceAccountIdTokenRequestUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 42 "SetNetworkServiceAccountIdTokenSuccess"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::npns::INpnsSystem" 43 "SetNetworkServiceAccountIdTokenFailure"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 44 "SetUidList"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 45 "PutDigitalTwinKeyValue"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 51 "DeleteDigitalTwinKeyValue"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 52 "Cmd52"
  :buffers ((buf0 #x6) (buf1 #x9))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 53 "Cmd53"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::npns::INpnsSystem" 60 "Cmd60"
  :buffers ((buf0 #x15))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 61 "Cmd61"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 70 "Cmd70"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 101 "Suspend"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 102 "Resume"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 104 "GetStatistics"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 105 "GetPlayReportRequestEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-sys-playrep-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsSystem" 106 "GetLastNotifiedTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-16*) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 107 "SetLastNotifiedTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-16* (wr64 in-raw)) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 111 "GetJid"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 112 "CreateJid"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 113 "DestroyJid"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 114 "AttachJid"
  :buffers ((buf0 #x9) (buf1 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 115 "DetachJid"
  :buffers ((buf0 #xa) (buf1 #xa))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 141 "Cmd141"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 142 "Cmd142"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 143 "Cmd143"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 144 "Cmd144"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 145 "Cmd145"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 146 "Cmd146"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 147 "Cmd147"
  :buffers ((buf0 #x9) (buf1 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 151 "GetStateWithHandover"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 152 "GetStateChangeEventWithHandover"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-state-ho-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsSystem" 153 "GetDropEventWithHandover"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-drop-ho-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsSystem" 154 "CreateTokenAsync"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::npns::ICreateTokenAsyncContext"))
  (sysmisc-give out-obj0 "nn::npns::ICreateTokenAsyncContext"))

(defipc-command "nn::npns::INpnsSystem" 155 "CreateTokenAsyncWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::npns::ICreateTokenAsyncContext"))
  (sysmisc-give out-obj0 "nn::npns::ICreateTokenAsyncContext"))

(defipc-command "nn::npns::INpnsSystem" 156 "CreateTokenWithNameAsync"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::ICreateTokenAsyncContext"))
  (sysmisc-give out-obj0 "nn::npns::ICreateTokenAsyncContext"))

(defipc-command "nn::npns::INpnsSystem" 161 "GetRequestChangeStateCancelEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-sys-cancel-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsSystem" 162 "RequestChangeStateForceTimedWithCancelEvent"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 201 "RequestChangeStateForceTimed"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 202 "RequestChangeStateForceAsync"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 203 "Cmd203"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 204 "Cmd204"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 8 "ListenToByName"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 104 "GetStatistics"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsUser" 111 "GetJid"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsUser" 151 "GetStateWithHandover"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::npns::INpnsUser" 152 "GetStateChangeEventWithHandover"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-state-ho-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::INpnsUser" 153 "GetDropEventWithHandover"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-drop-ho-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::npns::ISubscriptionUpdateNotifier" 1 "Cmd1"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::npns::ISubscriptionUpdateNotifier" 2 "Cmd2"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (npns-give-event *npns-sub-upd-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))
