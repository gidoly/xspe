;;;; pctl.lisp - Horizon pctl IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pctl promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant pctl-play-timer-not-configured 7)
(defconstant rc-pctl-wrong-pin #xCA8E) ; 142-101 InvalidPin

(defun pctl-play-timer (off)
  "the play timer's display at OFF of the reply"
  (declare (type (unsigned-byte 32) off))
  (out-put off 8 (if (/= *pctl-play-timer-on* 0) 0 pctl-play-timer-not-configured))
  (out-put (+ off 8) 8 0)
  (out-put (+ off 16) 8 0)
  rc-ok)

(defconstant pctl-free-comm-max 16)

(declaim
  (type (unsigned-byte 32) *si-kv-18* *pctl-pin-len* *pctl-free-comm-n* *pctl-safety-level*
        *pctl-exempt-n* *pctl-post-interval* *pctl-pin-ev* *pctl-sync-ev* *pctl-timer-ev*
        *pctl-ext-timer-ev* *pctl-err-ctx-ev*)
  (type (unsigned-byte 8) *si-kv-19* *pctl-play-timer-on* *pctl-features-disabled* *pctl-restricted*
        *pctl-temp-unlocked* *pctl-sys-entered* *pctl-stereo-confirmed* *pctl-alarm-disabled*)
  (type (simple-array (unsigned-byte 8) (8)) *pctl-pin*)
  (type (simple-array (unsigned-byte 8) (3)) *pctl-safety-settings*)
  (type (simple-array (unsigned-byte 8) (68)) *pctl-timer-settings*)
  (type (simple-array (unsigned-byte 64) (16)) *pctl-free-comm* *pctl-exempt*))

(defparameter *si-kv-18* 0)
(defparameter *si-kv-19* 0)
(defparameter *pctl-pin-len* 0)
(defparameter *pctl-free-comm-n* 0)
(defparameter *pctl-safety-level* 0)
(defparameter *pctl-exempt-n* 0)
(defparameter *pctl-post-interval* 0)
(defparameter *pctl-pin-ev* event-max)
(defparameter *pctl-sync-ev* event-max)
(defparameter *pctl-timer-ev* event-max)
(defparameter *pctl-ext-timer-ev* event-max)
(defparameter *pctl-err-ctx-ev* event-max)
(defparameter *pctl-play-timer-on* 0)
(defparameter *pctl-features-disabled* 0)
(defparameter *pctl-restricted* 0)
(defparameter *pctl-temp-unlocked* 0)
(defparameter *pctl-sys-entered* 0)
(defparameter *pctl-stereo-confirmed* 0)
(defparameter *pctl-alarm-disabled* 0)
(defparameter *pctl-pin* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *pctl-safety-settings* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *pctl-timer-settings* (make-array 68 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *pctl-free-comm* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pctl-exempt* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))

(defun pctl-reset ()
  "reset pctl batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-kv-18* 0 *si-kv-19* 0 *pctl-pin-len* 0 *pctl-free-comm-n* 0 *pctl-safety-level* 0
        *pctl-exempt-n* 0 *pctl-post-interval* 0
        *pctl-pin-ev* event-max *pctl-sync-ev* event-max *pctl-timer-ev* event-max
        *pctl-ext-timer-ev* event-max *pctl-err-ctx-ev* event-max
        *pctl-play-timer-on* 0 *pctl-features-disabled* 0 *pctl-restricted* 0
        *pctl-temp-unlocked* 0 *pctl-sys-entered* 0 *pctl-stereo-confirmed* 0 *pctl-alarm-disabled* 0)
  (dotimes (i 8) (setf (aref *pctl-pin* i) 0))
  (dotimes (i 3) (setf (aref *pctl-safety-settings* i) 0))
  (dotimes (i 68) (setf (aref *pctl-timer-settings* i) 0))
  (dotimes (i pctl-free-comm-max) (setf (aref *pctl-free-comm* i) 0 (aref *pctl-exempt* i) 0))
  nil)

(defun pctl-list-add (arr count-val app-id)
  "add APP-ID to ARR if absent and room remains -> new count"
  (declare (type (simple-array (unsigned-byte 64) (16)) arr) (type (unsigned-byte 32) count-val) (type (unsigned-byte 64) app-id))
  (dotimes (i count-val)
    (when (= (aref arr i) app-id) (return-from pctl-list-add count-val)))
  (when (< count-val pctl-free-comm-max)
    (setf (aref arr count-val) app-id)
    (setq count-val (+ count-val 1)))
  count-val)

(defun pctl-list-del (arr count-val app-id)
  "remove APP-ID from ARR if present -> new count"
  (declare (type (simple-array (unsigned-byte 64) (16)) arr) (type (unsigned-byte 32) count-val) (type (unsigned-byte 64) app-id))
  (dotimes (i count-val count-val)
    (when (= (aref arr i) app-id)
      (loop for j from i below (- count-val 1) do
        (setf (aref arr j) (aref arr (+ j 1))))
      (setq count-val (- count-val 1))
      (setf (aref arr count-val) 0)
      (return count-val))))

(defun pctl-free-comm-add (app-id)
  (declare (type (unsigned-byte 64) app-id))
  (setq *pctl-free-comm-n* (pctl-list-add *pctl-free-comm* *pctl-free-comm-n* app-id))
  nil)

(defun pctl-free-comm-del (app-id)
  (declare (type (unsigned-byte 64) app-id))
  (setq *pctl-free-comm-n* (pctl-list-del *pctl-free-comm* *pctl-free-comm-n* app-id))
  nil)

(defun pctl-pin-matches-p (buf buf-size)
  "T when no PIN is set or guest BUF matches *PCTL-PIN*"
  (declare (type (unsigned-byte 64) buf buf-size))
  (if (= *pctl-pin-len* 0)
      t
      (and (/= buf 0)
           (>= buf-size *pctl-pin-len*)
           (or (= buf-size *pctl-pin-len*) (= (wr8 (+ buf *pctl-pin-len*)) 0))
           (dotimes (i *pctl-pin-len* t)
             (when (/= (wr8 (+ buf i)) (aref *pctl-pin* i)) (return nil))))))

(defmacro pctl-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1005 "ConfirmSystemSettingsPermission"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1007 "RevertRestrictionTemporaryUnlocked"
  (setq *pctl-temp-unlocked* 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1008 "EnterRestrictedSystemSettings"
  (setq *pctl-sys-entered* 1)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1009 "LeaveRestrictedSystemSettings"
  (setq *pctl-sys-entered* 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1011 "RevertRestrictedSystemSettingsEntered"
  (setq *pctl-sys-entered* 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1020 "ConfirmLaunchSharedApplicationPermission"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1021 "TryBeginFreeCommunicationForStreamPlay"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1022 "EndFreeCommunicationForStreamPlay"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1034 "GetSafetyLevelSettings"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x3 1)))
  (dotimes (i 3) (out-put (+ out-raw i) 1 (aref *pctl-safety-settings* i)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1036 "SetCustomSafetyLevelSettings"
  :args ((in-raw (bytes #x3 1)))
  (dotimes (i 3) (setf (aref *pctl-safety-settings* i) (wr8 (+ in-raw i))))
  (when (< *pctl-sync-ev* event-max) (event-signal *pctl-sync-ev*))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1037 "GetDefaultRatingOrganization"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-18*) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1038 "SetDefaultRatingOrganization"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-18* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1042 "AddToFreeCommunicationApplicationList"
  :args ((in-raw (bytes #x8 8)))
  (pctl-free-comm-add (wr64 in-raw))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1043 "DeleteSettings"
  (let ((pe *pctl-pin-ev*) (se *pctl-sync-ev*) (te *pctl-timer-ev*))
    (declare (type (unsigned-byte 32) pe se te))
    (pctl-reset)
    (setq *pctl-pin-ev* pe *pctl-sync-ev* se *pctl-timer-ev* te)
    (when (< pe event-max) (event-signal pe))
    (when (< se event-max) (event-signal se)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1044 "GetFreeCommunicationApplicationList"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let* ((start (wr32 in-raw))
         (cap (floor buf0-size 8))
         (avail (if (< start *pctl-free-comm-n*) (- *pctl-free-comm-n* start) 0))
         (cnt (min cap avail)))
    (declare (type (unsigned-byte 32) start cap avail cnt))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i cnt) (ww64 (+ buf0 (* i 8)) (aref *pctl-free-comm* (+ start i))))
    (out-put out-raw 4 cnt))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1045 "UpdateFreeCommunicationApplicationList"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1046 "DisableFeaturesForReset"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1047 "NotifyApplicationDownloadStartedOld"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1048 "NotifyNetworkProfileCreated"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1049 "ResetFreeCommunicationApplicationList"
  (setq *pctl-free-comm-n* 0)
  (dotimes (i pctl-free-comm-max) (setf (aref *pctl-free-comm* i) 0))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1050 "AddToFreeCommunicationApplicationList_1050"
  :args ((in-raw (bytes #x10 8)))
  (pctl-free-comm-add (wr64 in-raw))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1051 "NotifyApplicationDownloadStarted"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1061 "ConfirmStereoVisionRestrictionConfigurable"
  (setq *pctl-stereo-confirmed* 1)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1062 "GetStereoVisionRestriction"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-19*) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1063 "SetStereoVisionRestriction"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-19* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1064 "ResetConfirmedStereoVisionPermission"
  (setq *pctl-stereo-confirmed* 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1201 "UnlockRestrictionTemporarily"
  :buffers ((buf0 #x9))
  (if (pctl-pin-matches-p buf0 buf0-size)
      (progn (setq *pctl-temp-unlocked* 1) rc-ok)
      rc-pctl-wrong-pin))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1202 "UnlockSystemSettingsRestriction"
  :buffers ((buf0 #x9))
  (if (pctl-pin-matches-p buf0 buf0-size)
      (progn (setq *pctl-sys-entered* 1) rc-ok)
      rc-pctl-wrong-pin))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1203 "SetPinCode"
  :buffers ((buf0 #x9))
  (let ((n (min 8 buf0-size)))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i 8) (setf (aref *pctl-pin* i) (if (< i n) (wr8 (+ buf0 i)) 0)))
    (setq *pctl-pin-len* n))
  (when (< *pctl-pin-ev* event-max) (event-signal *pctl-pin-ev*))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1204 "GenerateInquiryCode"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1205 "CheckMasterKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1206 "GetPinCodeLength"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *pctl-pin-len*) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1207 "GetPinCodeChangedEvent"
  :out-handles ((out-handle0 copy))
  (let ((h (pctl-give-event *pctl-pin-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1208 "GetPinCode"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (let ((n (min *pctl-pin-len* buf0-size)))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n) (ww8 (+ buf0 i) (aref *pctl-pin* i)))
    (out-put out-raw 4 n))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1406 "GetSettingsLastUpdated"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1411 "GetPairingAccountInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1421 "GetAccountNickname"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1424 "GetAccountState"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1451 "StartPlayTimer"
  (setq *pctl-play-timer-on* 1)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1452 "StopPlayTimer"
  (setq *pctl-play-timer-on* 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1454 "GetPlayTimerRemainingTime"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1455 "IsRestrictedByPlayTimer"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1425 "RequestPostEvents"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1426 "GetPostEventInterval"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *pctl-post-interval*) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1427 "SetPostEventInterval"
  :args ((in-raw (bytes #x4 4)))
  (setq *pctl-post-interval* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1456 "GetPlayTimerSettingsOld"
  :outs ((out-raw (bytes #x44 4)))
  (dotimes (i 68) (out-put (+ out-raw i) 1 (aref *pctl-timer-settings* i)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1458 "IsPlayTimerAlarmDisabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *pctl-alarm-disabled*) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1471 "NotifyWrongPinCodeInputManyTimes"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1472 "CancelNetworkRequest"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1474 "ClearUnlinkedEvent"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1475 "GetExtendedPlayTimerEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (pctl-give-event *pctl-ext-timer-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1501 "SetTimerEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1601 "DisableAllFeatures"
  :outs ((out-raw (bytes #x1 1)))
  (setq *pctl-features-disabled* 1)
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1602 "PostEnableAllFeatures"
  :outs ((out-raw (bytes #x1 1)))
  (setq *pctl-features-disabled* 0)
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1603 "IsAllFeaturesDisabled"
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 1 *pctl-features-disabled*)
  (out-put (+ out-raw 1) 1 (if (= *pctl-features-disabled* 0) 1 0))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1901 "DeleteFromFreeCommunicationApplicationListForDebug"
  :args ((in-raw (bytes #x8 8)))
  (pctl-free-comm-del (wr64 in-raw))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1902 "ClearFreeCommunicationApplicationListForDebug"
  (setq *pctl-free-comm-n* 0)
  (dotimes (i pctl-free-comm-max) (setf (aref *pctl-free-comm* i) 0))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1903 "GetExemptApplicationListCountForDebug"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *pctl-exempt-n*) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1904 "GetExemptApplicationListForDebug"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let* ((start (wr32 in-raw))
         (cap (floor buf0-size 8))
         (avail (if (< start *pctl-exempt-n*) (- *pctl-exempt-n* start) 0))
         (cnt (min cap avail)))
    (declare (type (unsigned-byte 32) start cap avail cnt))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i cnt) (ww64 (+ buf0 (* i 8)) (aref *pctl-exempt* (+ start i))))
    (out-put out-raw 4 cnt))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1905 "UpdateExemptApplicationListForDebug"
  :buffers ((buf0 #x5))
  (let ((n (min pctl-free-comm-max (floor buf0-size 8))))
    (declare (type (unsigned-byte 32) n))
    (setq *pctl-exempt-n* 0)
    (dotimes (i pctl-free-comm-max) (setf (aref *pctl-exempt* i) 0))
    (dotimes (i n)
      (setq *pctl-exempt-n* (pctl-list-add *pctl-exempt* *pctl-exempt-n* (wr64 (+ buf0 (* i 8)))))))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1906 "AddToExemptApplicationListForDebug"
  :args ((in-raw (bytes #x8 8)))
  (setq *pctl-exempt-n* (pctl-list-add *pctl-exempt* *pctl-exempt-n* (wr64 in-raw)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1907 "DeleteFromExemptApplicationListForDebug"
  :args ((in-raw (bytes #x8 8)))
  (setq *pctl-exempt-n* (pctl-list-del *pctl-exempt* *pctl-exempt-n* (wr64 in-raw)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1908 "ClearExemptApplicationListForDebug"
  (setq *pctl-exempt-n* 0)
  (dotimes (i pctl-free-comm-max) (setf (aref *pctl-exempt* i) 0))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1941 "DeletePairing"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1951 "SetPlayTimerSettingsForDebugOld"
  :args ((in-raw (bytes #x44 4)))
  (dotimes (i 68) (setf (aref *pctl-timer-settings* i) (wr8 (+ in-raw i))))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1952 "GetPlayTimerSpentTimeForTest"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1953 "SetPlayTimerAlarmDisabledForDebug"
  :args ((in-raw (bytes #x1 1)))
  (setq *pctl-alarm-disabled* (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1954 "IsBedtimeAlarmEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1955 "GetBedtimeAlarmTime"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1956 "GetBedtimeAlarmTimeHour"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1957 "GetBedtimeAlarmTimeMinute"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1958 "GetBedtimeAlarmResetTimeHour"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1959 "GetBedtimeAlarmResetTimeMinute"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1960 "GetExtraPlayingTimeForDebug"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2001 "RequestPairingAsync"
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2002 "FinishRequestPairing"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2003 "AuthorizePairingAsyncOld"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2004 "FinishAuthorizePairing"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2005 "RetrievePairingInfoAsync"
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2006 "FinishRetrievePairingInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2007 "UnlinkPairingAsync"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2008 "FinishUnlinkPairing"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2009 "GetAccountMiiImageAsync"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #xc 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 12) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2010 "FinishGetAccountMiiImage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2011 "GetAccountMiiImageContentTypeAsync"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #xc 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 12) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2012 "FinishGetAccountMiiImageContentType"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2013 "SynchronizeParentalControlSettingsAsync"
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2014 "FinishSynchronizeParentalControlSettings"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2015 "FinishSynchronizeParentalControlSettingsWithLastUpdated"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2016 "RequestUpdateExemptionListAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2017 "AuthorizePairingAsync"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2019 "RequestUpdateDeviceUsersBackground"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2021 "RequestCopyPairingAsync"
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2022 "FinishRequestCopyPairing"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2023 "IsFromPairingActiveDevice"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2024 "RollbackCopyPairing"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 3001 "GetErrorContextChangedEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (pctl-give-event *pctl-err-ctx-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9401 "GetEvents"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9402 "GetEventsWithJson"
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9403 "RequestPostEvents_9403"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9404 "GetPostEventInterval_9404"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *pctl-post-interval*) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9405 "SetPostEventInterval_9405"
  :args ((in-raw (bytes #x4 4)))
  (setq *pctl-post-interval* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 145601 "GetPlayTimerSettings"
  :outs ((out-raw (bytes #x44 4)))
  (dotimes (i 68) (out-put (+ out-raw i) 1 (aref *pctl-timer-settings* i)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 195101 "SetPlayTimerSettingsForDebug"
  :args ((in-raw (bytes #x44 4)))
  (dotimes (i 68) (setf (aref *pctl-timer-settings* i) (wr8 (+ in-raw i))))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::pctl::detail::ipc::IParentalControlServiceFactory" 0 "CreateService"
  :args ((pid pid))
  :out-objects ((service "nn::pctl::detail::ipc::IParentalControlService"))
  (misc-give service "nn::pctl::detail::ipc::IParentalControlService"))

(defipc-command "nn::pctl::detail::ipc::IParentalControlServiceFactory" 1 "CreateServiceWithoutInitialize"
  :args ((pid pid))
  :out-objects ((service "nn::pctl::detail::ipc::IParentalControlService"))
  (misc-give service "nn::pctl::detail::ipc::IParentalControlService"))

;; UNVERIFIED: unrestricted parental controls answers matching ScarletNX pctl
(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1 "Initialize"
  (setf (aref *obj-data* self) 1)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1001 "CheckFreeCommunicationPermission"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1002 "ConfirmLaunchApplicationPermission"
  :args ((application-id "nn::ncm::ApplicationId") (nacp-flag b8))
  :buffers ((restriction-bitset #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1003 "ConfirmResumeApplicationPermission"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1004 "ConfirmSnsPostPermission"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1006 "IsRestrictionTemporaryUnlocked"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *pctl-temp-unlocked*)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1010 "IsRestrictedSystemSettingsEntered"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *pctl-sys-entered*)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1012 "GetRestrictedFeatures"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1013 "ConfirmStereoVisionPermission"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1014 "ConfirmPlayableApplicationVideoOld"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1015 "ConfirmPlayableApplicationVideo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1016 "ConfirmShowNewsPermission"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1017 "EndFreeCommunication"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1018 "IsFreeCommunicationAvailable"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1019 "ConfirmLaunchApplicationPermission_1019"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1031 "IsRestrictionEnabled"
  :outs ((enabled b8))
  (setq enabled (if (and (= *pctl-features-disabled* 0)
                         (or (> *pctl-safety-level* 0) (/= *pctl-restricted* 0))
                         (= *pctl-temp-unlocked* 0))
                    1 0))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1032 "GetSafetyLevel"
  :outs ((safety-level i32))
  (setq safety-level (sext 32 *pctl-safety-level*))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1033 "SetSafetyLevel"
  :args ((in-raw (bytes #x4 4)))
  (setq *pctl-safety-level* (wr32 in-raw))
  (when (< *pctl-sync-ev* event-max) (event-signal *pctl-sync-ev*))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1035 "GetCurrentSettings"
  :outs ((out-raw (bytes #x3 1)))
  (dotimes (i 3) (out-put (+ out-raw i) 1 (aref *pctl-safety-settings* i)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1039 "GetFreeCommunicationApplicationListCount"
  :outs ((count i32))
  (setq count (sext 32 *pctl-free-comm-n*))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1065 "IsStereoVisionPermitted"
  :outs ((permitted b8))
  (setq permitted (if (or (= *si-kv-19* 0) (/= *pctl-features-disabled* 0) (/= *pctl-temp-unlocked* 0)) 1 0))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1403 "IsPairingActive"
  :outs ((active b8))
  (setq active 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1432 "GetSynchronizationEvent"
  :out-handles ((event copy))
  (let ((h (pctl-give-event *pctl-sync-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq event h) rc-ok))))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1453 "IsPlayTimerEnabled"
  :outs ((enabled b8))
  (setq enabled *pctl-play-timer-on*)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1457 "GetPlayTimerEventToRequestSuspension"
  :out-handles ((event copy))
  (let ((h (pctl-give-event *pctl-timer-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq event h) rc-ok))))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1459 "GetPlayTimerRemainingTimeDisplayInfo"
  :outs ((info "nn::pctl::PlayTimerRemainingTimeDisplayInfo"))
  (pctl-play-timer info))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1460 "Unknown1460"
  :args ((unknown u8))
  :outs ((info "nn::pctl::PlayTimerRemainingTimeDisplayInfo"))
  (pctl-play-timer info))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1473 "GetUnlinkedEvent"
  :out-handles ((event copy))
  (misc-event event))
