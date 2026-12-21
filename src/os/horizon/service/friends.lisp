;;;; friends.lisp - Horizon friends IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for friends promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant rc-account-no-notifications #x1E7C)

(defconstant friend-list-max 16)

(defconstant friend-presence-bytes 256)

(declaim (type (simple-array (unsigned-byte 32) (128)) *friend-ev* *friend-notif-ev*)
         (type (unsigned-byte 32) *friend-pres-perm* *friend-req-recv* *friend-playlog-perm*
               *friend-online-session* *friend-presence-len* *friend-blocked-count* *friend-ph-count*)
         (type (unsigned-byte 8) *friend-presence-active*)
         (type (simple-array (unsigned-byte 8) (256)) *friend-presence-buf*)
         (type (simple-array (unsigned-byte 64) (16)) *friend-blocked-ids* *friend-ph-nsa* *friend-ph-app* *friend-ph-ts*))

(defparameter *friend-ev* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *friend-notif-ev* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *friend-pres-perm* 0)
(defparameter *friend-req-recv* 1)
(defparameter *friend-playlog-perm* 0)
(defparameter *friend-online-session* 0)
(defparameter *friend-presence-active* 0)
(defparameter *friend-presence-len* 0)
(defparameter *friend-presence-buf* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *friend-blocked-ids* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *friend-blocked-count* 0)
(defparameter *friend-ph-nsa* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *friend-ph-app* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *friend-ph-ts* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *friend-ph-count* 0)

(defun friends-reset ()
  "reset friends service state to factory defaults (services-reset, hooks.lisp)"
  (setq *friend-pres-perm* 0 *friend-req-recv* 1 *friend-playlog-perm* 0
        *friend-online-session* 0 *friend-presence-active* 0 *friend-presence-len* 0
        *friend-blocked-count* 0 *friend-ph-count* 0)
  (dotimes (i friend-presence-bytes)
    (setf (aref *friend-presence-buf* i) 0))
  (dotimes (i friend-list-max)
    (setf (aref *friend-blocked-ids* i) 0
          (aref *friend-ph-nsa* i) 0
          (aref *friend-ph-app* i) 0
          (aref *friend-ph-ts* i) 0))
  (dotimes (i obj-max)
    (setf (aref *friend-ev* i) 0 (aref *friend-notif-ev* i) 0))
  nil)

(defun friend-blocked-find (nsa-id)
  "return index 0..15 of NSA-ID in blocked user list, or friend-list-max if absent"
  (declare (type (unsigned-byte 64) nsa-id))
  (dotimes (i *friend-blocked-count* friend-list-max)
    (when (= (aref *friend-blocked-ids* i) nsa-id)
      (return i))))

(defun friend-block-add (nsa-id)
  "insert NSA-ID into the blocked user list if not already present"
  (declare (type (unsigned-byte 64) nsa-id))
  (when (and (/= nsa-id 0)
             (= (friend-blocked-find nsa-id) friend-list-max)
             (< *friend-blocked-count* friend-list-max))
    (setf (aref *friend-blocked-ids* *friend-blocked-count*) nsa-id)
    (setq *friend-blocked-count* (+ *friend-blocked-count* 1)))
  nil)

(defun friend-ph-add (nsa-id app-id)
  "append a play history record (bounded by friend-list-max, dropping oldest on overflow)"
  (declare (type (unsigned-byte 64) nsa-id app-id))
  (when (= *friend-ph-count* friend-list-max)
    (dotimes (i (- friend-list-max 1))
      (setf (aref *friend-ph-nsa* i) (aref *friend-ph-nsa* (+ i 1))
            (aref *friend-ph-app* i) (aref *friend-ph-app* (+ i 1))
            (aref *friend-ph-ts* i) (aref *friend-ph-ts* (+ i 1))))
    (setq *friend-ph-count* (- friend-list-max 1)))
  (setf (aref *friend-ph-nsa* *friend-ph-count*) nsa-id
        (aref *friend-ph-app* *friend-ph-count*) app-id
        (aref *friend-ph-ts* *friend-ph-count*) (clock-now))
  (setq *friend-ph-count* (+ *friend-ph-count* 1))
  nil)

(defun friend-obj-freed (o)
  "release completion or notification event of object O when closed"
  (declare (type (unsigned-byte 32) o))
  (when (< o obj-max)
    (when (/= (aref *friend-ev* o) 0)
      (event-unref (- (aref *friend-ev* o) 1))
      (setf (aref *friend-ev* o) 0))
    (when (/= (aref *friend-notif-ev* o) 0)
      (event-unref (- (aref *friend-notif-ev* o) 1))
      (setf (aref *friend-notif-ev* o) 0)))
  nil)

(defun friend-ev-gc ()
  "release events of IFriendService/INotificationService objects whose last reference went"
  (dotimes (i obj-max)
    (when (= (aref *obj-refs* i) 0)
      (when (/= (aref *friend-ev* i) 0)
        (event-unref (- (aref *friend-ev* i) 1))
        (setf (aref *friend-ev* i) 0))
      (when (/= (aref *friend-notif-ev* i) 0)
        (event-unref (- (aref *friend-notif-ev* i) 1))
        (setf (aref *friend-notif-ev* i) 0))))
  nil)

(defun friend-create-with-event (self iface-id ev-arr)
  "a new friends service object with its own persistent event in EV-ARR -> (+ 1 object), or 0"
  (declare (type (unsigned-byte 32) self iface-id)
           (type (simple-array (unsigned-byte 32) (128)) ev-arr))
  (friend-ev-gc)
  (let ((o (obj-new iface-id (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max)
        0
        (let ((e (event-new 0)))
          (declare (type (unsigned-byte 32) e))
          (if (= e event-max)
              (progn (obj-unref o) 0)
              (progn (setf (aref ev-arr o) (+ e 1))
                     (+ o 1)))))))

(defun friend-create (self)
  "a new IFriendService object with its own completion event -> (+ 1 object), or 0"
  (declare (type (unsigned-byte 32) self))
  (friend-create-with-event self (iface-of "nn::friends::detail::ipc::IFriendService") *friend-ev*))

(defun friend-done (self)
  "signal IFriendService SELF's completion event, as every request except GetCompletionEvent does"
  (declare (type (unsigned-byte 32) self))
  (let ((ev (aref *friend-ev* self)))
    (declare (type (unsigned-byte 32) ev))
    (when (> ev 0) (event-signal (- ev 1))))
  nil)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10110 "GetFriendProfileImage"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10111 "GetFriendProfileImageWithImageSize"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10200 "SendFriendRequestForApplication"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10211 "AddFacedFriendRequestForApplication"
  :args ((pid pid) (in-raw (bytes #x78 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769) (buf2 #x5))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10500 "GetProfileList"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10501 "GetProfileListV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10610 "UpdateUserPresence"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  (let ((n (if (= buf0 0) 0 (min buf0-size friend-presence-bytes))))
    (declare (type (unsigned-byte 32) n))
    (setq *friend-presence-active* 1 *friend-presence-len* n)
    (dotimes (i n)
      (setf (aref *friend-presence-buf* i) (wr8 (+ buf0 i)))))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10702 "AddPlayHistory"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769) (buf2 #x19 u8 769))
  (friend-ph-add (if (and (/= buf0 0) (>= buf0-size 8)) (wr64 buf0) 0) 0)
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 11000 "GetProfileImageUrl"
  :args ((in-raw (bytes #xa4 4)))
  :outs ((out-raw (bytes #xa0 8)))
  (sysh-zero-out out-raw 160) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 11001 "GetProfileImageUrlV2"
  :args ((in-raw (bytes #xa4 4)))
  :outs ((out-raw (bytes #xa0 8)))
  (sysh-zero-out out-raw 160) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20100 "GetFriendCount"
  :args ((pid pid) (in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20101 "GetNewlyFriendCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20102 "GetFriendDetailedInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20103 "SyncFriendList"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20104 "RequestSyncFriendList"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20105 "GetFriendListForViewer"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20106 "UpdateFriendInfoForViewer"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20107 "GetFriendDetailedInfoV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20108 "GetFriendListForViewerV2"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20109 "UpdateFriendInfoForViewerV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20110 "LoadFriendSetting"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20111 "LoadFriendSettingV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20200 "GetReceivedFriendRequestCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20201 "GetFriendRequestListV1"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20202 "GetFriendRequestListV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20203 "GetFriendRequestReceivedNotificationCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20300 "GetFriendCandidateList"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20301 "GetNintendoNetworkIdInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20400 "GetBlockedUserListV1"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let* ((offset (wr32 in-raw))
         (cap (if (= buf0 0) 0 (min friend-list-max (floor buf0-size 8))))
         (avail (if (> *friend-blocked-count* offset) (- *friend-blocked-count* offset) 0))
         (n (min avail cap)))
    (declare (type (unsigned-byte 32) offset cap avail n))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i n)
      (ww64 (+ buf0 (* i 8)) (aref *friend-blocked-ids* (+ offset i))))
    (out-put out-raw 4 n))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20401 "SyncBlockedUserList"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20402 "GetBlockedUserListV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let* ((offset (wr32 in-raw))
         (cap (if (= buf0 0) 0 (min friend-list-max (floor buf0-size 8))))
         (avail (if (> *friend-blocked-count* offset) (- *friend-blocked-count* offset) 0))
         (n (min avail cap)))
    (declare (type (unsigned-byte 32) offset cap avail n))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i n)
      (ww64 (+ buf0 (* i 8)) (aref *friend-blocked-ids* (+ offset i))))
    (out-put out-raw 4 n))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20500 "GetProfileExtraListV1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20501 "GetRelationship"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8)
  (let ((nsa-id (wr64 (+ in-raw 16))))
    (declare (type (unsigned-byte 64) nsa-id))
    (when (< (friend-blocked-find nsa-id) friend-list-max)
      (out-put out-raw 4 2)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20502 "GetProfileExtraListV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20600 "GetUserPresenceViewV1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a (bytes #x100)))
  (sysmisc-zero-buf buf0 buf0-size)
  (when (= *friend-presence-active* 1)
    (dotimes (i (min *friend-presence-len* buf0-size))
      (ww8 (+ buf0 i) (aref *friend-presence-buf* i))))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20601 "GetUserPresenceViewV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a (bytes #x100)))
  (sysmisc-zero-buf buf0 buf0-size)
  (when (and (/= buf0 0) (= *friend-presence-active* 1))
    (dotimes (i (min *friend-presence-len* buf0-size))
      (ww8 (+ buf0 i) (aref *friend-presence-buf* i))))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20700 "GetPlayHistoryListV1"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let* ((offset (wr32 in-raw))
         (cap (if (= buf0 0) 0 (min friend-list-max (floor buf0-size 24))))
         (avail (if (> *friend-ph-count* offset) (- *friend-ph-count* offset) 0))
         (n (min avail cap)))
    (declare (type (unsigned-byte 32) offset cap avail n))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i n)
      (let ((idx (+ offset i))
            (dst (+ buf0 (* i 24))))
        (ww64 dst (aref *friend-ph-nsa* idx))
        (ww64 (+ dst 8) (aref *friend-ph-app* idx))
        (ww64 (+ dst 16) (aref *friend-ph-ts* idx))))
    (out-put out-raw 4 n))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20701 "GetPlayHistoryStatistics"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16)
  (out-put out-raw 4 *friend-ph-count*)
  (when (> *friend-ph-count* 0)
    (out-put (+ out-raw 8) 8 (aref *friend-ph-ts* (- *friend-ph-count* 1))))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20702 "GetPlayHistoryListV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let* ((offset (wr32 in-raw))
         (cap (if (= buf0 0) 0 (min friend-list-max (floor buf0-size 24))))
         (avail (if (> *friend-ph-count* offset) (- *friend-ph-count* offset) 0))
         (n (min avail cap)))
    (declare (type (unsigned-byte 32) offset cap avail n))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i n)
      (let ((idx (+ offset i))
            (dst (+ buf0 (* i 24))))
        (ww64 dst (aref *friend-ph-nsa* idx))
        (ww64 (+ dst 8) (aref *friend-ph-app* idx))
        (ww64 (+ dst 16) (aref *friend-ph-ts* idx))))
    (out-put out-raw 4 n))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20800 "LoadUserSettingV1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a (bytes #x100)))
  (sysmisc-zero-buf buf0 buf0-size)
  (when (and (/= buf0 0) (>= buf0-size 16))
    (ww64 buf0 (wr64 in-raw))
    (ww64 (+ buf0 8) (wr64 (+ in-raw 8))))
  (when (and (/= buf0 0) (>= buf0-size 28))
    (ww32 (+ buf0 16) *friend-pres-perm*)
    (ww32 (+ buf0 20) *friend-req-recv*)
    (ww32 (+ buf0 24) *friend-playlog-perm*))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20801 "SyncUserSetting"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20802 "LoadUserSettingV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a (bytes #x100)))
  (sysmisc-zero-buf buf0 buf0-size)
  (when (and (/= buf0 0) (>= buf0-size 16))
    (ww64 buf0 (wr64 in-raw))
    (ww64 (+ buf0 8) (wr64 (+ in-raw 8))))
  (when (and (/= buf0 0) (>= buf0-size 28))
    (ww32 (+ buf0 16) *friend-pres-perm*)
    (ww32 (+ buf0 20) *friend-req-recv*)
    (ww32 (+ buf0 24) *friend-playlog-perm*))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20900 "RequestListSummaryOverlayNotification"
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 21000 "GetExternalApplicationCatalog"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22000 "GetReceivedFriendInvitationListV1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22001 "GetReceivedFriendInvitationDetailedInfoV1"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22002 "GetReceivedFriendInvitationListV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22003 "GetReceivedFriendInvitationDetailedInfoV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22010 "GetReceivedFriendInvitationCountCache"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30100 "DropFriendNewlyFlags"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30101 "DeleteFriend"
  :args ((in-raw (bytes #x18 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30110 "DropFriendNewlyFlag"
  :args ((in-raw (bytes #x18 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30120 "ChangeFriendFavoriteFlag"
  :args ((in-raw (bytes #x20 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30121 "ChangeFriendOnlineNotificationFlag"
  :args ((in-raw (bytes #x20 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30130 "SetFriendNote"
  :args ((in-raw (bytes #x70 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30131 "RequestUploadPendingNote"
  :args ((in-raw (bytes #x20 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30190 "RequestSyncLocalUpdates"
  :args ((in-raw (bytes #x20 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30200 "SendFriendRequest"
  :args ((in-raw (bytes #x20 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30201 "SendFriendRequestWithApplicationInfoV1"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30202 "CancelFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30203 "AcceptFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30204 "RejectFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30205 "ReadFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30210 "GetFacedFriendRequestRegistrationKey"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30211 "AddFacedFriendRequest"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x5))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30212 "CancelFacedFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30213 "GetFacedFriendRequestProfileImage"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30214 "GetFacedFriendRequestProfileImageFromPath"
  :buffers ((buf0 #x9) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30215 "SendFriendRequestWithExternalApplicationCatalogId"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30216 "ResendFacedFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30217 "SendFriendRequestWithNintendoNetworkIdInfo"
  :args ((in-raw (bytes #x80 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30218 "SendFriendRequestWithApplicationInfoV2"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30400 "BlockUser"
  :args ((in-raw (bytes #x20 8)))
  (friend-block-add (wr64 (+ in-raw 16)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30401 "BlockUserWithApplicationInfoV1"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x19 u8 769))
  (friend-block-add (wr64 (+ in-raw 16)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30402 "UnblockUser"
  :args ((in-raw (bytes #x18 8)))
  (let ((idx (friend-blocked-find (wr64 (+ in-raw 16)))))
    (declare (type (unsigned-byte 32) idx))
    (when (< idx friend-list-max)
      (let ((last (- *friend-blocked-count* 1)))
        (declare (type (unsigned-byte 32) last))
        (when (< idx last)
          (setf (aref *friend-blocked-ids* idx) (aref *friend-blocked-ids* last)))
        (setf (aref *friend-blocked-ids* last) 0)
        (setq *friend-blocked-count* last))))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30403 "BlockUserWithApplicationInfoV2"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x19 u8 769))
  (friend-block-add (wr64 (+ in-raw 16)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30500 "GetProfileExtraFromFriendCodeV1"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30501 "GetProfileExtraFromFriendCodeV2"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30700 "DeletePlayHistory"
  :args ((in-raw (bytes #x10 8)))
  (setq *friend-ph-count* 0)
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30701 "AddPlayHistoryWithApplication"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769) (buf2 #x19 u8 769))
  (friend-ph-add (if (>= buf0-size 8) (wr64 buf0) 0) (wr64 (+ in-raw 16)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30810 "ChangePresencePermission"
  :args ((in-raw (bytes #x18 8)))
  (setq *friend-pres-perm* (wr32 (+ in-raw 16)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30811 "ChangeFriendRequestReception"
  :args ((in-raw (bytes #x18 8)))
  (setq *friend-req-recv* (if (/= (wr32 (+ in-raw 16)) 0) 1 0))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30812 "ChangePlayLogPermission"
  :args ((in-raw (bytes #x18 8)))
  (setq *friend-playlog-perm* (wr32 (+ in-raw 16)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30820 "IssueFriendCode"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30830 "ClearPlayLog"
  :args ((in-raw (bytes #x10 8)))
  (setq *friend-ph-count* 0)
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30900 "SendFriendInvitationV1"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x15) (buf1 #x9) (buf2 #x5))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30901 "SendFriendInvitationV2"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x15) (buf1 #x9) (buf2 #x5))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30910 "ReadFriendInvitation"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30911 "ReadAllFriendInvitations"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 31000 "OpenUser"
  :args ((in-raw (bytes #x28 8)))
  :out-objects ((out-obj0 "nn::friends::detail::ipc::INotificationService"))
  (friend-done self) (sysmisc-give out-obj0 "nn::friends::detail::ipc::INotificationService"))

(defipc-command "nn::friends::detail::ipc::IFriendService" 40100 "DeleteFriendListCache"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 40400 "DeleteBlockedUserListCache"
  :args ((in-raw (bytes #x10 8)))
  (setq *friend-blocked-count* 0)
  (dotimes (i friend-list-max)
    (setf (aref *friend-blocked-ids* i) 0))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 49900 "DeleteNetworkServiceAccountCache"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::INotificationService" 1 "Clear"
  (let ((ev (aref *friend-notif-ev* self)))
    (declare (type (unsigned-byte 32) ev))
    (when (> ev 0) (event-clear (- ev 1))))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::friends::detail::ipc::IServiceCreator" 0 "CreateFriendService"
  :out-objects ((service "nn::friends::detail::ipc::IFriendService"))
  (setq service (friend-create self))
  (if (= service 0) rc-out-of-handles rc-ok))

(defipc-command "nn::friends::detail::ipc::IServiceCreator" 1 "CreateNotificationService"
  :args ((uid "nn::account::Uid"))
  :out-objects ((service "nn::friends::detail::ipc::INotificationService"))
  (setq service (friend-create-with-event self (iface-of "nn::friends::detail::ipc::INotificationService") *friend-notif-ev*))
  (if (= service 0) rc-out-of-handles rc-ok))

(defipc-command "nn::friends::detail::ipc::IServiceCreator" 2 "CreateDaemonSuspendSessionService"
  :out-objects ((service "nn::friends::detail::ipc::IDaemonSuspendSessionService"))
  (misc-give service "nn::friends::detail::ipc::IDaemonSuspendSessionService"))

(defipc-command "nn::friends::detail::ipc::IFriendService" 0 "GetCompletionEvent"
  :out-handles ((event copy))
  (let ((ev (aref *friend-ev* self)))
    (declare (type (unsigned-byte 32) ev))
    (if (= ev 0)
        rc-out-of-handles
        (progn (setq event (event-new-handle (- ev 1)))
               (if (= event 0) rc-out-of-handles rc-ok)))))

(defipc-command "nn::friends::detail::ipc::IFriendService" 1 "Cancel"
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10100 "GetFriendListIds"
  :args ((offset i32) (uid "nn::account::Uid") (filter "nn::friends::detail::ipc::SizedFriendFilter") (pid pid))
  :buffers ((ids #xA (bytes 8)))
  :outs ((count i32))
  (setq count 0) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10101 "GetFriendList"
  :args ((offset i32) (uid "nn::account::Uid") (filter "nn::friends::detail::ipc::SizedFriendFilter") (pid pid))
  :buffers ((friends #x6 (bytes #x200)))
  :outs ((count i32))
  (setq count 0) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10102 "UpdateFriendInfo"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((ids #x9 (bytes 8)) (friends #x6 (bytes #x200)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10120 "CheckFriendListAvailability"
  :args ((uid "nn::account::Uid"))
  :outs ((available b8))
  (setq available 1) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10121 "EnsureFriendListAvailable"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10400 "GetBlockedUserListIds"
  :args ((offset i32) (uid "nn::account::Uid"))
  :buffers ((ids #xA (bytes 8)))
  :outs ((count i32))
  (let* ((start (if (< offset 0) 0 offset))
         (cap (if (= ids 0) 0 (min friend-list-max (floor ids-size 8))))
         (avail (if (> *friend-blocked-count* start) (- *friend-blocked-count* start) 0))
         (n (min avail cap)))
    (declare (type (unsigned-byte 32) start cap avail n))
    (dotimes (i n)
      (ww64 (+ ids (* i 8)) (aref *friend-blocked-ids* (+ start i))))
    (setq count n))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10420 "CheckBlockedUserListAvailability"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1)
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10421 "EnsureBlockedUserListAvailable"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10600 "DeclareOpenOnlinePlaySession"
  :args ((uid "nn::account::Uid"))
  (setq *friend-online-session* 1)
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10601 "DeclareCloseOnlinePlaySession"
  :args ((uid "nn::account::Uid"))
  (setq *friend-online-session* 0)
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10700 "GetPlayHistoryRegistrationKey"
  :args ((include-local b8) (uid "nn::account::Uid"))
  :buffers ((key #x1A (bytes #x40)))
  (misc-zero-buf key key-size)
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10701 "GetPlayHistoryRegistrationKeyWithNetworkServiceAccountId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1A))
  (misc-zero-buf buf0 buf0-size)
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::INotificationService" 0 "GetEvent"
  :out-handles ((event copy))
  (let ((ev (aref *friend-notif-ev* self)))
    (declare (type (unsigned-byte 32) ev))
    (if (= ev 0)
        rc-out-of-handles
        (progn (setq event (event-new-handle (- ev 1)))
               (if (= event 0) rc-out-of-handles rc-ok)))))

(defipc-command "nn::friends::detail::ipc::INotificationService" 2 "Pop"
  :outs ((info "nn::friends::detail::ipc::SizedNotificationInfo"))
  rc-account-no-notifications)
