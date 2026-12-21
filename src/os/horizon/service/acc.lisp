;;;; acc.lisp - acc:u0, acc:u1 and acc:su: the console's users, their profiles, a network service account with no server.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/acc.c and
;;;; src/common/utilities/users.c ([SCARLETNX]), which are ported from Eden
;;;; (src/core/hle/service/acc/acc.cpp, errors.h):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's acc.swipc first declared them (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * Users (up to 8 in memory for the run): starts with ScarletNX's
;;;;     first user, uid 0123456789ABCDEF FEDCBA9876543210 (its two halves,
;;;;     little-endian, as the program keeps them), nickname "Player",
;;;;     profile last changed 2019-01-01, open since launch. A list is the
;;;;     users in order, then zeros to the buffer's end.
;;;;   * GetProfile, GetProfileEditor and GetBaasAccountManager*:
;;;;     InvalidUserId for a uid no user has. Profile user_data (0x80 bytes)
;;;;     starts zero; a user's picture is its stored JPEG (up to 128 KiB)
;;;;     or ScarletNX's default JPEG of 256x256 (accpic.lisp).
;;;;   * The network service account: an id made from the uid as Eden makes
;;;;     it (the first half xor the second turned left by one bit), no id
;;;;     token (LoadIdTokenCache, 19.0.0+, 0x100 zeros at most; the
;;;;     deprecated one, nothing), each operation done at once and succeeded
;;;;     (an IAsyncContext whose event is signaled), no license, no online
;;;;     account (the system's pages that read one: UnderMaintenance).
;;;;   * ListOpenContextStoredUsers: none until StoreOpenContext.
;;;;   * IsUserAccountSwitchLocked: read from the program's control.nacp
;;;;     (#x3026), or 0 when absent.
;;;;   * StoreSaveDataThumbnail: checked (a uid, application id on acc:su,
;;;;     256x144 RGBA) and not kept.
;;;;   * acc:su (200 to 205) and IProfileEditor (0, 1, 10, 11, 100, 101):
;;;;     registration, deletion, ordering and profile editing in memory for
;;;;     the run (no host users.ini / trash persistence yet) (UNVERIFIED).
;;;;
;;;; Results: Switchbrew "Error codes", module 124.

(in-package :os.horizon.service)

(defconstant rc-acc-invalid-user-id #x287C)        ; 124-20 InvalidUserId
(defconstant rc-acc-invalid-application #x2C7C)   ; 124-22 InvalidApplication
(defconstant rc-acc-invalid-array-length #x407C)   ; 124-32 InvalidArrayLength
(defconstant rc-acc-user-not-exist #xC87C)         ; 124-100 UserNotExist
(defconstant rc-acc-under-maintenance #x28F07C)    ; 124-5249 UnderMaintenance

(defconstant +acc-uid0+ #x0123456789ABCDEF)
(defconstant +acc-uid1+ #xFEDCBA9876543210)
(defconstant +acc-nickname+ #x726579616C50)        ; "Player"
(defconstant +acc-last-edit+ 1546300800)            ; 2019-01-01 00:00:00 UTC
(defconstant +acc-thumbnail-size+ #x24000)          ; a save's thumbnail: 256x144 RGBA
(defconstant +acc-empty-token+ #x100)
(defconstant +acc-users-max+ 8)
(defconstant +acc-nick-max+ 32)
(defconstant +acc-user-data-size+ #x80)
(defconstant +acc-picture-max+ #x20000)

(declaim (type (unsigned-byte 8) *acc-context-stored*)
         (type (unsigned-byte 32) *acc-user-count* *acc-selected* *acc-baas-online-ev* *acc-notifier-ev*)
         (type (unsigned-byte 64) *acc-app-pid*)
         (type (simple-array (unsigned-byte 64) (8)) *acc-uids0* *acc-uids1* *acc-baas-prog-pid*)
         (type (simple-array (unsigned-byte 8) (8))
               *acc-nick-len* *acc-baas-req-dirty* *acc-baas-online-req-dirty*
               *acc-baas-registered* *acc-baas-token-refresh*)
         (type (simple-array (unsigned-byte 32) (8)) *acc-pic-size* *acc-baas-avail-err*)
         (type (simple-array (unsigned-byte 8) (256)) *acc-nick*)
         (type (simple-array (unsigned-byte 8) (1024)) *acc-user-data*)
         (type (simple-array (unsigned-byte 8) (1048576)) *acc-pic-data*)
         (type (simple-array (unsigned-byte 64) (128)) *acc-obj-uid0* *acc-obj-uid1*))
(defparameter *acc-context-stored* 0)
(defparameter *acc-user-count* 1)
(defparameter *acc-selected* 0)
(defparameter *acc-app-pid* 0)
(defparameter *acc-uids0* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *acc-uids1* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *acc-baas-prog-pid* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *acc-nick-len* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *acc-baas-req-dirty* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *acc-baas-online-req-dirty* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *acc-baas-registered* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *acc-baas-token-refresh* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *acc-baas-avail-err* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *acc-nick* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *acc-user-data* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *acc-pic-size* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *acc-pic-data* (make-array 1048576 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *acc-obj-uid0* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *acc-obj-uid1* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *acc-baas-online-ev* event-max)
(defparameter *acc-notifier-ev* event-max)

(defun acc-init-slot0 ()
  "initialize slot 0 as ScarletNX's default Player user"
  (setf (aref *acc-uids0* 0) +acc-uid0+
        (aref *acc-uids1* 0) +acc-uid1+
        (aref *acc-nick-len* 0) 6
        (aref *acc-pic-size* 0) 0)
  (dotimes (i +acc-nick-max+)
    (setf (aref *acc-nick* i) (if (< i 6) (ldb (byte 8 (* 8 i)) +acc-nickname+) 0)))
  (dotimes (i +acc-user-data-size+)
    (setf (aref *acc-user-data* i) 0))
  nil)

;; acc's part of SERVICES-RESET (hooks.lisp)
(defun acc-reset ()
  (setq *acc-context-stored* 0
        *acc-user-count* 1
        *acc-selected* 0
        *acc-app-pid* 0
        *acc-baas-online-ev* event-max
        *acc-notifier-ev* event-max)
  (dotimes (i +acc-users-max+)
    (setf (aref *acc-uids0* i) 0
          (aref *acc-uids1* i) 0
          (aref *acc-baas-prog-pid* i) 0
          (aref *acc-nick-len* i) 0
          (aref *acc-baas-req-dirty* i) 0
          (aref *acc-baas-online-req-dirty* i) 0
          (aref *acc-baas-registered* i) 1
          (aref *acc-baas-token-refresh* i) 0
          (aref *acc-baas-avail-err* i) 0
          (aref *acc-pic-size* i) 0))
  (dotimes (i obj-max)
    (setf (aref *acc-obj-uid0* i) 0 (aref *acc-obj-uid1* i) 0))
  (dotimes (i (* +acc-users-max+ +acc-nick-max+))
    (setf (aref *acc-nick* i) 0))
  (dotimes (i (* +acc-users-max+ +acc-user-data-size+))
    (setf (aref *acc-user-data* i) 0))
  (acc-init-slot0)
  nil)

(acc-init-slot0)

(defun acc-find-uid (u0 u1)
  "index of user with UID (U0, U1), or +ACC-USERS-MAX+"
  (declare (type (unsigned-byte 64) u0 u1))
  (dotimes (i *acc-user-count* +acc-users-max+)
    (when (and (= (aref *acc-uids0* i) u0) (= (aref *acc-uids1* i) u1))
      (return i))))

(defun acc-user-at-p (a)
  "the uid at guest address A belongs to an existing user"
  (declare (type (unsigned-byte 64) a))
  (< (acc-find-uid (wr64 a) (wr64 (+ a 8))) +acc-users-max+))

(defun acc-obj-user (o)
  "user index kept by IPC object O, or +ACC-USERS-MAX+"
  (declare (type (unsigned-byte 32) o))
  (acc-find-uid (aref *acc-obj-uid0* o) (aref *acc-obj-uid1* o)))

(defun acc-list (buf size mode)
  "write users into BUF of SIZE bytes then zeros: MODE 0 none, 1 all users, 2 open (selected) user"
  (declare (type (unsigned-byte 64) buf size) (type (unsigned-byte 32) mode))
  (when (= buf 0) (return-from acc-list nil))
  (dotimes (i size) (ww8 (+ buf i) 0))
  (let ((max-fit (ash size -4)))
    (declare (type (unsigned-byte 64) max-fit))
    (cond ((= mode 1)
           (dotimes (i (min *acc-user-count* max-fit))
             (ww64 (+ buf (* 16 i)) (aref *acc-uids0* i))
             (ww64 (+ buf (* 16 i) 8) (aref *acc-uids1* i))))
          ((= mode 2)
           (when (>= max-fit 1)
             (ww64 buf (aref *acc-uids0* *acc-selected*))
             (ww64 (+ buf 8) (aref *acc-uids1* *acc-selected*))))))
  nil)

(defun acc-put-uid-at (off u0 u1)
  (declare (type (unsigned-byte 32) off) (type (unsigned-byte 64) u0 u1))
  (out-put off 8 u0)
  (out-put (+ off 8) 8 u1)
  nil)

(defun acc-put-uid (off slot)
  (declare (type (unsigned-byte 32) off slot))
  (acc-put-uid-at off (aref *acc-uids0* slot) (aref *acc-uids1* slot)))

(defun acc-put-base-slot (off slot)
  "the ProfileBase (0x38 bytes) of user SLOT at offset OFF of the reply's data"
  (declare (type (unsigned-byte 32) off slot))
  (acc-put-uid off slot)
  (out-put (+ off 16) 8 +acc-last-edit+)
  (dotimes (k 4)
    (let ((w 0) (base (+ (* slot +acc-nick-max+) (* k 8))))
      (declare (type (unsigned-byte 64) w) (type (unsigned-byte 32) base))
      (dotimes (b 8)
        (setq w (logior w (ash (aref *acc-nick* (+ base b)) (* 8 b)))))
      (out-put (+ off 24 (* k 8)) 8 w)))
  nil)

(defun acc-account-id (o)
  (declare (type (unsigned-byte 32) o))
  (let ((u0 (aref *acc-obj-uid0* o))
        (u1 (aref *acc-obj-uid1* o)))
    (declare (type (unsigned-byte 64) u0 u1))
    (logxor u0 (logior (ldb (byte 64 0) (ash u1 1)) (ash u1 -63)))))

;; an object of IFACE out into VAR, for the user at UID -> the result
(defmacro acc-give (var uid iface)
  (let ((u0 (gensym "U0")) (u1 (gensym "U1")) (o (gensym "OBJ")))
    `(let ((,u0 (wr64 ,uid)) (,u1 (wr64 (+ ,uid 8))))
       (declare (type (unsigned-byte 64) ,u0 ,u1))
       (if (= (acc-find-uid ,u0 ,u1) +acc-users-max+)
           rc-acc-invalid-user-id
           (let ((,o (obj-new (iface-of ,iface) (aref *obj-name* self))))
             (declare (type (unsigned-byte 32) ,o))
             (if (= ,o obj-max)
                 rc-out-of-handles
                 (progn
                   (setf (aref *acc-obj-uid0* ,o) ,u0 (aref *acc-obj-uid1* ,o) ,u1)
                   (setq ,var (+ ,o 1))
                   rc-ok)))))))

(defmacro acc-async (var)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of "nn::account::detail::IAsyncContext") (aref *obj-name* self))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max) rc-out-of-handles (progn (setq ,var (+ ,o 1)) rc-ok)))))

;; the token: none here. LoadIdTokenCache answers zeros, as far as the buffer takes up to 0x100; the
;; deprecated one writes nothing and answers 0 (ScarletNX's acc_load_token: a game tells the two apart)
(defun acc-token (buf bsize pad)
  (declare (type (unsigned-byte 64) buf bsize) (type (unsigned-byte 8) pad))
  (let ((n (if (= pad 1) (min bsize +acc-empty-token+) 0)))
    (declare (type (unsigned-byte 64) n))
    (dotimes (i n) (ww8 (+ buf i) 0))
    n))

(defun acc-thumbnail (uid size)
  (declare (type (unsigned-byte 64) uid size))
  (cond ((and (= (wr64 uid) 0) (= (wr64 (+ uid 8)) 0)) rc-acc-invalid-user-id)
        ((/= size +acc-thumbnail-size+) rc-acc-invalid-array-length)
        (t rc-ok)))

(defipc-command "nn::account::IAccountServiceForApplication" 0 "GetUserCount"
  :outs ((count i32))
  (setq count *acc-user-count*) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 1 "GetUserExistence"
  :args ((uid "nn::account::Uid"))
  :outs ((exists b8))
  (setq exists (if (acc-user-at-p uid) 1 0)) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 2 "ListAllUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 3 "ListOpenUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size 2) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 4 "GetLastOpenedUser"
  :outs ((uid "nn::account::Uid"))
  (acc-put-uid uid *acc-selected*) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 5 "GetProfile"
  :args ((uid "nn::account::Uid"))
  :out-objects ((profile "nn::account::profile::IProfile"))
  (acc-give profile uid "nn::account::profile::IProfile"))

(defun acc-profile-digest (uid dst)
  "deterministic 16-byte offline digest of user UID into reply offset DST (UNVERIFIED)"
  (declare (type (unsigned-byte 64) uid) (type (unsigned-byte 32) dst))
  (let ((u0 (wr64 uid)) (u1 (wr64 (+ uid 8))))
    (declare (type (unsigned-byte 64) u0 u1))
    (if (= (acc-find-uid u0 u1) +acc-users-max+)
        rc-acc-invalid-user-id
        (progn
          (out-put dst 8 (logxor u0 #x5A5A5A5A5A5A5A5A))
          (out-put (+ dst 8) 8 (logxor u1 #xA5A5A5A5A5A5A5A5))
          rc-ok))))

(defun acc-baas-slot (o)
  "user slot for baas object O, clamped to 0..+acc-users-max+-1"
  (declare (type (unsigned-byte 32) o))
  (let ((s (acc-obj-user o)))
    (declare (type (unsigned-byte 32) s))
    (if (< s +acc-users-max+) s 0)))

(defun acc-baas-fingerprint (o dst)
  "deterministic 32-byte offline authentication fingerprint for baas object O at reply offset DST (UNVERIFIED)"
  (declare (type (unsigned-byte 32) o dst))
  (let* ((u0 (aref *acc-obj-uid0* o))
         (u1 (aref *acc-obj-uid1* o))
         (aid (acc-account-id o)))
    (declare (type (unsigned-byte 64) u0 u1 aid))
    (out-put dst 8 u0)
    (out-put (+ dst 8) 8 u1)
    (out-put (+ dst 16) 8 aid)
    (out-put (+ dst 24) 8 (logxor u0 u1 #x4E584143435F4650)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 6 "GetProfileDigest"
  :args ((uid "nn::account::Uid"))
  :outs ((digest "nn::account::ProfileDigest"))
  (acc-profile-digest uid digest))

(defipc-command "nn::account::IAccountServiceForApplication" 50 "IsUserRegistrationRequestPermitted"
  :args ((pid pid))
  :outs ((permitted b8))
  (setq permitted 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 51 "TrySelectUserWithoutInteractionDeprecated"
  :args ((is-network-service-account-required b8))
  :outs ((uid "nn::account::Uid"))
  (if (= *acc-user-count* 1) (acc-put-uid uid 0) (acc-put-uid-at uid 0 0))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 52 "TrySelectUserWithoutInteraction"
  :args ((is-network-service-account-required b8))
  :outs ((uid "nn::account::Uid"))
  (if (= *acc-user-count* 1) (acc-put-uid uid 0) (acc-put-uid-at uid 0 0))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 60 "ListOpenContextStoredUsersOld"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size (if (/= *acc-context-stored* 0) 2 0)) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 100 "InitializeApplicationInfoV0"
  :args ((pid pid))
  ;; UNVERIFIED: track caller PID offline
  (setq *acc-app-pid* pid) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 101 "GetBaasAccountManagerForApplication"
  :args ((uid "nn::account::Uid"))
  :out-objects ((manager "nn::account::baas::IManagerForApplication"))
  (acc-give manager uid "nn::account::baas::IManagerForApplication"))

(defipc-command "nn::account::IAccountServiceForApplication" 110 "StoreSaveDataThumbnail"
  :args ((uid "nn::account::Uid"))
  :buffers ((image #x5))
  (acc-thumbnail uid image-size))

(defipc-command "nn::account::IAccountServiceForApplication" 111 "ClearSaveDataThumbnail"
  :args ((uid "nn::account::Uid"))
  ;; UNVERIFIED: reject zero UID like StoreSaveDataThumbnail
  (if (and (= (wr64 uid) 0) (= (wr64 (+ uid 8)) 0)) rc-acc-invalid-user-id rc-ok))

(defipc-command "nn::account::IAccountServiceForApplication" 130 "LoadOpenContext"
  :args ((uid "nn::account::Uid"))
  :out-objects ((manager "nn::account::baas::IManagerForApplication"))
  (acc-give manager uid "nn::account::baas::IManagerForApplication"))

(defipc-command "nn::account::IAccountServiceForApplication" 131 "ListOpenContextStoredUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size (if (/= *acc-context-stored* 0) 2 0)) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 140 "InitializeApplicationInfo"
  :args ((pid pid))
  ;; UNVERIFIED: track caller PID offline
  (setq *acc-app-pid* pid) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 141 "ListQualifiedUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size 1) rc-ok)

(defun acc-user-account-switch-locked ()
  "1 when control.nacp locks account switching (#x3026), else 0"
  (if (/= (nacp-u8 #x3026) 0) 1 0))

(defipc-command "nn::account::IAccountServiceForApplication" 150 "IsUserAccountSwitchLocked"
  :outs ((locked b8))
  (setq locked (acc-user-account-switch-locked)) rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 160 "InitializeApplicationInfoV2"
  :args ((pid pid))
  ;; UNVERIFIED: track caller PID offline
  (setq *acc-app-pid* pid) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 0 "GetUserCount"
  :outs ((count i32))
  (setq count *acc-user-count*) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 1 "GetUserExistence"
  :args ((uid "nn::account::Uid"))
  :outs ((exists b8))
  (setq exists (if (acc-user-at-p uid) 1 0)) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 2 "ListAllUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 3 "ListOpenUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size 2) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 4 "GetLastOpenedUser"
  :outs ((uid "nn::account::Uid"))
  (acc-put-uid uid *acc-selected*) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 5 "GetProfile"
  :args ((uid "nn::account::Uid"))
  :out-objects ((profile "nn::account::profile::IProfile"))
  (acc-give profile uid "nn::account::profile::IProfile"))

(defipc-command "nn::account::IAccountServiceForSystemService" 6 "GetProfileDigest"
  :args ((uid "nn::account::Uid"))
  :outs ((digest "nn::account::ProfileDigest"))
  (acc-profile-digest uid digest))

(defipc-command "nn::account::IAccountServiceForSystemService" 50 "IsUserRegistrationRequestPermitted"
  :args ((pid pid))
  :outs ((permitted b8))
  (setq permitted 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 51 "TrySelectUserWithoutInteractionDeprecated"
  :args ((is-network-service-account-required b8))
  :outs ((uid "nn::account::Uid"))
  (if (= *acc-user-count* 1) (acc-put-uid uid 0) (acc-put-uid-at uid 0 0))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 52 "TrySelectUserWithoutInteraction"
  :args ((is-network-service-account-required b8))
  :outs ((uid "nn::account::Uid"))
  (if (= *acc-user-count* 1) (acc-put-uid uid 0) (acc-put-uid-at uid 0 0))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 60 "ListOpenContextStoredUsersOld"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size (if (/= *acc-context-stored* 0) 2 0)) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 102 "GetBaasAccountManagerForSystemService"
  :args ((uid "nn::account::Uid"))
  :out-objects ((manager "nn::account::baas::IManagerForSystemService"))
  (acc-give manager uid "nn::account::baas::IManagerForSystemService"))

(defipc-command "nn::account::IAccountServiceForSystemService" 110 "StoreSaveDataThumbnail"
  :args ((uid "nn::account::Uid"))
  :buffers ((image #x5))
  (acc-thumbnail uid image-size))

(defipc-command "nn::account::IAccountServiceForSystemService" 140 "ListQualifiedUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 401 "GetPinCodeLength"
  :outs ((length u32))
  (setq length 0) rc-ok)

;;; ---- multi-user & acc:su helpers (ScarletNX acc.c / users.c) ------------------------------------
(defun acc-swap-slots (a b)
  (declare (type (unsigned-byte 32) a b))
  (when (/= a b)
    (let ((u0 (aref *acc-uids0* a))
          (u1 (aref *acc-uids1* a))
          (nl (aref *acc-nick-len* a))
          (ps (aref *acc-pic-size* a))
          (pmax (max (aref *acc-pic-size* a) (aref *acc-pic-size* b))))
      (declare (type (unsigned-byte 64) u0 u1) (type (unsigned-byte 8) nl) (type (unsigned-byte 32) ps pmax))
      (setf (aref *acc-uids0* a) (aref *acc-uids0* b)
            (aref *acc-uids1* a) (aref *acc-uids1* b)
            (aref *acc-nick-len* a) (aref *acc-nick-len* b)
            (aref *acc-pic-size* a) (aref *acc-pic-size* b)
            (aref *acc-uids0* b) u0
            (aref *acc-uids1* b) u1
            (aref *acc-nick-len* b) nl
            (aref *acc-pic-size* b) ps)
      (dotimes (i +acc-nick-max+)
        (let* ((ia (+ (* a +acc-nick-max+) i))
               (ib (+ (* b +acc-nick-max+) i))
               (t0 (aref *acc-nick* ia)))
          (declare (type (unsigned-byte 32) ia ib) (type (unsigned-byte 8) t0))
          (setf (aref *acc-nick* ia) (aref *acc-nick* ib) (aref *acc-nick* ib) t0)))
      (dotimes (i +acc-user-data-size+)
        (let* ((ia (+ (* a +acc-user-data-size+) i))
               (ib (+ (* b +acc-user-data-size+) i))
               (t0 (aref *acc-user-data* ia)))
          (declare (type (unsigned-byte 32) ia ib) (type (unsigned-byte 8) t0))
          (setf (aref *acc-user-data* ia) (aref *acc-user-data* ib) (aref *acc-user-data* ib) t0)))
      (dotimes (i pmax)
        (let* ((ia (+ (* a +acc-picture-max+) i))
               (ib (+ (* b +acc-picture-max+) i))
               (t0 (aref *acc-pic-data* ia)))
          (declare (type (unsigned-byte 32) ia ib) (type (unsigned-byte 8) t0))
          (setf (aref *acc-pic-data* ia) (aref *acc-pic-data* ib) (aref *acc-pic-data* ib) t0)))
      (cond ((= *acc-selected* a) (setq *acc-selected* b))
            ((= *acc-selected* b) (setq *acc-selected* a)))))
  nil)

(defun acc-nickname-valid-p (a)
  "check UTF-8, control chars, length 1..32, no leading/trailing space (ScarletNX users.c)"
  (declare (type (unsigned-byte 64) a))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i +acc-nick-max+)
      (when (= (wr8 (+ a i)) 0) (return))
      (setq n (+ n 1)))
    (if (or (= n 0) (= (wr8 a) #x20) (= (wr8 (+ a (- n 1))) #x20))
        nil
        (let ((i 0) (ok 1))
          (declare (type (unsigned-byte 32) i ok))
          (loop while (and (< i n) (= ok 1)) do
            (let ((c (wr8 (+ a i))))
              (declare (type (unsigned-byte 32) c))
              (cond ((< c #x80)
                     (when (or (< c #x20) (= c #x7F)) (setq ok 0))
                     (setq i (+ i 1)))
                    (t
                     (let ((follow 0) (code 0))
                       (declare (type (unsigned-byte 32) follow code))
                       (cond ((and (>= c #xC2) (<= c #xDF)) (setq follow 1 code (logand c #x1F)))
                             ((and (>= c #xE0) (<= c #xEF)) (setq follow 2 code (logand c #x0F)))
                             ((and (>= c #xF0) (<= c #xF4)) (setq follow 3 code (logand c #x07)))
                             (t (setq ok 0)))
                       (when (= ok 1)
                         (if (<= (- n i) follow)
                             (setq ok 0)
                             (progn
                               (dotimes (k follow)
                                 (let ((b (wr8 (+ a i 1 k))))
                                   (declare (type (unsigned-byte 32) b))
                                   (if (/= (logand b #xC0) #x80)
                                       (setq ok 0)
                                       (setq code (logior (ash code 6) (logand b #x3F))))))
                               (when (and (= ok 1)
                                          (or (and (= follow 2) (< code #x800))
                                              (and (= follow 3) (or (< code #x10000) (> code #x10FFFF)))
                                              (and (>= code #xD800) (<= code #xDFFF))
                                              (and (>= code #x80) (<= code #x9F))))
                                 (setq ok 0))
                               (setq i (+ i follow 1))))))))))
          (= ok 1)))))

(defun acc-begin-registration (out-uid)
  (declare (type (unsigned-byte 32) out-uid))
  (if (>= *acc-user-count* +acc-users-max+)
      rc-acc-user-not-exist
      (let ((u0 0) (u1 0) (slot *acc-user-count*))
        (declare (type (unsigned-byte 64) u0 u1) (type (unsigned-byte 32) slot))
        (loop
          (setq u0 (logior (logand (rand64) #xFFFFFFFFFFFF0FFF) #x4000)
                u1 (logior (logand (rand64) #x3FFFFFFFFFFFFFFF) #x8000000000000000))
          (when (= (acc-find-uid u0 u1) +acc-users-max+) (return)))
        (setf (aref *acc-uids0* slot) u0
              (aref *acc-uids1* slot) u1
              (aref *acc-nick-len* slot) 6
              (aref *acc-pic-size* slot) 0)
        (dotimes (i +acc-nick-max+)
          (setf (aref *acc-nick* (+ (* slot +acc-nick-max+) i))
                (if (< i 6) (ldb (byte 8 (* 8 i)) +acc-nickname+) 0)))
        (dotimes (i +acc-user-data-size+)
          (setf (aref *acc-user-data* (+ (* slot +acc-user-data-size+) i)) 0))
        (setq *acc-user-count* (+ *acc-user-count* 1))
        (acc-put-uid-at out-uid u0 u1)
        rc-ok)))

(defun acc-delete-user (uid)
  (declare (type (unsigned-byte 64) uid))
  (let ((slot (acc-find-uid (wr64 uid) (wr64 (+ uid 8)))))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot +acc-users-max+) rc-acc-invalid-user-id)
          ((= slot *acc-selected*) rc-acc-user-not-exist)
          (t
           (loop for i from slot below (- *acc-user-count* 1) do (acc-swap-slots i (+ i 1)))
           (setq *acc-user-count* (- *acc-user-count* 1))
           (setf (aref *acc-uids0* *acc-user-count*) 0
                 (aref *acc-uids1* *acc-user-count*) 0
                 (aref *acc-nick-len* *acc-user-count*) 0
                 (aref *acc-pic-size* *acc-user-count*) 0)
           rc-ok))))

(defun acc-set-user-position (pos uid)
  (declare (type (unsigned-byte 64) pos uid))
  (let ((slot (acc-find-uid (wr64 uid) (wr64 (+ uid 8)))))
    (declare (type (unsigned-byte 32) slot))
    (when (and (< slot +acc-users-max+) (< pos *acc-user-count*))
      (let ((dst (ldb (byte 32 0) pos)))
        (declare (type (unsigned-byte 32) dst))
        (loop while (> slot dst) do
          (acc-swap-slots slot (- slot 1))
          (setq slot (- slot 1)))
        (loop while (< slot dst) do
          (acc-swap-slots slot (+ slot 1))
          (setq slot (+ slot 1)))))
    rc-ok))

(defun acc-profile-get (self user-data user-data-size base)
  (declare (type (unsigned-byte 32) self base) (type (unsigned-byte 64) user-data user-data-size))
  (let ((slot (acc-obj-user self)))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot +acc-users-max+)
        rc-acc-invalid-user-id
        (let ((off (* slot +acc-user-data-size+)))
          (declare (type (unsigned-byte 32) off))
          (dotimes (i (min user-data-size +acc-user-data-size+))
            (ww8 (+ user-data i) (aref *acc-user-data* (+ off i))))
          (acc-put-base-slot base slot)
          rc-ok))))

(defun acc-profile-get-base (self base)
  (declare (type (unsigned-byte 32) self base))
  (let ((slot (acc-obj-user self)))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot +acc-users-max+)
        rc-acc-invalid-user-id
        (progn (acc-put-base-slot base slot) rc-ok))))

(defun acc-profile-image-size (self)
  (declare (type (unsigned-byte 32) self))
  (let ((slot (acc-obj-user self)))
    (declare (type (unsigned-byte 32) slot))
    (if (and (< slot +acc-users-max+) (> (aref *acc-pic-size* slot) 0))
        (aref *acc-pic-size* slot)
        acc-picture-size)))

(defun acc-profile-load-image (self image image-size)
  (declare (type (unsigned-byte 32) self) (type (unsigned-byte 64) image image-size))
  (let ((slot (acc-obj-user self)))
    (declare (type (unsigned-byte 32) slot))
    (if (and (< slot +acc-users-max+) (> (aref *acc-pic-size* slot) 0))
        (let ((sz (aref *acc-pic-size* slot)) (off (* slot +acc-picture-max+)))
          (declare (type (unsigned-byte 32) sz off))
          (dotimes (i (min image-size sz))
            (ww8 (+ image i) (aref *acc-pic-data* (+ off i))))
          sz)
        (progn
          (dotimes (i (min image-size acc-picture-size))
            (ww8 (+ image i) (aref *acc-picture* i)))
          acc-picture-size))))

(defun acc-profile-image-id (self id)
  "write deterministic 16-byte image UUID (user UID) to OUT-RAW offset ID -> Result (UNVERIFIED)"
  (declare (type (unsigned-byte 32) self id))
  (let ((slot (acc-obj-user self)))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot +acc-users-max+)
        rc-acc-invalid-user-id
        (progn (acc-put-uid id slot) rc-ok))))

(defun acc-editor-store (self base user-data user-data-size image image-size has-image)
  (declare (type (unsigned-byte 32) self has-image) (type (unsigned-byte 64) base user-data user-data-size image image-size))
  (let ((slot (acc-obj-user self)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot +acc-users-max+) rc-acc-invalid-user-id)
          ((< user-data-size +acc-user-data-size+) rc-acc-invalid-array-length)
          ((and (/= has-image 0) (> image-size +acc-picture-max+)) rc-acc-invalid-array-length)
          ((or (/= (wr64 base) (aref *acc-uids0* slot))
               (/= (wr64 (+ base 8)) (aref *acc-uids1* slot)))
           rc-acc-invalid-user-id)
          ((not (acc-nickname-valid-p (+ base 24))) rc-acc-user-not-exist)
          (t
           (let ((noff (* slot +acc-nick-max+))
                 (doff (* slot +acc-user-data-size+))
                 (ended 0)
                 (nlen 0))
             (declare (type (unsigned-byte 32) noff doff ended nlen))
             (dotimes (i +acc-nick-max+)
               (let ((b (if (= ended 0) (wr8 (+ base 24 i)) 0)))
                 (declare (type (unsigned-byte 8) b))
                 (if (= b 0) (setq ended 1) (setq nlen (+ nlen 1)))
                 (setf (aref *acc-nick* (+ noff i)) (if (= ended 0) b 0))))
             (setf (aref *acc-nick-len* slot) nlen)
             (dotimes (i +acc-user-data-size+)
               (setf (aref *acc-user-data* (+ doff i)) (wr8 (+ user-data i))))
             (when (/= has-image 0)
               (let ((poff (* slot +acc-picture-max+)))
                 (declare (type (unsigned-byte 32) poff))
                 (setf (aref *acc-pic-size* slot) (ldb (byte 32 0) image-size))
                 (dotimes (i image-size)
                   (setf (aref *acc-pic-data* (+ poff i)) (wr8 (+ image i))))))
             rc-ok)))))

(defipc-command "nn::account::IAccountServiceForAdministrator" 0 "GetUserCount"
  :outs ((count i32))
  (setq count *acc-user-count*) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 1 "GetUserExistence"
  :args ((uid "nn::account::Uid"))
  :outs ((exists b8))
  (setq exists (if (acc-user-at-p uid) 1 0)) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 2 "ListAllUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 3 "ListOpenUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size 2) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 4 "GetLastOpenedUser"
  :outs ((uid "nn::account::Uid"))
  (acc-put-uid uid *acc-selected*) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 5 "GetProfile"
  :args ((uid "nn::account::Uid"))
  :out-objects ((profile "nn::account::profile::IProfile"))
  (acc-give profile uid "nn::account::profile::IProfile"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 6 "GetProfileDigest"
  :args ((uid "nn::account::Uid"))
  :outs ((digest "nn::account::ProfileDigest"))
  (acc-profile-digest uid digest))

(defipc-command "nn::account::IAccountServiceForAdministrator" 50 "IsUserRegistrationRequestPermitted"
  :args ((pid pid))
  :outs ((permitted b8))
  (setq permitted 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 51 "TrySelectUserWithoutInteractionDeprecated"
  :args ((is-network-service-account-required b8))
  :outs ((uid "nn::account::Uid"))
  (if (= *acc-user-count* 1) (acc-put-uid uid 0) (acc-put-uid-at uid 0 0))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 52 "TrySelectUserWithoutInteraction"
  :args ((is-network-service-account-required b8))
  :outs ((uid "nn::account::Uid"))
  (if (= *acc-user-count* 1) (acc-put-uid uid 0) (acc-put-uid-at uid 0 0))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 60 "ListOpenContextStoredUsersOld"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size (if (/= *acc-context-stored* 0) 2 0)) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 102 "GetBaasAccountManagerForSystemService"
  :args ((uid "nn::account::Uid"))
  :out-objects ((manager "nn::account::baas::IManagerForSystemService"))
  (acc-give manager uid "nn::account::baas::IManagerForSystemService"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 110 "StoreSaveDataThumbnail"
  :args ((uid "nn::account::Uid") (application-id "nn::ApplicationId"))
  :buffers ((image #x5))
  (if (= application-id 0) rc-acc-invalid-application (acc-thumbnail uid image-size)))

(defipc-command "nn::account::IAccountServiceForAdministrator" 140 "ListQualifiedUsers"
  :buffers ((users #xA (bytes #x10)))
  (acc-list users users-size 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 200 "BeginUserRegistration"
  :outs ((uid "nn::account::Uid"))
  (acc-begin-registration uid))

(defipc-command "nn::account::IAccountServiceForAdministrator" 201 "CompleteUserRegistration"
  :args ((uid "nn::account::Uid"))
  (if (acc-user-at-p uid) rc-ok rc-acc-invalid-user-id))

(defipc-command "nn::account::IAccountServiceForAdministrator" 203 "DeleteUser"
  :args ((uid "nn::account::Uid"))
  (acc-delete-user uid))

(defipc-command "nn::account::IAccountServiceForAdministrator" 204 "SetUserPosition"
  :args ((position u64) (uid "nn::account::Uid"))
  (acc-set-user-position position uid))

(defipc-command "nn::account::IAccountServiceForAdministrator" 205 "GetProfileEditor"
  :args ((uid "nn::account::Uid"))
  :out-objects ((editor "nn::account::profile::IProfileEditor"))
  (acc-give editor uid "nn::account::profile::IProfileEditor"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 250 "GetBaasAccountAdministrator"
  :args ((uid "nn::account::Uid"))
  :out-objects ((administrator "nn::account::baas::IAdministrator"))
  (acc-give administrator uid "nn::account::baas::IAdministrator"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 401 "GetPinCodeLength"
  :outs ((length u32))
  (setq length 0) rc-ok)

(defipc-command "nn::account::profile::IProfile" 0 "Get"
  :buffers ((user-data #x1A (bytes #x80)))
  :outs ((base "nn::account::profile::ProfileBase"))
  (acc-profile-get self user-data user-data-size base))

(defipc-command "nn::account::profile::IProfile" 1 "GetBase"
  :outs ((base "nn::account::profile::ProfileBase"))
  (acc-profile-get-base self base))

(defipc-command "nn::account::profile::IProfile" 10 "GetImageSize"
  :outs ((size u32))
  (setq size (acc-profile-image-size self)) rc-ok)

(defipc-command "nn::account::profile::IProfile" 11 "LoadImage"
  :buffers ((image #x6))
  :outs ((size u32))
  (setq size (acc-profile-load-image self image image-size)) rc-ok)

;; UNVERIFIED: serve profile image for LargeImage queries and user UID as ImageId
(defipc-command "nn::account::profile::IProfile" 20 "GetLargeImageSize"
  :outs ((size u32))
  (setq size (acc-profile-image-size self)) rc-ok)

(defipc-command "nn::account::profile::IProfile" 21 "LoadLargeImage"
  :buffers ((image #x6))
  :outs ((size u32))
  (setq size (acc-profile-load-image self image image-size)) rc-ok)

(defipc-command "nn::account::profile::IProfile" 30 "GetImageId"
  :outs ((id (bytes #x10 1)))
  (acc-profile-image-id self id))

;; the network service account, for the application and for the system
(defipc-command "nn::account::baas::IManagerForApplication" 0 "CheckAvailability"
  (if (= (acc-obj-user self) +acc-users-max+) rc-acc-invalid-user-id rc-ok))

(defipc-command "nn::account::baas::IManagerForApplication" 1 "GetAccountId"
  :outs ((id "nn::account::NetworkServiceAccountId"))
  (setq id (acc-account-id self)) rc-ok)

(defipc-command "nn::account::baas::IManagerForApplication" 2 "EnsureIdTokenCacheAsync"
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (acc-async context))

(defipc-command "nn::account::baas::IManagerForApplication" 3 "LoadIdTokenCacheDeprecated"
  :buffers ((token #x6))
  :outs ((size u32))
  (setq size (acc-token token token-size 0)) rc-ok)

(defipc-command "nn::account::baas::IManagerForApplication" 4 "LoadIdTokenCache"
  :buffers ((token #x6))
  :outs ((size u32))
  (setq size (acc-token token token-size 1)) rc-ok)

;; the online account's cached user resource: none of it is known, zeros; its id the account's
(defipc-command "nn::account::baas::IManagerForApplication" 130 "GetNintendoAccountUserResourceCacheForApplication"
  :buffers ((base #x1A (bytes #x68)) (extra #x6))
  :outs ((id u64))
  (dotimes (i base-size) (ww8 (+ base i) 0))
  (dotimes (i extra-size) (ww8 (+ extra i) 0))
  (setq id (acc-account-id self))
  rc-ok)

;; what a program does before ExecuteProgram: the open user kept for the next one
(defipc-command "nn::account::baas::IManagerForApplication" 160 "StoreOpenContext"
  (setq *acc-context-stored* 1) rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 0 "CheckAvailability"
  (if (= (acc-obj-user self) +acc-users-max+) rc-acc-invalid-user-id rc-ok))

(defipc-command "nn::account::baas::IManagerForSystemService" 1 "GetAccountId"
  :outs ((id "nn::account::NetworkServiceAccountId"))
  (setq id (acc-account-id self)) rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 2 "EnsureIdTokenCacheAsync"
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (acc-async context))

(defipc-command "nn::account::baas::IManagerForSystemService" 3 "LoadIdTokenCacheDeprecated"
  :buffers ((token #x6))
  :outs ((size u32))
  (setq size (acc-token token token-size 0)) rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 4 "LoadIdTokenCache"
  :buffers ((token #x6))
  :outs ((size u32))
  (setq size (acc-token token token-size 1)) rc-ok)

;; UNVERIFIED: baas::IManagerForSystemService offline cache/async commands promoted from stubs/account.lisp
(defipc-command "nn::account::baas::IManagerForSystemService" 120 "GetNintendoAccountId"
  :outs ((id u64))
  (setq id (acc-account-id self)) rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 131 "RefreshNintendoAccountUserResourceCacheAsync"
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (acc-async context))

(defipc-command "nn::account::baas::IManagerForSystemService" 132 "RefreshNintendoAccountUserResourceCacheAsyncIfSecondsElapsed"
  :args ((elapsed u32))
  :outs ((needed b8))
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (setq needed 1)
  (acc-async context))

(defipc-command "nn::account::baas::IManagerForSystemService" 134 "RefreshNintendoAccountVerificationUrlCacheAsync"
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (acc-async context))

(defipc-command "nn::account::baas::IManagerForSystemService" 135 "RefreshNintendoAccountVerificationUrlCacheAsyncIfSecondsElapsed"
  :args ((elapsed u32))
  :outs ((needed b8))
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (setq needed 1)
  (acc-async context))

(defipc-command "nn::account::baas::IManagerForSystemService" 140 "GetNetworkServiceLicenseCache"
  :outs ((license u32) (expiration i64))
  (setq license 0 expiration 0) rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 141 "RefreshNetworkServiceLicenseCacheAsync"
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (acc-async context))

(defipc-command "nn::account::baas::IManagerForSystemService" 142 "RefreshNetworkServiceLicenseCacheAsyncIfSecondsElapsed"
  :args ((elapsed u32))
  :outs ((needed b8))
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (setq needed 1)
  (acc-async context))

(defipc-command "nn::account::baas::IManagerForSystemService" 143 "GetNetworkServiceLicenseCacheEx"
  :outs ((license u32) (expiration i64))
  (setq license 0 expiration 0) rc-ok)

;; UNVERIFIED: remaining Switch 1 baas::IManagerForSystemService commands promoted from stubs/account.lisp
(defipc-command "nn::account::baas::IManagerForSystemService" 100 "SetSystemProgramIdentification"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 #x301))
  (setf (aref *acc-baas-prog-pid* (acc-baas-slot self)) pid)
  rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 101 "RefreshNotificationTokenAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IManagerForSystemService" 110 "GetServiceEntryRequirementCacheForLogin"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (aref *acc-baas-req-dirty* (acc-baas-slot self)))
  rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 111 "InvalidateServiceEntryRequirementCache"
  :args ((in-raw (bytes #x8 8)))
  (let ((s (acc-baas-slot self)))
    (setf (aref *acc-baas-req-dirty* s) 1
          (aref *acc-baas-online-req-dirty* s) 1))
  rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 113 "GetServiceEntryRequirementCacheForOnlinePlay"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (aref *acc-baas-online-req-dirty* (acc-baas-slot self)))
  rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 121 "CalculateNintendoAccountAuthenticationFingerprint"
  :outs ((out-raw (bytes #x20 8)))
  (acc-baas-fingerprint self out-raw))

(defipc-command "nn::account::baas::IManagerForSystemService" 136 "GetNintendoAccountUserResourceCache_136"
  :buffers ((buf0 #x1A) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysmisc-zero-buf buf1 buf1-size)
  (out-put out-raw 8 (acc-account-id self))
  rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 150 "CreateAuthorizationRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 #x301) (buf1 #x19 u8 #x301))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IAuthorizationRequest"))
  (sysmisc-give out-obj0 "nn::account::nas::IAuthorizationRequest"))

(defipc-command "nn::account::baas::IManagerForSystemService" 160 "RequiresUpdateNetworkServiceAccountIdTokenCache"
  (setf (aref *acc-baas-token-refresh* (acc-baas-slot self)) 1)
  rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 161 "RequireReauthenticationOfNetworkServiceAccount"
  (setf (aref *acc-baas-token-refresh* (acc-baas-slot self)) 2)
  rc-ok)

(defipc-command "nn::account::baas::IManagerForSystemService" 181 "CreateProcedureToReauthenticateNintendoAccount"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::baas::IManagerForSystemService" 182 "ResumeProcedureToReauthenticateNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::baas::IAdministrator" 0 "CheckAvailability"
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 1 "GetAccountId"
  :outs ((id "nn::account::NetworkServiceAccountId"))
  (setq id (acc-account-id self)) rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 2 "EnsureIdTokenCacheAsync"
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (acc-async context))

(defipc-command "nn::account::baas::IAdministrator" 3 "LoadIdTokenCacheDeprecated"
  :buffers ((token #x6))
  :outs ((size u32))
  (setq size (acc-token token token-size 0)) rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 4 "LoadIdTokenCache"
  :buffers ((token #x6))
  :outs ((size u32))
  (setq size (acc-token token token-size 1)) rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 120 "GetNintendoAccountId"
  :outs ((id u64))
  (setq id (acc-account-id self)) rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 130 "GetNintendoAccountUserResourceCache"
  :buffers ((base #x1A) (extra #x6))
  :outs ((id u64))
  (dotimes (i base-size) (ww8 (+ base i) 0))
  (dotimes (i extra-size) (ww8 (+ extra i) 0))
  (setq id (acc-account-id self))
  rc-ok)

;; UNVERIFIED: baas::IAdministrator offline cache/async commands promoted from stubs/account.lisp
(defipc-command "nn::account::baas::IAdministrator" 131 "RefreshNintendoAccountUserResourceCacheAsync"
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (acc-async context))

(defipc-command "nn::account::baas::IAdministrator" 132 "RefreshNintendoAccountUserResourceCacheAsyncIfSecondsElapsed"
  :args ((elapsed u32))
  :outs ((needed b8))
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (setq needed 1)
  (acc-async context))

(defipc-command "nn::account::baas::IAdministrator" 134 "RefreshNintendoAccountVerificationUrlCacheAsync"
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (acc-async context))

(defipc-command "nn::account::baas::IAdministrator" 135 "RefreshNintendoAccountVerificationUrlCacheAsyncIfSecondsElapsed"
  :args ((elapsed u32))
  :outs ((needed b8))
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (setq needed 1)
  (acc-async context))

(defipc-command "nn::account::baas::IAdministrator" 140 "GetNetworkServiceLicenseCache"
  :outs ((license u32) (expiration i64))
  (setq license 0 expiration 0) rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 141 "RefreshNetworkServiceLicenseCacheAsync"
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (acc-async context))

(defipc-command "nn::account::baas::IAdministrator" 142 "RefreshNetworkServiceLicenseCacheAsyncIfSecondsElapsed"
  :args ((elapsed u32))
  :outs ((needed b8))
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (setq needed 1)
  (acc-async context))

(defipc-command "nn::account::baas::IAdministrator" 143 "GetNetworkServiceLicenseCacheEx"
  :outs ((license u32) (expiration i64))
  (setq license 0 expiration 0) rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 200 "IsRegistered"
  :outs ((registered b8))
  (setq registered (aref *acc-baas-registered* (acc-baas-slot self))) rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 250 "IsLinkedWithNintendoAccount"
  :outs ((linked b8))
  (setq linked 0) rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 401 "RefreshServiceEntryRequirementCacheForOnlinePlayAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((context "nn::account::detail::IAsyncContext"))
  (setf (aref *acc-baas-online-req-dirty* (acc-baas-slot self)) 0)
  (acc-async context))

;; UNVERIFIED: remaining Switch 1 baas::IAdministrator commands promoted from stubs/account.lisp
(defipc-command "nn::account::baas::IAdministrator" 100 "SetSystemProgramIdentification"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 #x301))
  (setf (aref *acc-baas-prog-pid* (acc-baas-slot self)) pid)
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 101 "RefreshNotificationTokenAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 110 "GetServiceEntryRequirementCache"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (aref *acc-baas-req-dirty* (acc-baas-slot self)))
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 111 "InvalidateServiceEntryRequirementCache"
  :args ((in-raw (bytes #x8 8)))
  (let ((s (acc-baas-slot self)))
    (setf (aref *acc-baas-req-dirty* s) 1
          (aref *acc-baas-online-req-dirty* s) 1))
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 113 "GetServiceEntryRequirementCacheForOnlinePlay"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (aref *acc-baas-online-req-dirty* (acc-baas-slot self)))
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 121 "CalculateNintendoAccountAuthenticationFingerprint"
  :outs ((out-raw (bytes #x20 8)))
  (acc-baas-fingerprint self out-raw))

(defipc-command "nn::account::baas::IAdministrator" 133 "GetNintendoAccountVerificationUrlCache"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysh-zero-out out-raw 16)
  rc-acc-under-maintenance)

(defipc-command "nn::account::baas::IAdministrator" 136 "GetNintendoAccountUserResourceCache_136"
  :buffers ((buf0 #x1A) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysmisc-zero-buf buf1 buf1-size)
  (out-put out-raw 8 (acc-account-id self))
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 150 "CreateAuthorizationRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 #x301) (buf1 #x19 u8 #x301))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IAuthorizationRequest"))
  (sysmisc-give out-obj0 "nn::account::nas::IAuthorizationRequest"))

(defipc-command "nn::account::baas::IAdministrator" 160 "RequiresUpdateNetworkServiceAccountIdTokenCache"
  (setf (aref *acc-baas-token-refresh* (acc-baas-slot self)) 1)
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 161 "RequireReauthenticationOfNetworkServiceAccount"
  (setf (aref *acc-baas-token-refresh* (acc-baas-slot self)) 2)
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 181 "CreateProcedureToReauthenticateNintendoAccount"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::baas::IAdministrator" 182 "ResumeProcedureToReauthenticateNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::baas::IAdministrator" 201 "RegisterAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (setf (aref *acc-baas-registered* (acc-baas-slot self)) 1)
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 202 "UnregisterAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (setf (aref *acc-baas-registered* (acc-baas-slot self)) 0)
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 203 "DeleteRegistrationInfoLocally"
  (setf (aref *acc-baas-registered* (acc-baas-slot self)) 0)
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 220 "SynchronizeProfileAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 221 "UploadProfileAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 222 "SynchronizeProfileAsyncIfSecondsElapsed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (out-put out-raw 1 1)
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 223 "DownloadProfileAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 251 "CreateProcedureToLinkWithNintendoAccount"
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage"))

(defipc-command "nn::account::baas::IAdministrator" 252 "ResumeProcedureToLinkWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage"))

(defipc-command "nn::account::baas::IAdministrator" 255 "CreateProcedureToUpdateLinkageStateOfNintendoAccount"
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  (sysmisc-give out-obj0 "nn::account::http::IOAuthProcedure"))

(defipc-command "nn::account::baas::IAdministrator" 256 "ResumeProcedureToUpdateLinkageStateOfNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  (sysmisc-give out-obj0 "nn::account::http::IOAuthProcedure"))

(defipc-command "nn::account::baas::IAdministrator" 260 "CreateProcedureToLinkNnidWithNintendoAccount"
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  (sysmisc-give out-obj0 "nn::account::http::IOAuthProcedure"))

(defipc-command "nn::account::baas::IAdministrator" 261 "ResumeProcedureToLinkNnidWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  (sysmisc-give out-obj0 "nn::account::http::IOAuthProcedure"))

(defipc-command "nn::account::baas::IAdministrator" 280 "ProxyProcedureToAcquireApplicationAuthorizationForNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  (sysmisc-give out-obj0 "nn::account::http::IOAuthProcedure"))

(defipc-command "nn::account::baas::IAdministrator" 291 "GetRequestForAnalyticsOptIn"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 300 "TryRecoverNintendoAccountUserStateAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 400 "IsServiceEntryRequirementCacheRefreshRequiredForOnlinePlay"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (aref *acc-baas-online-req-dirty* (acc-baas-slot self)))
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 900 "GetAuthenticationInfoForWin"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysh-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::account::baas::IAdministrator" 901 "ImportAsyncForWin"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 997 "DebugUnlinkNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (setf (aref *acc-baas-registered* (acc-baas-slot self)) 0)
  (acc-async out-obj0))

(defipc-command "nn::account::baas::IAdministrator" 998 "DebugSetAvailabilityErrorDetail"
  :args ((in-raw (bytes #x4 4)))
  (setf (aref *acc-baas-avail-err* (acc-baas-slot self)) (wr32 in-raw))
  rc-ok)

(defipc-command "nn::account::detail::IAsyncContext" 0 "GetSystemEvent"
  :out-handles ((event copy))
  (setq event (event-give 1)) (if (= event 0) rc-out-of-handles rc-ok))

(defipc-command "nn::account::detail::IAsyncContext" 1 "Cancel"
  rc-ok)

(defipc-command "nn::account::detail::IAsyncContext" 2 "HasDone"
  :outs ((done b8))
  (setq done 1) rc-ok)

(defipc-command "nn::account::detail::IAsyncContext" 3 "GetResult"
  rc-ok)

;; the online account's caches (IManagerForSystemService 130 and 133) and page (IAdministrator 290): no online
;; account service, which the system's pages show as not available now; the other commands as stub_ok
(defun acc-system-manager-other (o)
  (declare (type (unsigned-byte 32) o))
  (if (or (= *rq-cmd* 130) (= *rq-cmd* 133)) rc-acc-under-maintenance (ipc-stub-ok o)))
(defun acc-administrator-other (o)
  (declare (type (unsigned-byte 32) o))
  (if (= *rq-cmd* 290) rc-acc-under-maintenance (ipc-stub-ok o)))

(defipc-fallback "acc_system_manager_other" acc-system-manager-other)
(defipc-fallback "acc_administrator_other" acc-administrator-other)

(defipc-command "nn::account::profile::IProfileEditor" 0 "Get"
  :buffers ((user-data #x1A (bytes #x80)))
  :outs ((base "nn::account::profile::ProfileBase"))
  (acc-profile-get self user-data user-data-size base))

(defipc-command "nn::account::profile::IProfileEditor" 1 "GetBase"
  :outs ((base "nn::account::profile::ProfileBase"))
  (acc-profile-get-base self base))

(defipc-command "nn::account::profile::IProfileEditor" 10 "GetImageSize"
  :outs ((size u32))
  (setq size (acc-profile-image-size self)) rc-ok)

(defipc-command "nn::account::profile::IProfileEditor" 11 "LoadImage"
  :buffers ((image #x6))
  :outs ((size u32))
  (setq size (acc-profile-load-image self image image-size)) rc-ok)

;; UNVERIFIED: serve profile image for LargeImage queries and user UID as ImageId
(defipc-command "nn::account::profile::IProfileEditor" 20 "GetLargeImageSize"
  :outs ((size u32))
  (setq size (acc-profile-image-size self)) rc-ok)

(defipc-command "nn::account::profile::IProfileEditor" 21 "LoadLargeImage"
  :buffers ((image #x6))
  :outs ((size u32))
  (setq size (acc-profile-load-image self image image-size)) rc-ok)

(defipc-command "nn::account::profile::IProfileEditor" 30 "GetImageId"
  :outs ((id (bytes #x10 1)))
  (acc-profile-image-id self id))

(defipc-command "nn::account::profile::IProfileEditor" 100 "Store"
  :args ((base "nn::account::profile::ProfileBase"))
  :buffers ((user-data #x19 (bytes #x80)))
  (acc-editor-store self base user-data user-data-size 0 0 0))

(defipc-command "nn::account::profile::IProfileEditor" 101 "StoreWithImage"
  :args ((base "nn::account::profile::ProfileBase"))
  :buffers ((user-data #x19 (bytes #x80)) (image #x5))
  (acc-editor-store self base user-data user-data-size image image-size 1))

;;; ---- promoted acc family commands [UNVERIFIED] --------------------------------------------

(defipc-interface "nn::account::IAccountEntityServiceForAccountPolicy" :prefix "si-accou-iaccounten" :services ("acc:e") :fallback "stub_ok")
(defipc-interface "nn::account::IAccountEntityServiceForApplication" :prefix "si-accou-iaccounten-2" :fallback "stub_ok")
(defipc-interface "nn::account::IAccountServiceForSystemServiceWithProfileEditor" :prefix "si-accou-iaccountse" :services ("acc:e:u2") :fallback "stub_ok")
(defipc-interface "nn::account::IBaasAccessTokenAccessor" :prefix "si-accou-ibaasacces" :services ("acc:aa") :fallback "stub_ok")
(defipc-interface "nn::account::baas::IAsyncContextForLoginForOnlinePlay" :prefix "si-accou-iasynccont" :fallback "stub_ok")
(defipc-interface "nn::account::baas::IFloatingRegistrationRequest" :prefix "si-accou-ifloatingr" :fallback "stub_ok")
(defipc-interface "nn::account::baas::IGuestLoginRequest" :prefix "si-accou-iguestlogi" :fallback "stub_ok")
(defipc-interface "nn::account::detail::INotifier" :prefix "si-accou-inotifier" :fallback "stub_ok")
(defipc-interface "nn::account::detail::ISessionObject" :prefix "si-accou-isessionob" :fallback "stub_ok")
(defipc-interface "nn::account::detail::IUserStateManager" :prefix "si-accou-iuserstate" :fallback "stub_ok")
(defipc-interface "nn::account::http::IOAuthProcedure" :prefix "si-accou-ioauthproc" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IAuthorizationRequest" :prefix "si-accou-iauthoriza" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IOAuthProcedureForExternalNsa" :prefix "si-accou-ioauthproc-2" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" :prefix "si-accou-ioauthproc-3" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IOAuthProcedureForUserRegistration" :prefix "si-accou-ioauthproc-4" :fallback "stub_ok")

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 0 "GetUserCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 1 "GetUserExistence"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 2 "ListAllUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 3 "ListOpenUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 4 "GetLastOpenedUser"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 5 "GetProfile"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfile"))
  (sysmisc-give out-obj0 "nn::account::profile::IProfile"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 6 "GetProfileDigest"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 50 "IsUserRegistrationRequestPermitted"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 51 "TrySelectUserWithoutInteractionDeprecated"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 52 "TrySelectUserWithoutInteraction"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 100 "GetUserRegistrationNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 101 "GetUserStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 102 "GetBaasAccountManagerForSystemService"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IManagerForSystemService"))
  (sysmisc-give out-obj0 "nn::account::baas::IManagerForSystemService"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 103 "GetBaasUserAvailabilityChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 104 "GetProfileUpdateNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 105 "CheckNetworkServiceAvailabilityAsync"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 106 "GetProfileSyncNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 110 "StoreSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 112 "LoadSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 113 "GetSaveDataThumbnailExistence"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 120 "ListOpenUsersInApplication"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 130 "ActivateOpenContextRetention"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 140 "ListQualifiedUsers"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 151 "EnsureSignedDeviceIdentifierCacheForNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 152 "LoadSignedDeviceIdentifierCacheForNintendoAccount"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 170 "GetNasOp2MembershipStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 200 "BeginUserRegistration"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 201 "CompleteUserRegistration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 202 "CancelUserRegistration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 203 "DeleteUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 204 "SetUserPosition"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 205 "GetProfileEditor"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfileEditor"))
  (acc-give out-obj0 in-raw "nn::account::profile::IProfileEditor"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 206 "CompleteUserRegistrationForcibly"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 210 "CreateFloatingRegistrationRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::baas::IFloatingRegistrationRequest"))
  (sysmisc-give out-obj0 "nn::account::baas::IFloatingRegistrationRequest"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 211 "CreateProcedureToRegisterUserWithNintendoAccount"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 212 "ResumeProcedureToRegisterUserWithNintendoAccount"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 213 "CreateProcedureToCreateUserWithNintendoAccount"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 214 "ResumeProcedureToCreateUserWithNintendoAccount"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 215 "ResumeProcedureToCreateUserWithNintendoAccountAfterApplyResponse"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 230 "AuthenticateServiceAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 250 "GetBaasAccountAdministrator"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IAdministrator"))
  (acc-give out-obj0 in-raw "nn::account::baas::IAdministrator"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 251 "SynchronizeNetworkServiceAccountsSnapshotAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 290 "ProxyProcedureForGuestLoginWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 291 "ProxyProcedureForFloatingRegistrationWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 292 "ProxyProcedureForDeviceMigrationAuthenticatingOperatingUser"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 293 "ProxyProcedureForDeviceMigrationDownload"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 299 "SuspendBackgroundDaemon"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 350 "CreateDeviceMigrationUserExportRequest"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 351 "UploadNasCredential"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 352 "CreateDeviceMigrationUserImportRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 353 "DeleteUserMigrationSaveData"
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 400 "SetPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 401 "GetPinCodeLength"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 403 "GetPinCodeParity"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 404 "VerifyPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 405 "IsPinCodeVerificationForbidden"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 410 "GetPinCodeErrorCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 413 "SetPinCodeErrorCount"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 420 "SetStartPenaltyTime"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 421 "GetStartPenaltyTime"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 900 "SetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 901 "UnsetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 902 "ListUsersUnqualifiedForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 910 "RefreshFirmwareSettingsForDebug"
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 997 "DebugInvalidateTokenCacheForUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 998 "DebugSetUserStateClose"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 999 "DebugSetUserStateOpen"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 1000 "CreateIAccountEntityServiceForApplication"
  :out-objects ((out-obj0 "nn::account::IAccountEntityServiceForApplication"))
  (sysmisc-give out-obj0 "nn::account::IAccountEntityServiceForApplication"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 1100 "CreateIUserStateManager"
  :out-objects ((out-obj0 "nn::account::detail::IUserStateManager"))
  (sysmisc-give out-obj0 "nn::account::detail::IUserStateManager"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 10050 "IsUserRegistrationRequestPermittedForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 10105 "CheckNetworkServiceAvailabilityAsyncForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 0 "GetUserCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *acc-user-count*) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 1 "GetUserExistence"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (acc-user-at-p in-raw) 1 0)) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 2 "ListAllUsers"
  :buffers ((buf0 #xa))
  (acc-list buf0 buf0-size 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 3 "ListOpenUsers"
  :buffers ((buf0 #xa))
  (acc-list buf0 buf0-size 2) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 4 "GetLastOpenedUser"
  :outs ((out-raw (bytes #x10 8)))
  (acc-put-uid out-raw *acc-selected*) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 5 "GetProfile"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfile"))
  (acc-give out-obj0 in-raw "nn::account::profile::IProfile"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 6 "GetProfileDigest"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 50 "IsUserRegistrationRequestPermitted"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 51 "TrySelectUserWithoutInteractionDeprecated"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (if (= *acc-user-count* 1) (acc-put-uid out-raw 0) (acc-put-uid-at out-raw 0 0))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 52 "TrySelectUserWithoutInteraction"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (if (= *acc-user-count* 1) (acc-put-uid out-raw 0) (acc-put-uid-at out-raw 0 0))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 100 "InitializeApplicationInfoV0"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 101 "GetBaasAccountManagerForApplication"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IManagerForApplication"))
  (acc-give out-obj0 in-raw "nn::account::baas::IManagerForApplication"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 102 "AuthenticateApplicationAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (acc-async out-obj0))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 103 "CheckNetworkServiceAvailabilityAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (acc-async out-obj0))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 110 "StoreSaveDataThumbnail"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  (acc-thumbnail in-raw buf0-size))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 120 "CreateGuestLoginRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::baas::IGuestLoginRequest"))
  (sysmisc-give out-obj0 "nn::account::baas::IGuestLoginRequest"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 130 "LoadOpenContext"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IManagerForApplication"))
  (acc-give out-obj0 in-raw "nn::account::baas::IManagerForApplication"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 131 "ListOpenContextStoredUsers"
  :buffers ((buf0 #xa))
  (acc-list buf0 buf0-size (if (/= *acc-context-stored* 0) 2 0)) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 140 "InitializeApplicationInfoV1"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 141 "ListQualifiedUsers"
  :buffers ((buf0 #xa))
  (acc-list buf0 buf0-size 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 150 "IsUserAccountSwitchLocked"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (acc-user-account-switch-locked)) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 160 "InitializeApplicationInfoV2"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 10050 "IsUserRegistrationRequestPermittedForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 10100 "InitializeApplicationInfoV0ForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 10140 "InitializeApplicationInfoV1ForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 10160 "InitializeApplicationInfoV2ForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 100 "GetUserRegistrationNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 101 "GetUserStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 103 "GetBaasUserAvailabilityChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 104 "GetProfileUpdateNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 105 "CheckNetworkServiceAvailabilityAsync"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 106 "GetProfileSyncNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 112 "LoadSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 113 "GetSaveDataThumbnailExistence"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 120 "ListOpenUsersInApplication"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 130 "ActivateOpenContextRetention"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 151 "EnsureSignedDeviceIdentifierCacheForNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 152 "LoadSignedDeviceIdentifierCacheForNintendoAccount"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 170 "GetNasOp2MembershipStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 202 "CancelUserRegistration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 206 "CompleteUserRegistrationForcibly"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 210 "CreateFloatingRegistrationRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::baas::IFloatingRegistrationRequest"))
  (sysmisc-give out-obj0 "nn::account::baas::IFloatingRegistrationRequest"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 211 "CreateProcedureToRegisterUserWithNintendoAccount"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 212 "ResumeProcedureToRegisterUserWithNintendoAccount"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 213 "CreateProcedureToCreateUserWithNintendoAccount"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 214 "ResumeProcedureToCreateUserWithNintendoAccount"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 215 "ResumeProcedureToCreateUserWithNintendoAccountAfterApplyResponse"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 230 "AuthenticateServiceAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 251 "SynchronizeNetworkServiceAccountsSnapshotAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 290 "ProxyProcedureForGuestLoginWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 291 "ProxyProcedureForFloatingRegistrationWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 292 "ProxyProcedureForDeviceMigrationAuthenticatingOperatingUser"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 293 "ProxyProcedureForDeviceMigrationDownload"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 299 "SuspendBackgroundDaemon"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 350 "CreateDeviceMigrationUserExportRequest"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 351 "UploadNasCredential"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 352 "CreateDeviceMigrationUserImportRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 353 "DeleteUserMigrationSaveData"
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 400 "SetPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 403 "GetPinCodeParity"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 404 "VerifyPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 405 "IsPinCodeVerificationForbidden"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 410 "GetPinCodeErrorCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 413 "SetPinCodeErrorCount"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 420 "SetStartPenaltyTime"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 421 "GetStartPenaltyTime"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 900 "SetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 901 "UnsetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 902 "ListUsersUnqualifiedForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 910 "RefreshFirmwareSettingsForDebug"
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 997 "DebugInvalidateTokenCacheForUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 998 "DebugSetUserStateClose"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 999 "DebugSetUserStateOpen"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForApplication" 102 "AuthenticateApplicationAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForApplication" 103 "CheckNetworkServiceAvailabilityAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForApplication" 120 "CreateGuestLoginRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::baas::IGuestLoginRequest"))
  (sysmisc-give out-obj0 "nn::account::baas::IGuestLoginRequest"))

(defipc-command "nn::account::IAccountServiceForSystemService" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForSystemService" 100 "GetUserRegistrationNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 101 "GetUserStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 103 "GetBaasUserAvailabilityChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 104 "GetProfileUpdateNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 105 "CheckNetworkServiceAvailabilityAsync"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForSystemService" 106 "GetProfileSyncNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 112 "LoadSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 113 "GetSaveDataThumbnailExistence"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 120 "ListOpenUsersInApplication"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 130 "ActivateOpenContextRetention"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForSystemService" 151 "EnsureSignedDeviceIdentifierCacheForNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForSystemService" 152 "LoadSignedDeviceIdentifierCacheForNintendoAccount"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 170 "GetNasOp2MembershipStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 403 "GetPinCodeParity"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 404 "VerifyPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 405 "IsPinCodeVerificationForbidden"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 997 "DebugInvalidateTokenCacheForUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 998 "DebugSetUserStateClose"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 999 "DebugSetUserStateOpen"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 0 "GetUserCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 1 "GetUserExistence"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 2 "ListAllUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 3 "ListOpenUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 4 "GetLastOpenedUser"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 5 "GetProfile"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfile"))
  (sysmisc-give out-obj0 "nn::account::profile::IProfile"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 6 "GetProfileDigest"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 50 "IsUserRegistrationRequestPermitted"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 51 "TrySelectUserWithoutInteractionDeprecated"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 52 "TrySelectUserWithoutInteraction"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 100 "GetUserRegistrationNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 101 "GetUserStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 102 "GetBaasAccountManagerForSystemService"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IManagerForSystemService"))
  (sysmisc-give out-obj0 "nn::account::baas::IManagerForSystemService"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 103 "GetBaasUserAvailabilityChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 104 "GetProfileUpdateNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 105 "CheckNetworkServiceAvailabilityAsync"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 106 "GetProfileSyncNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 110 "StoreSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 112 "LoadSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 113 "GetSaveDataThumbnailExistence"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 120 "ListOpenUsersInApplication"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 130 "ActivateOpenContextRetention"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 140 "ListQualifiedUsers"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 151 "EnsureSignedDeviceIdentifierCacheForNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 152 "LoadSignedDeviceIdentifierCacheForNintendoAccount"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 170 "GetNasOp2MembershipStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 205 "GetProfileEditor"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfileEditor"))
  (sysmisc-give out-obj0 "nn::account::profile::IProfileEditor"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 401 "GetPinCodeLength"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 403 "GetPinCodeParity"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 404 "VerifyPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 405 "IsPinCodeVerificationForbidden"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 997 "DebugInvalidateTokenCacheForUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 998 "DebugSetUserStateClose"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 999 "DebugSetUserStateOpen"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IBaasAccessTokenAccessor" 0 "EnsureCacheAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IBaasAccessTokenAccessor" 1 "LoadCache"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IBaasAccessTokenAccessor" 2 "GetDeviceAccountId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defmacro acc-give-event (out-handle slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles (progn (setq ,out-handle ,h) rc-ok)))))))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (acc-give-event out-handle0 *acc-baas-online-ev*))

(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 1 "Cancel"
  rc-ok)

(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 2 "HasDone"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 3 "GetResult"
  rc-ok)

(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 100 "GetNetworkServiceLicenseInfoForOnlinePlay"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 0 "GetSessionId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 12 "GetAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 13 "GetLinkedNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 14 "GetNickname"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 15 "GetProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 21 "LoadIdTokenCache"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 100 "RegisterUser"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 101 "RegisterUserWithUid"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 102 "RegisterNetworkServiceAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 103 "RegisterNetworkServiceAccountWithUidAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 110 "SetSystemProgramIdentification"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 111 "EnsureIdTokenCacheAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::baas::IGuestLoginRequest" 0 "GetSessionId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 12 "GetAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 13 "GetLinkedNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 14 "GetNickname"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 15 "GetProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 16 "GetProfileLargeImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 21 "LoadIdTokenCache"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IManagerForApplication" 150 "CreateAuthorizationRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IAuthorizationRequest"))
  (sysmisc-give out-obj0 "nn::account::nas::IAuthorizationRequest"))

(defipc-command "nn::account::baas::IManagerForApplication" 170 "LoadNetworkServiceLicenseKindAsync"
  :out-objects ((out-obj0 "nn::account::baas::IAsyncContextForLoginForOnlinePlay"))
  (sysmisc-give out-obj0 "nn::account::baas::IAsyncContextForLoginForOnlinePlay"))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::account::detail::INotifier" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (acc-give-event out-handle0 *acc-notifier-ev*))

(defipc-command "nn::account::detail::ISessionObject" 999 "Dummy"
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 100 "EnableQualificationLimitation"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 101 "DisableQualificationLimitation"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 110 "SelectQualifiedUsers"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 900 "SetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 901 "UnsetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 902 "ListUsersUnqualifiedForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::http::IOAuthProcedure" 0 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::http::IOAuthProcedure" 1 "GetRequest"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::http::IOAuthProcedure" 2 "ApplyResponse"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::http::IOAuthProcedure" 3 "ApplyResponseAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::http::IOAuthProcedure" 10 "Suspend"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 0 "GetSessionId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 10 "InvokeWithoutInteractionAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IAuthorizationRequest" 19 "IsAuthorized"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 20 "GetAuthorizationCode"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 21 "GetIdToken"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 22 "GetState"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 0 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 1 "GetRequest"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 2 "ApplyResponse"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 3 "ApplyResponseAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 10 "Suspend"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 100 "GetAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 101 "GetLinkedNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 102 "GetNickname"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 103 "GetProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 104 "GetProfileLargeImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 1000 "GetRequestForMoving"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 0 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 1 "GetRequest"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 2 "ApplyResponse"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 3 "ApplyResponseAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 10 "Suspend"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 100 "GetRequestWithTheme"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 101 "IsNetworkServiceAccountReplaced"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 200 "ApplyAsyncWithAuthorizedToken"
  :buffers ((buf0 #x9) (buf1 #x9) (buf2 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 0 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 1 "GetRequest"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 2 "ApplyResponse"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 3 "ApplyResponseAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 10 "Suspend"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 100 "GetAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 101 "GetLinkedNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 102 "GetNickname"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 103 "GetProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 104 "GetProfileLargeImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 110 "RegisterUserAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 111 "GetUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 200 "ApplyResponseForUserCreationAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 205 "SuspendAfterApplyResponse"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 210 "IsProfileAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 220 "RegisterUserAsyncWithoutProfile"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 221 "RegisterUserWithProfileAsync"
  :args ((in-raw (bytes #x21 1)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 230 "RegisterUserWithLargeImageProfileAsync"
  :args ((in-raw (bytes #x21 1)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::profile::IProfile" 40 "GetStableUserId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::profile::IProfileEditor" 40 "GetStableUserId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::profile::IProfileEditor" 110 "StoreWithLargeImage"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x5))
  rc-ok)
