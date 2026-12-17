;;;; sm.lisp - sm:, the service manager: a session to a service by its name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/sm.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/sm/sm.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interface is declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's sm.swipc first declared it (src/os/horizon/ipc/ifaces.lisp). A name is 1 to 8
;;;; characters, NUL-padded, with nothing after the first NUL; another is
;;;; InvalidServiceName.
;;;;
;;;;   * GetServiceHandle (1): a session to a new object of the interface
;;;;     that serves the name. For a service the kit does not have, a
;;;;     stand-in answers each command with success (said once): the
;;;;     console's sm would keep the client waiting for the service to
;;;;     register, which never happens here.
;;;;   * RegisterService (2): an application's access control lets it host
;;;;     no service, and sm checks it before the name: NotAllowed.
;;;;   * UnregisterService (3): only a service's owner may, and the kit's
;;;;     services are the system's: NotRegistered for a name the kit does
;;;;     not serve, else NotAllowed.
;;;;   * RegisterClient (0) and DetachClient (4) are stubs (success).
;;;;   * The TIPC forms of 2 and 3 (newer SDKs speak TIPC to sm): no
;;;;     buffers, descriptors or handles, and a service space may come
;;;;     first (RegisterService 20 bytes, with max_sessions before is_light;
;;;;     UnregisterService 12; without a space 16 and 8 bytes). The kit
;;;;     serves one service space.
;;;;
;;;; Not ported: ScarletNX's services that its runtime answers only in the
;;;; SDK's own functions (no session): the kit has no such functions yet, so
;;;; a stand-in answers them too.

(in-package :os.horizon.service)

;; the results: Switchbrew "Error codes", module 21, description << 9 | module
(defconstant rc-sm-invalid-name #xC15)             ; 21-6 InvalidServiceName
(defconstant rc-sm-not-registered #xE15)           ; 21-7 NotRegistered
(defconstant rc-sm-not-allowed #x1015)             ; 21-8 NotAllowed

(declaim (type (unsigned-byte 64) *sm-client-pid*))
(defparameter *sm-client-pid* 0)

(defun sm-reset ()
  (setq *sm-client-pid* 0)
  nil)

(defun sm-name (a)
  "the 8 bytes of a name at A as sm reads them -> the word, or 0 for a name sm refuses"
  (declare (type (unsigned-byte 64) a))
  (let ((n 8) (bad 0) (w (wr64 a)))
    (declare (type (unsigned-byte 32) n bad) (type (unsigned-byte 64) w))
    (dotimes (i 8)
      (let ((c (ldb (byte 8 (* 8 i)) w)))
        (cond ((and (= c 0) (= n 8)) (setq n i))
              ((and (/= c 0) (< n 8)) (setq bad 1)))))
    (if (or (= n 0) (= bad 1)) 0 w)))

(defun sm-say-name (w)
  (declare (type (unsigned-byte 64) w))
  (host-write-string "0x")
  (host-write-hex w 16)
  nil)

(defun sm-tipc-shaped ()
  "sm's TIPC commands take no buffer, receive list, X descriptor or handle"
  (and (= (aref *rq-nbuf* buf-a) 0) (= (aref *rq-nbuf* buf-b) 0) (= (aref *rq-nbuf* buf-w) 0)
       (= (aref *rq-nbuf* buf-x) 0) (= (aref *rq-nbuf* buf-c) 0) (= *rq-ncopy* 0)))

(defun sm-register (w light sessions)
  "RegisterService of the name word W (0: refused)"
  (declare (type (unsigned-byte 64) w) (type (unsigned-byte 32) light) (type (signed-byte 32) sessions))
  (if (= w 0)
      rc-sm-invalid-name
      (progn (ipc-say 1 "sm: the program registers a service of its own, " (sm-say-name w) " (" (dec sessions)
                  " sessions" (when (/= light 0) (host-write-string ", light")) "): NotAllowed")
             rc-sm-not-allowed)))

(defun sm-unregister (w)
  (declare (type (unsigned-byte 64) w))
  (cond ((= w 0) rc-sm-invalid-name)
        ((= (service-iface w) 0) rc-sm-not-registered)
        (t (ipc-say 1 "sm: the program unregisters " (sm-say-name w) ", which the kit serves: NotAllowed")
           rc-sm-not-allowed)))

;; UNVERIFIED: tracked client registration/detachment
(defipc-command "nn::sm::detail::IUserInterface" 0 "RegisterClient"
  :args ((pid pid))
  (setq *sm-client-pid* pid) rc-ok)

(defipc-command "nn::sm::detail::IUserInterface" 1 "GetServiceHandle"
  :args ((name "nn::sm::ServiceName"))
  :out-handles ((session move))
  (let ((w (sm-name name)))
    (if (= w 0)
        rc-sm-invalid-name
        (let ((iface (service-iface w)))
          (when (and (= iface 0) (ipc-say-once (logand w #xFFFFFFFF)))
            (ipc-say 1 "sm: the service " (sm-say-name w) " is not here: a stand-in answers its commands"))
          (when (= iface 0) (ipc-not-served-record w))
          (let ((o (obj-new iface w)))
            (if (= o obj-max)
                (progn (ipc-say 1 "sm: all " (udec obj-max) " service objects are in use") rc-out-of-handles)
                (progn (setq session (session-new o))
                       (if (= session 0) rc-out-of-handles rc-ok))))))))

(defipc-command "nn::sm::detail::IUserInterface" 2 "RegisterService"
  :args ((name "nn::sm::ServiceName") (is-light b8) (max-sessions i32))
  :out-handles ((port move))
  (cond ((= *rq-tipc* 0) (sm-register (sm-name name) is-light max-sessions))
        ((not (sm-tipc-shaped)) (ipc-bad-request self))
        ((or (= *rq-raw-size* 16) (= *rq-raw-size* 20))
         (let ((off (- *rq-raw-size* 16)))
           (sm-register (sm-name (+ *rq-raw* off)) (raw-read (+ off 12) 1)
                        (sext 32 (wrap 32 (raw-read (+ off 8) 4))))))
        (t (ipc-bad-request self))))

(defipc-command "nn::sm::detail::IUserInterface" 3 "UnregisterService"
  :args ((name "nn::sm::ServiceName"))
  (cond ((= *rq-tipc* 0) (sm-unregister (sm-name name)))
        ((not (sm-tipc-shaped)) (ipc-bad-request self))
        ((or (= *rq-raw-size* 8) (= *rq-raw-size* 12))
         (sm-unregister (sm-name (+ *rq-raw* (- *rq-raw-size* 8)))))
        (t (ipc-bad-request self))))

;; UNVERIFIED: tracked client detachment
(defipc-command "nn::sm::detail::IUserInterface" 4 "DetachClient"
  :args ((pid pid))
  (when (= *sm-client-pid* pid) (setq *sm-client-pid* 0)) rc-ok)

;; UNVERIFIED: Atmosphere sm_user_service.hpp extensions
(defun sm-mitm-refuse (name)
  "validate NAME for an unsupported Atmosphere MITM registration/query -> InvalidServiceName or NotAllowed"
  (declare (type (unsigned-byte 64) name))
  (let ((w (sm-name name)))
    (if (= w 0) rc-sm-invalid-name rc-sm-not-allowed)))

(defipc-command "nn::sm::detail::IUserInterface" 65000 "AtmosphereInstallMitm"
  :args ((name "nn::sm::ServiceName"))
  (sm-mitm-refuse name))

(defipc-command "nn::sm::detail::IUserInterface" 65001 "AtmosphereUninstallMitm"
  :args ((name "nn::sm::ServiceName"))
  (sm-mitm-refuse name))

(defipc-command "nn::sm::detail::IUserInterface" 65003 "AtmosphereAcknowledgeMitmSession"
  :args ((name "nn::sm::ServiceName"))
  (sm-mitm-refuse name))

(defipc-command "nn::sm::detail::IUserInterface" 65004 "AtmosphereHasMitm"
  :args ((name "nn::sm::ServiceName"))
  :outs ((has b8))
  (let ((w (sm-name name)))
    (if (= w 0)
        rc-sm-invalid-name
        (progn (setq has 0) rc-ok))))

(defipc-command "nn::sm::detail::IUserInterface" 65005 "AtmosphereWaitMitm"
  :args ((name "nn::sm::ServiceName"))
  (let ((w (sm-name name)))
    (if (= w 0) rc-sm-invalid-name rc-sm-not-registered)))

(defipc-command "nn::sm::detail::IUserInterface" 65006 "AtmosphereDeclareFutureMitm"
  :args ((name "nn::sm::ServiceName"))
  (sm-mitm-refuse name))

(defipc-command "nn::sm::detail::IUserInterface" 65007 "AtmosphereClearFutureMitm"
  :args ((name "nn::sm::ServiceName"))
  (sm-mitm-refuse name))

(defipc-command "nn::sm::detail::IUserInterface" 65100 "AtmosphereHasService"
  :args ((name "nn::sm::ServiceName"))
  :outs ((has b8))
  (let ((w (sm-name name)))
    (if (= w 0)
        rc-sm-invalid-name
        (progn (setq has (if (/= (service-iface w) 0) 1 0)) rc-ok))))

(defipc-command "nn::sm::detail::IUserInterface" 65101 "AtmosphereWaitService"
  :args ((name "nn::sm::ServiceName"))
  (let ((w (sm-name name)))
    (cond ((= w 0) rc-sm-invalid-name)
          ((/= (service-iface w) 0) rc-ok)
          (t rc-sm-not-registered))))
