;;;; srv.lisp - srv:, the service manager: the handles of the other services.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As ScarletNX's src/3ds/services/srv.c ([SCARLETNX]; its layout from
;;;; its srv.swipc, declared here): RegisterClient,
;;;; EnableNotification (a semaphore no notification is ever posted to),
;;;; GetServiceHandle (a session of the service's interface, or of the
;;;; stand-in for a name the kit does not have, ipc.lisp). Subscribe,
;;;; Unsubscribe, ReceiveNotification and PublishToSubscriber are written
;;;; here: no notification comes.

(in-package :sys.ctr.hle)

(declaim (type u32 *srv-sem* *srv-standins*))
(defparameter *srv-sem* 0)
(defparameter *srv-standins* 0)

(defun srv-reset () (setq *srv-sem* 0 *srv-standins* 0) nil)

(defctr-command "snx::ctr::srv" #x1 "RegisterClient"
  :args ((process pid))
  +ok+)

(defctr-command "snx::ctr::srv" #x2 "EnableNotification"
  :out-handles ((semaphore copy))
  (when (= *srv-sem* 0)
    (setq *srv-sem* (obj-new +o-semaphore+))
    (unless (= *srv-sem* 0) (setf (ob *srv-sem*) 64) (obj-ref *srv-sem*)))
  (setq semaphore (copy-handle *srv-sem*))
  (if (= semaphore 0) +r-out-of-handles+ +ok+))

(defctr-command "snx::ctr::srv" #x5 "GetServiceHandle"
  :args ((name (bytes 8)) (length u32) (flags u32))
  :out-handles ((session move))
  (let* ((len (min length 8)) (iface (ctr-service-iface name len)) (o (session-new iface)))
    (declare (type u32 len iface o))
    (when (= iface 0)
      (setq *srv-standins* (+ *srv-standins* 1))
      (unless (= o 0)
        (setf (oa o) (iface-of "xspe::ctr::standin") (oc o) (rd32 name) (od o) (rd32 (+ name 4)))))
    (if (= iface 0)
        (say 0 "ctr: srv: " (text name (cstr-len name len)) ": not described, a stand-in session answers it")
        (when (first-time-p (+ #x50000000 iface)) (say 1 "ctr: srv: " (text name (cstr-len name len)))))
    (if (= o 0)
        +r-out-of-memory+
        (progn (setq session (obj-handle o)) (if (= session 0) +r-out-of-handles+ +ok+)))))

;; RegisterService(name, name_len, max_sessions) -> move handle to port session
(defctr-raw-command "snx::ctr::srv" #x3 (1 2)
  (let ((o (session-new (iface-of "xspe::ctr::standin"))))
    (declare (type u32 o))
    (if (= o 0)
        +r-out-of-memory+
        (let ((h (obj-handle o)))
          (declare (type u32 h))
          (if (= h 0) +r-out-of-handles+ (progn (out 2 #x10) (out 3 h) +ok+))))))
;; UnregisterService(name, name_len)
(defctr-raw-command "snx::ctr::srv" #x4 (1 0) +ok+)
;; RegisterPort(name, name_len; handle), UnregisterPort(name, name_len)
(defctr-raw-command "snx::ctr::srv" #x6 (1 0) +ok+)
(defctr-raw-command "snx::ctr::srv" #x7 (1 0) +ok+)
;; GetPort(name, name_len, flags) -> move handle to port/service session
(defctr-raw-command "snx::ctr::srv" #x8 (1 2)
  (let* ((len (min (in 3) 8)) (iface (ctr-service-iface (+ *cb* 4) len))
         (o (session-new (if (= iface 0) (iface-of "xspe::ctr::standin") iface))))
    (declare (type u32 len iface o))
    (if (= o 0)
        +r-out-of-memory+
        (let ((h (obj-handle o)))
          (declare (type u32 h))
          (if (= h 0) +r-out-of-handles+ (progn (out 2 #x10) (out 3 h) +ok+))))))
;; Subscribe(notification), Unsubscribe(notification)
(defctr-raw-command "snx::ctr::srv" #x9 (1 0) +ok+)
(defctr-raw-command "snx::ctr::srv" #xA (1 0) +ok+)
;; ReceiveNotification -> the notification: none
(defctr-raw-command "snx::ctr::srv" #xB (2 0) (out 2 0) +ok+)
;; PublishToSubscriber(notification, flags)
(defctr-raw-command "snx::ctr::srv" #xC (1 0) +ok+)
;; PublishAndGetSubscriber(notification) -> process count 0
(defctr-raw-command "snx::ctr::srv" #xD (2 0) (out 2 0) +ok+)
;; IsServiceRegistered(name, name_len) -> 1 if registered, 0 otherwise
(defctr-raw-command "snx::ctr::srv" #xE (2 0)
  (let ((len (min (in 3) 8)))
    (declare (type u32 len))
    (out 2 (if (/= (ctr-service-iface (+ *cb* 4) len) 0) 1 0))
    +ok+))
