;;;; arp.lisp - Horizon arp IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for arp promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 64) *arp-last-id* *arp-launch-0* *arp-launch-1* *arp-next-id* *arp-proc-0* *arp-proc-1*)
  (type (unsigned-byte 32) *arp-unreg-ev*)
)

(defparameter *arp-last-id* 0)
(defparameter *arp-launch-0* 0)
(defparameter *arp-launch-1* 0)
(defparameter *arp-next-id* 0)
(defparameter *arp-proc-0* 0)
(defparameter *arp-proc-1* 0)
(defparameter *arp-unreg-ev* event-max)

(defun arp-reset ()
  "reset arp batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *arp-last-id* 0 *arp-launch-0* 0 *arp-launch-1* 0 *arp-next-id* 0 *arp-proc-0* 0 *arp-proc-1* 0
        *arp-unreg-ev* event-max)
  nil)

(defmacro arp-give-event (out-handle slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles (progn (setq ,out-handle ,h) rc-ok)))))))

(defipc-command "nn::arp::detail::IWriter" 0 "AcquireRegistrar"
  :out-objects ((out-obj0 "nn::arp::detail::IRegistrar"))
  (sysmisc-give out-obj0 "nn::arp::detail::IRegistrar"))

(defipc-command "nn::arp::detail::IWriter" 1 "UnregisterApplicationInstance"
  :args ((in-raw (bytes #x8 8)))
  (when (= (wr64 in-raw) *arp-last-id*) (setq *arp-last-id* 0)) rc-ok)

(defipc-command "nn::arp::detail::IWriter" 2 "AcquireApplicationProcessPropertyUpdater"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::arp::detail::IUpdater"))
  (sysmisc-give out-obj0 "nn::arp::detail::IUpdater"))

(defipc-command "nn::arp::detail::IRegistrar" 0 "Issue"
  :outs ((out-raw (bytes #x8 8)))
  (setq *arp-next-id* (+ *arp-next-id* 1) *arp-last-id* *arp-next-id*)
  (out-put out-raw 8 *arp-last-id*) rc-ok)

(defipc-command "nn::arp::detail::IRegistrar" 1 "SetApplicationLaunchProperty"
  :args ((in-raw (bytes #x10 8)))
  (setq *arp-launch-0* (wr64 in-raw) *arp-launch-1* (wr64 (+ in-raw 8))) rc-ok)

(defipc-command "nn::arp::detail::IUpdater" 0 "Issue_2"
  rc-ok)

(defipc-command "nn::arp::detail::IUpdater" 1 "SetApplicationProcessProperty"
  :args ((in-raw (bytes #x18 8)))
  (setq *arp-proc-0* (wr64 (+ in-raw 8)) *arp-proc-1* (wr64 (+ in-raw 16))) rc-ok)

(defipc-command "nn::arp::detail::IUpdater" 2 "DeleteApplicationProcessProperty"
  rc-ok)

(defipc-command "nn::arp::detail::IUpdater" 3 "SetApplicationCertificate"
  :buffers ((buf0 #x15))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::arp::detail::IUnregistrationNotifier" 0 "GetReadableHandle"
  :out-handles ((out-handle0 copy))
  (arp-give-event out-handle0 *arp-unreg-ev*))

(defipc-command "nn::arp::detail::IReader" 0 "GetApplicationLaunchProperty"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *arp-launch-0*) (out-put (+ out-raw 8) 8 *arp-launch-1*) rc-ok)

(defipc-command "nn::arp::detail::IReader" 1 "GetApplicationControlProperty"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::arp::detail::IReader" 2 "GetApplicationProcessProperty"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *arp-proc-0*) (out-put (+ out-raw 8) 8 *arp-proc-1*) rc-ok)

(defipc-command "nn::arp::detail::IReader" 3 "GetApplicationInstanceId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *arp-last-id*) rc-ok)

(defipc-command "nn::arp::detail::IReader" 4 "GetApplicationInstanceUnregistrationNotifier"
  :out-objects ((out-obj0 "nn::arp::detail::IUnregistrationNotifier"))
  (sysmisc-give out-obj0 "nn::arp::detail::IUnregistrationNotifier"))

(defipc-command "nn::arp::detail::IReader" 5 "ListApplicationInstanceId"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let ((n (if (and (/= *arp-last-id* 0) (/= buf0 0) (>= buf0-size 8))
               (progn (ww64 buf0 *arp-last-id*) 1)
               0)))
    (declare (type (unsigned-byte 32) n))
    (out-put out-raw 4 n) rc-ok))

(defipc-command "nn::arp::detail::IReader" 6 "GetMicroApplicationInstanceId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *arp-last-id*) rc-ok)

(defipc-command "nn::arp::detail::IReader" 7 "GetApplicationCertificate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::arp::detail::IReader" 9998 "GetPreomiaApplicationLaunchProperty"
  rc-ok)

(defipc-command "nn::arp::detail::IReader" 9999 "GetPreomiaApplicationControlProperty"
  rc-ok)

(defipc-command "nn::arp::detail::IRegistrar" 2 "SetApplicationControlProperty"
  rc-ok)

(defipc-command "nn::arp::detail::IWriter" 3 "AcquireApplicationCertificateUpdater"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::arp::detail::IUpdater"))
  (sysmisc-give out-obj0 "nn::arp::detail::IUpdater"))

(defipc-command "nn::arp::detail::IWriter" 4 "RegisterApplicationControlProperty"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)
