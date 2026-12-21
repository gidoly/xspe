;;;; capmtp.lisp - Horizon capmtp IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for capmtp promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 8) *capmtp-connected* *capmtp-enabled*)
  (type (unsigned-byte 32) *capmtp-err-ev* *capmtp-isen-ev*)
)

(defparameter *capmtp-connected* 0)
(defparameter *capmtp-enabled* 0)
(defparameter *capmtp-err-ev* event-max)
(defparameter *capmtp-isen-ev* event-max)

(defun capmtp-reset ()
  "reset capmtp batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *capmtp-connected* 0 *capmtp-enabled* 0
        *capmtp-err-ev* event-max *capmtp-isen-ev* event-max)
  nil)

(defmacro capmtp-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::capmtp::ICapmtpRootSession" 0 "CreateInterface"
  :out-objects ((out-obj0 "nn::capmtp::ICapmtpInterface"))
  (sysmisc-give out-obj0 "nn::capmtp::ICapmtpInterface"))

(defipc-command "nn::capmtp::ICapmtpInterface" 0 "Initialize"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 1 "Finalize"
  (setq *capmtp-enabled* 0) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 2 "Enable"
  (setq *capmtp-enabled* 1) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 3 "Disable"
  (setq *capmtp-enabled* 0) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 6 "IsConnected"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *capmtp-connected*) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 7 "GetUpdatedErrorEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (capmtp-give-event *capmtp-err-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::capmtp::ICapmtpInterface" 8 "GetLastError"
  rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 4 "GetConnectionStateChangeEvent"
  :outs ((out-raw (bytes #x1 1)))
  (sysg-zero-out out-raw 1)
  rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 5 "IsEnabled"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (capmtp-give-event *capmtp-isen-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))
