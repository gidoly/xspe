;;;; tcap.lisp - Horizon tcap IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for tcap promoted from service/stubs.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 32) *tcap-high-temp-ev*))

(defparameter *tcap-high-temp-ev* event-max)

(defun tcap-reset ()
  "reset tcap batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *tcap-high-temp-ev* event-max)
  nil)

(defmacro tcap-give-event (slot-var out-handle)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles (progn (setq ,out-handle ,h) rc-ok)))))))

(defipc-command "nn::tcap::server::IManager" 0 "GetContinuousHighSkinTemperatureEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (tcap-give-event *tcap-high-temp-ev* out-handle0))

(defipc-command "nn::tcap::server::IManager" 1 "SetOperationMode"
  rc-ok)

(defipc-command "nn::tcap::server::IManager" 2 "LoadAndApplySettings"
  rc-ok)
