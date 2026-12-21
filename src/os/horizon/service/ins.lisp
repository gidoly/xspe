;;;; ins.lisp - Horizon ins IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ins promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *ins-recv-trig-ev* *ins-send-notify-ev*)
)

(defparameter *ins-recv-trig-ev* event-max)
(defparameter *ins-send-notify-ev* event-max)

(defun ins-reset ()
  "reset ins batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *ins-recv-trig-ev* event-max *ins-send-notify-ev* event-max)
  nil)

(defmacro ins-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::ins::IReceiverManager" 0 "GetInputSourceState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::ins::IReceiverManager" 1 "GetTriggerTargetEvent"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (ins-give-event *ins-recv-trig-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::ins::ISenderManager" 0 "GetNotifyEvent"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (ins-give-event *ins-send-notify-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))
