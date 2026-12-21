;;;; profiler.lisp - Horizon profiler IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for profiler promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *profiler-sys-ev*))

(defparameter *profiler-sys-ev* event-max)

(defun profiler-reset ()
  "reset profiler HLE state at boot (services-reset, hooks.lisp)"
  (setq *profiler-sys-ev* event-max)
  nil)

(defmacro profiler-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::profiler::IProfiler" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (profiler-give-event *profiler-sys-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::profiler::IProfiler" 1 "StartSignalingEvent"
  rc-ok)

(defipc-command "nn::profiler::IProfiler" 2 "StopSignalingEvent"
  rc-ok)
