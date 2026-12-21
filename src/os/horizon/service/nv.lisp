;;;; nv.lisp - Horizon nv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for nv promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *nv-gemctrl-ev*))

(defparameter *nv-gemctrl-ev* event-max)

(defun nv-reset ()
  "reset nv HLE state at boot (services-reset, hooks.lisp)"
  (setq *nv-gemctrl-ev* event-max)
  nil)

(defmacro nv-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-interface "nv::gemcontrol::INvGemControl" :prefix "si-nv-invgemcont" :services ("nvgem:c") :fallback "stub_ok")
(defipc-interface "nv::gemcoredump::INvGemCoreDump" :prefix "si-nv-invgemcore" :services ("nvgem:cd") :fallback "stub_ok")

(defipc-command "nv::gemcontrol::INvGemControl" 0 "Initialize_2"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 1 "GetEventHandle"
  :outs ((out-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (sysh-zero-out out-raw 4)
  (let ((h (nv-give-event *nv-gemctrl-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nv::gemcontrol::INvGemControl" 2 "ControlNotification"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 3 "SetNotificationPerm"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 4 "SetCoreDumpPerm"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 6 "Reset"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 7 "GetAruid2"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nv::gemcoredump::INvGemCoreDump" 0 "Initialize_3"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcoredump::INvGemCoreDump" 1 "GetAruid_2"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nv::gemcoredump::INvGemCoreDump" 3 "GetNextBlockSize"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nv::gemcoredump::INvGemCoreDump" 4 "ReadNextBlock2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)
