;;;; regulato.lisp - Horizon regulato IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for regulato promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *sg-reg-uv* *regulato-tbl-ev*)
  (type (unsigned-byte 64) *sg-reg-hold*)
  (type (unsigned-byte 8) *sg-reg-enabled*)
)

(defparameter *sg-reg-enabled* 1)
(defparameter *sg-reg-hold* 0)
(defparameter *sg-reg-uv* 1000000)
(defparameter *regulato-tbl-ev* event-max)

(defun regulato-reset ()
  "reset regulato batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sg-reg-enabled* 1 *sg-reg-hold* 0 *sg-reg-uv* 1000000
        *regulato-tbl-ev* event-max)
  nil)

(defmacro regulato-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::regulator::IRegulatorManager" 0 "OpenSession_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::regulator::IRegulatorSession"))
  (sysmisc-give out-obj0 "nn::regulator::IRegulatorSession"))

(defipc-command "nn::regulator::IRegulatorManager" 1 "GetRegulatorStateTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::regulator::IRegulatorManager" 2 "GetRegulatorStateTableUpdateEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (regulato-give-event *regulato-tbl-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::regulator::IRegulatorManager" 3 "GetRegulatorStateTableCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 0 "RequestOutput"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-reg-enabled* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 1 "CancelOutputRequest"
  (setq *sg-reg-enabled* 0) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 2 "IsOutputEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-reg-enabled*) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 3 "GetVoltageRangeInMicroVolt"
  :outs ((out-raw (bytes #xC 4)))
  (out-put out-raw 4 500000) (out-put (+ out-raw 4) 4 1500000) (out-put (+ out-raw 8) 4 12500) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 4 "GetVoltageInMicroVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-reg-uv*) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 5 "RequestVoltageInMicroVolt"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-reg-uv* (wr32 in-raw)) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 6 "CancelVoltageRequest"
  rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 7 "GetMinimumOffStateHoldTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-reg-hold*) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 8 "RequestMinimumOffStateHoldTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-reg-hold* (wr64 in-raw)) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 9 "CancelMinimumOffStateHoldTimeRequest"
  rc-ok)
