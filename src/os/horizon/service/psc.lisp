;;;; psc.lisp - Horizon psc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for psc promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *pscc-state* *psc-init-ev* *psc-lock-upd-ev*)
  (type (unsigned-byte 8) *pscl-locked*)
)

(defparameter *pscc-state* 0)
(defparameter *pscl-locked* 0)
(defparameter *psc-init-ev* event-max)
(defparameter *psc-lock-upd-ev* event-max)

(defun psc-reset ()
  "reset psc batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *pscc-state* 0 *pscl-locked* 0
        *psc-init-ev* event-max *psc-lock-upd-ev* event-max)
  nil)

(defmacro psc-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::psc::sf::IPmControl" 0 "Initialize"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (psc-give-event *psc-init-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::psc::sf::IPmControl" 1 "DispatchRequest"
  :args ((in-raw (bytes #xC 4)))
  (setq *pscc-state* (wr32 in-raw)) rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 2 "GetResult"
  rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 3 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *pscc-state*) rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 4 "Cancel"
  rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 6 "GetModuleInformation"
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x28 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysmisc-zero-buf buf1 buf1-size)
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0))
  rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 7 "SetRandomDelay"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 10 "GetStateLockUpdateEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (psc-give-event *psc-lock-upd-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::psc::sf::IPmControl" 11 "IsStateLocked"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *pscl-locked*) rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 0 "Initialize_3"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 1 "Lock"
  (setq *pscl-locked* 1) rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 2 "Unlock"
  (setq *pscl-locked* 0) rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 3 "IsLocked"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *pscl-locked*) rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 4 "GetRelatedState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *pscc-state*) rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 5 "PrintModuleInformation"
  rc-ok)

(defipc-command "nn::psc::sf::IPmModule" 1 "GetRequest"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::psc::sf::IPmModule" 2 "Acknowledge"
  rc-ok)

(defipc-command "nn::psc::sf::IPmModule" 3 "Finalize"
  rc-ok)

(defipc-command "nn::psc::sf::IPmModule" 4 "AcknowledgeEx"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::psc::sf::IPmService" 0 "GetPmModule"
  :out-objects ((out-obj0 "nn::psc::sf::IPmModule"))
  (misc-give out-obj0 "nn::psc::sf::IPmModule"))

(defipc-command "nn::psc::sf::IPmModule" 0 "Initialize_2"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))
