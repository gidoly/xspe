;;;; pcv.lisp - Horizon pcv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pcv (cmds 0-11, 26-27) without retail Switch 1 HW validation.

(in-package :os.horizon.service)

(declaim (type (simple-array (unsigned-byte 32) (64)) *pcv-rate* *pcv-volt-val*)
         (type (simple-array (unsigned-byte 8) (64)) *pcv-power* *pcv-clock* *pcv-reset* *pcv-volt-en*))

(defparameter *pcv-rate* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *pcv-volt-val* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *pcv-power* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *pcv-clock* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *pcv-reset* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *pcv-volt-en* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 1))

(defun pcv-reset ()
  "reset pcv module power/clock/reset/voltage state"
  (dotimes (i 64)
    (setf (aref *pcv-rate* i) 0 (aref *pcv-volt-val* i) 0
          (aref *pcv-power* i) 1 (aref *pcv-clock* i) 1
          (aref *pcv-reset* i) 0 (aref *pcv-volt-en* i) 1))
  nil)

(defipc-command "nn::pcv::detail::IPcvService" 0 "SetPowerEnabled"
  :args ((in-raw (bytes #x8 4)))
  (let ((en (wr8 in-raw))
        (mod (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 8) en) (type (unsigned-byte 32) mod))
    (when (< mod 64) (setf (aref *pcv-power* mod) (if (/= en 0) 1 0))))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 1 "SetClockEnabled"
  :args ((in-raw (bytes #x8 4)))
  (let ((en (wr8 in-raw))
        (mod (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 8) en) (type (unsigned-byte 32) mod))
    (when (< mod 64) (setf (aref *pcv-clock* mod) (if (/= en 0) 1 0))))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 2 "SetClockRate"
  :args ((in-raw (bytes #x8 4)))
  (let ((mod (wr32 in-raw))
        (hz (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) mod hz))
    (when (< mod 64) (setf (aref *pcv-rate* mod) hz)))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 3 "GetClockRate"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((mod (wr32 in-raw)))
    (declare (type (unsigned-byte 32) mod))
    (out-put out-raw 4 (if (< mod 64) (aref *pcv-rate* mod) 0)))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 4 "GetState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (let ((mod (wr32 in-raw)))
    (declare (type (unsigned-byte 32) mod))
    (sysh-zero-out out-raw 16)
    (when (< mod 64)
      (out-put out-raw 8 (aref *pcv-rate* mod))
      (out-put (+ out-raw 8) 4 (aref *pcv-clock* mod))
      (out-put (+ out-raw 12) 4 (aref *pcv-reset* mod))))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 5 "GetPossibleClockRates"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysh-zero-out out-raw 8)
  (let ((cap (truncate buf0-size 4)))
    (declare (type (unsigned-byte 32) cap))
    (when (>= cap 1)
      (ww32 buf0 307200000)
      (out-put (+ out-raw 4) 4 1)))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 7 "SetReset"
  :args ((in-raw (bytes #x8 4)))
  (let ((mod (wr32 in-raw))
        (rst (wr8 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) mod) (type (unsigned-byte 8) rst))
    (when (< mod 64) (setf (aref *pcv-reset* mod) (if (/= rst 0) 1 0))))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 8 "SetVoltageEnabled"
  :args ((in-raw (bytes #x8 4)))
  (let ((en (wr8 in-raw))
        (dom (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 8) en) (type (unsigned-byte 32) dom))
    (when (< dom 64) (setf (aref *pcv-volt-en* dom) (if (/= en 0) 1 0))))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 9 "GetVoltageEnabled"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (let ((dom (wr32 in-raw)))
    (declare (type (unsigned-byte 32) dom))
    (out-put out-raw 1 (if (< dom 64) (aref *pcv-volt-en* dom) 0)))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 10 "SetVoltageValue"
  :args ((in-raw (bytes #x8 4)))
  (let ((dom (wr32 in-raw))
        (uv (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) dom uv))
    (when (< dom 64) (setf (aref *pcv-volt-val* dom) uv)))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 11 "GetVoltageValue"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((dom (wr32 in-raw)))
    (declare (type (unsigned-byte 32) dom))
    (out-put out-raw 4 (if (< dom 64) (aref *pcv-volt-val* dom) 0)))
  rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 26 "GetFuseInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 27 "GetDramId"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::pcv::IArbitrationManager" 0 "ReleaseControl"
  rc-ok)

(defipc-command "nn::pcv::IImmediateManager" 0 "SetClockRate"
  rc-ok)
