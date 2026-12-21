;;;; i2c.lisp - Horizon i2c IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful retry policy and 64-byte Send/Receive loopback buffer for i2c.

(in-package :os.horizon.service)

(defconstant +i2c-buf-max+ 64)

(declaim
  (type (unsigned-byte 32) *i2c-retry-max* *i2c-retry-us* *i2c-len*)
  (type (simple-array (unsigned-byte 8) (64)) *i2c-buf*))

(defparameter *i2c-retry-max* 0)
(defparameter *i2c-retry-us* 0)
(defparameter *i2c-len* 0)
(defparameter *i2c-buf* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))

(defun i2c-reset ()
  "reset i2c HLE state at boot (services-reset, hooks.lisp)"
  (setq *i2c-retry-max* 0 *i2c-retry-us* 0 *i2c-len* 0)
  (dotimes (i +i2c-buf-max+) (setf (aref *i2c-buf* i) 0))
  nil)

(defipc-command "nn::i2c::IManager" 0 "OpenSessionForDev_2"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::i2c::ISession"))
  (sysmisc-give out-obj0 "nn::i2c::ISession"))

(defipc-command "nn::i2c::IManager" 1 "OpenSession_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::i2c::ISession"))
  (sysmisc-give out-obj0 "nn::i2c::ISession"))

(defipc-command "nn::i2c::IManager" 4 "OpenSession2_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::i2c::ISession"))
  (sysmisc-give out-obj0 "nn::i2c::ISession"))

(defipc-command "nn::i2c::ISession" 10 "Send"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  (let ((n (if (= buf0 0) 0 (min +i2c-buf-max+ (wrap 32 (min buf0-size #xFFFFFFFF))))))
    (declare (type (unsigned-byte 32) n))
    (setq *i2c-len* n)
    (dotimes (i n) (setf (aref *i2c-buf* i) (wr8 (+ buf0 i)))))
  rc-ok)

(defipc-command "nn::i2c::ISession" 11 "Receive"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size)
  (when (and (/= buf0 0) (> buf0-size 0))
    (let ((n (min *i2c-len* (wrap 32 (min buf0-size #xFFFFFFFF)))))
      (declare (type (unsigned-byte 32) n))
      (dotimes (i n) (ww8 (+ buf0 i) (aref *i2c-buf* i)))))
  rc-ok)

(defipc-command "nn::i2c::ISession" 12 "ExecuteCommandList"
  :buffers ((buf0 #x22) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::i2c::ISession" 13 "SetRetryPolicy_2"
  :args ((in-raw (bytes #x8 8)))
  (setq *i2c-retry-max* (wr32 in-raw) *i2c-retry-us* (wr32 (+ in-raw 4)))
  rc-ok)

(defipc-command "nn::i2c::IManager" 2 "HasDevice"
  rc-ok)

(defipc-command "nn::i2c::IManager" 3 "HasDeviceForDev"
  rc-ok)

(defipc-command "nn::i2c::ISession" 0 "SendOld"
  rc-ok)

(defipc-command "nn::i2c::ISession" 1 "ReceiveOld"
  rc-ok)

(defipc-command "nn::i2c::ISession" 2 "ExecuteCommandListOld"
  rc-ok)
