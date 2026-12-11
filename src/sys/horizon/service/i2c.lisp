;;;; i2c.lisp - Horizon i2c IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for i2c promoted from service/stubs.

(in-package :sys.horizon.service)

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
  rc-ok)

(defipc-command "nn::i2c::ISession" 11 "Receive"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::i2c::ISession" 12 "ExecuteCommandList"
  :buffers ((buf0 #x22) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::i2c::ISession" 13 "SetRetryPolicy_2"
  :args ((in-raw (bytes #x8 8)))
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
