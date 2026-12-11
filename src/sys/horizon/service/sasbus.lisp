;;;; sasbus.lisp - Horizon sasbus IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for sasbus promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::sasbus::IManager" 0 "OpenSession_4"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::sasbus::ISession"))
  (sysmisc-give out-obj0 "nn::sasbus::ISession"))

(defipc-command "nn::sasbus::ISession" 0 "Send_3"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::sasbus::ISession" 1 "Receive_3"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::sasbus::ISession" 2 "StartPeriodicReceiveMode"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::sasbus::ISession" 3 "StopPeriodicReceiveMode"
  rc-ok)

(defipc-command "nn::sasbus::ISession" 4 "Cmd4"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::sasbus::ISession" 5 "Cmd5"
  rc-ok)
