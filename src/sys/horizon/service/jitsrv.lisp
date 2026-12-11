;;;; jitsrv.lisp - Horizon jitsrv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for jitsrv promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::jitsrv::IJitService" 0 "CreateJitEnvironment"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy) (handle1 copy) (handle2 copy))
  :out-objects ((out-obj0 "nn::jitsrv::IJitEnvironment"))
  (sysmisc-give out-obj0 "nn::jitsrv::IJitEnvironment"))

(defipc-command "nn::jitsrv::IJitEnvironment" 0 "GenerateCode"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::jitsrv::IJitEnvironment" 1 "Control"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::jitsrv::IJitEnvironment" 1000 "LoadPlugin"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::jitsrv::IJitEnvironment" 1001 "GetCodeAddress"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)
