;;;; imf.lisp - Horizon imf IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for imf promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::imf::IClientService" 0 "CreateSession"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::imf::ISession"))
  :unsorted t
  (sysmisc-give out-obj0 "nn::imf::ISession"))

(defipc-command "nn::imf::ISession" 0 "ReadMessage"
  :outs ((out-raw (bytes #x38 8)))
  (sysg-zero-out out-raw 56)
  rc-ok)

(defipc-command "nn::imf::ISession" 4 "SetSelection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::imf::ISession" 8 "ReadText"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::imf::ISession" 9 "WriteText"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::imf::ISession" 10 "Cmd10"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::imf::ISession" 11 "TerminateComposition"
  rc-ok)

(defipc-command "nn::imf::ISession" 20 "EnableUserWords"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::imf::ISession" 21 "DisableUserWords"
  rc-ok)

(defipc-command "nn::imf::ISession" 22 "SetUserWords"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::imf::ISession" 24 "EnableAdditionalDictionaries"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::imf::ISession" 25 "DisableAdditionalDictionaries"
  rc-ok)

(defipc-command "nn::imf::ISession" 26 "SetAdditionalDictionaries"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::imf::ISession" 27 "Cmd27"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::imf::ISession" 44 "PassHidStateSet"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)
