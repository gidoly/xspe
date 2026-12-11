;;;; chat.lisp - Horizon chat IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for chat promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::chat::IWebUserShimScopedObject" 1 "Cmd1"
  :buffers ((buf0 #x32))
  :outs ((out-raw (bytes #x43 1)))
  (dotimes (i #x43) (out-put (+ out-raw i) 1 0)) rc-ok)

(defipc-command "nn::chat::IWebUserShimScopedObject" 2 "Cmd2"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::chat::IWebUserShimScopedObject" 3 "Cmd3"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::chat::IWebUserService" 1 "Cmd1"
  rc-ok)
