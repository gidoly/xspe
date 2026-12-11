;;;; mnpp.lisp - Horizon mnpp IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for mnpp promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 64) *mnpp-pid*)
)

(defparameter *mnpp-pid* 0)

(defun mnpp-reset ()
  "reset mnpp batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *mnpp-pid* 0)
  nil)

(defipc-command "nn::mnpp::detail::ipc::IServiceForApplication" 0 "Initialize"
  :args ((pid pid))
  (setq *mnpp-pid* pid) rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForApplication" 1 "SubmitEvent"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 0 "Cmd0"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 10 "Cmd10"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 100 "Cmd100"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 200 "Cmd200"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 300 "Cmd300"
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 400 "Cmd400"
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 0 "Cmd0"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size)
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 1 "Cmd1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x6))
  (sysmisc-zero-buf buf2 buf2-size)
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 10 "Cmd10"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 1)
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 20 "Cmd20"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 100 "Cmd100"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x6))
  (sysmisc-zero-buf buf2 buf2-size)
  rc-ok)
