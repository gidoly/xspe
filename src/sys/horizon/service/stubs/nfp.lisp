;;;; nfp.lisp - the IPC declarations of nfp's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::nfp::detail::IDebug" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::IDebugManager" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::ISystem" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::ISystemManager" :fallback "stub_ok")

(defipc-command "nn::nfp::detail::IDebug" 304 "Cmd304"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 305 "Cmd305"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 306 "Cmd306"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 307 "Cmd307"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 308 "Cmd308"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 309 "Cmd309"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 310 "Cmd310"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 311 "Cmd311"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 312 "Cmd312"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 313 "Cmd313"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")

(defipc-command "nn::nfp::detail::IDebug" 314 "Cmd314"
  :unserved t :nosig t :firmware "3.0.0-3.0.2")
