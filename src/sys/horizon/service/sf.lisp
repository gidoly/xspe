;;;; sf.lisp - Horizon sf IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for sf promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-interface "nn::sf::hipc::detail::IHipcManager" :prefix "hipc-mgr" :fallback "stub_ok")

(defipc-command "nn::sf::hipc::detail::IHipcManager" 0 "ConvertCurrentObjectToDomain"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1) rc-ok)

(defipc-command "nn::sf::hipc::detail::IHipcManager" 1 "CopyFromCurrentDomain"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 move))
  (sysh-move-stub out-handle0))

(defipc-command "nn::sf::hipc::detail::IHipcManager" 2 "CloneCurrentObject"
  :out-handles ((out-handle0 move))
  (sysh-move-stub out-handle0))

(defipc-command "nn::sf::hipc::detail::IHipcManager" 3 "QueryPointerBufferSize"
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 #x1000) rc-ok)

(defipc-command "nn::sf::hipc::detail::IHipcManager" 4 "CloneCurrentObjectEx"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 move))
  (sysh-move-stub out-handle0))
