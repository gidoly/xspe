;;;; ncm.lisp - the IPC declarations of ncm's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::ncm::IContentManager" :fallback "stub_ok")
(defipc-interface "nn::ncm::IContentMetaDatabase" :fallback "stub_ok")
(defipc-interface "nn::ncm::IContentStorage" :fallback "stub_ok")
(defipc-interface "nn::ncm::ISystemVersionManager" :services ("ncm:v") :fallback "stub_ok")

(defipc-command "nn::ncm::IContentManager" 4 "OpenContentStorage"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::ncm::IContentStorage"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::ncm::IContentManager" 5 "OpenContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::ncm::IContentMetaDatabase"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::ncm::IContentManager" 6 "CloseContentStorageForcibly"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ncm::IContentManager" 7 "CloseContentMetaDatabaseForcibly"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ncm::ISystemVersionManager" 0 "GetSystemVersion"
  :unserved t :nosig t :firmware "0.0.0+")
