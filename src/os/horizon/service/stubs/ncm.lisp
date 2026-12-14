;;;; ncm.lisp - the IPC declarations of ncm's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::ncm::IContentManager" :fallback "stub_ok")
(defipc-interface "nn::ncm::IContentMetaDatabase" :fallback "stub_ok")
(defipc-interface "nn::ncm::IContentStorage" :fallback "stub_ok")
(defipc-interface "nn::ncm::ISystemVersionManager" :services ("ncm:v") :fallback "stub_ok")

(defipc-command "nn::ncm::IContentManager" 6 "CloseContentStorageForcibly"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ncm::IContentManager" 7 "CloseContentMetaDatabaseForcibly"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::ncm::ISystemVersionManager" 0 "GetSystemVersion"
  :unserved t :nosig t :firmware "0.0.0+")
