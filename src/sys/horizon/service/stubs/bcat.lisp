;;;; bcat.lisp - the IPC declarations of bcat's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::bcat::ipc::IBcatService" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheDirectoryService" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheFileService" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheProgressService" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheStorageService" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryTaskSuspensionService" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::INotifierService" :fallback "stub_ok")

(defipc-command "nn::bcat::ipc::IBcatService" 30101 "Cmd30101"
  :unserved t :nosig t :firmware "2.0.0-2.3.0")

(defipc-command "nn::bcat::ipc::IBcatService" 30102 "Cmd30102"
  :unserved t :nosig t :firmware "2.0.0-2.3.0")
