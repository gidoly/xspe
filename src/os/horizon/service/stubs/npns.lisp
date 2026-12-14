;;;; npns.lisp - the IPC declarations of npns's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::npns::ICreateTokenAsyncContext" :fallback "stub_ok")
(defipc-interface "nn::npns::IFuture" :fallback "stub_ok")
(defipc-interface "nn::npns::INotificationReceiver" :fallback "stub_ok")
(defipc-interface "nn::npns::INpnsSystem" :services ("npns:s") :fallback "stub_ok")
(defipc-interface "nn::npns::INpnsUser" :services ("npns:u") :fallback "stub_ok")
(defipc-interface "nn::npns::ISubscriptionUpdateNotifier" :fallback "stub_ok")

(defipc-command "nn::npns::INpnsSystem" 13 "QueryIsTopicExist"
  :unserved t :nosig t :firmware "1.0.0-17.0.1")

(defipc-command "nn::npns::INpnsSystem" 34 "SetBaasDeviceAccountIdList"
  :unserved t :nosig t :firmware "7.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 301 "GetPassword"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 302 "GetAllImmigration"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 303 "GetNotificationHistories"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 304 "GetPersistentConnectionSummary"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 305 "GetDigitalTwinSummary"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::npns::INpnsSystem" 306 "GetDigitalTwinValue"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")
