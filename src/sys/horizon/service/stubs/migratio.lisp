;;;; migratio.lisp - the IPC declarations of migration's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::migration::detail::IAsyncContext" :fallback "stub_ok")
(defipc-interface "nn::migration::detail::IAsyncSaveDataMigrationPolicyInfoContext" :fallback "stub_ok")
(defipc-interface "nn::migration::savedata::IClient" :fallback "stub_ok")
(defipc-interface "nn::migration::savedata::IServer" :fallback "stub_ok")
(defipc-interface "nn::migration::user::IClient" :fallback "stub_ok")
(defipc-interface "nn::migration::user::IServer" :fallback "stub_ok")
(defipc-interface "nn::migration::user::IService" :fallback "stub_ok")

(defipc-command "nn::migration::detail::IAsyncSaveDataMigrationPolicyInfoContext" 0 "GetSystemEvent"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::migration::detail::IAsyncSaveDataMigrationPolicyInfoContext" 1 "Cancel"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::migration::detail::IAsyncSaveDataMigrationPolicyInfoContext" 2 "HasDone"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::migration::detail::IAsyncSaveDataMigrationPolicyInfoContext" 3 "GetResult"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::migration::detail::IAsyncSaveDataMigrationPolicyInfoContext" 100 "GetSaveDataMigrationPolicyInfo"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::migration::savedata::IClient" 221 "DeclineAsync"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::migration::savedata::IClient" 500 "Abort"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::migration::savedata::IServer" 1 "GetApplicationId"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::migration::savedata::IServer" 500 "Abort"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::migration::user::IService" 10 "TryGetLastUserMigrationInfo"
  :unserved t :nosig t :firmware "7.0.0-19.0.1")

(defipc-command "nn::migration::user::IService" 1001 "GetSaveDataMigrationPolicyInfoAsync"
  :unserved t :nosig t :firmware "8.0.0-20.5.0")
