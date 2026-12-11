;;;; olsc.lisp - the IPC declarations of olsc's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::olsc::srv::IAsyncDataTransferPolicyRequest" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IAsyncListData" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IAsyncTransferRequest" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IDaemonController" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IForbiddenSaveDataIndication" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::INativeHandleHolder" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IOlscServiceForSystemService" :services ("olsc:s") :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IRemoteStorageController" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::ITransferTaskListController" :fallback "stub_ok")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9010 "VerifySaveDataBackupLicenseAsyncForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9013 "GetSaveDataBackupSettingForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9014 "SetSaveDataBackupSettingEnabledForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9015 "SetCustomDataForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9016 "DeleteSaveDataBackupSettingForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9018 "GetSaveDataBackupInfoCacheForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9019 "UpdateSaveDataBackupInfoCacheAsyncForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9022 "DeleteSaveDataBackupAsyncForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9025 "ListDownloadableSaveDataBackupInfoAsyncForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 9026 "DownloadSaveDataBackupAsyncForDebug"
  :unserved t :nosig t :firmware "10.0.0-10.0.4")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 202 "Cmd202"
  :unserved t :nosig t :firmware "6.0.0-7.0.1")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1010 "Cmd1010"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1011 "Cmd1011"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1012 "Cmd1012"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1013 "Cmd1013"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1014 "Cmd1014"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1020 "Cmd1020"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1021 "Cmd1021"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1022 "Cmd1022"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1023 "Cmd1023"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1024 "Cmd1024"
  :unserved t :nosig t :firmware "7.0.0-8.1.0")

(defipc-command "nn::olsc::srv::IRemoteStorageController" 2 "Cmd2"
  :unserved t :nosig t :firmware "6.0.0-7.0.1")

(defipc-command "nn::olsc::srv::IRemoteStorageController" 4 "Cmd4"
  :unserved t :nosig t :firmware "6.0.0-7.0.1")
