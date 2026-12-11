;;;; fssrv.lisp - the IPC declarations of fssrv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::fssrv::sf::ISaveDataChunkExporter" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataChunkImporter" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataChunkIterator" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataDivisionExporter" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataDivisionImporter" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataExporter" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataImporter" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataMover" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManager" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManagerForRepair" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::IWiper" :fallback "stub_ok")
(defipc-interface "nn::fssrv::storage::sf::IStorageDevice" :fallback "stub_ok")
(defipc-interface "nn::fssrv::storage::sf::IStorageDeviceManager" :fallback "stub_ok")
(defipc-interface "nn::fssrv::storage::sf::IStorageDeviceOperator" :fallback "stub_ok")

(defipc-command "nn::fssrv::sf::IDeviceOperator" 800 "OpenStorageDeviceManager"
  :unserved t :nosig t :firmware "0.0.0+ ounceOnly")

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 120 "OpenCloudBackupWorkStorageFileSystem"
  :unserved t :nosig t :firmware "6.0.0-9.2.0")

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 600 "SetCurrentPosixTime"
  :unserved t :nosig t :firmware "1.0.0-3.0.2")

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 609 "GetRightsIdByPath"
  :unserved t :nosig t :firmware "2.0.0-15.0.1")

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 640 "IsSignedSystemPartitionOnSdCardValid"
  :unserved t :nosig t :firmware "4.0.0-7.0.1")

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 650 "Cmd650"
  :unserved t :nosig t :firmware "0.0.0+ ounceOnly")

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1000 "SetBisRootForHost"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1010 "SetDataStorageRedirectTarget"
  :unserved t :nosig t :firmware "5.1.0-6.2.0")

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1014 "OutputMultiProgramTagAccessLog"
  :unserved t :nosig t :firmware "10.0.0-10.2.0")

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1100 "OverrideSaveDataTransferTokenSignVerificationKey"
  :unserved t :nosig t :firmware "4.0.0-17.0.1")

(defipc-command "nn::fssrv::sf::IFileSystemProxyForLoader" 0 "OpenCodeFileSystem"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 64 "FinalizeFullExport"
  :unserved t :nosig t :firmware "6.0.0-8.1.0")

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 65 "FinalizeDiffExport"
  :unserved t :nosig t :firmware "6.0.0-8.1.0")

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 70 "GetKeySeed"
  :unserved t :nosig t :firmware "6.0.0-17.0.1")

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 64 "OpenSaveDataImporterDeprecated"
  :unserved t :nosig t :firmware "OpenSaveDataImporter 5.0.0-5.1.0; OpenSaveDataImporterDeprecated 6.0.0-17.0.1")

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 65 "OpenSaveDataImporterForDiffImport"
  :unserved t :nosig t :firmware "5.0.0-17.0.1")

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 66 "OpenSaveDataImporterForDuplicateDiffImport"
  :unserved t :nosig t :firmware "6.0.0-17.0.1")

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 67 "OpenSaveDataImporter_67"
  :unserved t :nosig t :firmware "6.0.0-16.1.0")

(defipc-command "nn::fssrv::sf::ISaveDataTransferProhibiter" 1 "Add"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::sf::ISaveDataTransferProhibiter" 2 "Commit"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDevice" 0 "GetHandle"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDevice" 1 "IsHandleValid"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDevice" 10 "OpenOperator"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDevice" 20 "Read"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDevice" 21 "Write"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDevice" 22 "Flush"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDevice" 23 "SetSize"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDevice" 24 "GetSize"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDevice" 25 "OperateRange"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceManager" 0 "IsInserted"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceManager" 1 "IsHandleValid"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceManager" 2 "OpenDetectionEvent"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceManager" 3 "IEventNotifier"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceManager" 10 "OpenOperator"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceManager" 20 "OpenDevice"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceManager" 21 "OpenStorage"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceManager" 34 "Invalidate"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceOperator" 0 "Operate"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceOperator" 1 "OperateIn"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceOperator" 10 "OperateOut"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceOperator" 11 "OperateOut2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceOperator" 20 "OperateInOut"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::fssrv::storage::sf::IStorageDeviceOperator" 21 "OperateIn2Out"
  :unserved t :nosig t :firmware "0.0.0+")
