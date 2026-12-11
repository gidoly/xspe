;;;; wlan.lisp - the IPC declarations of wlan's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::wlan::detail::IDetectManager" :services ("wlan:dtc") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IGeneralServiceCreator" :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IInfraManager" :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::ILocalGetActionFrame" :services ("wlan:lga") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::ILocalGetFrame" :services ("wlan:lg") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::ILocalManager" :services ("wlan:lcl") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IPrivateServiceCreator" :services ("wlan:p") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IPrivateWirelessCommunicationService" :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::ISocketGetFrame" :services ("wlan:sg") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::ISocketManager" :services ("wlan:soc") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IWirelessCommunicationService" :fallback "stub_ok")

(defipc-command "nn::wlan::detail::IDetectManager" 0 "Cmd0"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 1 "Cmd1"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 2 "Cmd2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 3 "Cmd3"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 4 "Cmd4"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 5 "Cmd5"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 6 "Cmd6"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 7 "Cmd7"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 8 "Cmd8"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 9 "Cmd9"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 10 "Cmd10"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 11 "Cmd11"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 12 "Cmd12"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 13 "Cmd13"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 14 "Cmd14"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 15 "Cmd15"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 16 "Cmd16"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 17 "Cmd17"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 18 "Cmd18"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 19 "Cmd19"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 20 "Cmd20"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 21 "Cmd21"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 22 "Cmd22"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 23 "Cmd23"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 24 "Cmd24"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 25 "Cmd25"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 26 "Cmd26"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IDetectManager" 27 "Cmd27"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 0 "OpenMode"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 1 "CloseMode"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 2 "GetMacAddress"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 3 "StartScan"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 4 "StopScan"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 5 "Connect"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 6 "CancelConnect"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 7 "Disconnect"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 8 "GetConnectionEvent"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 9 "GetConnectionStatus"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 10 "GetState"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 11 "GetScanResult"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 12 "GetRssi"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 13 "ChangeRxAntenna"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 14 "GetFwVersion"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 15 "RequestSleep"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 16 "RequestWakeUp"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 17 "ConnectWithWps"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 18 "GetWakeupReason"
  :unserved t :nosig t :firmware "3.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 19 "SetTcpSessionInformation"
  :unserved t :nosig t :firmware "3.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 20 "RemoveTcpSessionInformation"
  :unserved t :nosig t :firmware "3.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 21 "GetWakeupReasonRaw"
  :unserved t :nosig t :firmware "3.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 22 "SetWakeupReasonRaw"
  :unserved t :nosig t :firmware "3.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 23 "EnableWowlFeatures"
  :unserved t :nosig t :firmware "3.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 24 "GetWowlStats"
  :unserved t :nosig t :firmware "3.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 25 "ClearWowlStats"
  :unserved t :nosig t :firmware "3.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 26 "EmulateDriverInitFail"
  :unserved t :nosig t :firmware "4.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 27 "GetAllowedChannels"
  :unserved t :nosig t :firmware "4.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 28 "InitializeWlan"
  :unserved t :nosig t :firmware "5.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 29 "FinalizeWlan"
  :unserved t :nosig t :firmware "7.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 30 "SetWowlDelayedWakeTime"
  :unserved t :nosig t :firmware "8.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 31 "StartConcurrentCommunication"
  :unserved t :nosig t :firmware "11.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 32 "StopConcurrentCommunication"
  :unserved t :nosig t :firmware "11.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 33 "SendConcurrentData"
  :unserved t :nosig t :firmware "11.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 34 "RecvConcurrentData"
  :unserved t :nosig t :firmware "11.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 35 "CancelRecvConcurrentData"
  :unserved t :nosig t :firmware "11.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 36 "SetConcurrentCycle"
  :unserved t :nosig t :firmware "11.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 37 "SetConcurrentDataRate"
  :unserved t :nosig t :firmware "11.0.0+")

(defipc-command "nn::wlan::detail::IInfraManager" 38 "SetPowerSaveMode"
  :unserved t :nosig t :firmware "13.0.0+")

(defipc-command "nn::wlan::detail::ILocalGetActionFrame" 0 "GetActionFrame"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ILocalGetFrame" 0 "GetFrameRaw"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 0 "OpenMode_2"
  :unserved t :nosig t :firmware "OpenMasterMode 1.0.0-8.1.0; OpenMode_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 1 "CloseMode_2"
  :unserved t :nosig t :firmware "CloseMasterMode 1.0.0-8.1.0; CloseMode_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 2 "GetMacAddress_2"
  :unserved t :nosig t :firmware "OpenClientMode 1.0.0-8.1.0; GetMacAddress_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 3 "CreateBss"
  :unserved t :nosig t :firmware "CloseClientMode 1.0.0-8.1.0; CreateBss 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 4 "DestroyBss"
  :unserved t :nosig t :firmware "OpenSpectatorMode 1.0.0-8.1.0; DestroyBss 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 5 "StartScan_2"
  :unserved t :nosig t :firmware "CloseSpectatorMode 1.0.0-8.1.0; StartScan_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 6 "StopScan_2"
  :unserved t :nosig t :firmware "GetMacAddress_2 1.0.0-8.1.0; StopScan_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 7 "Connect_2"
  :unserved t :nosig t :firmware "CreateBss 1.0.0-8.1.0; Connect_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 8 "CancelConnect_2"
  :unserved t :nosig t :firmware "DestroyBss 1.0.0-8.1.0; CancelConnect_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 9 "Join"
  :unserved t :nosig t :firmware "StartScan_2 1.0.0-8.1.0; Join 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 10 "CancelJoin"
  :unserved t :nosig t :firmware "StopScan_2 1.0.0-8.1.0; CancelJoin 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 11 "Disconnect_2"
  :unserved t :nosig t :firmware "Connect_2 1.0.0-8.1.0; Disconnect_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 12 "SetBeaconLostCount"
  :unserved t :nosig t :firmware "CancelConnect_2 1.0.0-8.1.0; SetBeaconLostCount 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 13 "GetSystemEvent_2"
  :unserved t :nosig t :firmware "Join 1.0.0-8.1.0; GetSystemEvent_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 14 "GetConnectionStatus_2"
  :unserved t :nosig t :firmware "CancelJoin 1.0.0-8.1.0; GetConnectionStatus_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 15 "GetClientStatus"
  :unserved t :nosig t :firmware "Disconnect_2 1.0.0-8.1.0; GetClientStatus 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 16 "GetBssIndicationEvent"
  :unserved t :nosig t :firmware "SetBeaconLostCount 1.0.0-8.1.0; GetBssIndicationEvent 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 17 "GetBssIndicationInfo"
  :unserved t :nosig t :firmware "GetSystemEvent_2 1.0.0-8.1.0; GetBssIndicationInfo 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 18 "GetState_2"
  :unserved t :nosig t :firmware "GetConnectionStatus_2 1.0.0-8.1.0; GetState_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 19 "GetAllowedChannels"
  :unserved t :nosig t :firmware "GetClientStatus 1.0.0-8.1.0; GetAllowedChannels 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 20 "AddIe"
  :unserved t :nosig t :firmware "GetBssIndicationEvent 1.0.0-8.1.0; AddIe 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 21 "DeleteIe"
  :unserved t :nosig t :firmware "GetBssIndicationInfo 1.0.0-8.1.0; DeleteIe 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 22 "PutFrameRaw"
  :unserved t :nosig t :firmware "GetState_2 1.0.0-8.1.0; PutFrameRaw 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 23 "CancelGetFrame"
  :unserved t :nosig t :firmware "GetAllowedChannels 1.0.0-8.1.0; CancelGetFrame 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 24 "CreateRxEntry"
  :unserved t :nosig t :firmware "AddIe 1.0.0-8.1.0; CreateRxEntry 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 25 "DeleteRxEntry"
  :unserved t :nosig t :firmware "DeleteIe 1.0.0-8.1.0; DeleteRxEntry 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 26 "AddEthertypeToRxEntry"
  :unserved t :nosig t :firmware "PutFrameRaw 1.0.0-8.1.0; AddEthertypeToRxEntry 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 27 "DeleteEthertypeFromRxEntry"
  :unserved t :nosig t :firmware "CancelGetFrame 1.0.0-8.1.0; DeleteEthertypeFromRxEntry 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 28 "AddMatchingDataToRxEntry"
  :unserved t :nosig t :firmware "CreateRxEntry 1.0.0-8.1.0; AddMatchingDataToRxEntry 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 29 "RemoveMatchingDataFromRxEntry"
  :unserved t :nosig t :firmware "DeleteRxEntry 1.0.0-8.1.0; RemoveMatchingDataFromRxEntry 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 30 "GetScanResult_2"
  :unserved t :nosig t :firmware "AddEthertypeToRxEntry 1.0.0-8.1.0; GetScanResult_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 31 "PutActionFrameOneShot"
  :unserved t :nosig t :firmware "DeleteEthertypeFromRxEntry 1.0.0-8.1.0; PutActionFrameOneShot 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 32 "SetActionFrameWithBeacon"
  :unserved t :nosig t :firmware "AddMatchingDataToRxEntry 1.0.0-8.1.0; SetActionFrameWithBeacon 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 33 "CancelActionFrameWithBeacon"
  :unserved t :nosig t :firmware "RemoveMatchingDataFromRxEntry 1.0.0-8.1.0; CancelActionFrameWithBeacon 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 34 "CreateRxEntryForActionFrame"
  :unserved t :nosig t :firmware "GetScanResult_2 1.0.0-8.1.0; CreateRxEntryForActionFrame 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 35 "DeleteRxEntryForActionFrame"
  :unserved t :nosig t :firmware "PutActionFrameOneShot 1.0.0-8.1.0; DeleteRxEntryForActionFrame 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 36 "AddSubtypeToRxEntryForActionFrame"
  :unserved t :nosig t :firmware "SetActionFrameWithBeacon 1.0.0-8.1.0; AddSubtypeToRxEntryForActionFrame 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 37 "DeleteSubtypeFromRxEntryForActionFrame"
  :unserved t :nosig t :firmware "CancelActionFrameWithBeacon 1.0.0-8.1.0; DeleteSubtypeFromRxEntryForActionFrame 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 38 "CancelGetActionFrame"
  :unserved t :nosig t :firmware "CreateRxEntryForActionFrame 1.0.0-8.1.0; CancelGetActionFrame 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 39 "GetRssi_2"
  :unserved t :nosig t :firmware "DeleteRxEntryForActionFrame 1.0.0-8.1.0; GetRssi_2 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 40 "SetMaxAssociationNumber"
  :unserved t :nosig t :firmware "AddSubtypeToRxEntryForActionFrame 1.0.0-8.1.0; SetMaxAssociationNumber 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 41 "Cmd41"
  :unserved t :nosig t :firmware "DeleteSubtypeFromRxEntryForActionFrame 1.0.0-8.1.0; Cmd41 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 42 "Cmd42"
  :unserved t :nosig t :firmware "CancelGetActionFrame 1.0.0-8.1.0; Cmd42 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 43 "Cmd43"
  :unserved t :nosig t :firmware "GetRssi_2 1.0.0-8.1.0; Cmd43 9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 44 "SetMaxAssociationNumber_44"
  :unserved t :nosig t :firmware "1.0.0-8.1.0")

(defipc-command "nn::wlan::detail::ILocalManager" 45 "OpenLcsMasterMode"
  :unserved t :nosig t :firmware "9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 46 "CloseLcsMasterMode"
  :unserved t :nosig t :firmware "9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 47 "OpenLcsClientMode"
  :unserved t :nosig t :firmware "9.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 48 "CloseLcsClientMode"
  :unserved t :nosig t :firmware "10.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 49 "GetChannelStats"
  :unserved t :nosig t :firmware "13.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 50 "Cmd50"
  :unserved t :nosig t :firmware "13.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 51 "Cmd51"
  :unserved t :nosig t :firmware "13.0.0+")

(defipc-command "nn::wlan::detail::ILocalManager" 52 "Cmd52"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 1 "ChangeRxAntenna"
  :unserved t :nosig t :firmware "15.0.0-16.1.0")

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 4 "SetWakeupReasonRaw"
  :unserved t :nosig t :firmware "15.0.0-20.5.0")

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 5 "EnableWowlFeatures"
  :unserved t :nosig t :firmware "15.0.0-20.5.0")

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 8 "EmulateDriverInitFail"
  :unserved t :nosig t :firmware "15.0.0-19.0.1")

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 20 "Cmd20"
  :unserved t :nosig t :firmware "15.0.0-16.1.0")

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 21 "Cmd21"
  :unserved t :nosig t :firmware "15.0.0-16.1.0")

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 22 "Cmd22"
  :unserved t :nosig t :firmware "15.0.0-16.1.0")

(defipc-command "nn::wlan::detail::ISocketGetFrame" 0 "GetFrameRaw_2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 0 "PutFrameRaw_2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 1 "CancelGetFrame_2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 2 "CreateRxEntry_2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 3 "DeleteRxEntry_2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 4 "AddEthertypeToRxEntry_2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 5 "DeleteEthertypeFromRxEntry_2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 6 "GetMacAddress_3"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 7 "SwitchTsfTimerFunction"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 8 "GetDeltaTimeBetweenSystemAndTsf"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 9 "RegisterSharedMemory"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 10 "UnregisterSharedMemory"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 11 "EnableSharedMemory"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::wlan::detail::ISocketManager" 12 "SetMulticastFilter"
  :unserved t :nosig t :firmware "6.0.0+")
