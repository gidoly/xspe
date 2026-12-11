;;;; hid.lisp - the IPC declarations of hid's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::hid::IHidDebugServer" :services ("hid:dbg") :fallback "stub_ok")
(defipc-interface "nn::hid::IHidTemporaryServer" :services ("hid:tmp") :fallback "stub_ok")

(defipc-command "nn::hid::IHidDebugServer" 51 "SetXpadAutoPilotState"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::hid::IHidDebugServer" 52 "UnsetXpadAutoPilotState"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::hid::IHidDebugServer" 53 "DeactivateJoyXpad"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::hid::IHidDebugServer" 123 "DeactivateInputDetector"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::hid::IHidDebugServer" 301 "GetAbstractedPadHandles"
  :unserved t :nosig t :firmware "5.0.0-8.1.0")

(defipc-command "nn::hid::IHidDebugServer" 302 "GetAbstractedPadState"
  :unserved t :nosig t :firmware "5.0.0-8.1.0")

(defipc-command "nn::hid::IHidDebugServer" 303 "GetAbstractedPadsState"
  :unserved t :nosig t :firmware "5.0.0-8.1.0")

(defipc-command "nn::hid::IHidDebugServer" 321 "SetAutoPilotVirtualPadState"
  :unserved t :nosig t :firmware "5.0.0-8.1.0")

(defipc-command "nn::hid::IHidDebugServer" 322 "UnsetAutoPilotVirtualPadState"
  :unserved t :nosig t :firmware "5.0.0-8.1.0")

(defipc-command "nn::hid::IHidDebugServer" 351 "GetRegisteredDevicesCountDebug"
  :unserved t :nosig t :firmware "17.0.0-18.1.0")

(defipc-command "nn::hid::IHidDebugServer" 352 "DeleteRegisteredDevicesDebug"
  :unserved t :nosig t :firmware "17.0.0-18.1.0")

(defipc-command "nn::hid::IHidServer" 408 "GetNpadOfHighestBatteryLevelForJoyRight"
  :unserved t :nosig t :firmware "9.0.0-9.2.0")

(defipc-command "nn::hid::IHidSystemServer" 31 "SendKeyboardLockKeyEvent_2"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 32 "SetSystemKeyboardState"
  :args ((in-raw (bytes #x30 8)))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 33 "UnsetSystemKeyboardState"
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 101 "AcquireHomeButtonEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 111 "ActivateHomeButton"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 121 "AcquireSleepButtonEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 131 "ActivateSleepButton"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 141 "AcquireCaptureButtonEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 151 "ActivateCaptureButton"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 161 "GetPlatformConfig"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 171 "Cmd171"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 181 "Cmd181"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 210 "AcquireNfcDeviceUpdateEventHandle"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 211 "GetNpadsWithNfc"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 212 "AcquireNfcActivateEventHandle"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 213 "ActivateNfc"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 214 "GetXcdHandleForNpadWithNfc"
  :unserved t :nosig t :firmware "4.0.0-18.1.0")

(defipc-command "nn::hid::IHidSystemServer" 215 "IsNfcActivated"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 216 "GetAbstractedPadIdForNpadWithNfc"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 217 "SetNfcEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy) (out-handle1 copy))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 218 "GetNfcInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x32))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 219 "StartNfcDiscovery"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 220 "StopNfcDiscovery"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 221 "StartNtagRead"
  :args ((in-raw (bytes #x30 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 222 "StartNtagWrite"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 223 "SendNfcRawData"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 224 "RegisterMifareKey"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 225 "ClearMifareKey"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 226 "StartMifareRead"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 227 "StartMifareWrite"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 230 "AcquireIrSensorEventHandle"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 231 "ActivateIrSensor"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 232 "GetIrSensorState"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 233 "GetXcdHandleForNpadWithIrSensor"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 234 "GetNpadJoyHoldType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 241 "GetDataFormat"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 242 "SetDataFormat"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 243 "GetMcuState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 244 "SetMcuState"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 245 "GetMcuVersionForNfc"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 246 "CheckNfcDevicePower"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 247 "SetMcuStateImmediate"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 251 "Cmd251"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 252 "Cmd252"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 253 "Cmd253"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x31))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 301 "ActivateNpadSystem"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 303 "ApplyNpadSystemCommonPolicy"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 304 "EnableAssigningSingleOnSlSrPress"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 305 "DisableAssigningSingleOnSlSrPress"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 306 "GetLastActiveNpad"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 307 "GetNpadSystemExtStyle"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::hid::IHidSystemServer" 308 "ApplyNpadSystemCommonPolicyFull"
  :args ((pid pid))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 309 "GetNpadFullKeyGripColor"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 310 "GetMaskedSupportedNpadStyleSet"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 311 "SetNpadPlayerLedBlinkingDevice"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 312 "SetSupportedNpadStyleSetAll"
  :args ((pid pid))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 313 "GetNpadCaptureButtonAssignment"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 314 "GetAppletFooterUiType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 315 "GetAppletDetailedUiType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 316 "GetNpadInterfaceType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 317 "GetNpadLeftRightInterfaceType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 318 "HasBattery"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 319 "HasLeftRightBattery"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 321 "GetUniquePadsFromNpad"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 322 "SetNpadSystemExtStateEnabled"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "GetIrSensorState 1.0.0-9.2.0; SetNpadSystemExtStateEnabled 10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 323 "GetLastActiveUniquePad"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "GetXcdHandleForNpadWithIrSensor 1.0.0-9.2.0; GetLastActiveUniquePad 10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 324 "GetUniquePadButtonSet"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 325 "GetUniquePadColor"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "10.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::hid::IHidSystemServer" 326 "GetUniquePadAppletDetailedUiType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 327 "GetAbstractedPadIdDataFromNpad"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 328 "AttachAbstractedPadToNpad"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 329 "DetachAbstractedPadAll"
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 330 "CheckAbstractedPadConnection"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 332 "ConvertAppletDetailedUiTypeFromPlayReportType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 333 "SetNpadUserSpgApplet"
  :args ((pid pid))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 334 "AcquireUniquePadButtonStateChangedEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 500 "SetAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 501 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 502 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 503 "EnableAppletToGetInput"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 504 "SetAruidValidForVibration"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 505 "EnableAppletToGetSixAxisSensor"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 506 "EnableAppletToGetPadInput"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 507 "EnableAppletToGetTouchScreen"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 510 "SetVibrationMasterVolume"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 511 "GetVibrationMasterVolume"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 512 "BeginPermitVibrationSession"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 513 "EndPermitVibrationSession"
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 514 "SendVibrationNotificationPattern"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 520 "EnableHandheldHids"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 521 "DisableHandheldHids"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 522 "SetJoyConRailEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 523 "IsJoyConRailEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 524 "IsHandheldHidsEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 525 "IsJoyConAttachedOnAllRail"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 526 "IsInvertedControllerConnectedOnRail"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 540 "AcquirePlayReportControllerUsageUpdateEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 541 "GetPlayReportControllerUsages"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 542 "AcquirePlayReportRegisteredDeviceUpdateEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 543 "GetRegisteredDevicesOld"
  :unserved t :nosig t :firmware "GetRegisteredDevices 1.0.0-4.1.0; GetRegisteredDevicesOld 5.0.0-18.1.0")

(defipc-command "nn::hid::IHidSystemServer" 544 "AcquireConnectionTriggerTimeoutEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 545 "SendConnectionTrigger"
  :args ((in-raw (bytes #x6 2)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 546 "AcquireDeviceRegisteredEventForControllerSupport"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 547 "GetAllowedBluetoothLinksCount"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 548 "GetRegisteredDevices"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 549 "GetConnectableRegisteredDevices"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 550 "Cmd550"
  :outs ((out-raw (bytes #xC 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 551 "GetRegisteredDevicesForControllerSupport"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 700 "ActivateUniquePad"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 702 "AcquireUniquePadConnectionEventHandle"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 703 "GetUniquePadIds"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 704 "Cmd704"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 705 "Cmd705"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 707 "Cmd707"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 711 "AcquireUniquePadConnectionOnHandheldForNsEventHandle"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "20.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::hid::IHidSystemServer" 712 "GetUniquePadColor12"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x34 4)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 721 "Cmd721"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 722 "Cmd722"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 723 "Cmd723"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 724 "Cmd724"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 725 "Cmd725"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 726 "Cmd726"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 727 "Cmd727"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 728 "Cmd728"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 729 "Cmd729"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 730 "Cmd730"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 731 "Cmd731"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 732 "Cmd732"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 733 "Cmd733"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 734 "Cmd734"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 735 "Cmd735"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 736 "Cmd736"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 737 "Cmd737"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 738 "Cmd738"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 739 "Cmd739"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 740 "Cmd740"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 741 "Cmd741"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 742 "Cmd742"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 743 "Cmd743"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 744 "Cmd744"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 745 "Cmd745"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 746 "Cmd746"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 751 "AcquireJoyDetachOnBluetoothOffEventHandle"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 800 "ListSixAxisSensorHandles"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 801 "IsSixAxisSensorUserCalibrationSupported"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 802 "ResetSixAxisSensorCalibrationValues"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 803 "StartSixAxisSensorUserCalibration"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 804 "CancelSixAxisSensorUserCalibration"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 805 "GetUniquePadBluetoothAddress"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x6 2)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 806 "DisconnectUniquePad"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 807 "GetUniquePadType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 808 "GetUniquePadInterface"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 809 "GetUniquePadSerialNumber"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 810 "GetUniquePadControllerNumber"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 811 "GetSixAxisSensorUserCalibrationStage"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 812 "GetConsoleUniqueSixAxisSensorHandle"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 813 "GetDeviceType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 821 "StartAnalogStickManualCalibration"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 822 "RetryCurrentAnalogStickManualCalibrationStage"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 823 "CancelAnalogStickManualCalibration"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 824 "ResetAnalogStickManualCalibration"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 825 "GetAnalogStickState"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 826 "GetAnalogStickManualCalibrationStage"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 827 "IsAnalogStickButtonPressed"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 828 "IsAnalogStickInReleasePosition"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 829 "IsAnalogStickInCircumference"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 830 "SetNotificationLedPattern"
  :args ((in-raw (bytes #x50 8)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 831 "SetNotificationLedPatternWithTimeout"
  :args ((in-raw (bytes #x58 8)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 832 "PrepareHidsForNotificationWake"
  :buffers ((buf0 #x9))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 850 "IsUsbFullKeyControllerEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 851 "EnableUsbFullKeyController"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 852 "IsUsbConnected"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 870 "IsHandheldButtonPressedOnConsoleMode"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "5.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 900 "ActivateInputDetector"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::hid::IHidSystemServer" 901 "NotifyInputDetector"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::hid::IHidSystemServer" 1000 "InitializeFirmwareUpdate"
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1001 "GetFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1002 "GetAvailableFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1003 "IsFirmwareUpdateAvailable"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1004 "CheckFirmwareUpdateRequired"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1005 "StartFirmwareUpdate"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1006 "AbortFirmwareUpdate"
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1007 "GetFirmwareUpdateState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1008 "ActivateAudioControl"
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1009 "AcquireAudioControlEventHandle"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1010 "GetAudioControlStates"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1011 "DeactivateAudioControl"
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1012 "GetFirmwareVersionStringForUserSupportPage"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1D 1)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1050 "IsSixAxisSensorAccurateUserCalibrationSupported"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :unsorted t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1051 "StartSixAxisSensorAccurateUserCalibration"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1052 "CancelSixAxisSensorAccurateUserCalibration"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1053 "GetSixAxisSensorAccurateUserCalibrationState"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1100 "GetHidbusSystemServiceObject"
  :out-objects ((out-obj0 "nn::hidbus::IHidbusSystemServer"))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1120 "SetFirmwareHotfixUpdateSkipEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1130 "InitializeUsbFirmwareUpdate"
  :unserved t :nosig t :firmware "6.0.0-15.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1131 "FinalizeUsbFirmwareUpdate"
  :args ((pid pid))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1132 "CheckUsbFirmwareUpdateRequired"
  :args ((pid pid))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1133 "StartUsbFirmwareUpdate"
  :args ((pid pid))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1134 "GetUsbFirmwareUpdateState"
  :args ((pid pid))
  :outs ((out-raw (bytes #xC 4)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1135 "InitializeUsbFirmwareUpdateWithoutMemory"
  :args ((pid pid))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1150 "SetTouchScreenMagnification"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1151 "GetTouchScreenFirmwareVersion"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1152 "SetTouchScreenDefaultConfiguration"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1153 "GetTouchScreenDefaultConfiguration"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1154 "IsFirmwareAvailableForNotification"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :unsorted t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1155 "SetForceHandheldStyleVibration"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1156 "SendConnectionTriggerWithoutTimeoutEvent"
  :args ((in-raw (bytes #x6 2)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1157 "CancelConnectionTrigger"
  :args ((in-raw (bytes #x6 2)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1158 "SetConnectionLimitForSplay"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "20.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1159 "ClearConnectionLimitForSplay"
  :unserved t :firmware "20.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1200 "IsButtonConfigSupported"
  :unserved t :nosig t :firmware "10.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1201 "IsButtonConfigEmbeddedSupported"
  :unserved t :nosig t :firmware "DeleteButtonConfig 10.0.0-10.2.0; IsButtonConfigEmbeddedSupported 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1202 "DeleteButtonConfig"
  :unserved t :nosig t :firmware "SetButtonConfigEnabled 10.0.0-10.2.0; DeleteButtonConfig 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1203 "DeleteButtonConfigEmbedded"
  :unserved t :nosig t :firmware "IsButtonConfigEnabled 10.0.0-10.2.0; DeleteButtonConfigEmbedded 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1204 "SetButtonConfigEnabled"
  :unserved t :nosig t :firmware "SetButtonConfigEmbedded 10.0.0-10.2.0; SetButtonConfigEnabled 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1205 "SetButtonConfigEmbeddedEnabled"
  :unserved t :nosig t :firmware "SetButtonConfigFull 10.0.0-10.2.0; SetButtonConfigEmbeddedEnabled 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1206 "IsButtonConfigEnabled"
  :unserved t :nosig t :firmware "SetButtonConfigLeft 10.0.0-10.2.0; IsButtonConfigEnabled 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1207 "IsButtonConfigEmbeddedEnabled"
  :unserved t :nosig t :firmware "SetButtonConfigRight 10.0.0-10.2.0; IsButtonConfigEmbeddedEnabled 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1208 "SetButtonConfigEmbedded"
  :unserved t :nosig t :firmware "GetButtonConfigEmbedded 10.0.0-10.2.0; SetButtonConfigEmbedded 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1209 "SetButtonConfigFull"
  :unserved t :nosig t :firmware "GetButtonConfigFull 10.0.0-10.2.0; SetButtonConfigFull 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1210 "GetButtonConfigLeft"
  :unserved t :nosig t :firmware "10.0.0-10.2.0")

(defipc-command "nn::hid::IHidSystemServer" 1211 "SetButtonConfigRight"
  :unserved t :nosig t :firmware "GetButtonConfigRight 10.0.0-10.2.0; SetButtonConfigRight 11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1212 "GetButtonConfigEmbedded"
  :unserved t :nosig t :firmware "11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1213 "GetButtonConfigFull"
  :unserved t :nosig t :firmware "11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1214 "GetButtonConfigLeft_1214"
  :unserved t :nosig t :firmware "11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1215 "GetButtonConfigRight"
  :unserved t :nosig t :firmware "11.0.0-17.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1250 "IsCustomButtonConfigSupported"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1251 "IsDefaultButtonConfigEmbedded"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1252 "IsDefaultButtonConfigFull"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1253 "IsDefaultButtonConfigLeft"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1254 "IsDefaultButtonConfigRight"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1255 "IsButtonConfigStorageEmbeddedEmpty"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1256 "IsButtonConfigStorageFullEmpty"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1257 "IsButtonConfigStorageLeftEmpty"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1258 "IsButtonConfigStorageRightEmpty"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1259 "GetButtonConfigStorageEmbeddedDeprecated"
  :unserved t :nosig t :firmware "GetButtonConfigStorageEmbeddedDeprecated 10.0.0-10.2.0; GetButtonConfigStorageEmbeddedDeprecated 11.0.0-12.1.0")

(defipc-command "nn::hid::IHidSystemServer" 1260 "GetButtonConfigStorageFullDeprecated"
  :unserved t :nosig t :firmware "GetButtonConfigStorageFullDeprecated 10.0.0-10.2.0; GetButtonConfigStorageFullDeprecated 11.0.0-12.1.0")

(defipc-command "nn::hid::IHidSystemServer" 1261 "GetButtonConfigStorageLeftDeprecated"
  :unserved t :nosig t :firmware "GetButtonConfigStorageLeftDeprecated 10.0.0-10.2.0; GetButtonConfigStorageLeftDeprecated 11.0.0-12.1.0")

(defipc-command "nn::hid::IHidSystemServer" 1262 "GetButtonConfigStorageRightDeprecated"
  :unserved t :nosig t :firmware "GetButtonConfigStorageRightDeprecated 10.0.0-10.2.0; GetButtonConfigStorageRightDeprecated 11.0.0-12.1.0")

(defipc-command "nn::hid::IHidSystemServer" 1263 "SetButtonConfigStorageEmbeddedDeprecated"
  :unserved t :nosig t :firmware "SetButtonConfigStorageEmbeddedDeprecated 10.0.0-10.2.0; SetButtonConfigStorageEmbeddedDeprecated 11.0.0-12.1.0")

(defipc-command "nn::hid::IHidSystemServer" 1264 "SetButtonConfigStorageFullDeprecated"
  :unserved t :nosig t :firmware "SetButtonConfigStorageFullDeprecated 10.0.0-10.2.0; SetButtonConfigStorageFullDeprecated 11.0.0-12.1.0")

(defipc-command "nn::hid::IHidSystemServer" 1265 "SetButtonConfigStorageLeftDeprecated"
  :unserved t :nosig t :firmware "SetButtonConfigStorageLeftDeprecated 10.0.0-10.2.0; SetButtonConfigStorageLeftDeprecated 11.0.0-12.1.0")

(defipc-command "nn::hid::IHidSystemServer" 1266 "SetButtonConfigStorageRightDeprecated"
  :unserved t :nosig t :firmware "SetButtonConfigStorageRightDeprecated 10.0.0-10.2.0; SetButtonConfigStorageRightDeprecated 11.0.0-12.1.0")

(defipc-command "nn::hid::IHidSystemServer" 1267 "DeleteButtonConfigStorageEmbedded"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1268 "DeleteButtonConfigStorageFull"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1269 "DeleteButtonConfigStorageLeft"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1270 "DeleteButtonConfigStorageRight"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1271 "IsUsingCustomButtonConfig"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1272 "IsAnyCustomButtonConfigEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1273 "SetAllCustomButtonConfigEnabled"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1274 "SetDefaultButtonConfig"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1275 "SetAllDefaultButtonConfig"
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1276 "SetHidButtonConfigEmbedded"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1277 "SetHidButtonConfigFull"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1278 "SetHidButtonConfigLeft"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1279 "SetHidButtonConfigRight"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1280 "GetHidButtonConfigEmbedded"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1281 "GetHidButtonConfigFull"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1282 "GetHidButtonConfigLeft"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1283 "GetHidButtonConfigRight"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1284 "GetButtonConfigStorageEmbedded"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16) (buf1 #x1A))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1285 "GetButtonConfigStorageFull"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16) (buf1 #x1A))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1286 "GetButtonConfigStorageLeft"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16) (buf1 #x1A))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1287 "GetButtonConfigStorageRight"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16) (buf1 #x1A))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1288 "SetButtonConfigStorageEmbedded"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x15) (buf1 #x19))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1289 "SetButtonConfigStorageFull"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x15) (buf1 #x19))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1290 "SetButtonConfigStorageLeft"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x15) (buf1 #x19))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1291 "SetButtonConfigStorageRight"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x15) (buf1 #x19))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1292 "Cmd1292"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1293 "Cmd1293"
  :unserved t :nosig t :firmware "0.0.0+ ounceOnly")

(defipc-command "nn::hid::IHidSystemServer" 1294 "Cmd1294"
  :unserved t :nosig t :firmware "0.0.0+ ounceOnly")

(defipc-command "nn::hid::IHidSystemServer" 1295 "Cmd1295"
  :unserved t :nosig t :firmware "0.0.0+ ounceOnly")

(defipc-command "nn::hid::IHidSystemServer" 1296 "Cmd1296"
  :unserved t :nosig t :firmware "0.0.0+ ounceOnly")

(defipc-command "nn::hid::IHidSystemServer" 1297 "Cmd1297"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1298 "Cmd1298"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1299 "Cmd1299"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16) (buf1 #x1A))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1300 "Cmd1300"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x15) (buf1 #x19))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1301 "Cmd1301"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1302 "Cmd1302"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1303 "Cmd1303"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1304 "Cmd1304"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1305 "Cmd1305"
  :args ((in-raw (bytes #xC 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1306 "Cmd1306"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1307 "Cmd1307"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1308 "SetButtonConfigVisible"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1309 "IsButtonConfigVisible"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1310 "Cmd1310"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1320 "WakeTouchScreenUp"
  :unserved t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1321 "PutTouchScreenToSleep"
  :unserved t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1322 "AcquireTouchScreenAsyncWakeCompletedEvent"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1323 "StartTouchScreenAutoTuneForSystemSettings"
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1324 "AcquireTouchScreenAutoTuneCompletedEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1325 "IsTouchScreenAutoTuneRequiredForRepairProviderReplacement"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1326 "SetTouchScreenOffset"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1350 "Cmd1350"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1351 "Cmd1351"
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1352 "Cmd1352"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1360 "Cmd1360"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1361 "Cmd1361"
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1362 "Cmd1362"
  :buffers ((buf0 #x16))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1380 "Cmd1380"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1381 "Cmd1381"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1382 "Cmd1382"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1383 "Cmd1383"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1384 "Cmd1384"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1385 "Cmd1385"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1386 "Cmd1386"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1387 "Cmd1387"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1388 "Cmd1388"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1400 "Cmd1400"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1401 "Cmd1401"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1420 "GetAppletResourceProperty"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #xC 4)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1445 "Cmd1445"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1446 "Cmd1446"
  :args ((pid pid))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1447 "Cmd1447"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1448 "Cmd1448"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1449 "Cmd1449"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1455 "Cmd1455"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1456 "Cmd1456"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1457 "Cmd1457"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1458 "Cmd1458"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1459 "Cmd1459"
  :args ((pid pid))
  :buffers ((buf0 #x9))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1460 "Cmd1460"
  :args ((pid pid))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1461 "Cmd1461"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1470 "Cmd1470"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1471 "Cmd1471"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1472 "Cmd1472"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1473 "Cmd1473"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1474 "Cmd1474"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 1480 "Cmd1480"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::hid::IHidSystemServer" 12010 "SetButtonConfigLeft"
  :unserved t :nosig t :firmware "11.0.0-17.0.1")

(defipc-command "nn::hid::IHidTemporaryServer" 0 "GetConsoleSixAxisSensorCalibrationValues"
  :unserved t :nosig t :firmware "0.0.0+")
