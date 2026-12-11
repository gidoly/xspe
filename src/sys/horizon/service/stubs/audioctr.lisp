;;;; audioctr.lisp - the IPC declarations of audioctrl's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::audioctrl::detail::IAudioController" :fallback "stub_ok")

(defipc-command "nn::audioctrl::detail::IAudioController" 0 "GetTargetVolume"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 1 "SetTargetVolume"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 2 "GetTargetVolumeMin"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 3 "GetTargetVolumeMax"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 4 "IsTargetMute"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 5 "SetTargetMute"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 7 "SetDefaultTarget"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 8 "GetDefaultTarget"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 9 "GetAudioOutputMode"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 10 "SetAudioOutputMode"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 11 "SetForceMutePolicy"
  :unserved t :nosig t :firmware "1.0.0-13.2.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 12 "GetForceMutePolicy"
  :unserved t :nosig t :firmware "1.0.0-13.2.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 13 "GetOutputModeSetting"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 14 "SetOutputModeSetting"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 15 "SetOutputTarget"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 16 "SetInputTargetForceEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 17 "SetHeadphoneOutputLevelMode"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 18 "GetHeadphoneOutputLevelMode"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 19 "SetForceMonauralOutputModeEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "AcquireAudioVolumeUpdateEventForPlayReport 3.0.0-13.2.1; SetForceMonauralOutputModeEnabled 17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 20 "IsForceMonauralOutputModeEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "AcquireAudioOutputDeviceUpdateEventForPlayReport 3.0.0-13.2.1; IsForceMonauralOutputModeEnabled 17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 21 "GetAudioOutputTargetForPlayReport"
  :unserved t :nosig t :firmware "3.0.0-13.2.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 26 "UpdateHeadphoneSettings"
  :unserved t :nosig t :firmware "4.0.0-14.1.2")

(defipc-command "nn::audioctrl::detail::IAudioController" 27 "SetVolumeMappingTableForDev"
  :unserved t :nosig t :firmware "7.0.0-16.1.0")

(defipc-command "nn::audioctrl::detail::IAudioController" 28 "GetAudioOutputChannelCountForPlayReport"
  :unserved t :nosig t :firmware "10.0.0-13.2.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 29 "BindAudioOutputChannelCountUpdateEventForPlayReport"
  :unserved t :nosig t :firmware "10.0.0-13.2.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 35 "SetHearingProtectionSafeguardTimerRemainingTimeForDebug"
  :unserved t :nosig t :firmware "14.0.0-14.1.2")

(defipc-command "nn::audioctrl::detail::IAudioController" 36 "GetHearingProtectionSafeguardTimerRemainingTimeForDebug"
  :unserved t :nosig t :firmware "14.0.0-14.1.2")

(defipc-command "nn::audioctrl::detail::IAudioController" 37 "SetHearingProtectionSafeguardEnabled"
  :unserved t :nosig t :firmware "14.0.0-14.1.2")

(defipc-command "nn::audioctrl::detail::IAudioController" 38 "IsHearingProtectionSafeguardEnabled"
  :unserved t :nosig t :firmware "14.0.0-14.1.2")

(defipc-command "nn::audioctrl::detail::IAudioController" 39 "IsHearingProtectionSafeguardMonitoringOutputForDebug"
  :unserved t :nosig t :firmware "14.0.0-14.1.2")

(defipc-command "nn::audioctrl::detail::IAudioController" 41 "SetVolumeButtonLongPressTime"
  :unserved t :nosig t :firmware "15.0.0-19.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 10000 "NotifyAudioOutputTargetForPlayReport"
  :unserved t :nosig t :firmware "13.0.0-19.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 10001 "NotifyAudioOutputChannelCountForPlayReport"
  :unserved t :nosig t :firmware "13.0.0-19.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 10002 "NotifyUnsupportedUsbOutputDeviceAttachedForPlayReport"
  :unserved t :nosig t :firmware "13.0.0-19.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 10102 "BindAudioOutputTargetUpdateEventForPlayReport"
  :unserved t :nosig t :firmware "14.0.0-19.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 10103 "GetAudioOutputTargetForPlayReport_10103"
  :unserved t :nosig t :firmware "14.0.0-19.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 10104 "GetAudioOutputChannelCountForPlayReport_10104"
  :unserved t :nosig t :firmware "14.0.0-19.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 10105 "BindAudioOutputChannelCountUpdateEventForPlayReport_10105"
  :unserved t :nosig t :firmware "14.0.0-19.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 10106 "GetDefaultAudioOutputTargetForPlayReport"
  :unserved t :nosig t :firmware "14.0.0-19.0.1")

(defipc-command "nn::audioctrl::detail::IAudioController" 50000 "SetAnalogInputBoostGainForPrototyping"
  :unserved t :nosig t :firmware "15.0.0-18.1.0")

(defipc-command "nn::audioctrl::detail::IAudioController" 50001 "OverrideDefaultTargetForDebug"
  :unserved t :nosig t :firmware "19.0.0-19.0.1")
