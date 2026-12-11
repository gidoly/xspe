;;;; audio.lisp - the IPC declarations of audio's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::audio::IUserClientSession" :fallback "stub_ok") ; ounceOnly
(defipc-interface "nn::audio::detail::IAudioDebugManager" :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IAudioInManagerForApplet" :services ("audin:a") :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IAudioOutManagerForApplet" :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IAudioOutManagerForDebugger" :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IAudioRendererManagerForApplet" :services ("audren:a") :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IAudioSnoopManager" :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IAudioSystemManagerForApplet" :services ("aud:a") :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IAudioSystemManagerForDebugger" :services ("aud:d") :fallback "stub_ok")
(defipc-interface "nn::audio::detail::ICodecController" :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IFinalOutputRecorder" :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IFinalOutputRecorderManager" :services ("audrec:u") :fallback "stub_ok")
(defipc-interface "nn::audio::detail::IFinalOutputRecorderManagerForApplet" :services ("audrec:a") :fallback "stub_ok")
(defipc-interface "nn::audio::detail::ISpatialDownmixOutputModeManager" :fallback "stub_ok")
(defipc-interface "nn::audio::devmgr::IUserSession" :fallback "stub_ok")
(defipc-interface "nn::audio::devmgr::IUserSessionManager" :services ("auddmg:u") :fallback "stub_ok") ; ounceOnly
(defipc-interface "nn::audio::sysmix::IExternalStreamSession" :fallback "stub_ok")
(defipc-interface "nn::audio::sysmix::IUserSession" :fallback "stub_ok")
(defipc-interface "nn::audio::sysmix::IUserSessionManager" :services ("audsmx:u") :fallback "stub_ok") ; ounceOnly

(defipc-command "nn::audio::IUserClientSession" 0 "Cmd0"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::IUserClientSession" 1 "Cmd1"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::IUserClientSession" 2 "Cmd2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::IUserClientSession" 3 "Cmd3"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioDebugManager" 0 "ProfilerStart"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioDebugManager" 1 "ProfilerStop"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioDebugManager" 2 "CpuProfilerStart"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioDebugManager" 3 "CpuProfilerStop"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioIn" 0 "GetAudioInState"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 1 "Start_2"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 2 "Stop_2"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 3 "AppendAudioInBuffer"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 4 "RegisterBufferEvent_2"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 5 "GetReleasedAudioInBuffers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 6 "ContainsAudioInBuffer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 7 "AppendUacInBuffer"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :handles ((handle0 copy))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 8 "AppendAudioInBufferAuto"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 9 "GetReleasedAudioInBuffersAuto"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 10 "AppendUacInBufferAuto"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  :handles ((handle0 copy))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 11 "GetAudioInBufferCount"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 12 "SetDeviceGain"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 13 "GetDeviceGain"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioIn" 14 "FlushAudioInBuffers"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioInManagerForApplet" 0 "RequestSuspend"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioInManagerForApplet" 1 "RequestResume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioInManagerForApplet" 2 "GetProcessMasterVolume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioInManagerForApplet" 3 "SetProcessMasterVolume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioOutManagerForApplet" 0 "RequestSuspend"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioOutManagerForApplet" 1 "RequestResume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioOutManagerForApplet" 2 "GetProcessMasterVolume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioOutManagerForApplet" 3 "SetProcessMasterVolume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioOutManagerForApplet" 4 "GetProcessRecordVolume"
  :unserved t :nosig t :firmware "4.0.0+")

(defipc-command "nn::audio::detail::IAudioOutManagerForApplet" 5 "SetProcessRecordVolume"
  :unserved t :nosig t :firmware "4.0.0+")

(defipc-command "nn::audio::detail::IAudioOutManagerForDebugger" 0 "RequestSuspend"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioOutManagerForDebugger" 1 "RequestResume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioRendererManagerForApplet" 0 "RequestSuspend"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioRendererManagerForApplet" 1 "RequestResume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioRendererManagerForApplet" 2 "GetProcessMasterVolume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioRendererManagerForApplet" 3 "SetProcessMasterVolume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioRendererManagerForApplet" 4 "RegisterAppletResourceUserId"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioRendererManagerForApplet" 5 "UnregisterAppletResourceUserId"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IAudioRendererManagerForApplet" 6 "GetProcessRecordVolume"
  :unserved t :nosig t :firmware "4.0.0+")

(defipc-command "nn::audio::detail::IAudioRendererManagerForApplet" 7 "SetProcessRecordVolume"
  :unserved t :nosig t :firmware "4.0.0+")

(defipc-command "nn::audio::detail::IAudioSnoopManager" 0 "GetDspStatistics"
  :buffers ((buf0 #x16))
  :unserved t :firmware "EnableDspUsageMeasurement 6.0.0-16.1.0; GetDspStatistics 17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSnoopManager" 1 "GetAppletStateSummaries"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "DisableDspUsageMeasurement 6.0.0-16.1.0; GetAppletStateSummaries 20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSnoopManager" 2 "SetDspStatisticsParameter"
  :buffers ((buf0 #x15))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSnoopManager" 3 "GetDspStatisticsParameter"
  :buffers ((buf0 #x16))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSnoopManager" 6 "GetDspUsage"
  :unserved t :nosig t :firmware "6.0.0-16.1.0")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 0 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 1 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 2 "RequestSuspendAudio"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 3 "RequestResumeAudio"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 4 "GetAudioOutputProcessMasterVolume"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 5 "SetAudioOutputProcessMasterVolume"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 6 "GetAudioInputProcessMasterVolume"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 7 "SetAudioInputProcessMasterVolume"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 8 "GetAudioOutputProcessRecordVolume"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 9 "SetAudioOutputProcessRecordVolume"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 10 "GetAppletStateSummaries"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForDebugger" 0 "RequestSuspendAudioForDebug"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IAudioSystemManagerForDebugger" 1 "RequestResumeAudioForDebug"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::ICodecController" 0 "Initialize"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 1 "Finalize"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 2 "Sleep"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 3 "Wake"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 4 "SetVolume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 5 "GetVolumeMax"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 6 "GetVolumeMin"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 7 "SetActiveTarget"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 8 "GetActiveTarget"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 9 "BindHeadphoneMicJackInterrupt"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 10 "IsHeadphoneMicJackInserted"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 11 "ClearHeadphoneMicJackInterrupt"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ICodecController" 12 "IsRequested"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 0 "GetFinalOutputRecorderState"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 1 "Start_3"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 2 "Stop_3"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 3 "AppendFinalOutputRecorderBuffer"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 4 "RegisterBufferEvent_3"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 5 "GetReleasedFinalOutputRecorderBuffers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 6 "ContainsFinalOutputRecorderBuffer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 7 "GetFinalOutputRecorderBufferEndTime"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 8 "AppendFinalOutputRecorderBufferAuto"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 9 "GetReleasedFinalOutputRecorderBuffersAuto"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 10 "FlushFinalOutputRecorderBuffers"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 11 "AttachWorkBuffer"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorderManager" 0 "OpenFinalOutputRecorder"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::audio::detail::IFinalOutputRecorder"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::audio::detail::IFinalOutputRecorderManagerForApplet" 0 "RequestSuspend"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::IFinalOutputRecorderManagerForApplet" 1 "RequestResume"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::detail::ISpatialDownmixOutputModeManager" 0 "Cmd0"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 0 "Cmd0"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 100 "Cmd100"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 200 "Cmd200"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 300 "Cmd300"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 401 "Cmd401"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 500 "Cmd500"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 600 "Cmd600"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 700 "Cmd700"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 800 "Cmd800"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 900 "Cmd900"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 1000 "Cmd1000"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 1500 "Cmd1500"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 1550 "Cmd1550"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 1600 "Cmd1600"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 2000 "Cmd2000"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 2100 "Cmd2100"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 2200 "Cmd2200"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSession" 2301 "Cmd2301"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::devmgr::IUserSessionManager" 0 "Cmd0"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 0 "Cmd0"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 1 "Cmd1"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 2 "Cmd2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 3 "Cmd3"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 4 "Cmd4"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 5 "Cmd5"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 6 "Cmd6"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 7 "Cmd7"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 8 "Cmd8"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 9 "Cmd9"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 10 "Cmd10"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 11 "Cmd11"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IExternalStreamSession" 12 "Cmd12"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IUserSession" 1 "Cmd1"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IUserSession" 2 "Cmd2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IUserSession" 3 "Cmd3"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::audio::sysmix::IUserSessionManager" 0 "Cmd0"
  :unserved t :nosig t :firmware "0.0.0+")
