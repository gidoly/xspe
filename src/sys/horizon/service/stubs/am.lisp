;;;; am.lisp - the IPC declarations of am's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::am::service::IApmManager" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApmSession" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletAccessor" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletAlternativeFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletCommonFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationAccessor" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationCreator" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationObserver" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationProxyServiceForNxCompat" :fallback "stub_ok") ; ounceOnly
(defipc-interface "nn::am::service::ICradleFirmwareUpdater" :fallback "stub_ok")
(defipc-interface "nn::am::service::IGlobalStateController" :fallback "stub_ok")
(defipc-interface "nn::am::service::IGpuErrorHandler" :fallback "stub_ok")
(defipc-interface "nn::am::service::IHomeMenuFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::ILibraryAppletProxy" :fallback "stub_ok")
(defipc-interface "nn::am::service::ILibraryAppletSelfAccessor" :fallback "stub_ok")
(defipc-interface "nn::am::service::IMovieWriter" :fallback "stub_ok")
(defipc-interface "nn::am::service::INotificationReceiver" :fallback "stub_ok")
(defipc-interface "nn::am::service::INotificationSender" :fallback "stub_ok")
(defipc-interface "nn::am::service::INxCompatApplicationFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::IOverlayAppletProxy" :fallback "stub_ok")
(defipc-interface "nn::am::service::IOverlayFunctions" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISenderService" :fallback "stub_ok")
(defipc-interface "nn::am::service::IStorageChannel" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemAppletControllerForDebug" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemAppletProxy" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemProcessCommonFunctions" :fallback "stub_ok")

(defipc-command "nn::am::service::IApplicationFunctions" 29 "GetCacheStorageMax"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 30 "BeginBlockingHomeButtonShortAndLongPressed"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 31 "EndBlockingHomeButtonShortAndLongPressed"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 36 "GetLimitedApplicationLicense"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 65 "IsGamePlayRecordingSupported"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 70 "RequestToShutdown"
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 71 "RequestToReboot"
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 80 "ExitAndRequestToShowThanksMessage"
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 102 "SetApplicationCopyrightVisibility"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 131 "SetDelayTimeToAbortOnGpuError"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 200 "GetLastApplicationExitReason"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationProxyServiceForNxCompat" 0 "OpenApplicationProxy"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::am::service::IApplicationProxyServiceForNxCompat" 2000 "OpenCompatApplicationFunctions"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::am::service::ICommonStateGetter" 3 "AllowToEnterSleep"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 4 "DisallowToEnterSleep"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 7 "GetCradleStatus"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 14 "GetWakeupCount"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 20 "PushToGeneralChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 90 "SetPerformanceConfigurationChangedNotification"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 100 "SetHandlingHomeButtonShortPressedEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "9.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 110 "OpenMyGpuErrorHandler"
  :out-objects ((out-obj0 "nn::am::service::IGpuErrorHandler"))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 200 "GetOperationModeSystemInfo"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 502 "IsSleepEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 503 "IsDisablingSleepSuppressed"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 0 "NotifyMessageToHomeMenuForDebug"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 1 "OpenMainApplication"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::am::service::IDebugFunctions" 10 "PerformSystemButtonPressing"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 20 "InvalidateTransitionLayer"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 30 "RequestLaunchApplicationWithUserAndArgumentForDebug"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 31 "RequestLaunchApplicationByApplicationLaunchInfoForDebug"
  :args ((in-raw (bytes #x88 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 40 "GetAppletResourceUsageInfo"
  :outs ((out-raw (bytes #x20 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 50 "AddSystemProgramIdAndAppletIdForDebug"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 51 "AddOperationConfirmedLibraryAppletIdForDebug"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 52 "GetProgramIdFromAppletIdForDebug"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 53 "GetProgramIdFromAppletIdAndLibraryAppletModeForDebug"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 100 "SetCpuBoostModeForApplet"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 101 "CancelCpuBoostModeForApplet"
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 110 "PushToAppletBoundChannelForDebug"
  :args ((in-raw (bytes #x4 4)))
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 111 "TryPopFromAppletBoundChannelForDebug"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 120 "AlarmSettingNotificationEnableAppEventReserve"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 121 "AlarmSettingNotificationDisableAppEventReserve"
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 122 "AlarmSettingNotificationPushAppEventNotify"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 130 "FriendInvitationSetApplicationParameter"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 131 "FriendInvitationClearApplicationParameter"
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 132 "FriendInvitationPushApplicationParameter"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 140 "RestrictPowerOperationForSecureLaunchModeForDebug"
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 150 "Cmd150"
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 200 "CreateFloatingLibraryAppletAccepterForDebug"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::am::service::IAllSystemAppletProxiesService"))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 300 "TerminateAllRunningApplicationsForDebug"
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 400 "LaunchDebugAppletForDebug"
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 401 "TerminateDebugAppletForDebug"
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 402 "IsDebugAppletLaunchedForDebug"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 403 "Cmd403"
  :args ((in-raw (bytes #xC 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 410 "CreateGeneralStorageForDebug"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 411 "ReadGeneralStorageForDebug"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 412 "WriteGeneralStorageForDebug"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 430 "Cmd430"
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 431 "Cmd431"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 900 "GetGrcProcessLaunchedSystemEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 910 "Cmd910"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 2000 "Cmd2000"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::IDebugFunctions" 10000 "Cmd10000"
  :args ((in-raw (bytes #xC 4)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 0 "GetLastForegroundCaptureImage"
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 1 "UpdateLastForegroundCaptureImage"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 2 "GetLastApplicationCaptureImage"
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 3 "GetCallerAppletCaptureImage"
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 4 "UpdateCallerAppletCaptureImage"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 5 "GetLastForegroundCaptureImageEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 6 "GetLastApplicationCaptureImageEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 7 "GetCallerAppletCaptureImageEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 8 "TakeScreenShotOfOwnLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 9 "CopyBetweenCaptureBuffers"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 10 "AcquireLastApplicationCaptureBuffer"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 11 "ReleaseLastApplicationCaptureBuffer"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 12 "AcquireLastForegroundCaptureBuffer"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 13 "ReleaseLastForegroundCaptureBuffer"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 14 "AcquireCallerAppletCaptureBuffer"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 15 "ReleaseCallerAppletCaptureBuffer"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 16 "AcquireLastApplicationCaptureBufferEx"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 17 "AcquireLastForegroundCaptureBufferEx"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 18 "AcquireCallerAppletCaptureBufferEx"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 20 "ClearCaptureBuffer"
  :args ((in-raw (bytes #xC 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 21 "ClearAppletTransitionBuffer"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 22 "AcquireLastApplicationCaptureSharedBuffer"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 23 "ReleaseLastApplicationCaptureSharedBuffer"
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 24 "AcquireLastForegroundCaptureSharedBuffer"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 25 "ReleaseLastForegroundCaptureSharedBuffer"
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 26 "AcquireCallerAppletCaptureSharedBuffer"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 27 "ReleaseCallerAppletCaptureSharedBuffer"
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IDisplayController" 28 "TakeScreenShotOfOwnLayerEx"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGpuErrorHandler" 100 "GetManualGpuErrorInfoSize"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGpuErrorHandler" 101 "GetManualGpuErrorInfo"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGpuErrorHandler" 102 "GetManualGpuErrorDetectionSystemEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGpuErrorHandler" 103 "FinishManualGpuErrorHandling"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletAccessor" 110 "NeedsToExitProcess"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletAccessor" 160 "GetIndirectLayerConsumerHandle"
  :args ((pid pid))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletCreator" 1 "TerminateAllLibraryApplets"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletCreator" 2 "AreAnyLibraryAppletsLeft"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IProcessWindingController" 0 "GetLaunchReason"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IProcessWindingController" 11 "OpenCallingLibraryApplet"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletAccessor"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IProcessWindingController" 21 "PushContext"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IProcessWindingController" 22 "PopContext"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IProcessWindingController" 23 "CancelWindingReservation"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IProcessWindingController" 30 "WindAndDoReserved"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IProcessWindingController" 40 "ReserveToStartAndWaitAndUnwindThis"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IProcessWindingController" 41 "ReserveToStartAndWait"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 61 "SetMediaPlaybackState"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 65 "ReportUserIsActive"
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 66 "GetCurrentIlluminance"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 67 "IsIlluminanceAvailable"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 130 "SetRecordVolumeMuted"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "13.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 2100 "SetRecordingLayerEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::ISelfController" 2200 "SetSharingLayerEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::ISelfController" 2300 "SetCopyrightLayerEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::ISelfController" 2401 "SetStreamPlayMirroringAudioEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::ISystemProcessCommonFunctions" 0 "Cmd0"
  :unserved t :nosig t :firmware "Cmd0 0.0.0+; Cmd0 19.0.0+")

(defipc-command "nn::am::service::IWindowController" 2 "GetAppletResourceUserIdOfCallerApplet"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IWindowController" 20 "SetAppletWindowVisibility"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IWindowController" 21 "SetAppletGpuTimeSlice"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")
