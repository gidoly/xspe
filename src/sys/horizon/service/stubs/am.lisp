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

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 100 "OpenSystemAppletProxyOld"
  :args ((pid pid))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ISystemAppletProxy"))
  :unserved t :firmware "OpenSystemAppletProxyOld 0.0.0+; OpenSystemAppletProxy 1.0.0-19.0.1" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 110 "OpenSystemAppletProxy"
  :args ((pid pid))
  :buffers ((buf0 #x15))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ISystemAppletProxy"))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 200 "OpenLibraryAppletProxyOld"
  :args ((pid pid))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletProxy"))
  :unserved t :firmware "OpenLibraryAppletProxyOld 0.0.0+; OpenLibraryAppletProxy 1.0.0-2.3.0" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 201 "OpenLibraryAppletProxy"
  :args ((pid pid))
  :buffers ((buf0 #x15))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletProxy"))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 300 "OpenOverlayAppletProxy"
  :args ((pid pid))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::IOverlayAppletProxy"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 400 "CreateSelfLibraryAppletCreatorForDevelop"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 410 "GetSystemAppletControllerForDebug"
  :out-objects ((out-obj0 "nn::am::service::ISystemAppletControllerForDebug"))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 450 "GetSystemProcessCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::ISystemProcessCommonFunctions"))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 460 "Cmd460"
  :out-objects ((out-obj0 "nn::am::service::IAppletAlternativeFunctions"))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApmManager" 0 "OpenSession"
  :out-objects ((out-obj0 "nn::am::service::IApmSession"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApmManager" 1 "GetPerformanceMode"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApmManager" 6 "IsCpuOverclockEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApmSession" 0 "SetPerformanceConfiguration"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApmSession" 1 "GetPerformanceConfiguration"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApmSession" 2 "SetCpuOverclockEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletAccessor" 0 "GetAppletStateChangedEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletAccessor" 1 "IsCompleted"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletAccessor" 10 "Start"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletAccessor" 20 "RequestExit"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletAccessor" 25 "Terminate"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletAccessor" 30 "GetResult"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletAlternativeFunctions" 0 "Cmd0"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletAlternativeFunctions" 1 "Cmd1"
  :args ((in-raw (bytes #xC 4)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletAlternativeFunctions" 2 "Cmd2"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 0 "SetTerminateResult"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 10 "ReadThemeStorage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 11 "WriteThemeStorage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 20 "PushToAppletBoundChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 21 "TryPopFromAppletBoundChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 40 "GetDisplayLogicalResolution"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 42 "SetDisplayMagnification"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 50 "SetHomeButtonDoubleClickEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 51 "GetHomeButtonDoubleClickEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 52 "IsHomeButtonShortPressedBlocked"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 60 "IsVrModeCurtainRequired"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 61 "IsSleepRequiredByHighTemperature"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 62 "IsSleepRequiredByLowBattery"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 70 "SetCpuBoostRequestPriority"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 80 "SetHandlingCaptureButtonShortPressedMessageEnabledForApplet"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 81 "SetHandlingCaptureButtonLongPressedMessageEnabledForApplet"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 82 "SetBlockingCaptureButtonInEntireSystem"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 90 "OpenNamedChannelAsParent"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 91 "OpenNamedChannelAsChild"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 100 "SetApplicationCoreUsageMode"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 160 "GetNotificationReceiverService"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 161 "GetNotificationSenderService"
  :out-objects ((out-obj0 "nn::am::service::ISenderService"))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 300 "GetCurrentApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 310 "IsSystemAppletHomeMenu"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 311 "Cmd311"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 320 "SetGpuTimeSliceBoost"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 321 "SetGpuTimeSliceBoostDueToApplication"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 322 "Cmd322"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 330 "Cmd330"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 340 "Cmd340"
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 341 "Cmd341"
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 342 "Cmd342"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 350 "Cmd350"
  :outs ((out-raw (bytes #x2 2)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IAppletCommonFunctions" 360 "Cmd360"
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 0 "GetAppletStateChangedEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 1 "IsCompleted"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 10 "Start"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 20 "RequestExit"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 25 "Terminate"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 30 "GetResult"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 101 "RequestForApplicationToGetForeground"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 110 "TerminateAllLibraryApplets"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 111 "AreAnyLibraryAppletsLeft"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 112 "GetCurrentLibraryApplet"
  :out-objects ((out-obj0 "nn::am::service::IAppletAccessor"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 120 "GetApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 121 "PushLaunchParameter"
  :args ((in-raw (bytes #x4 4)))
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 122 "GetApplicationControlProperty"
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 123 "GetApplicationLaunchProperty"
  :buffers ((buf0 #x6))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 124 "GetApplicationLaunchRequestInfo"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 130 "SetUsers"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 131 "CheckRightsEnvironmentAvailable"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 132 "GetNsRightsEnvironmentHandle"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 140 "GetDesirableUids"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 150 "ReportApplicationExitTimeout"
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 160 "SetApplicationAttribute"
  :buffers ((buf0 #x15))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 170 "HasSaveDataAccessPermission"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 180 "PushToFriendInvitationStorageChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 190 "PushToNotificationStorageChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 200 "RequestApplicationSoftReset"
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 201 "RestartApplicationTimer"
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 300 "Cmd300"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 301 "Cmd301"
  :outs ((out-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationAccessor" 310 "Cmd310"
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationCreator" 0 "CreateApplication"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationCreator" 1 "PopLaunchRequestedApplication"
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationCreator" 10 "CreateSystemApplication"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationCreator" 100 "PopFloatingApplicationForDevelopment"
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 10 "CreateApplicationAndPushAndRequestToStart"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 11 "CreateApplicationAndPushAndRequestToStartForQuest"
  :args ((in-raw (bytes #x10 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 12 "CreateApplicationAndRequestToStart"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 13 "CreateApplicationAndRequestToStartForQuest"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 14 "CreateApplicationWithAttributeAndPushAndRequestToStartForQuest"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 15 "CreateApplicationWithAttributeAndRequestToStartForQuest"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 24 "GetLaunchStorageInfoForDebug"
  :outs ((out-raw (bytes #x2 2)))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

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

(defipc-command "nn::am::service::IApplicationFunctions" 72 "RequestToSleep"
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 80 "ExitAndRequestToShowThanksMessage"
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 102 "SetApplicationCopyrightVisibility"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 112 "Cmd112"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 113 "Cmd113"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 131 "SetDelayTimeToAbortOnGpuError"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 180 "GetLaunchRequiredVersion"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  :unserved t :unsorted t :firmware "10.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 181 "UpgradeLaunchRequiredVersion"
  :args ((pid pid) (in-raw (bytes #x48 8)))
  :unserved t :unsorted t :firmware "10.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 190 "SendServerMaintenanceOverlayNotification"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 200 "GetLastApplicationExitReason"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 220 "SetAudioOutputPolicy"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 300 "CreateMovieWriter"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::IMovieWriter"))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 310 "RequestExitApplicationAndTryPopMessage"
  :args ((in-raw (bytes #x18 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 500 "StartContinuousRecordingFlushForDebug"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationFunctions" 1001 "PrepareForJit"
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationObserver" 1 "Cmd1"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationObserver" 2 "Cmd2"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationObserver" 10 "Cmd10"
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationObserver" 20 "Cmd20"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationObserver" 30 "Cmd30"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IApplicationProxyServiceForNxCompat" 0 "OpenApplicationProxy"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::am::service::IApplicationProxyServiceForNxCompat" 2000 "OpenCompatApplicationFunctions"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::am::service::IAudioController" 5 "Cmd5"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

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

(defipc-command "nn::am::service::ICommonStateGetter" 15 "Cmd15"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 20 "PushToGeneralChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 40 "GetCradleFwVersion"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 64 "SetTvPowerStateMatchingMode"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 65 "GetApplicationIdByContentActionName"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 80 "PerformSystemButtonPressingIfInFocus"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 90 "SetPerformanceConfigurationChangedNotification"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 100 "SetHandlingHomeButtonShortPressedEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "9.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 110 "OpenMyGpuErrorHandler"
  :out-objects ((out-obj0 "nn::am::service::IGpuErrorHandler"))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 120 "GetAppletLaunchedHistory"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "13.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 200 "GetOperationModeSystemInfo"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 400 "ActivateMigrationService"
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 401 "DeactivateMigrationService"
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 500 "DisableSleepTillShutdown"
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 501 "SuppressDisablingSleepTemporarily"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 502 "IsSleepEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 503 "IsDisablingSleepSuppressed"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 600 "SetHidInputMagnificationForApplication"
  :args ((in-raw (bytes #xC 4)))
  :unserved t :firmware "OpenNamedChannelAsChild 17.0.0-18.1.0; SetHidInputMagnificationForApplication 20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 610 "Cmd610"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 611 "Cmd611"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "22.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 910 "GetLaunchRequiredTick"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 1003 "GetVrLaboGoggleViewport"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 1004 "GetPanelPhysicalSizeForSpecificTitle"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICommonStateGetter" 1005 "GetPanelResolutionForSpecificTitle"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 0 "StartUpdate"
  :unserved t :firmware "Start 0.0.0+; StartUpdate 0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 1 "FinishUpdate"
  :unserved t :firmware "Finish 0.0.0+; FinishUpdate 0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 2 "GetUpdateDeviceStatus"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "GetCradleDeviceInfo 0.0.0+; GetUpdateDeviceStatus 0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 3 "GetUpdateProgress"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "GetCradleDeviceInfoChangeEvent 0.0.0+; GetUpdateProgress 0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 4 "GetUpdateProgressInfo"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "GetUpdateDeviceStatusChangeEvent 0.0.0+; GetUpdateProgressInfo 0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 5 "GetUpdateProgress2"
  :unserved t :firmware "GetLastInternalResult 0.0.0+; GetUpdateProgress2 0.0.0+" :layout "ns1/23.0.1")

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

(defipc-command "nn::am::service::IGlobalStateController" 0 "RequestToEnterSleep"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 1 "EnterSleep"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 2 "StartSleepSequence"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 3 "StartShutdownSequence"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 4 "StartRebootSequence"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 9 "IsAutoPowerDownRequested"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 10 "LoadAndApplyIdlePolicySettings"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 11 "NotifyCecSettingsChanged"
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 12 "SetDefaultHomeButtonLongPressTime"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 13 "UpdateDefaultDisplayResolution"
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 14 "ShouldSleepOnBoot"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 15 "GetHdcpAuthenticationFailedEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IGlobalStateController" 30 "OpenCradleFirmwareUpdater"
  :out-objects ((out-obj0 "nn::am::service::ICradleFirmwareUpdater"))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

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

(defipc-command "nn::am::service::IHomeMenuFunctions" 10 "RequestToGetForeground"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 11 "LockForeground"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 12 "UnlockForeground"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 20 "PopFromGeneralChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 21 "GetPopFromGeneralChannelEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 30 "GetHomeButtonWriterLockAccessor"
  :out-objects ((out-obj0 "nn::am::service::ILockAccessor"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 31 "GetWriterLockAccessorEx"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::am::service::ILockAccessor"))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 40 "IsSleepEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 41 "IsRebootEnabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 50 "LaunchSystemApplet"
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 51 "LaunchStarter"
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 60 "Cmd60"
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 61 "Cmd61"
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 100 "PopRequestLaunchApplicationForDebug"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 110 "IsForceTerminateApplicationDisabledForDebug"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 200 "LaunchDevMenu"
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IHomeMenuFunctions" 1000 "SetLastApplicationExitReason"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletAccessor" 80 "RequestForLibraryAppletToGetForeground"
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletAccessor" 81 "GetCurrentChildLibraryApplet"
  :out-objects ((out-obj0 "nn::am::service::IAppletAccessor"))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletAccessor" 102 "PushExtraStorage"
  :objects ((obj0 "xspe::stub::IObject"))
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

(defipc-command "nn::am::service::ILibraryAppletProxy" 0 "GetCommonStateGetter"
  :out-objects ((out-obj0 "nn::am::service::ICommonStateGetter"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 1 "GetSelfController"
  :out-objects ((out-obj0 "nn::am::service::ISelfController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 2 "GetWindowController"
  :out-objects ((out-obj0 "nn::am::service::IWindowController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 3 "GetAudioController"
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 4 "GetDisplayController"
  :out-objects ((out-obj0 "nn::am::service::IDisplayController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 10 "GetProcessWindingController"
  :out-objects ((out-obj0 "nn::am::service::IProcessWindingController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 20 "OpenLibraryAppletSelfAccessor"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletSelfAccessor"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 21 "GetAppletCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::IAppletCommonFunctions"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 22 "GetHomeMenuFunctions"
  :out-objects ((out-obj0 "nn::am::service::IHomeMenuFunctions"))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 23 "GetGlobalStateController"
  :out-objects ((out-obj0 "nn::am::service::IGlobalStateController"))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletProxy" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 0 "PopInData"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 1 "PushOutData"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 2 "PopInteractiveInData"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 3 "PushInteractiveOutData"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 5 "GetPopInDataEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 6 "GetPopInteractiveInDataEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 10 "ExitProcessAndReturn"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 11 "GetLibraryAppletInfo"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 12 "GetMainAppletIdentityInfo"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 13 "CanUseApplicationCore"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 14 "GetCallerAppletIdentityInfo"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 15 "GetMainAppletApplicationControlProperty"
  :buffers ((buf0 #x16))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 16 "GetMainAppletStorageId"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 17 "GetCallerAppletIdentityInfoStack"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 18 "GetNextReturnDestinationAppletIdentityInfo"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 19 "GetDesirableKeyboardLayout"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 20 "PopExtraStorage"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 25 "GetPopExtraStorageEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 30 "UnpopInData"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 31 "UnpopExtraStorage"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 40 "GetIndirectLayerProducerHandle"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 50 "ReportVisibleError"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 51 "ReportVisibleErrorWithErrorContext"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 60 "GetMainAppletApplicationDesiredLanguage"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 70 "GetCurrentApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 80 "RequestExitToSelf"
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 90 "CreateApplicationAndPushAndRequestToLaunch"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 100 "CreateGameMovieTrimmer"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IGameMovieTrimmer"))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 101 "ReserveResourceForMovieOperation"
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 102 "UnreserveResourceForMovieOperation"
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 110 "GetMainAppletAvailableUsers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 120 "GetLaunchStorageInfoForDebug"
  :outs ((out-raw (bytes #x2 2)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 130 "GetGpuErrorDetectedSystemEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 140 "SetApplicationMemoryReservation"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 150 "ShouldSetGpuTimeSliceManually"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 160 "GetLibraryAppletInfoEx"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IMovieWriter" 0 "CreateAmInterface"
  :out-objects ((out-obj0 "nn::grcsrv::IMovieWriter"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::INotificationReceiver" 0 "AddSource"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::INotificationReceiver" 1 "RemoveSource"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::INotificationReceiver" 2 "GetEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::INotificationReceiver" 3 "Receive"
  :outs ((out-raw (bytes #x80 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::INotificationReceiver" 4 "ReceiveWithTick"
  :outs ((out-raw (bytes #x88 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::INotificationSender" 0 "Send"
  :args ((in-raw (bytes #x88 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::INotificationSender" 1 "GetUnreceivedMessageCount"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2000 "GetGraphicsInterfaceForNxCompat"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2001 "Cmd2001"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2002 "Cmd2002"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2003 "SetCopyright"
  :args ((in-raw (bytes #x14 4)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2004 "Cmd2004"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2010 "Cmd2010"
  :outs ((out-raw (bytes #x2 2)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2020 "Initialize"
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2030 "GetVsyncEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2040 "GetVsyncTimestamp"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2050 "Cmd2050"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2060 "Cmd2060"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2070 "CreateMovieMaker"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::IMovieMaker"))
  :unserved t :firmware "0.0.0+" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 0 "GetCommonStateGetter"
  :out-objects ((out-obj0 "nn::am::service::ICommonStateGetter"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 1 "GetSelfController"
  :out-objects ((out-obj0 "nn::am::service::ISelfController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 2 "GetWindowController"
  :out-objects ((out-obj0 "nn::am::service::IWindowController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 3 "GetAudioController"
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 4 "GetDisplayController"
  :out-objects ((out-obj0 "nn::am::service::IDisplayController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 10 "GetProcessWindingController"
  :out-objects ((out-obj0 "nn::am::service::IProcessWindingController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 20 "GetOverlayFunctions"
  :out-objects ((out-obj0 "nn::am::service::IOverlayFunctions"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 21 "GetAppletCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::IAppletCommonFunctions"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 23 "GetGlobalStateController"
  :out-objects ((out-obj0 "nn::am::service::IGlobalStateController"))
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayAppletProxy" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 0 "BeginToWatchShortHomeButtonMessage"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 1 "EndToWatchShortHomeButtonMessage"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 2 "GetApplicationIdForLogo"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 3 "SetGpuTimeSliceBoost"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 4 "SetAutoSleepTimeAndDimmingTimeEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 5 "TerminateApplicationAndSetReason"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 6 "SetScreenShotPermissionGlobally"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 10 "StartShutdownSequenceForOverlay"
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 11 "StartRebootSequenceForOverlay"
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 20 "SetHandlingHomeButtonShortPressedEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 21 "SetHandlingTouchScreenInputEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 30 "SetHealthWarningShowingState"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 31 "IsHealthWarningRequired"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 40 "GetApplicationNintendoLogo"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 41 "GetApplicationStartupMovie"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 50 "SetGpuTimeSliceBoostForApplication"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 60 "Cmd60"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 70 "Cmd70"
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 71 "Cmd71"
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 75 "Cmd75"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 90 "SetRequiresGpuResourceUse"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IOverlayFunctions" 101 "BeginToObserveHidInputForDevelop"
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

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

(defipc-command "nn::am::service::ISelfController" 15 "SetScreenShotAppletIdentityInfo"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 17 "SetControllerFirmwareUpdateSection"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 18 "SetRequiresCaptureButtonShortPressedMessage"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 20 "SetDesirableKeyboardLayout"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 21 "GetScreenShotProgramId"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "13.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 22 "GetScreenShotAcdIndex"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 23 "GetScreenShotApparentPlatform"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 24 "GetScreenShotApplicationProperty"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 42 "GetSystemSharedLayerHandle"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 43 "GetSystemSharedBufferHandle"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 45 "SetManagedDisplayLayerSeparationMode"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 46 "SetRecordingLayerCompositionEnabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "13.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 50 "SetHandlesRequestToDisplay"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 51 "ApproveToDisplay"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 60 "OverrideAutoSleepTimeAndDimmingTime"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 61 "SetMediaPlaybackState"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 64 "SetInputDetectionSourceSet"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 65 "ReportUserIsActive"
  :unserved t :firmware "2.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 66 "GetCurrentIlluminance"
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 67 "IsIlluminanceAvailable"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 70 "ReportMultimediaError"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 71 "GetCurrentIlluminanceEx"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 72 "SetInputDetectionPolicy"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 73 "Cmd73"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 80 "SetWirelessPriorityMode"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 130 "SetRecordVolumeMuted"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "13.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 200 "Cmd200"
  :args ((in-raw (bytes #x20 8)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 210 "Cmd210"
  :buffers ((buf0 #x5))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 211 "Cmd211"
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 220 "Cmd220"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 221 "Cmd221"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 230 "Cmd230"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISelfController" 1000 "GetDebugStorageChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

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

(defipc-command "nn::am::service::ISelfController" 2402 "Cmd2402"
  :args ((in-raw (bytes #x2 2)))
  :unserved t :firmware "0.0.0+ ounceOnly" :layout "ns2/23.0.1")

(defipc-command "nn::am::service::ISenderService" 0 "OpenSender"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::am::service::INotificationSender"))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IStorageChannel" 0 "Push"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IStorageChannel" 1 "Unpop"
  :objects ((obj0 "xspe::stub::IObject"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IStorageChannel" 2 "Pop"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IStorageChannel" 3 "GetPopEventHandle"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IStorageChannel" 4 "Clear"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 1 "RequestLaunchApplicationForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 2 "GetDebugStorageChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 3 "CreateStorageForDebug"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 4 "CreateCradleFirmwareUpdaterForDebug"
  :out-objects ((out-obj0 "nn::am::service::ICradleFirmwareUpdater"))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 0 "GetCommonStateGetter"
  :out-objects ((out-obj0 "nn::am::service::ICommonStateGetter"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 1 "GetSelfController"
  :out-objects ((out-obj0 "nn::am::service::ISelfController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 2 "GetWindowController"
  :out-objects ((out-obj0 "nn::am::service::IWindowController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 3 "GetAudioController"
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 4 "GetDisplayController"
  :out-objects ((out-obj0 "nn::am::service::IDisplayController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 10 "GetProcessWindingController"
  :out-objects ((out-obj0 "nn::am::service::IProcessWindingController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 20 "GetHomeMenuFunctions"
  :out-objects ((out-obj0 "nn::am::service::IHomeMenuFunctions"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 21 "GetGlobalStateController"
  :out-objects ((out-obj0 "nn::am::service::IGlobalStateController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 22 "GetApplicationCreator"
  :out-objects ((out-obj0 "nn::am::service::IApplicationCreator"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 23 "GetAppletCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::IAppletCommonFunctions"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemAppletProxy" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::ISystemProcessCommonFunctions" 0 "Cmd0"
  :unserved t :nosig t :firmware "Cmd0 0.0.0+; Cmd0 19.0.0+")

(defipc-command "nn::am::service::IWindowController" 0 "CreateWindow"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IWindowController" 2 "GetAppletResourceUserIdOfCallerApplet"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IWindowController" 20 "SetAppletWindowVisibility"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::am::service::IWindowController" 21 "SetAppletGpuTimeSlice"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")
