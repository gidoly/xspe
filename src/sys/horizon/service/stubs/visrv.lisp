;;;; visrv.lisp - the IPC declarations of visrv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2103 "Cmd2103"
  :outs ((out-raw (bytes #x18 8)))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 200 "AllocateProcessHeapBlock"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 201 "FreeProcessHeapBlock"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2050 "CreateIndirectLayer"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2051 "DestroyIndirectLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2052 "CreateIndirectProducerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2053 "DestroyIndirectProducerEndPoint"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2054 "CreateIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2055 "DestroyIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2060 "CreateWatermarkCompositor"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2062 "SetWatermarkText"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2063 "SetWatermarkLayerStacks"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2501 "GetCompositorErrorInfo"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4201 "SetDisplayAlpha"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4203 "SetDisplayLayerStack"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4205 "SetDisplayPowerState"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4206 "SetDefaultDisplay"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4207 "ResetDisplayPanel"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4208 "SetDisplayFatalErrorEnabled"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "EnableDisplayFatalError 11.0.0-11.0.1; SetDisplayFatalErrorEnabled 11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4300 "GetInternalPanelId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x3 1)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6003 "SetLayerConfig"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6004 "AttachLayerPresentationTracer"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6005 "DetachLayerPresentationTracer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6006 "StartLayerPresentationRecording"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6007 "StopLayerPresentationRecording"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6008 "StartLayerPresentationFenceWait"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6009 "StopLayerPresentationFenceWait"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6011 "EnableLayerAutoClearTransitionBuffer"
  :args ((in-raw (bytes #x30 8)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6012 "DisableLayerAutoClearTransitionBuffer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6013 "SetLayerOpacity"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "13.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6014 "AttachLayerWatermarkCompositor"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6015 "DetachLayerWatermarkCompositor"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 7000 "SetContentVisibility"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8000 "SetConductorLayer"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8001 "SetTimestampTracking"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8100 "SetIndirectProducerFlipOffset"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8200 "CreateSharedBufferStaticStorage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8201 "CreateSharedBufferTransferMemory"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8202 "DestroySharedBuffer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8203 "BindSharedLowLevelLayerToManagedLayer"
  :args ((pid pid) (in-raw (bytes #x48 8)))
  :unserved t :unsorted t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8204 "BindSharedLowLevelLayerToIndirectLayer"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8207 "UnbindSharedLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8208 "ConnectSharedLowLevelLayerToSharedBuffer"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8209 "DisconnectSharedLowLevelLayerFromSharedBuffer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8210 "CreateSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8211 "DestroySharedLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8216 "AttachSharedLayerToLowLevelLayer"
  :args ((in-raw (bytes #x20 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8217 "ForceDetachSharedLayerFromLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8218 "StartDetachSharedLayerFromLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8219 "FinishDetachSharedLayerFromLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8223 "RegisterSharedBufferImporterAruid"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8224 "UnregisterSharedBufferImporterAruid"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8227 "CreateSharedBufferProcessHeap"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8228 "GetSharedLayerLayerStacks"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8229 "SetSharedLayerLayerStacks"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8291 "PresentDetachedSharedFrameBufferToLowLevelLayer"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8292 "FillDetachedSharedFrameBufferColor"
  :args ((in-raw (bytes #x28 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8293 "GetDetachedSharedFrameBufferImage"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8294 "SetDetachedSharedFrameBufferImage"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x5))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8295 "CopyDetachedSharedFrameBufferImage"
  :args ((in-raw (bytes #x38 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8296 "SetDetachedSharedFrameBufferSubImage"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x45))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8297 "GetSharedFrameBufferContentParameter"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x20 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8298 "ExpandStartupLogoOnSharedFrameBuffer"
  :args ((in-raw (bytes #x20 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerRootService" 100 "PrepareFatal"
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerRootService" 101 "ShowFatal"
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerRootService" 102 "DrawFatalRectangle"
  :args ((in-raw (bytes #x14 4)))
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerRootService" 103 "DrawFatalText32"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2210 "SetLayerPositionAndSize"
  :unserved t :nosig t :firmware "11.0.0-11.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2312 "CreateStrayLayer"
  :unserved t :nosig t :firmware "1.0.0-6.2.0")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3001 "ListDisplayRgbRanges"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3002 "ListDisplayContentTypes"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3218 "SetDisplayCrcMode"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 6013 "GetLayerPresentationSubmissionTimestamps"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8225 "GetSharedBufferMemoryHandleId"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :unsorted t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8250 "OpenSharedLayer"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8251 "CloseSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8252 "ConnectSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8253 "DisconnectSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8254 "AcquireSharedFrameBuffer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8255 "PresentSharedFrameBuffer"
  :args ((in-raw (bytes #x50 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8257 "FillSharedFrameBufferColor"
  :args ((in-raw (bytes #x20 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8258 "CancelSharedFrameBuffer"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")
