;;;; visrv.lisp - the IPC declarations of visrv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 1102 "GetDisplayResolution"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2011 "DestroyManagedLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2012 "CreateStrayLayer"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2301 "ReleaseLayerTexturePresentingEvent"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2402 "GetDisplayHotplugState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2601 "GetDisplayErrorEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2701 "GetDisplayFatalErrorEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4209 "IsDisplayPanelOn"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "12.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6000 "AddToLayerStack"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6001 "RemoveFromLayerStack"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6010 "GetLayerPresentationAllFencesExpiredEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8220 "GetSharedLayerDetachReadyEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8221 "GetSharedLowLevelLayerSynchronizedEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8222 "CheckSharedLowLevelLayerSynchronized"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 1204 "SetDisplayMagnification"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2201 "SetLayerPosition"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2203 "SetLayerSize"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2204 "GetLayerZ"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2205 "SetLayerZ"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2207 "SetLayerVisibility"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2209 "SetLayerAlpha"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2210 "SetLayerPositionAndSize"
  :unserved t :nosig t :firmware "11.0.0-11.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2312 "CreateStrayLayer"
  :unserved t :nosig t :firmware "1.0.0-6.2.0")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2400 "OpenIndirectLayer"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2401 "CloseIndirectLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2402 "FlipIndirectLayer"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3000 "ListDisplayModes"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3201 "SetDisplayMode"
  :args ((in-raw (bytes #x18 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3202 "GetDisplayUnderscan"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3203 "SetDisplayUnderscan"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3204 "GetDisplayContentType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3205 "SetDisplayContentType"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3206 "GetDisplayRgbRange"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3207 "SetDisplayRgbRange"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3208 "GetDisplayCmuMode"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3209 "SetDisplayCmuMode"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3210 "GetDisplayContrastRatio"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3211 "SetDisplayContrastRatio"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3214 "GetDisplayGamma"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3215 "SetDisplayGamma"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3216 "GetDisplayCmuLuma"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3217 "SetDisplayCmuLuma"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8256 "GetSharedFrameBufferAcquirableEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 9000 "GetDp2hdmiController"
  :out-objects ((out-obj0 "nn::dp2hdmi::detail::IDp2hdmiController"))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")
