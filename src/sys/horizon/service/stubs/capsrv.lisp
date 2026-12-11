;;;; capsrv.lisp - the IPC declarations of capsrv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::capsrv::sf::IAlbumAccessorApplicationSession" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IAlbumAccessorService" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IAlbumAccessorSession" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IAlbumControlSession" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::ICaptureControllerService" :services ("caps:c") :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IDecoderControlService" :services ("caps:dc") :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IScreenShotControlService" :services ("caps:sc") :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IScreenShotService" :fallback "stub_ok")

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 202 "SaveEditedScreenShot"
  :unserved t :nosig t :firmware "1.0.0-2.3.0")

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 32 "SetShimLibraryVersion"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 102 "GetAlbumFileList0AafeAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 145 "GetAlbumFileList5AaeAruid"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 146 "GetAlbumFileList6AaeUidAruid"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 147 "GetAllAlbumFileList5AaeAruid"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :unsorted t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 60002 "OpenAccessorSessionForApplication"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :out-objects ((out-obj0 "nn::capsrv::sf::IAlbumAccessorApplicationSession"))
  :unserved t :unsorted t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2345 "Cmd2345"
  :unserved t :nosig t :firmware "18.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 1 "CaptureRawImage"
  :unserved t :nosig t :firmware "CaptureRawImage 0.0.0+; [1.0.0] CaptureRawImage 0.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2 "CaptureRawImageWithTimeout"
  :unserved t :nosig t :firmware "CaptureRawImageWithTimeout 0.0.0+; [1.0.0] CaptureRawImageWithTimeout 0.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 33 "SetApplicationShimLibraryVersion"
  :unserved t :nosig t :firmware "#SetApplicationShimLibraryVersion 0.0.0+; SetApplicationShimLibraryVersion 7.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 1001 "RequestTakingScreenShot"
  :unserved t :nosig t :firmware "RequestTakingScreenShot 0.0.0+; [1.0.0] RequestTakingScreenShot 0.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 1002 "RequestTakingScreenShotWithTimeout"
  :unserved t :nosig t :firmware "RequestTakingScreenShotWithTimeout 0.0.0+; [1.0.0] RequestTakingScreenShotWithTimeout 0.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 1011 "NotifyTakingScreenShotRefused"
  :unserved t :nosig t :firmware "NotifyTakingScreenShotRefused 0.0.0+; [1.0.0] NotifyTakingScreenShotRefused 0.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2001 "NotifyAlbumStorageIsAvailable"
  :unserved t :nosig t :firmware "NotifyAlbumStorageIsAvailable 0.0.0+; NotifyAlbumStorageIsAvailable 0.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2002 "NotifyAlbumStorageIsUnavailable"
  :unserved t :nosig t :firmware "NotifyAlbumStorageIsUnavailable 0.0.0+; NotifyAlbumStorageIsUnavailable 0.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2011 "RegisterAppletResourceUserId"
  :unserved t :nosig t :firmware "#RegisterAppletResourceUserId 0.0.0+; RegisterAppletResourceUserId 2.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2012 "UnregisterAppletResourceUserId"
  :unserved t :nosig t :firmware "#UnregisterAppletResourceUserId 0.0.0+; UnregisterAppletResourceUserId 2.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2013 "GetApplicationIdFromAruid"
  :unserved t :nosig t :firmware "#GetApplicationIdFromAruid 0.0.0+; GetApplicationIdFromAruid 2.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2014 "CheckApplicationIdRegistered"
  :unserved t :nosig t :firmware "CheckApplicationIdRegistered 0.0.0+; CheckApplicationIdRegistered 2.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2015 "Cmd2015"
  :unserved t :nosig t :firmware "20.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2016 "Cmd2016"
  :unserved t :nosig t :firmware "20.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2101 "GenerateCurrentAlbumFileId"
  :unserved t :nosig t :firmware "#GenerateCurrentAlbumFileId 0.0.0+; GenerateCurrentAlbumFileId 2.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2102 "GenerateApplicationAlbumEnrty"
  :unserved t :nosig t :firmware "GenerateApplicationAlbumEnrty 0.0.0+; GenerateApplicationAlbumEnrty 2.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2103 "Cmd2103"
  :unserved t :nosig t :firmware "19.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2104 "Cmd2104"
  :unserved t :nosig t :firmware "19.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2201 "SaveAlbumScreenShotFile"
  :unserved t :nosig t :firmware "SaveAlbumScreenShotFile 0.0.0+; SaveAlbumScreenShotFile 2.0.0-3.0.2")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2202 "SaveAlbumScreenShotFileEx"
  :unserved t :nosig t :firmware "SaveAlbumScreenShotFileEx 0.0.0+; SaveAlbumScreenShotFileEx 4.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2301 "SetOverlayScreenShotThumbnailData"
  :unserved t :nosig t :firmware "SetOverlayScreenShotThumbnailData 0.0.0+; SetOverlayScreenShotThumbnailData 2.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2302 "SetOverlayMovieThumbnailData"
  :unserved t :nosig t :firmware "SetOverlayMovieThumbnailData 0.0.0+; SetOverlayMovieThumbnailData 4.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2401 "Cmd2401"
  :unserved t :nosig t :firmware "19.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 2501 "GetAlbumAccessResultForDebug"
  :unserved t :nosig t :firmware "GetAlbumAccessResultForDebug 0.0.0+; GetAlbumAccessResultForDebug 19.0.0+")

(defipc-command "nn::capsrv::sf::ICaptureControllerService" 60001 "OpenControlSession"
  :unserved t :nosig t :firmware "#OpenControlSession 0.0.0+; OpenControlSession 4.0.0+")

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1001 "RequestTakingScreenShot"
  :unserved t :nosig t :firmware "2.0.0-4.1.0")

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1002 "RequestTakingScreenShotWithTimeout"
  :unserved t :nosig t :firmware "2.0.0-4.1.0")

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1003 "RequestTakingScreenShotEx"
  :unserved t :nosig t :firmware "3.0.0-4.1.0")
