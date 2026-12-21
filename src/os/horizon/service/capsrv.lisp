;;;; capsrv.lisp - Horizon capsrv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for capsrv promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant rc-capsrv-album-out-of-range #x10CE)

(defconstant +caps-rgba-bytes+ (* 1280 720 4))

(defun caps-save-entry (image-size entry)
  "validate screenshot RGBA size and populate synthetic ApplicationAlbumEntry metadata (no host JPEG write)"
  (declare (type (unsigned-byte 64) image-size) (type (unsigned-byte 32) entry))
  (if (< image-size +caps-rgba-bytes+)
      rc-capsrv-album-out-of-range
      (progn
        (misc-zero-raw entry #x20)
        (out-put entry 8 #x1000)
        (out-put (+ entry 8) 8 *npdm-title*)
        (out-put (+ entry 16) 8 (time-wall-seconds))
        (out-put (+ entry 24) 4 1)
        rc-ok)))

(declaim
  (type (unsigned-byte 32) *si-kv-5* *capsrv-album-ev* *capsrv-cmd170-ev*)
)

(defparameter *si-kv-5* 0)
(defparameter *capsrv-album-ev* event-max)
(defparameter *capsrv-cmd170-ev* event-max)

(defun capsrv-reset ()
  "reset capsrv batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-kv-5* 0 *capsrv-album-ev* event-max *capsrv-cmd170-ev* event-max)
  nil)

;; UNVERIFIED: route caps:a to IAlbumAccessorService for album accessor calls
(defipc-interface "nn::capsrv::sf::IAlbumAccessorService" :prefix "si-capsr-ialbumacce" :services ("caps:a") :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IAlbumAccessorSession" :prefix "si-capsr-ialbumacce-2" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IAlbumControlSession" :prefix "si-capsr-ialbumcont" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IScreenShotService" :prefix "si-capsr-iscreensho" :fallback "stub_ok")

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2001 "OpenAlbumMovieReadStream"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2002 "CloseAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2003 "GetAlbumMovieReadStreamMovieDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2004 "ReadMovieDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2005 "GetAlbumMovieReadStreamBrokenReason"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 0 "GetAlbumFileCount"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 1 "GetAlbumFileList"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 2 "LoadAlbumFile"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 3 "DeleteAlbumFile"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 4 "StorageCopyAlbumFile"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 5 "IsAlbumMounted"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 6 "GetAlbumUsage"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48)
  (out-put out-raw 8 #x40000000)
  (out-put (+ out-raw 8) 8 #x20000000)
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 7 "GetAlbumFileSize"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8 "LoadAlbumFileThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 9 "LoadAlbumScreenShotImage"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 10 "LoadAlbumScreenShotThumbnailImage"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 11 "GetAlbumEntryFromApplicationAlbumEntry"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 12 "LoadAlbumScreenShotImageEx"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 13 "LoadAlbumScreenShotThumbnailImageEx"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 14 "LoadAlbumScreenShotImageEx0"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x50 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 80) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 15 "GetAlbumUsage3"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x48 8)))
  (sysh-zero-out out-raw 72) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 16 "GetAlbumMountResult"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 17 "GetAlbumUsage16"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 18 "GetAppletProgramIdTable"
  :buffers ((buf0 #x46))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 19 "GetAlbumFileName"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 20 "Cmd20"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 100 "GetAlbumFileCountEx0"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 101 "GetAlbumFileListEx0"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 110 "GetAlbumFileListEx1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 120 "GetAlbumFileListEx2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6) (buf1 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 121 "Cmd121"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 122 "Cmd122"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 123 "Cmd123"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 130 "LoadAlbumFileRawData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 140 "GetAlbumFileCreatedEvent"
  :out-handles ((out-handle0 copy))
  (when (= *capsrv-album-ev* event-max) (setq *capsrv-album-ev* (event-new 0)))
  (if (= *capsrv-album-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *capsrv-album-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 141 "Cmd141"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 150 "LoadAlbumSystemReservedInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 151 "Cmd151"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x40 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 160 "Cmd160"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 170 "Cmd170"
  :out-handles ((out-handle0 copy))
  (when (= *capsrv-cmd170-ev* event-max) (setq *capsrv-cmd170-ev* (event-new 0)))
  (if (= *capsrv-cmd170-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *capsrv-cmd170-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 171 "Cmd171"
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 172 "Cmd172"
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 301 "GetLastOverlayScreenShotThumbnail"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x20 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 302 "GetLastOverlayMovieThumbnail"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x20 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 401 "GetAutoSavingStorage"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 501 "GetRequiredStorageSpaceSizeToCopyAll"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 502 "Cmd502"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 600 "Cmd600"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 1001 "LoadAlbumScreenShotThumbnailImageEx0"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x50 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 80) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 1002 "LoadAlbumScreenShotImageEx1"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x16) (buf1 #x46) (buf2 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 1003 "LoadAlbumScreenShotThumbnailImageEx1"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x16) (buf1 #x46) (buf2 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8001 "ForceAlbumUnmounted"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8002 "ResetAlbumMountStatus"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8011 "RefreshAlbumCache"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8012 "GetAlbumCache"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8013 "GetAlbumCacheEx"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8021 "GetAlbumEntryFromApplicationAlbumEntryAruid"
  :args ((pid pid) (in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8022 "Cmd8022"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8031 "Cmd8031"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8032 "Cmd8032"
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 10011 "SetInternalErrorConversionEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50000 "LoadMakerNoteInfoForDebug"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50001 "Cmd50001"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50010 "Cmd50010"
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50011 "GetAlbumAccessResultForDebug"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-5*) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50012 "SetAlbumAccessResultForDebug"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-5* (wr32 in-raw)) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50021 "Cmd50021"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50022 "Cmd50022"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50023 "Cmd50023"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50024 "Cmd50024"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50031 "Cmd50031"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50032 "Cmd50032"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 60002 "OpenAccessorSession"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::capsrv::sf::IAlbumAccessorSession"))
  (sysmisc-give out-obj0 "nn::capsrv::sf::IAlbumAccessorSession"))

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2001 "OpenAlbumMovieReadStream"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2002 "CloseAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2003 "GetAlbumMovieReadStreamMovieDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2004 "ReadMovieDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2005 "GetAlbumMovieReadStreamBrokenReason"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2006 "GetAlbumMovieReadStreamImageDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2007 "ReadImageDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2008 "ReadFileAttributeFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2009 "Cmd2009"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 5000 "Cmd5000"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 103 "DeleteAlbumFileByAruid"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 104 "GetAlbumFileSizeByAruid"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 105 "DeleteAlbumFileByAruidForDebug"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 110 "LoadAlbumScreenShotImageByAruid"
  :args ((pid pid) (in-raw (bytes #x50 8)))
  :buffers ((buf0 #x16) (buf1 #x46) (buf2 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 120 "LoadAlbumScreenShotThumbnailImageByAruid"
  :args ((pid pid) (in-raw (bytes #x50 8)))
  :buffers ((buf0 #x16) (buf1 #x46) (buf2 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 130 "PrecheckToCreateContentsByAruid"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 140 "GetAlbumFileList1AafeAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 141 "GetAlbumFileList2AafeUidAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 142 "GetAlbumFileList3AaeAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 143 "GetAlbumFileList4AaeUidAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 144 "GetAllAlbumFileList3AaeAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 148 "Cmd148"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2001 "OpenAlbumMovieReadStream"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2002 "CloseAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2003 "GetAlbumMovieReadStreamMovieDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2004 "ReadMovieDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2005 "GetAlbumMovieReadStreamBrokenReason"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2006 "GetAlbumMovieReadStreamImageDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2007 "ReadImageDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2008 "ReadFileAttributeFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2009 "Cmd2009"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2401 "OpenAlbumMovieWriteStream"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2402 "FinishAlbumMovieWriteStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2403 "CommitAlbumMovieWriteStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2404 "DiscardAlbumMovieWriteStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2405 "DiscardAlbumMovieWriteStreamNoDelete"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2406 "CommitAlbumMovieWriteStreamEx"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2411 "StartAlbumMovieWriteStreamDataSection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2412 "EndAlbumMovieWriteStreamDataSection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2413 "StartAlbumMovieWriteStreamMetaSection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2414 "EndAlbumMovieWriteStreamMetaSection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2421 "ReadDataFromAlbumMovieWriteStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2422 "WriteDataToAlbumMovieWriteStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2424 "WriteMetaToAlbumMovieWriteStream"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2431 "GetAlbumMovieWriteStreamBrokenReason"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2433 "GetAlbumMovieWriteStreamDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2434 "SetAlbumMovieWriteStreamDataSize"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2436 "Cmd2436"
  :args ((in-raw (bytes #x48 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 5000 "Cmd5000"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IDecoderControlService" 3001 "DecodeJpeg"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x46) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IDecoderControlService" 4001 "ShrinkJpeg"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x46) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IDecoderControlService" 4002 "ShrinkJpegEx"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x46) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotApplicationService" 201 "SaveScreenShot"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1 "CaptureRawImageRgba32IntoArray"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x46))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 2 "CaptureRawImageRgba32IntoArrayWithTimeout"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x46))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 3 "AttachSharedBufferToCaptureModule"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 5 "CaptureRawImageToAttachedSharedBuffer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 210 "SaveScreenShotEx2ViaAm"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1004 "RequestTakingScreenShotEx1"
  :args ((in-raw (bytes #x70 8)))
  :buffers ((buf0 #x15) (buf1 #x15))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1009 "CancelTakingScreenShot"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1010 "SetTakingScreenShotCancelState"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1011 "NotifyTakingScreenShotRefused"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1012 "NotifyTakingScreenShotFailed"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1100 "Cmd1100"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1101 "SetupOverlayMovieThumbnail"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x46) (buf1 #x46))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1106 "CreateProtoMovieMetaDataNv12Ex2"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x15) (buf3 #x6) (buf4 #x46) (buf5 #x46))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf3 buf3-size) (sysmisc-zero-buf buf4 buf4-size) (sysmisc-zero-buf buf5 buf5-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1107 "CreateProtoMovieMetaDataRgbaEx2"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x15) (buf3 #x6) (buf4 #x45))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf3 buf3-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1108 "Cmd1108"
  :args ((in-raw (bytes #x80 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x15) (buf3 #x6))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf3 buf3-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1109 "Cmd1109"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x15) (buf3 #x6) (buf4 #x45) (buf5 #x45))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf3 buf3-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1110 "Cmd1110"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x45) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1111 "Cmd1111"
  :args ((in-raw (bytes #x80 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x6) (buf3 #x46) (buf4 #x46))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf2 buf2-size) (sysmisc-zero-buf buf3 buf3-size) (sysmisc-zero-buf buf4 buf4-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1112 "Cmd1112"
  :args ((in-raw (bytes #x80 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x6) (buf3 #x45))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1113 "Cmd1113"
  :args ((in-raw (bytes #x88 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x6))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1114 "Cmd1114"
  :args ((in-raw (bytes #x80 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x6) (buf3 #x45) (buf4 #x45))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1201 "OpenRawScreenShotReadStream"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1202 "CloseRawScreenShotReadStream"
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1203 "ReadRawScreenShotReadStream"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1204 "CaptureCrashScreenShot"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x46))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 9000 "Cmd9000"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 201 "SaveScreenShot"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 202 "SaveEditedScreenShot"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x45) (buf1 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 203 "SaveScreenShotEx0"
  :args ((pid pid) (in-raw (bytes #x48 8)))
  :buffers ((buf0 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 204 "SaveEditedScreenShotEx0"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x45) (buf1 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 206 "SaveEditedScreenShotEx1"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x45) (buf2 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 208 "SaveScreenShotOfMovieEx1"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x45) (buf2 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 1000 "RequestTakingScreenShotForApplet"
  :args ((in-raw (bytes #x70 8)))
  :buffers ((buf0 #x15) (buf1 #x15))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 2000 "Cmd2000"
  :args ((in-raw (bytes #x70 8)))
  :buffers ((buf0 #x15) (buf1 #x15))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::capsrv::sf::IScreenShotApplicationService" 32 "SetShimLibraryVersion"
  :args ((version u64) (aruid aruid))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotApplicationService" 203 "SaveScreenShotEx0"
  :args ((attribute "nn::capsrv::ScreenShotAttribute") (report-option u32) (aruid aruid))
  :buffers ((image #x45))
  :outs ((entry "nn::capsrv::ApplicationAlbumEntry"))
  (caps-save-entry image-size entry))

(defipc-command "nn::capsrv::sf::IScreenShotApplicationService" 205 "SaveScreenShotEx1"
  :args ((attribute "nn::capsrv::ScreenShotAttribute") (report-option u32) (aruid aruid))
  :buffers ((data #x15 (bytes #x404)) (image #x45))
  :outs ((entry "nn::capsrv::ApplicationAlbumEntry"))
  (caps-save-entry image-size entry))

(defipc-command "nn::capsrv::sf::IScreenShotApplicationService" 210 "SaveScreenShotEx2"
  :args ((attribute "nn::capsrv::ScreenShotAttribute") (report-option u32) (applet-resource-user-id u64))
  :buffers ((users #x15 (bytes #x88)) (image #x45))
  :outs ((entry "nn::capsrv::ApplicationAlbumEntry"))
  (caps-save-entry image-size entry))

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 32 "SetShimLibraryVersion"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :unsorted t
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 102 "GetAlbumFileList0AafeAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unsorted t
  (misc-zero-buf buf0 buf0-size)
  (out-put out-raw 8 0)
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 145 "GetAlbumFileList5AaeAruid"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unsorted t
  (misc-zero-buf buf0 buf0-size)
  (out-put out-raw 8 0)
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 146 "GetAlbumFileList6AaeUidAruid"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unsorted t
  (misc-zero-buf buf0 buf0-size)
  (out-put out-raw 8 0)
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 147 "GetAllAlbumFileList5AaeAruid"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unsorted t
  (misc-zero-buf buf0 buf0-size)
  (out-put out-raw 8 0)
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 60002 "OpenAccessorSessionForApplication"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :out-objects ((out-obj0 "nn::capsrv::sf::IAlbumAccessorApplicationSession"))
  :unsorted t
  (misc-give out-obj0 "nn::capsrv::sf::IAlbumAccessorApplicationSession"))
