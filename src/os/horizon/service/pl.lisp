;;;; pl.lisp - pl:u and pl:s: the shared fonts, six TrueType fonts in one shared memory, each behind its header.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/pl.c at 9d371eb8^ ([SCARLETNX]: the
;;;; service before ScarletNX answered nn::pl natively), which is ported from Eden
;;;; (src/core/hle/service/ns/platform_service_manager.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interface is declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's pl.swipc first declared it (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;; The shared memory is the console's size, 0x1100000 bytes, which the SDK
;;;; maps whole: the kernel's large slot (src/os/horizon/kernel/shmem.lisp;
;;;; the maintainer's answer B of #609). It is made at pl's first command,
;;;; read only for the program. The fonts are not the console's but the
;;;; stand-ins ScarletNX compiles in, which the build compiles into the
;;;; binary (cmake/plfont.cmake, tools/plfont: Noto Sans JP, SC, TC and KR
;;;; subsets and yuzu's button glyphs, each cmap given the console fonts'
;;;; private-use characters; docs/refs.md [NXFONTS]); HOST-PL-FONT-SIZE and
;;;; HOST-PL-FONT-COPY give them. The six types in order, each behind an 8
;;;; byte header that the SDK reads the size from: the word 0x7F9A0218 (a
;;;; .bfttf's first word, 0x36F81A1E, decrypted), then the font's size padded
;;;; to words, XORed with the key 0x49621806 (the two words XORed), both
;;;; big-endian; the font, then zeros to the next word. Type 2 (extended
;;;; simplified Chinese) is the same font as type 1. A font that does not fit
;;;; is left out, and said.
;;;;
;;;;   * RequestLoad: success; GetLoadState: loaded (1), every font from the
;;;;     start.
;;;;   * GetSize and GetSharedMemoryAddressOffset: the font's size and the
;;;;     offset of its bytes (past the header); 0 for a type with no font or
;;;;     past the six.
;;;;   * GetSharedMemoryNativeHandle: a copy handle of the memory.
;;;;   * GetSharedFontInOrderOfPriority and ...ForSystem: every type in
;;;;     order, whatever the language, as Eden does: its code, offset and
;;;;     size into the three buffers, as many as the smallest holds (6 at
;;;;     most); loaded 1 and that count.
;;;;   * GetBuiltInFontSharedMemory (2000): the memory's size and a handle.
;;;;   * GetBuiltInFontData (2010): a type with a font: found 1, and the 12
;;;;     bytes 1, 0, 0, 0, the offset, the size (the first byte the value a
;;;;     game ran with: what it means is not known); else found 0.
;;;;
;;;; A build with no font file has none (cmake/plfont.cmake): its types give
;;;; a size of 0, said once.
;;;;
;;;; Not done yet: a game folder's own fonts (ScarletNX reads fonts/<Name>.bfttf,
;;;; decrypted, or fonts/<Name>.ttf before its stand-ins).

(in-package :os.horizon.service)

(defconstant +pl-loaded+ 1)               ; nn::pl::LoadState

(defun pl-handle ()
  "a handle of the shared memory, made first -> the handle, or 0"
  (if (= (pl-make) 0) 0 (shm-new-handle *pl-shm*)))

(defun pl-font-size (type)
  (declare (type (unsigned-byte 32) type))
  (pl-make)
  (if (< type +pl-fonts+) (aref *pl-size* type) 0))

(defun pl-font-off (type)
  (declare (type (unsigned-byte 32) type))
  (pl-make)
  (if (< type +pl-fonts+) (aref *pl-off* type) 0))

(defun pl-in-order (codes codes-size offsets offsets-size sizes sizes-size)
  "every type in order into the three buffers, as many as the smallest holds -> their count"
  (declare (type (unsigned-byte 64) codes codes-size offsets offsets-size sizes sizes-size))
  (pl-make)
  (when (or (= codes 0) (= offsets 0) (= sizes 0))
    (return-from pl-in-order 0))
  (let ((n (min +pl-fonts+ (ash codes-size -2) (ash offsets-size -2) (ash sizes-size -2))))
    (declare (type (unsigned-byte 64) n))
    (dotimes (i n)
      (ww32 (+ codes (* 4 i)) i)
      (ww32 (+ offsets (* 4 i)) (aref *pl-off* i))
      (ww32 (+ sizes (* 4 i)) (aref *pl-size* i)))
    n))

(defipc-command "nn::pl::detail::IPlatformServiceManager" 0 "RequestLoad"
  :args ((font-type u32))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManager" 1 "GetLoadState"
  :args ((font-type u32))
  :outs ((state u32))
  (setq state +pl-loaded+) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManager" 2 "GetSize"
  :args ((font-type u32))
  :outs ((size u32))
  (setq size (pl-font-size font-type)) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManager" 3 "GetSharedMemoryAddressOffset"
  :args ((font-type u32))
  :outs ((offset u32))
  (setq offset (pl-font-off font-type)) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManager" 4 "GetSharedMemoryNativeHandle"
  :out-handles ((shared-memory copy))
  (setq shared-memory (pl-handle))
  (if (= shared-memory 0) rc-out-of-handles rc-ok))

(defipc-command "nn::pl::detail::IPlatformServiceManager" 5 "GetSharedFontInOrderOfPriority"
  :args ((language-code "nn::settings::LanguageCode"))
  :buffers ((font-codes #x6 (bytes 4)) (offsets #x6 (bytes 4)) (sizes #x6 (bytes 4)))
  :outs ((loaded b8) (count u32))
  (setq count (pl-in-order font-codes font-codes-size offsets offsets-size sizes sizes-size) loaded 1)
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManager" 6 "GetSharedFontInOrderOfPriorityForSystem"
  :args ((language-code "nn::settings::LanguageCode"))
  :buffers ((font-codes #x6 (bytes 4)) (offsets #x6 (bytes 4)) (sizes #x6 (bytes 4)))
  :outs ((loaded b8) (count u32))
  (setq count (pl-in-order font-codes font-codes-size offsets offsets-size sizes sizes-size) loaded 1)
  rc-ok)

(defun pl-write-built-in-font (out-off font-type)
  "write the 12-byte built-in font data (present, offset, size) at reply offset OUT-OFF -> 1 if found, else 0"
  (declare (type (unsigned-byte 32) out-off font-type))
  (sysh-zero-out out-off 12)
  (let ((sz (pl-font-size font-type)))
    (declare (type (unsigned-byte 32) sz))
    (if (= sz 0)
        0
        (progn
          (out-put out-off 1 1)
          (out-put (+ out-off 4) 4 (pl-font-off font-type))
          (out-put (+ out-off 8) 4 sz)
          1))))

(defipc-command "nn::pl::detail::IPlatformServiceManager" 2000 "GetBuiltInFontSharedMemory"
  :outs ((size u32))
  :out-handles ((shared-memory copy))
  (setq size +pl-shm-size+ shared-memory (pl-handle))
  (if (= shared-memory 0) rc-out-of-handles rc-ok))

(defipc-command "nn::pl::detail::IPlatformServiceManager" 2010 "GetBuiltInFontData"
  :args ((font-type u8) (flag b8))
  :outs ((found b8) (data (bytes #xC 4)))
  (setq found (pl-write-built-in-font data font-type))
  rc-ok)

;;; ---- promoted pl family commands [UNVERIFIED] --------------------------------------------

(defipc-interface "nn::pl::detail::IPlatformServiceManagerForSystem" :prefix "si-pl-iplatforms" :fallback "stub_ok")
(defipc-interface "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" :prefix "si-pl-iplatforms-2" :fallback "stub_ok")

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 0 "RequestLoad"
  :args ((font-type u32))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 1 "GetLoadState"
  :args ((font-type u32))
  :outs ((state u32))
  (setq state +pl-loaded+) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 2 "GetSize"
  :args ((font-type u32))
  :outs ((size u32))
  (setq size (pl-font-size font-type)) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 3 "GetSharedMemoryAddressOffset"
  :args ((font-type u32))
  :outs ((offset u32))
  (setq offset (pl-font-off font-type)) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 4 "GetSharedMemoryNativeHandle"
  :out-handles ((shared-memory copy))
  (setq shared-memory (pl-handle))
  (if (= shared-memory 0) rc-out-of-handles rc-ok))

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 5 "GetSharedFontInOrderOfPriority"
  :args ((language-code "nn::settings::LanguageCode"))
  :buffers ((font-codes #x6 (bytes 4)) (offsets #x6 (bytes 4)) (sizes #x6 (bytes 4)))
  :outs ((loaded b8) (count u32))
  (setq count (pl-in-order font-codes font-codes-size offsets offsets-size sizes sizes-size) loaded 1)
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 6 "GetSharedFontInOrderOfPriorityForSystem"
  :args ((language-code "nn::settings::LanguageCode"))
  :buffers ((font-codes #x6 (bytes 4)) (offsets #x6 (bytes 4)) (sizes #x6 (bytes 4)))
  :outs ((loaded b8) (count u32))
  (setq count (pl-in-order font-codes font-codes-size offsets offsets-size sizes sizes-size) loaded 1)
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 100 "RequestApplicationFunctionAuthorization"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 101 "RequestApplicationFunctionAuthorizationByProcessId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 102 "RequestApplicationFunctionAuthorizationByApplicationId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 103 "RefreshApplicationFunctionBlackListDebugRecord"
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 104 "RequestApplicationFunctionAuthorizationByProgramId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 105 "GetFunctionBlackListSystemVersionToAuthorize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 106 "GetFunctionBlackListVersion"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 107 "RequestApplicationFunctionAuthorizationByApplicationIdAndProgramId"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 108 "GetRequiredApplicationVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 2000 "GetBuiltInFontSharedMemory"
  :outs ((size u32))
  :out-handles ((shared-memory copy))
  (setq size +pl-shm-size+ shared-memory (pl-handle))
  (if (= shared-memory 0) rc-out-of-handles rc-ok))

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 2010 "GetBuiltInFontData"
  :args ((font-type u8) (flag b8))
  :outs ((found b8) (data (bytes #xC 4)))
  (setq found (pl-write-built-in-font data font-type))
  rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 0 "RequestLoad"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 1 "GetLoadState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 +pl-loaded+) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2 "GetSize"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (pl-font-size (wr32 in-raw))) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 3 "GetSharedMemoryAddressOffset"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (pl-font-off (wr32 in-raw))) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 4 "GetSharedMemoryNativeHandle"
  :out-handles ((out-handle0 copy))
  (setq out-handle0 (pl-handle)) (if (= out-handle0 0) rc-out-of-handles rc-ok))

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 5 "GetSharedFontInOrderOfPriority"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (let ((n (pl-in-order buf0 buf0-size buf1 buf1-size buf2 buf2-size))) (sysh-zero-out out-raw 8) (out-put out-raw 1 1) (out-put (+ out-raw 4) 4 n) rc-ok))

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 6 "GetSharedFontInOrderOfPriorityForSystem"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (let ((n (pl-in-order buf0 buf0-size buf1 buf1-size buf2 buf2-size))) (sysh-zero-out out-raw 8) (out-put out-raw 1 1) (out-put (+ out-raw 4) 4 n) rc-ok))

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2000 "Cmd2000"
  :outs ((out-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (out-put out-raw 4 +pl-shm-size+) (setq out-handle0 (pl-handle)) (if (= out-handle0 0) rc-out-of-handles rc-ok))

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2010 "Cmd2010"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x10 8)))
  (let ((font-type (wr8 in-raw)))
    (declare (type (unsigned-byte 8) font-type))
    (sysh-zero-out out-raw 4)
    (out-put out-raw 1 (pl-write-built-in-font (+ out-raw 4) font-type)))
  rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2020 "Cmd2020"
  :args ((in-raw (bytes #x9 1)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2100 "IFontService"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::pl::sharedresource::detail::IFontService"))
  (sysmisc-give out-obj0 "nn::pl::sharedresource::detail::IFontService"))
