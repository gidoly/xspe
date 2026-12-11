;;;; ncm.lisp - Horizon ncm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ncm promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::ncm::IContentManager" 0 "CreateContentStorage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 1 "CreateContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 2 "VerifyContentStorage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 3 "VerifyContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 8 "CleanupContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 9 "ActivateContentStorage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 10 "InactivateContentStorage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 11 "ActivateContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 12 "InactivateContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 13 "InvalidateRightsIdCache"
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 14 "GetMemoryReport"
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::ncm::IContentManager" 15 "ActivateFsContentStorage"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 0 "Set"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 1 "Get"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 2 "Remove"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 3 "GetContentIdByType"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 4 "ListContentInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 5 "List"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 6 "GetLatestContentMetaKey"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 7 "ListApplication"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 8 "Has"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 9 "HasAll"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 10 "GetSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 11 "GetRequiredSystemVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 12 "GetPatchId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 13 "DisableForcibly"
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 14 "LookupOrphanContent"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 15 "Commit"
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 16 "HasContent"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 17 "ListContentMetaInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 18 "GetAttributes"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 19 "GetRequiredApplicationVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 20 "GetContentIdByTypeAndIdOffset"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 21 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 22 "GetOwnerApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 23 "GetContentAccessibilities"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 24 "GetContentInfoByType"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 25 "GetContentInfoByTypeAndIdOffset"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 26 "GetPlatform"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 27 "Cmd27"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 0 "GeneratePlaceHolderId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 1 "CreatePlaceHolder"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 2 "DeletePlaceHolder"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 3 "HasPlaceHolder"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 4 "WritePlaceHolder"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 5 "Register"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 6 "Delete"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 7 "Has"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 8 "GetPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 9 "GetPlaceHolderPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 10 "CleanupAllPlaceHolder"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 11 "ListPlaceHolder"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 12 "GetContentCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 13 "ListContentId"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 14 "GetSizeFromContentId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 15 "DisableForcibly"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 16 "RevertToPlaceHolder"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 17 "SetPlaceHolderSize"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 18 "ReadContentIdFile"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 19 "GetRightsIdFromPlaceHolderId"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 20 "GetRightsIdFromContentId"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 21 "WriteContentForDebug"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 22 "GetFreeSpaceSize"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x400000000) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 23 "GetTotalSpaceSize"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x800000000) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 24 "FlushPlaceHolder"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 25 "GetSizeFromPlaceHolderId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 26 "RepairInvalidFileAttribute"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 27 "GetRightsIdFromPlaceHolderIdWithCache"
  :args ((in-raw (bytes #x21 1)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 28 "RegisterPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 29 "ClearRegisteredPath"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 30 "GetProgramId"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::ncm::IContentManager" 4 "OpenContentStorage"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::ncm::IContentStorage"))
  (misc-give out-obj0 "nn::ncm::IContentStorage"))

(defipc-command "nn::ncm::IContentManager" 5 "OpenContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::ncm::IContentMetaDatabase"))
  (misc-give out-obj0 "nn::ncm::IContentMetaDatabase"))
