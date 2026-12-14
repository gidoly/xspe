;;;; aocsrv.lisp - Horizon aocsrv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for aocsrv promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant rc-am-title-id-not-found #x4A80)

(defconstant rc-ec-no-purchased-product #x320A4)

(defun aoc-base-id (application)
  "the add-on content base id of APPLICATION: control.nacp's AddOnContentBaseId (#x3070) for the running
   application when non-zero, else the SDK's default"
  (declare (type (unsigned-byte 64) application))
  (let ((nacp-base (if (and (= application *npdm-title*) (<= #x3078 *nacp-size*))
                       (nacp-u64 #x3070)
                       0)))
    (declare (type (unsigned-byte 64) nacp-base))
    (if (/= nacp-base 0)
        nacp-base
        (+ (logand application #xFFFFFFFFFFFFE000) #x1000))))

(defun aoc-list (offset)
  "a list from OFFSET of no add-on content -> the result"
  (declare (type (signed-byte 32) offset))
  (if (/= offset 0) rc-am-title-id-not-found rc-ok))

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 300 "SetupHostAddOnContent"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 301 "GetRegisteredAddOnContentPath"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 302 "UpdateCachedList"
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 0 "CountAddOnContentByApplicationId"
  :args ((application-id "nn::ncm::ApplicationId"))
  :outs ((count i32))
  (setq count 0) rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 1 "ListAddOnContentByApplicationId"
  :args ((offset i32) (count i32) (application-id "nn::ncm::ApplicationId"))
  :buffers ((indices #x6 (bytes 4)))
  :outs ((out-count i32))
  (setq out-count 0) (aoc-list offset))

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 2 "CountAddOnContent"
  :args ((pid pid))
  :outs ((count i32))
  (setq count 0) rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 3 "ListAddOnContent"
  :args ((offset i32) (count i32) (pid pid))
  :buffers ((indices #x6 (bytes 4)))
  :outs ((out-count i32))
  (setq out-count 0) (aoc-list offset))

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 4 "GetAddOnContentBaseIdByApplicationId"
  :args ((application-id "nn::ncm::ApplicationId"))
  :outs ((base-id u64))
  (setq base-id (aoc-base-id application-id)) rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 5 "GetAddOnContentBaseId"
  :args ((pid pid))
  :outs ((base-id u64))
  (setq base-id (aoc-base-id *npdm-title*)) rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 6 "PrepareAddOnContentByApplicationId"
  :args ((index i32) (application-id "nn::ncm::ApplicationId"))
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 7 "PrepareAddOnContent"
  :args ((index i32) (pid pid))
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 8 "GetAddOnContentListChangedEvent"
  :out-handles ((event copy))
  (misc-event event))

;; UNVERIFIED: offline AOC / EC stubs returning consistent no-DLC / not-mounted / ok answers
(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 9 "GetAddOnContentLostErrorCode"
  :args ((pid pid))
  :buffers ((indices #x5 (bytes 4)))
  :outs ((error-code (bytes 8 4)))
  (misc-zero-raw error-code 8)
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 10 "GetAddOnContentListChangedEventWithProcessId"
  :args ((pid pid))
  :out-handles ((event copy))
  (misc-event event))

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 11 "NotifyMountAddOnContent"
  :args ((data-id "nn::ncm::DataId") (pid pid))
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 12 "NotifyUnmountAddOnContent"
  :args ((data-id "nn::ncm::DataId") (pid pid))
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 13 "IsAddOnContentMountedForDebug"
  :args ((data-id "nn::ncm::DataId") (pid pid))
  :outs ((mounted b8))
  (setq mounted 0)
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 50 "CheckAddOnContentMountStatus"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 100 "CreateEcPurchasedEventManager"
  :out-objects ((manager "nn::ec::IPurchaseEventManager"))
  (misc-give manager "nn::ec::IPurchaseEventManager"))

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 101 "CreatePermanentEcPurchasedEventManager"
  :args ((pid pid))
  :out-objects ((manager "nn::ec::IPurchaseEventManager"))
  (misc-give manager "nn::ec::IPurchaseEventManager"))

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 110 "CreateContentsServiceManager"
  :out-objects ((manager "nn::ec::IContentsServiceManager"))
  (misc-give manager "nn::ec::IContentsServiceManager"))

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 200 "SetRequiredAddOnContentsOnContentsAvailabilityTransition"
  :args ((pid pid))
  :buffers ((indices #x5 (bytes 4)))
  rc-ok)

(defipc-command "nn::ec::IPurchaseEventManager" 0 "SetDefaultDeliveryTarget"
  :args ((pid pid))
  :buffers ((indices #x5 (bytes 4)))
  rc-ok)

(defipc-command "nn::ec::IPurchaseEventManager" 1 "SetDeliveryTarget"
  :args ((unknown u64))
  :buffers ((indices #x5 (bytes 4)))
  rc-ok)

(defipc-command "nn::ec::IPurchaseEventManager" 2 "GetPurchasedEventReadableHandle"
  :out-handles ((event copy))
  (misc-event event))

(defipc-command "nn::ec::IPurchaseEventManager" 3 "PopPurchasedProductInfo"
  :outs ((info "nn::ec::srv::detail::PurchasedProductInfo"))
  rc-ec-no-purchased-product)

(defipc-command "nn::ec::IPurchaseEventManager" 4 "PopPurchasedProductInfoWithUid"
  :args ((uid "nn::account::Uid"))
  :outs ((info "nn::ec::srv::detail::PurchasedProductInfo"))
  rc-ec-no-purchased-product)

(defipc-command "nn::ec::IContentsServiceManager" 0 "RequestContentsAuthorizationToken"
  :args ((nonce (bytes #x41 1)) (pid pid))
  :buffers ((data #x5))
  :out-handles ((event copy))
  :out-objects ((async "nn::ec::detail::IAsyncData"))
  rc-nifm-no-internet)
