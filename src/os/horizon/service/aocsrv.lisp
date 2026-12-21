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

(defconstant +aoc-max+ 32)
(declaim (type (simple-array (unsigned-byte 64) (32)) *aoc-mounted*)
         (type (unsigned-byte 32) *aoc-mounted-n* *aoc-ev*))
(defparameter *aoc-mounted* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *aoc-mounted-n* 0)
(defparameter *aoc-ev* event-max)

(defun aocsrv-reset ()
  "reset aocsrv mounted AOC table and change event at boot (services-reset, hooks.lisp)"
  (setq *aoc-mounted-n* 0 *aoc-ev* event-max)
  (dotimes (i +aoc-max+) (setf (aref *aoc-mounted* i) 0))
  nil)

(defun aoc-mounted-p (data-id)
  (declare (type (unsigned-byte 64) data-id))
  (dotimes (i *aoc-mounted-n* nil)
    (when (= (aref *aoc-mounted* i) data-id) (return t))))

(defun aoc-mount (data-id)
  (declare (type (unsigned-byte 64) data-id))
  (when (and (/= data-id 0) (not (aoc-mounted-p data-id)) (< *aoc-mounted-n* +aoc-max+))
    (setf (aref *aoc-mounted* *aoc-mounted-n*) data-id)
    (setq *aoc-mounted-n* (+ *aoc-mounted-n* 1))
    (when (< *aoc-ev* event-max) (event-signal *aoc-ev*)))
  nil)

(defun aoc-unmount (data-id)
  (declare (type (unsigned-byte 64) data-id))
  (dotimes (i *aoc-mounted-n*)
    (when (= (aref *aoc-mounted* i) data-id)
      (loop for j from i below (- *aoc-mounted-n* 1) do
        (setf (aref *aoc-mounted* j) (aref *aoc-mounted* (+ j 1))))
      (setq *aoc-mounted-n* (- *aoc-mounted-n* 1))
      (setf (aref *aoc-mounted* *aoc-mounted-n*) 0)
      (when (< *aoc-ev* event-max) (event-signal *aoc-ev*))
      (return)))
  nil)

(defun aoc-give-event ()
  (when (= *aoc-ev* event-max) (setq *aoc-ev* (event-new 0)))
  (if (= *aoc-ev* event-max) 0 (event-new-handle *aoc-ev*)))

(defun aoc-count-for (application)
  (declare (type (unsigned-byte 64) application))
  (let ((base (aoc-base-id application))
        (n 0))
    (declare (type (unsigned-byte 64) base) (type (unsigned-byte 32) n))
    (dotimes (i *aoc-mounted-n* n)
      (let ((id (aref *aoc-mounted* i)))
        (declare (type (unsigned-byte 64) id))
        (when (and (>= id base) (< (- id base) #x1000))
          (setq n (+ n 1)))))))

(defun aoc-fill-list (application offset max-n buf buf-size)
  "fill BUF with u32 AOC indices for APPLICATION starting at OFFSET -> (values count rc)"
  (declare (type (unsigned-byte 64) application buf buf-size) (type (signed-byte 32) offset max-n))
  (let ((total (aoc-count-for application)))
    (declare (type (unsigned-byte 32) total))
    (when (or (< offset 0) (and (= total 0) (/= offset 0)))
      (return-from aoc-fill-list (values 0 rc-am-title-id-not-found)))
    (when (or (= total 0) (<= max-n 0) (= buf 0) (< buf-size 4))
      (return-from aoc-fill-list (values 0 rc-ok)))
    (let ((base (aoc-base-id application))
          (cap (min (wrap 32 max-n) (wrap 32 (ash buf-size -2))))
          (seen 0)
          (written 0))
      (declare (type (unsigned-byte 64) base) (type (unsigned-byte 32) cap seen written))
      (dotimes (i *aoc-mounted-n*)
        (let ((id (aref *aoc-mounted* i)))
          (declare (type (unsigned-byte 64) id))
          (when (and (>= id base) (< (- id base) #x1000))
            (when (and (>= seen (wrap 32 offset)) (< written cap))
              (ww32 (+ buf (* 4 written)) (wrap 32 (- id base)))
              (setq written (+ written 1)))
            (setq seen (+ seen 1)))))
      (values written rc-ok))))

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
  (setq count (aoc-count-for application-id)) rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 1 "ListAddOnContentByApplicationId"
  :args ((offset i32) (count i32) (application-id "nn::ncm::ApplicationId"))
  :buffers ((indices #x6 (bytes 4)))
  :outs ((out-count i32))
  (multiple-value-bind (n rc) (aoc-fill-list application-id offset count indices indices-size)
    (declare (type (unsigned-byte 32) n rc))
    (setq out-count n) rc))

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 2 "CountAddOnContent"
  :args ((pid pid))
  :outs ((count i32))
  (setq count (aoc-count-for *npdm-title*)) rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 3 "ListAddOnContent"
  :args ((offset i32) (count i32) (pid pid))
  :buffers ((indices #x6 (bytes 4)))
  :outs ((out-count i32))
  (multiple-value-bind (n rc) (aoc-fill-list *npdm-title* offset count indices indices-size)
    (declare (type (unsigned-byte 32) n rc))
    (setq out-count n) rc))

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
  (let ((h (aoc-give-event)))
    (declare (type (unsigned-byte 32) h))
    (if (= h 0) rc-out-of-handles (progn (setq event h) rc-ok))))

;; UNVERIFIED: offline AOC / EC handlers tracking mounted AOC list and change event
(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 9 "GetAddOnContentLostErrorCode"
  :args ((pid pid))
  :buffers ((indices #x5 (bytes 4)))
  :outs ((error-code (bytes 8 4)))
  (misc-zero-raw error-code 8)
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 10 "GetAddOnContentListChangedEventWithProcessId"
  :args ((pid pid))
  :out-handles ((event copy))
  (let ((h (aoc-give-event)))
    (declare (type (unsigned-byte 32) h))
    (if (= h 0) rc-out-of-handles (progn (setq event h) rc-ok))))

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 11 "NotifyMountAddOnContent"
  :args ((data-id "nn::ncm::DataId") (pid pid))
  (aoc-mount data-id)
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 12 "NotifyUnmountAddOnContent"
  :args ((data-id "nn::ncm::DataId") (pid pid))
  (aoc-unmount data-id)
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 13 "IsAddOnContentMountedForDebug"
  :args ((data-id "nn::ncm::DataId") (pid pid))
  :outs ((mounted b8))
  (setq mounted (if (aoc-mounted-p data-id) 1 0))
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
