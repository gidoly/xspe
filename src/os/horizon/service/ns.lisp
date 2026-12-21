;;;; ns.lisp - Horizon ns IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ns promoted from service/stubs.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 8) *ns-upd-dl* *ns-upd-applied* *ns-upd-card-dl* *ns-upd-recv*
               *ns-upd-exfat* *ns-upd-bg-state* *ns-upd-shutdown*)
         (type (unsigned-byte 32) *ns-upd-notif-ev*))
(defparameter *ns-upd-dl* 0)
(defparameter *ns-upd-applied* 0)
(defparameter *ns-upd-card-dl* 0)
(defparameter *ns-upd-recv* 0)
(defparameter *ns-upd-exfat* 0)
(defparameter *ns-upd-bg-state* 0)
(defparameter *ns-upd-shutdown* 0)
(defparameter *ns-upd-notif-ev* event-max)

(defun ns-reset ()
  "reset ns system-update HLE state at boot (services-reset, hooks.lisp)"
  (setq *ns-upd-dl* 0 *ns-upd-applied* 0 *ns-upd-card-dl* 0 *ns-upd-recv* 0
        *ns-upd-exfat* 0 *ns-upd-bg-state* 0 *ns-upd-shutdown* 0
        *ns-upd-notif-ev* event-max)
  nil)

(defipc-interface "nn::ns::detail::ISystemUpdateControl" :prefix "ns-suc" :fallback "stub_ok")
(defipc-interface "nn::ns::detail::ISystemUpdateInterface" :prefix "ns-sui" :fallback "stub_ok")
(defipc-alias "ns:su" "nn::ns::detail::ISystemUpdateInterface")
;; UNVERIFIED: ns:vm vulnerability manager interface for homebrew checks
(defipc-interface "nn::ns::detail::IVulnerabilityManagerInterface" :prefix "ns-vm" :services ("ns:vm") :fallback "stub_ok")

(defipc-command "nn::ns::detail::IVulnerabilityManagerInterface" 1200 "NeedsUpdateVulnerability"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 0 "HasDownloaded"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *ns-upd-dl*) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 1 "RequestCheckLatestUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 2 "RequestDownloadLatestUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (setq *ns-upd-dl* 1)
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 3 "GetDownloadProgress"
  :outs ((out-raw (bytes #x10 8)))
  (let ((sz (if (= *ns-upd-dl* 1) #x100000 0)))
    (out-put out-raw 8 sz)
    (out-put (+ out-raw 8) 8 sz))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 4 "ApplyDownloadedUpdate"
  (when (= *ns-upd-dl* 1)
    (setq *ns-upd-applied* 1 *ns-upd-dl* 0))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 5 "RequestPrepareCardUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (setq *ns-upd-card-dl* 1)
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 6 "GetPrepareCardUpdateProgress"
  :outs ((out-raw (bytes #x10 8)))
  (let ((sz (if (= *ns-upd-card-dl* 1) #x100000 0)))
    (out-put out-raw 8 sz)
    (out-put (+ out-raw 8) 8 sz))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 7 "HasPreparedCardUpdate"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *ns-upd-card-dl*) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 8 "ApplyCardUpdate"
  (when (= *ns-upd-card-dl* 1)
    (setq *ns-upd-applied* 1 *ns-upd-card-dl* 0))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 9 "GetDownloadedEulaDataSize"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 10 "GetDownloadedEulaData"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 11 "SetupCardUpdate"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 12 "GetPreparedCardUpdateEulaDataSize"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 13 "GetPreparedCardUpdateEulaData"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 14 "SetupCardUpdateViaSystemUpdater"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 15 "HasReceived"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *ns-upd-recv*) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 16 "RequestReceiveSystemUpdate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (setq *ns-upd-recv* 1)
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 17 "GetReceiveProgress"
  :outs ((out-raw (bytes #x10 8)))
  (let ((sz (if (= *ns-upd-recv* 1) #x100000 0)))
    (out-put out-raw 8 sz)
    (out-put (+ out-raw 8) 8 sz))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 18 "ApplyReceivedUpdate"
  (when (= *ns-upd-recv* 1)
    (setq *ns-upd-applied* 1 *ns-upd-recv* 0))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 19 "GetReceivedEulaDataSize"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 20 "GetReceivedEulaData"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 21 "SetupToReceiveSystemUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 22 "RequestCheckLatestUpdateIncludesRebootlessUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 0 "GetBackgroundNetworkUpdateState"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *ns-upd-bg-state*) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 1 "OpenSystemUpdateControl"
  :out-objects ((out-obj0 "nn::ns::detail::ISystemUpdateControl"))
  (sysmisc-give out-obj0 "nn::ns::detail::ISystemUpdateControl"))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 2 "NotifyExFatDriverRequired"
  (setq *ns-upd-exfat* 1)
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 3 "ClearExFatDriverStatusForDebug"
  (setq *ns-upd-exfat* 0)
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 4 "RequestBackgroundNetworkUpdate"
  (setq *ns-upd-bg-state* 1)
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 5 "NotifyBackgroundNetworkUpdate"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 6 "NotifyExFatDriverDownloadedForDebug"
  (setq *ns-upd-exfat* 2)
  rc-ok)

;; UNVERIFIED: persistent notification event shared across repeated calls
(defipc-command "nn::ns::detail::ISystemUpdateInterface" 9 "GetSystemUpdateNotificationEventForContentDelivery"
  :out-handles ((out-handle0 copy))
  (when (= *ns-upd-notif-ev* event-max) (setq *ns-upd-notif-ev* (event-new 0)))
  (if (= *ns-upd-notif-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *ns-upd-notif-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 10 "NotifySystemUpdateForContentDelivery"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 11 "PrepareShutdown"
  (setq *ns-upd-shutdown* 1)
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 16 "DestroySystemUpdateTask"
  (setq *ns-upd-bg-state* 0)
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 17 "RequestSendSystemUpdate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 18 "GetSendSystemUpdateProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7988 "GetDynamicRightsInterface"
  :out-objects ((iface "nn::ns::detail::IDynamicRightsInterface"))
  (misc-give iface "nn::ns::detail::IDynamicRightsInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7989 "GetReadOnlyApplicationControlDataInterface"
  :out-objects ((iface "nn::ns::detail::IReadOnlyApplicationControlDataInterface"))
  (misc-give iface "nn::ns::detail::IReadOnlyApplicationControlDataInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7991 "GetReadOnlyApplicationRecordInterface"
  :out-objects ((iface "nn::ns::detail::IReadOnlyApplicationRecordInterface"))
  (misc-give iface "nn::ns::detail::IReadOnlyApplicationRecordInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7992 "GetECommerceInterface"
  :out-objects ((iface "nn::ns::detail::IECommerceInterface"))
  (misc-give iface "nn::ns::detail::IECommerceInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7993 "GetApplicationVersionInterface"
  :out-objects ((iface "nn::ns::detail::IApplicationVersionInterface"))
  (misc-give iface "nn::ns::detail::IApplicationVersionInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7994 "GetFactoryResetInterface"
  :out-objects ((iface "nn::ns::detail::IFactoryResetInterface"))
  (misc-give iface "nn::ns::detail::IFactoryResetInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7995 "GetAccountProxyInterface"
  :out-objects ((iface "nn::ns::detail::IAccountProxyInterface"))
  (misc-give iface "nn::ns::detail::IAccountProxyInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7996 "GetApplicationManagerInterface"
  :out-objects ((iface "nn::ns::detail::IApplicationManagerInterface"))
  (misc-give iface "nn::ns::detail::IApplicationManagerInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7997 "GetDownloadTaskInterface"
  :out-objects ((iface "nn::ns::detail::IDownloadTaskInterface"))
  (misc-give iface "nn::ns::detail::IDownloadTaskInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7998 "GetContentManagementInterface"
  :out-objects ((iface "nn::ns::detail::IContentManagementInterface"))
  (misc-give iface "nn::ns::detail::IContentManagementInterface"))

(defipc-command "nn::ns::detail::IServiceGetterInterface" 7999 "GetDocumentInterface"
  :out-objects ((iface "nn::ns::detail::IDocumentInterface"))
  (misc-give iface "nn::ns::detail::IDocumentInterface"))
