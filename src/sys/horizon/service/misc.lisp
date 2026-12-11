;;;; misc.lisp - nfp:user, nfc:user, aoc:u, pctl, lm, friend, bcat, ns, prepo, chat:u, ntc, stpl:u, ectx:aw, psm, mm:u, nim:eca, irs, btm:u and olsc:u: the small services of a console offline, with no NFC device.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]; its
;;;; pctl part as commit 9d371eb8 has it, before ScarletNX answered nn::pctl
;;;; natively; its lm, friend, bcat, ns, chat, ntc, streamplay, ectx, psm,
;;;; mm:u, nim:eca, irs, btm:u and olsc:u parts as commit 6954af42 have them;
;;;; its prepo part as commit bd22eecaf8 has it), which is ported from
;;;; Eden (src/core/hle/service/nfc/, aoc/addon_content_manager.cpp,
;;;; aoc/purchase_event_manager.cpp, pctl/parental_control_service.cpp,
;;;; lm/lm.cpp, friend/friend_interface.cpp, bcat/, ns/, prepo/prepo.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's misc.swipc and pctl.swipc first declared them (src/sys/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * nfp:user and nfc:user: CreateUserInterface gives an IUser. Its
;;;;     state (the object's data) is 0 until Initialize, 1 after, 0 after
;;;;     Finalize; GetState reads it. There is no device: each command on a
;;;;     device is DeviceNotFound once initialized, else nfp's NfcDisabled or
;;;;     nfc's NfcNotInitialized. GetDeviceState is Finalized (6). NFC is
;;;;     enabled. AttachAvailabilityChangeEvent gives an event that nothing
;;;;     signals.
;;;;   * aoc:u: the program has no add-on content (the kit reads no DLC):
;;;;     the counts are 0, a list from 0 lists nothing and a list from past
;;;;     the end is am's TitleIdNotFound (the offset read unsigned, as the
;;;;     console reads it). The base id: the application's id less its low
;;;;     13 bits, and 0x1000 (the SDK's default, with no control.nacp read);
;;;;     another application's too. The list changed and purchased events
;;;;     are never signaled. PopPurchasedProductInfo: none
;;;;     (NoPurchasedProductInfoAvailable). The contents authorization token
;;;;     needs a network: NoInternetConnection.
;;;;   * pctl, pctl:a, pctl:s, pctl:r: no parental controls set. The
;;;;     commands with no body answer success and zeros: nothing is
;;;;     restricted, the safety level is none and free communication is
;;;;     permitted. Stereo vision is permitted. The play timer's display is
;;;;     NotConfigured (7 in its first byte; zeros read as TimesUp). The
;;;;     events are never signaled.
;;;;   * lm: OpenLogger gives an ILogger (a stub gave no object, and a
;;;;     program then stopped). Its Log writes the packet's text to the log, with
;;;;     the file and the line when the packet has them, and answers
;;;;     success. SetDestination and each other command lm does not
;;;;     declare answer success.
;;;;
;;;;   * friend:u, friend:v, friend:a: an offline console has no friends.
;;;;     IFriendService keeps one completion event per object:
;;;;     GetCompletionEvent returns a handle to it, and every other
;;;;     request signals it at once before returning; CheckFriendListAvailability
;;;;     answers true, GetPlayHistoryRegistrationKey fills zeros, and
;;;;     INotificationService Pop answers account's NoNotifications (124-15).
;;;;   * bcat:u, bcat:a: sync completes at once with an empty cache:
;;;;     IDeliveryCacheProgressService gives a signaled event and
;;;;     DeliveryCacheProgressStatus Done (9), and IDeliveryCacheFileService
;;;;     Open answers NotFound (122-2).
;;;;   * ns:am2, ns:ec, ns:rid, ns:rt, ns:web, ns:ro: IServiceGetterInterface
;;;;     hands out each sub-interface (whose commands answer success).
;;;;   * prepo:u, prepo:a, prepo:a2, prepo:m, prepo:s: play reports are kept
;;;;     nowhere (GetTransmissionStatus and GetSystemSessionId answer 0);
;;;;     user agreement check defaults disabled and toggles via
;;;;     IsUserAgreementCheckEnabled / SetUserAgreementCheckEnabled;
;;;;     SendReportWithUser returns a finished IAsyncContext (signaled event).
;;;;   * chat:u: OpenUserShim gives an IUserShimScopedObject; GetChattingEvent
;;;;     gives an unsignaled event.
;;;;   * ntc: OpenEnsureNetworkClockAvailabilityService gives an
;;;;     IEnsureNetworkClockAvailabilityService whose task finishes at once
;;;;     (GetFinishNotificationEvent gives a signaled event, IsProcessing
;;;;     answers false, GetServerTime answers POSIX seconds from
;;;;     TIME-WALL-SECONDS).
;;;;   * stpl:u: OpenUserShim gives an IUserShimScopedObject; work buffer
;;;;     sizes agree with GetRequiredMemorySize (3 * 0x1000 per guest, 0x1000
;;;;     each for first/second/third) and GetHidSharedMemory returns a 0x40000
;;;;     read-only shared memory handle with HidSharedMemoryConfig {0x40000, 0}.
;;;;   * ectx:aw: CreateContextRegistrar gives an IContextRegistrar (whose
;;;;     commands answer success quietly).
;;;;   * psm: full battery (100%) on regular charger (1); OpenSession gives
;;;;     an IPsmSession whose BindStateChangeEvent gives an unsignaled event.
;;;;   * mm:u: up to 64 clock requests per fixed table across sessions
;;;;     (Initialize/Old, Finalize/Old, SetAndWait/Old, Get/Old); an overflow
;;;;     keeps issuing monotonic ids that read back 0.
;;;;   * nim:eca: CreateServerInterface and CreateServerInterface2 give an
;;;;     IShopServiceAccessServer; CreateAccessorInterface gives an
;;;;     IShopServiceAccessor.
;;;;   * irs: GetIrsensorSharedMemoryHandle lazily allocates a 0x8000
;;;;     read-only shared memory slot with no IR camera writes.
;;;;   * btm:u: GetCore gives an IBtmUserCore whose BLE events succeed with
;;;;     an unsignaled event.
;;;;   * olsc:u: Initialize marks the session open; VerifySaveDataBackupLicenseAsync
;;;;     returns an IAsyncResult with MembershipRequired (124-5113) and a
;;;;     signaled event; GetSaveDataBackupSetting reads 0.
;;;;
;;;; Results: Switchbrew "Error codes": nfp 115, bcat 122, account 124, nfc 127,
;;;; am 128, ec 164, nifm 110; olsc 179 ([SCARLETNX] result_codes.inc).

(in-package :sys.horizon.service)

(defconstant rc-nfp-device-not-found #x8073)       ; 115-64 DeviceNotFound
(defconstant rc-nfp-nfc-disabled #xA073)           ; 115-80 NfcDisabled
(defconstant rc-nfc-device-not-found #x807F)       ; 127-64 DeviceNotFound
(defconstant rc-nfc-not-initialized #x9A7F)        ; 127-77 NfcNotInitialized
(defconstant rc-am-title-id-not-found #x4A80)      ; 128-37 TitleIdNotFound
(defconstant rc-account-no-notifications #x1E7C)   ; 124-15 NoNotifications
(defconstant rc-bcat-not-found #x47A)              ; 122-2 NotFound
(defconstant rc-ec-no-purchased-product #x320A4)   ; 164-400 NoPurchasedProductInfoAvailable
(defconstant rc-nifm-no-internet #x2586E)          ; 110-300 NoInternetConnection
(defconstant rc-olsc-null-argument #xC8B3)         ; 179-100 NullArgument
(defconstant rc-olsc-not-initialized #xCAB3)       ; 179-101 NotInitialized
(defconstant rc-account-membership-required #x27F27C) ; 124-5113 MembershipRequired
(defconstant rc-capsrv-album-out-of-range #x10CE)    ; 206-8 AlbumOutOfRange (UNVERIFIED)
(defconstant nfc-finalized 6)                      ; nn::nfp::DeviceState of a device that is not there
(defconstant pctl-play-timer-not-configured 7)
(defconstant bcat-progress-done 9)                 ; nn::bcat::DeliveryCacheProgressStatus::Done
(defconstant psm-charger-regular 1)                ; nn::psm::ChargerType::RegularCharger
(defconstant +caps-rgba-bytes+ (* 1280 720 4))     ; 1280x720 RGBA screenshot size (UNVERIFIED)

(defun misc-zero-buf (addr size)
  "zero guest buffer [ADDR, ADDR + SIZE) when ADDR is non-zero"
  (declare (type (unsigned-byte 64) addr size))
  (when (/= addr 0) (dotimes (i size) (ww8 (+ addr i) 0)))
  nil)

(defun misc-zero-raw (off n)
  "write N zero bytes at raw reply offset OFF"
  (declare (type (unsigned-byte 32) off n))
  (dotimes (i n) (out-put (+ off i) 1 0))
  nil)

;; an object of IFACE out into VAR -> the result
(defmacro misc-give (var iface)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) (aref *obj-name* self))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max)
           rc-out-of-handles
           (progn (setf (aref *obj-data* ,o) 0) (setq ,var (+ ,o 1)) rc-ok)))))

;; a new event for one handle into VAR -> the result
(defmacro misc-event (var &optional (signaled 0))
  `(progn (setq ,var (event-give ,signaled)) (if (= ,var 0) rc-out-of-handles rc-ok)))

;; a read-only shared memory of SIZE bytes lazily allocated into SLOT, its handle into VAR -> the result
(defmacro misc-shm (var slot size)
  `(progn
     (when (= ,slot shm-max)
       (setq ,slot (shm-new ,size 1)))
     (setq ,var (if (= ,slot shm-max) 0 (shm-new-handle ,slot)))
     (if (= ,var 0) rc-out-of-handles rc-ok)))

;;; ---- nfp and nfc: no device -----------------------------------------------------------------------

(defun nfp-device (self)
  "what an nfp command on a device answers: there is none"
  (declare (type (unsigned-byte 32) self))
  (if (/= (aref *obj-data* self) 0) rc-nfp-device-not-found rc-nfp-nfc-disabled))

(defun nfc-device (self)
  (declare (type (unsigned-byte 32) self))
  (if (/= (aref *obj-data* self) 0) rc-nfc-device-not-found rc-nfc-not-initialized))

(defipc-command "nn::nfp::detail::IUserManager" 0 "CreateUserInterface"
  :out-objects ((user "nn::nfp::detail::IUser"))
  (misc-give user "nn::nfp::detail::IUser"))

(defipc-command "nn::nfc::detail::IUserManager" 0 "CreateUserInterface"
  :out-objects ((user "nn::nfc::detail::IUser"))
  (misc-give user "nn::nfc::detail::IUser"))

(defipc-command "nn::nfp::detail::IUser" 0 "Initialize"
  :args ((applet-resource-user-id u64) (pid pid))
  :buffers ((mcu-version-data #x5))
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::nfp::detail::IUser" 1 "Finalize"
  (setf (aref *obj-data* self) 0) rc-ok)

(defipc-command "nn::nfp::detail::IUser" 2 "ListDevices"
  :buffers ((devices #xA (bytes 8)))
  :outs ((count i32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 3 "StartDetection"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 4 "StopDetection"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 5 "Mount"
  :args ((device-handle "nn::nfc::DeviceHandle") (model-type u32) (mount-target u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 6 "Unmount"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 7 "OpenApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle") (access-id u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 8 "GetApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((data #x6))
  :outs ((size u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 9 "SetApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((data #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 10 "Flush"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 11 "Restore"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 12 "CreateApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle") (access-id u32))
  :buffers ((data #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 13 "GetTagInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x58)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 14 "GetRegisterInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x100)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 15 "GetCommonInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x40)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 16 "GetModelInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x40)))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 17 "AttachActivateEvent"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :out-handles ((event copy))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 18 "AttachDeactivateEvent"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :out-handles ((event copy))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 19 "GetState"
  :outs ((state u32))
  (setq state (aref *obj-data* self)) rc-ok)

(defipc-command "nn::nfp::detail::IUser" 20 "GetDeviceState"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((state u32))
  (setq state nfc-finalized) rc-ok)

(defipc-command "nn::nfp::detail::IUser" 21 "GetNpadId"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((npad-id u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 22 "GetApplicationAreaSize"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((size u32))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 23 "AttachAvailabilityChangeEvent"
  :out-handles ((event copy))
  (misc-event event))

(defipc-command "nn::nfp::detail::IUser" 24 "RecreateApplicationArea"
  :args ((device-handle "nn::nfc::DeviceHandle") (access-id u32))
  :buffers ((data #x5))
  (nfp-device self))

(defipc-command "nn::nfp::detail::IUser" 25 "StartDetectionWithFilter"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfp-device self))

(defipc-command "nn::nfc::detail::IUser" 0 "InitializeOld"
  :args ((applet-resource-user-id u64) (pid pid))
  :buffers ((mcu-version-data #x5))
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1 "FinalizeOld"
  (setf (aref *obj-data* self) 0) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 2 "GetStateOld"
  :outs ((state u32))
  (setq state (aref *obj-data* self)) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 3 "IsNfcEnabledOld"
  :outs ((enabled b8))
  (setq enabled 1) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 400 "Initialize"
  :args ((applet-resource-user-id u64) (pid pid))
  :buffers ((mcu-version-data #x5))
  (setf (aref *obj-data* self) 1) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 401 "Finalize"
  (setf (aref *obj-data* self) 0) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 402 "GetState"
  :outs ((state u32))
  (setq state (aref *obj-data* self)) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 403 "IsNfcEnabled"
  :outs ((enabled b8))
  (setq enabled 1) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 404 "ListDevices"
  :buffers ((devices #xA (bytes 8)))
  :outs ((count i32))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 405 "GetDeviceState"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((state u32))
  (setq state nfc-finalized) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 406 "GetNpadId"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :outs ((npad-id u32))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 407 "AttachAvailabilityChangeEvent"
  :out-handles ((event copy))
  (misc-event event))

(defipc-command "nn::nfc::detail::IUser" 408 "StartDetection"
  :args ((device-handle "nn::nfc::DeviceHandle") (protocol u32))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 409 "StopDetection"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 410 "GetTagInfo"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :buffers ((info #x1A (bytes #x58)))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 411 "AttachActivateEvent"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :out-handles ((event copy))
  (nfc-device self))

(defipc-command "nn::nfc::detail::IUser" 412 "AttachDeactivateEvent"
  :args ((device-handle "nn::nfc::DeviceHandle"))
  :out-handles ((event copy))
  (nfc-device self))

;;; ---- aoc:u: no add-on content -----------------------------------------------------------------------

(defun aoc-base-id (application)
  "the add-on content base id of APPLICATION: the SDK's default, with no control.nacp read"
  (declare (type (unsigned-byte 64) application))
  (+ (logand application #xFFFFFFFFFFFFE000) #x1000))

(defun aoc-list (offset)
  "a list from OFFSET of no add-on content -> the result"
  (declare (type (signed-byte 32) offset))
  (if (/= offset 0) rc-am-title-id-not-found rc-ok))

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

;;; ---- pctl: no parental controls set -------------------------------------------------------------

(defun pctl-play-timer (off)
  "the play timer's display at OFF of the reply as nobody configured it"
  (declare (type (unsigned-byte 32) off))
  (out-put off 8 pctl-play-timer-not-configured)
  (out-put (+ off 8) 8 0)
  (out-put (+ off 16) 8 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlServiceFactory" 0 "CreateService"
  :args ((pid pid))
  :out-objects ((service "nn::pctl::detail::ipc::IParentalControlService"))
  (misc-give service "nn::pctl::detail::ipc::IParentalControlService"))

(defipc-command "nn::pctl::detail::ipc::IParentalControlServiceFactory" 1 "CreateServiceWithoutInitialize"
  :args ((pid pid))
  :out-objects ((service "nn::pctl::detail::ipc::IParentalControlService"))
  (misc-give service "nn::pctl::detail::ipc::IParentalControlService"))

;; UNVERIFIED: unrestricted parental controls answers matching ScarletNX pctl
(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1 "Initialize"
  (setf (aref *obj-data* self) 1)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1001 "CheckFreeCommunicationPermission"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1002 "ConfirmLaunchApplicationPermission"
  :args ((application-id "nn::ncm::ApplicationId") (nacp-flag b8))
  :buffers ((restriction-bitset #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1003 "ConfirmResumeApplicationPermission"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1004 "ConfirmSnsPostPermission"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1006 "IsRestrictionTemporaryUnlocked"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1010 "IsRestrictedSystemSettingsEntered"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1012 "GetRestrictedFeatures"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1013 "ConfirmStereoVisionPermission"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1014 "ConfirmPlayableApplicationVideoOld"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1015 "ConfirmPlayableApplicationVideo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1016 "ConfirmShowNewsPermission"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1017 "EndFreeCommunication"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1018 "IsFreeCommunicationAvailable"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1019 "ConfirmLaunchApplicationPermission_1019"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1031 "IsRestrictionEnabled"
  :outs ((enabled b8))
  (setq enabled 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1032 "GetSafetyLevel"
  :outs ((safety-level i32))
  (setq safety-level 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1033 "SetSafetyLevel"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1035 "GetCurrentSettings"
  :outs ((out-raw (bytes #x3 1)))
  (misc-zero-raw out-raw 3)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1039 "GetFreeCommunicationApplicationListCount"
  :outs ((count i32))
  (setq count 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1065 "IsStereoVisionPermitted"
  :outs ((permitted b8))
  (setq permitted 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1403 "IsPairingActive"
  :outs ((active b8))
  (setq active 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1432 "GetSynchronizationEvent"
  :out-handles ((event copy))
  (misc-event event))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1453 "IsPlayTimerEnabled"
  :outs ((enabled b8))
  (setq enabled 0)
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1457 "GetPlayTimerEventToRequestSuspension"
  :out-handles ((event copy))
  (misc-event event))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1459 "GetPlayTimerRemainingTimeDisplayInfo"
  :outs ((info "nn::pctl::PlayTimerRemainingTimeDisplayInfo"))
  (pctl-play-timer info))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1460 "Unknown1460"
  :args ((unknown u8))
  :outs ((info "nn::pctl::PlayTimerRemainingTimeDisplayInfo"))
  (pctl-play-timer info))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1473 "GetUnlinkedEvent"
  :out-handles ((event copy))
  (misc-event event))

;;; ---- lm: the program's log, to the kit's -----------------------------------------------------------

(defconstant lm-header #x18)        ; a log packet's header: its payload's size at 0x14
(defconstant lm-text-max 1000)      ; ScarletNX's LM_TEXT: the text kept of one packet
(defconstant lm-chunk-line 3)       ; nn::lm's LogDataChunkKey: the line, the text, the file
(defconstant lm-chunk-text 2)
(defconstant lm-chunk-file 4)

(defun lm-log (msg size)
  "the text of the log packet at MSG of SIZE bytes, with its file and line when it has them, to the log. The fields
   after the header are a type byte, a ULEB128 size and the data; each text field, in order, up to LM-TEXT-MAX bytes"
  (declare (type (unsigned-byte 64) msg size))
  (when (>= size lm-header)
    (let* ((end (+ msg lm-header (min (wr32 (+ msg #x14)) (- size lm-header))))
           (p (+ msg lm-header))
           (top *stage-top*)
           (buf (stage-alloc lm-text-max))
           (tn 0) (file 0) (fn 0) (line 0) (stop 0))
      (declare (type (unsigned-byte 64) end p tn file fn line) (type (unsigned-byte 32) top buf stop))
      (loop while (and (< p end) (= stop 0)) do
        (let ((ty (wr8 p)) (n 0) (shift 0) (more 1))
          (declare (type (unsigned-byte 64) n shift more ty))
          (setq p (+ p 1))
          (loop while (and (< p end) (< shift 35) (= more 1)) do
            (let ((b (wr8 p)))
              (declare (type (unsigned-byte 64) b))
              (setq n (logior n (ash (logand b #x7F) shift)) shift (+ shift 7) p (+ p 1))
              (when (= (logand b #x80) 0) (setq more 0))))
          (if (> n (- end p))
              (setq stop 1)
              (progn
                (cond ((= ty lm-chunk-text)
                       (let ((k (min n (- lm-text-max tn))))
                         (declare (type (unsigned-byte 64) k))
                         (when (/= buf 0)
                           (dotimes (i k) (mem-write 8 (+ buf tn i) (wr8 (+ p i)))))
                         (setq tn (+ tn k))))
                      ((= ty lm-chunk-file) (setq file p fn (min n lm-text-max)))
                      ((and (= ty lm-chunk-line) (>= n 4)) (setq line (wr32 p))))
                (setq p (+ p n))))))
      ;; the newlines and NULs at the text's end go. The text is staged in the flat space, where the log reads it
      (loop while (and (> tn 0) (/= buf 0)
                       (or (= (mem-read 8 (+ buf tn -1)) 10) (= (mem-read 8 (+ buf tn -1)) 0)))
            do (setq tn (- tn 1)))
      (when (and (> tn 0) (/= buf 0))
        (let ((fbuf (if (= fn 0) 0 (stage-alloc (wrap 32 fn)))))
          (declare (type (unsigned-byte 32) fbuf))
          (if (= fbuf 0)
              (say 1 "lm: " (text buf (wrap 32 tn)))
              (progn
                (dotimes (i fn) (mem-write 8 (+ fbuf i) (wr8 (+ file i))))
                (say 1 "lm: " (text buf (wrap 32 tn)) " (" (text fbuf (wrap 32 fn)) ":" (udec line) ")")))))
      (setq *stage-top* top)))
  nil)

(defipc-command "nn::lm::ILogService" 0 "OpenLogger"
  :args ((pid pid))
  :out-objects ((logger "nn::lm::ILogger"))
  (misc-give logger "nn::lm::ILogger"))

;; SetDestination (1), which misc.swipc did not declare, answers success as each undeclared command of lm does
(defipc-command "nn::lm::ILogger" 0 "Log"
  :buffers ((message #x21))
  (lm-log message message-size) rc-ok)

;;; ---- friend: offline, completion event signaled per request ----------------------------------------

(declaim (type (simple-array (unsigned-byte 32) (128)) *friend-ev*))
(defparameter *friend-ev* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))

(defun friend-ev-gc ()
  "release completion events of IFriendService objects whose last reference went"
  (dotimes (i obj-max)
    (when (and (/= (aref *friend-ev* i) 0) (= (aref *obj-refs* i) 0))
      (event-unref (- (aref *friend-ev* i) 1))
      (setf (aref *friend-ev* i) 0)))
  nil)

(defun friend-create (self)
  "a new IFriendService object with its own completion event -> (+ 1 object), or 0"
  (declare (type (unsigned-byte 32) self))
  (friend-ev-gc)
  (let ((o (obj-new (iface-of "nn::friends::detail::ipc::IFriendService") (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max)
        0
        (let ((e (event-new 0)))
          (declare (type (unsigned-byte 32) e))
          (if (= e event-max)
              (progn (obj-unref o) 0)
              (progn (setf (aref *friend-ev* o) (+ e 1))
                     (+ o 1)))))))

(defun friend-done (self)
  "signal IFriendService SELF's completion event, as every request except GetCompletionEvent does"
  (declare (type (unsigned-byte 32) self))
  (let ((ev (aref *friend-ev* self)))
    (declare (type (unsigned-byte 32) ev))
    (when (> ev 0) (event-signal (- ev 1))))
  nil)

(defipc-command "nn::friends::detail::ipc::IServiceCreator" 0 "CreateFriendService"
  :out-objects ((service "nn::friends::detail::ipc::IFriendService"))
  (setq service (friend-create self))
  (if (= service 0) rc-out-of-handles rc-ok))

(defipc-command "nn::friends::detail::ipc::IServiceCreator" 1 "CreateNotificationService"
  :args ((uid "nn::account::Uid"))
  :out-objects ((service "nn::friends::detail::ipc::INotificationService"))
  (misc-give service "nn::friends::detail::ipc::INotificationService"))

(defipc-command "nn::friends::detail::ipc::IServiceCreator" 2 "CreateDaemonSuspendSessionService"
  :out-objects ((service "nn::friends::detail::ipc::IDaemonSuspendSessionService"))
  (misc-give service "nn::friends::detail::ipc::IDaemonSuspendSessionService"))

(defipc-command "nn::friends::detail::ipc::IFriendService" 0 "GetCompletionEvent"
  :out-handles ((event copy))
  (let ((ev (aref *friend-ev* self)))
    (declare (type (unsigned-byte 32) ev))
    (if (= ev 0)
        rc-out-of-handles
        (progn (setq event (event-new-handle (- ev 1)))
               (if (= event 0) rc-out-of-handles rc-ok)))))

(defipc-command "nn::friends::detail::ipc::IFriendService" 1 "Cancel"
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10100 "GetFriendListIds"
  :args ((offset i32) (uid "nn::account::Uid") (filter "nn::friends::detail::ipc::SizedFriendFilter") (pid pid))
  :buffers ((ids #xA (bytes 8)))
  :outs ((count i32))
  (setq count 0) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10101 "GetFriendList"
  :args ((offset i32) (uid "nn::account::Uid") (filter "nn::friends::detail::ipc::SizedFriendFilter") (pid pid))
  :buffers ((friends #x6 (bytes #x200)))
  :outs ((count i32))
  (setq count 0) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10102 "UpdateFriendInfo"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((ids #x9 (bytes 8)) (friends #x6 (bytes #x200)))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10120 "CheckFriendListAvailability"
  :args ((uid "nn::account::Uid"))
  :outs ((available b8))
  (setq available 1) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10121 "EnsureFriendListAvailable"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10400 "GetBlockedUserListIds"
  :args ((offset i32) (uid "nn::account::Uid"))
  :buffers ((ids #xA (bytes 8)))
  :outs ((count i32))
  (setq count 0) (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10420 "CheckBlockedUserListAvailability"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1)
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10421 "EnsureBlockedUserListAvailable"
  :args ((in-raw (bytes #x10 8)))
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10600 "DeclareOpenOnlinePlaySession"
  :args ((uid "nn::account::Uid"))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10601 "DeclareCloseOnlinePlaySession"
  :args ((uid "nn::account::Uid"))
  (friend-done self) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10700 "GetPlayHistoryRegistrationKey"
  :args ((include-local b8) (uid "nn::account::Uid"))
  :buffers ((key #x1A (bytes #x40)))
  (misc-zero-buf key key-size)
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10701 "GetPlayHistoryRegistrationKeyWithNetworkServiceAccountId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1A))
  (misc-zero-buf buf0 buf0-size)
  (friend-done self)
  rc-ok)

(defipc-command "nn::friends::detail::ipc::INotificationService" 0 "GetEvent"
  :out-handles ((event copy))
  (misc-event event))

(defipc-command "nn::friends::detail::ipc::INotificationService" 2 "Pop"
  :outs ((info "nn::friends::detail::ipc::SizedNotificationInfo"))
  rc-account-no-notifications)

;;; ---- bcat: synchronized at once, the cache empty --------------------------------------------------

(defipc-command "nn::bcat::detail::ipc::IServiceCreator" 0 "CreateBcatService"
  :args ((pid pid))
  :out-objects ((service "nn::bcat::detail::ipc::IBcatService"))
  (misc-give service "nn::bcat::detail::ipc::IBcatService"))

(defipc-command "nn::bcat::detail::ipc::IServiceCreator" 1 "CreateDeliveryCacheStorageService"
  :args ((pid pid))
  :out-objects ((service "nn::bcat::detail::ipc::IDeliveryCacheStorageService"))
  (misc-give service "nn::bcat::detail::ipc::IDeliveryCacheStorageService"))

(defipc-command "nn::bcat::detail::ipc::IServiceCreator" 2 "CreateDeliveryCacheStorageServiceWithApplicationId"
  :args ((application-id "nn::ApplicationId"))
  :out-objects ((service "nn::bcat::detail::ipc::IDeliveryCacheStorageService"))
  (misc-give service "nn::bcat::detail::ipc::IDeliveryCacheStorageService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 10100 "RequestSyncDeliveryCache"
  :out-objects ((progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))
  (misc-give progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 10101 "RequestSyncDeliveryCacheWithDirectoryName"
  :args ((directory-name "nn::bcat::DirectoryName"))
  :out-objects ((progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))
  (misc-give progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 20100 "RequestSyncDeliveryCacheWithApplicationId"
  :args ((application-id "nn::ApplicationId") (unknown u32))
  :out-objects ((progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))
  (misc-give progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 20101 "RequestSyncDeliveryCacheWithApplicationIdAndDirectoryName"
  :args ((application-id "nn::ApplicationId") (unknown u32) (directory-name "nn::bcat::DirectoryName"))
  :out-objects ((progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))
  (misc-give progress "nn::bcat::detail::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 20300 "GetDeliveryCacheStorageUpdateNotifier"
  :args ((application-id "nn::ApplicationId"))
  :out-objects ((notifier "nn::bcat::detail::ipc::INotifierService"))
  (misc-give notifier "nn::bcat::detail::ipc::INotifierService"))

(defipc-command "nn::bcat::detail::ipc::IBcatService" 20301 "RequestSuspendDeliveryTask"
  :args ((application-id "nn::ApplicationId"))
  :out-objects ((suspension "nn::bcat::detail::ipc::IDeliveryTaskSuspensionService"))
  (misc-give suspension "nn::bcat::detail::ipc::IDeliveryTaskSuspensionService"))

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheProgressService" 0 "GetEvent"
  :out-handles ((event copy))
  (setq event (event-give 1)) (if (= event 0) rc-out-of-handles rc-ok))

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheProgressService" 1 "GetImpl"
  :buffers ((impl #x1A (bytes #x200)))
  (dotimes (i impl-size) (ww8 (+ impl i) 0))
  (when (>= impl-size 4) (ww32 impl bcat-progress-done))
  rc-ok)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheStorageService" 0 "CreateFileService"
  :out-objects ((file "nn::bcat::detail::ipc::IDeliveryCacheFileService"))
  (misc-give file "nn::bcat::detail::ipc::IDeliveryCacheFileService"))

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheStorageService" 1 "CreateDirectoryService"
  :out-objects ((directory "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService"))
  (misc-give directory "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService"))

;; UNVERIFIED: empty delivery cache enumerations and not-found file reads
(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheStorageService" 10 "EnumerateDeliveryCacheDirectory"
  :buffers ((directories #x6 (bytes #x20)))
  :outs ((count i32))
  (misc-zero-buf directories directories-size)
  (setq count 0)
  rc-ok)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheFileService" 0 "Open"
  :args ((directory-name "nn::bcat::DirectoryName") (file-name "nn::bcat::FileName"))
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheFileService" 1 "Read"
  :args ((offset i64))
  :buffers ((data #x6))
  :outs ((size u64))
  (setq size 0)
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheFileService" 2 "GetSize"
  :outs ((size i64))
  (setq size 0)
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheFileService" 3 "GetDigest"
  :outs ((digest "nn::bcat::Digest"))
  (misc-zero-raw digest 16)
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::INotifierService" 0 "GetEvent"
  :out-handles ((event copy))
  (misc-event event))

;;; ---- ns: sub-interfaces whose commands answer success ---------------------------------------------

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

;;; ---- prepo: play reports kept nowhere, fixed scalar state -----------------------------------------

(declaim (type (unsigned-byte 8) *prepo-agreement-check*)
         (type (unsigned-byte 64) *prepo-operation-mode*)
         (type (unsigned-byte 32) *prepo-report-count*))
(defparameter *prepo-agreement-check* 0)
(defparameter *prepo-operation-mode* 0)
(defparameter *prepo-report-count* 0)

(defun prepo-reset ()
  "reset prepo service state to factory defaults"
  (setq *prepo-agreement-check* 0 *prepo-operation-mode* 0 *prepo-report-count* 0)
  nil)

(defun prepo-save-report ()
  "record a play report submission against the fixed counter without allocating"
  (setq *prepo-report-count* (wrap 32 (+ *prepo-report-count* 1)))
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10100 "SaveReportOld"
  :args ((pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10101 "SaveReportWithUserOld"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10102 "SaveReportOld2"
  :args ((pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10103 "SaveReportWithUserOld2"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10104 "SaveReportOld3"
  :args ((pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10105 "SaveReportWithUserOld3"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10106 "SaveReport"
  :args ((pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10107 "SaveReportWithUser"
  :args ((uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

;; UNVERIFIED: prepo offline transmission, SendReport (22.0.0+) and storage usage queries
(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10200 "RequestImmediateTransmission"
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10300 "GetTransmissionStatus"
  :outs ((status i32))
  (setq status 0) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10400 "GetSystemSessionId"
  :outs ((id u64))
  (setq id 0) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10500 "SendReportWithUser"
  :args ((flag u8) (memory-size u32) (report-size u32) (uid "nn::account::Uid") (pid pid))
  :buffers ((event-id #x9))
  :handles ((report copy))
  :out-objects ((context "nn::prepo::detail::ipc::IAsyncContext"))
  (prepo-save-report)
  (misc-give context "nn::prepo::detail::ipc::IAsyncContext"))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 10501 "SendReport"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::prepo::detail::ipc::IAsyncContext"))
  :unsorted t
  (prepo-save-report)
  (misc-give out-obj0 "nn::prepo::detail::ipc::IAsyncContext"))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20100 "SaveSystemReportOld"
  :args ((application-id "nn::ApplicationId"))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20101 "SaveSystemReportWithUserOld"
  :args ((uid "nn::account::Uid") (application-id "nn::ApplicationId"))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20102 "SaveSystemReport"
  :args ((application-id "nn::ApplicationId"))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20103 "SaveSystemReportWithUser"
  :args ((uid "nn::account::Uid") (application-id "nn::ApplicationId"))
  :buffers ((event-id #x9) (report #x5))
  (prepo-save-report))

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 20200 "SetOperationMode"
  :args ((mode u64))
  (setq *prepo-operation-mode* mode) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30100 "ClearStorage"
  (setq *prepo-report-count* 0) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30200 "ClearStatistics"
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30300 "GetStorageUsage"
  :outs ((out-raw (bytes #x10 8)))
  (misc-zero-raw out-raw 16)
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 40100 "IsUserAgreementCheckEnabled"
  :outs ((enabled b8))
  (setq enabled *prepo-agreement-check*) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 40101 "SetUserAgreementCheckEnabled"
  :args ((enabled b8))
  (setq *prepo-agreement-check* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 90100 "GetStorageUsageOld"
  :outs ((system-used u64) (application-used u64))
  (setq system-used 0 application-used 0)
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IAsyncContext" 0 "GetSystemEvent"
  :out-handles ((event copy))
  (misc-event event 1))

(defipc-command "nn::prepo::detail::ipc::IAsyncContext" 1 "Cancel"
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IAsyncContext" 2 "GetResult"
  rc-ok)

;;; ---- chat: offline user shim ---------------------------------------------------------------------

(defipc-command "nn::chat::IUserService" 0 "OpenUserShim"
  :out-objects ((shim "nn::chat::IUserShimScopedObject"))
  (misc-give shim "nn::chat::IUserShimScopedObject"))

(defipc-command "nn::chat::IUserShimScopedObject" 1 "GetChattingEvent"
  :out-handles ((event copy))
  (misc-event event))

;;; ---- ntc: the network clock, with no network -----------------------------------------------------

(defipc-command "nn::ntc::detail::service::IStaticService" 0 "OpenEnsureNetworkClockAvailabilityService"
  :args ((event-clear-mode u32) (mode u32))
  :out-objects ((service "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService"))
  (misc-give service "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService"))

(defipc-command "nn::ntc::detail::service::IStaticService" 100 "SuspendAutonomicTimeCorrection"
  rc-ok)

(defipc-command "nn::ntc::detail::service::IStaticService" 101 "ResumeAutonomicTimeCorrection"
  rc-ok)

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 0 "StartTask"
  rc-ok)

;; signaled: the task is done the moment it starts
(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 1 "GetFinishNotificationEvent"
  :out-handles ((event copy))
  (misc-event event 1))

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 2 "GetResult"
  rc-ok)

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 3 "Cancel"
  rc-ok)

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 4 "IsProcessing"
  :outs ((processing b8))
  (setq processing 0)
  rc-ok)

(defipc-command "nn::ntc::detail::service::IEnsureNetworkClockAvailabilityService" 5 "GetServerTime"
  :outs ((time i64))
  (setq time (time-wall-seconds))
  rc-ok)

;;; ---- streamplay: agreed work-buffer sizes and HID shared memory ----------------------------------

(defconstant +stpl-work-buffer-size+ #x1000)
(defconstant +stpl-hid-shm-size+ #x40000)  ; as big as hid's: no guest ever appears in it

(declaim (type (unsigned-byte 32) *stpl-shm*))
(defparameter *stpl-shm* shm-max)

;; streamplay's part of SERVICES-RESET (hooks.lisp)
(defun stpl-reset ()
  "reset streamplay's shared memory slot to none"
  (setq *stpl-shm* shm-max)
  nil)

(defipc-command "nn::streamplay::IUserService" 0 "OpenUserShim"
  :args ((version u32))
  :out-objects ((shim "nn::streamplay::IUserShimScopedObject"))
  (misc-give shim "nn::streamplay::IUserShimScopedObject"))

(defipc-command "nn::streamplay::IUserShimScopedObject" 1 "GetRequiredMemorySize"
  :args ((type u8) (mode u8) (guests i32))
  :outs ((size u32))
  (setq size (wrap 32 (* guests 3 +stpl-work-buffer-size+)))
  rc-ok)

(defipc-command "nn::streamplay::IUserShimScopedObject" 9 "GetWorkBufferSizes"
  :args ((type u8) (mode u8))
  :outs ((common u64) (first u64) (second u64) (third u64))
  (setq common 0
        first +stpl-work-buffer-size+
        second +stpl-work-buffer-size+
        third +stpl-work-buffer-size+)
  rc-ok)

(defipc-command "nn::streamplay::IUserShimScopedObject" 300 "GetHidSharedMemory"
  :outs ((config "nn::streamplay::HidSharedMemoryConfig"))
  :out-handles ((memory copy))
  (let ((r (misc-shm memory *stpl-shm* +stpl-hid-shm-size+)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok)
      (out-put config 8 +stpl-hid-shm-size+)
      (out-put (+ config 8) 8 0))
    r))

;;; ---- ectx: error context registrar ---------------------------------------------------------------

(defipc-command "nn::err::context::IWriterForApplication" 0 "CreateContextRegistrar"
  :out-objects ((registrar "nn::err::context::IContextRegistrar"))
  (misc-give registrar "nn::err::context::IContextRegistrar"))

;;; ---- psm: full battery on regular charger --------------------------------------------------------

(defipc-command "nn::psm::IPsmServer" 0 "GetBatteryChargePercentage"
  :outs ((percentage u32))
  (setq percentage 100)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 1 "GetChargerType"
  :outs ((charger-type "nn::psm::ChargerType"))
  (setq charger-type psm-charger-regular)
  rc-ok)

;; UNVERIFIED: full regular-charger power/battery defaults
(defipc-command "nn::psm::IPsmServer" 4 "IsBatteryChargingEnabled"
  :outs ((enabled b8))
  (setq enabled 1)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 5 "AcquireControllerPowerSupply"
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 6 "ReleaseControllerPowerSupply"
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 7 "OpenSession"
  :out-objects ((session "nn::psm::IPsmSession"))
  (misc-give session "nn::psm::IPsmSession"))

(defipc-command "nn::psm::IPsmServer" 12 "GetBatteryVoltageState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 14 "IsEnoughPowerSupplied"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1)
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 16 "GetBatteryChargeInfoEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::psm::IPsmSession" 0 "BindStateChangeEvent"
  :out-handles ((event copy))
  (misc-event event))

;;; ---- mm:u: fixed clock-request table -------------------------------------------------------------

(defconstant mm-requests 64)

(declaim (type (simple-array (unsigned-byte 8) (64)) *mm-used*)
         (type (simple-array (unsigned-byte 32) (64)) *mm-obj* *mm-id* *mm-module* *mm-current*))
(defparameter *mm-used* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mm-obj* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mm-id* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mm-module* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mm-current* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

;; mm:u's part of SERVICES-RESET and OBJ-FREED (hooks.lisp)
(defun mm-reset ()
  "clear all mm:u clock requests"
  (dotimes (i mm-requests) (setf (aref *mm-used* i) 0))
  nil)

(defun mm-obj-freed (o)
  "drop clock requests owned by session O when its last reference goes"
  (declare (type (unsigned-byte 32) o))
  (when (= (aref *obj-iface* o) (iface-of "nn::mmnv::IRequest"))
    (dotimes (i mm-requests)
      (when (and (= (aref *mm-used* i) 1) (= (aref *mm-obj* i) o))
        (setf (aref *mm-used* i) 0))))
  nil)

(defun mm-find (self by-module key)
  "slot 0..MM-REQUESTS-1 for session SELF matching MODULE or ID KEY, or MM-REQUESTS"
  (declare (type (unsigned-byte 32) self by-module key))
  (dotimes (i mm-requests mm-requests)
    (when (and (= (aref *mm-used* i) 1)
               (= (aref *mm-obj* i) self)
               (= (if (/= by-module 0) (aref *mm-module* i) (aref *mm-id* i)) key))
      (return i))))

(defun mm-initialize (self module)
  "allocate a clock request for MODULE on session SELF -> its monotonic request id"
  (declare (type (unsigned-byte 32) self module))
  (let ((id (wrap 32 (+ (aref *obj-data* self) 1)))
        (slot (dotimes (i mm-requests mm-requests) (when (= (aref *mm-used* i) 0) (return i)))))
    (declare (type (unsigned-byte 32) id slot))
    (setf (aref *obj-data* self) id)
    (if (< slot mm-requests)
        (setf (aref *mm-used* slot) 1
              (aref *mm-obj* slot) self
              (aref *mm-id* slot) id
              (aref *mm-module* slot) module
              (aref *mm-current* slot) 0)
        (ipc-say 1 "mm:u: more than " (udec mm-requests) " clock requests, request " (udec id) " is not kept"))
    id))

(defun mm-finalize (self by-module key)
  (declare (type (unsigned-byte 32) self by-module key))
  (let ((slot (mm-find self by-module key)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot mm-requests) (setf (aref *mm-used* slot) 0)))
  rc-ok)

(defun mm-set (self by-module key setting)
  (declare (type (unsigned-byte 32) self by-module key setting))
  (let ((slot (mm-find self by-module key)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot mm-requests) (setf (aref *mm-current* slot) setting)))
  rc-ok)

(defun mm-get (self by-module key)
  (declare (type (unsigned-byte 32) self by-module key))
  (let ((slot (mm-find self by-module key)))
    (declare (type (unsigned-byte 32) slot))
    (if (< slot mm-requests) (aref *mm-current* slot) 0)))

(defipc-command "nn::mmnv::IRequest" 0 "InitializeOld"
  :args ((module "nn::mmnv::Module") (priority "nn::mmnv::Priority") (event-clear-mode u32))
  (mm-initialize self module)
  rc-ok)

(defipc-command "nn::mmnv::IRequest" 1 "FinalizeOld"
  :args ((module "nn::mmnv::Module"))
  (mm-finalize self 1 module))

(defipc-command "nn::mmnv::IRequest" 2 "SetAndWaitOld"
  :args ((module "nn::mmnv::Module") (min "nn::mmnv::Setting") (max "nn::mmnv::Setting"))
  (mm-set self 1 module min))

(defipc-command "nn::mmnv::IRequest" 3 "GetOld"
  :args ((module "nn::mmnv::Module"))
  :outs ((current "nn::mmnv::Setting"))
  (setq current (mm-get self 1 module))
  rc-ok)

(defipc-command "nn::mmnv::IRequest" 4 "Initialize"
  :args ((module "nn::mmnv::Module") (priority "nn::mmnv::Priority") (event-clear-mode u32))
  :outs ((request-id u32))
  (setq request-id (mm-initialize self module))
  rc-ok)

(defipc-command "nn::mmnv::IRequest" 5 "Finalize"
  :args ((request-id u32))
  (mm-finalize self 0 request-id))

(defipc-command "nn::mmnv::IRequest" 6 "SetAndWait"
  :args ((request-id u32) (min "nn::mmnv::Setting") (max "nn::mmnv::Setting"))
  (mm-set self 0 request-id min))

(defipc-command "nn::mmnv::IRequest" 7 "Get"
  :args ((request-id u32))
  :outs ((current "nn::mmnv::Setting"))
  (setq current (mm-get self 0 request-id))
  rc-ok)

;;; ---- nim:eca: shop access server offline ---------------------------------------------------------

(defipc-command "nn::nim::detail::IShopServiceAccessServerInterface" 0 "CreateServerInterface"
  :args ((pid pid) (size u64))
  :handles ((transfer-memory copy))
  :out-objects ((server "nn::nim::detail::IShopServiceAccessServer"))
  (misc-give server "nn::nim::detail::IShopServiceAccessServer"))

(defipc-command "nn::nim::detail::IShopServiceAccessServerInterface" 4 "IsLargeResourceAvailable"
  :args ((pid pid))
  :outs ((available b8))
  (setq available 0)
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAccessServerInterface" 5 "CreateServerInterface2"
  :args ((pid pid) (size u64))
  :handles ((transfer-memory copy))
  :out-objects ((server "nn::nim::detail::IShopServiceAccessServer"))
  (misc-give server "nn::nim::detail::IShopServiceAccessServer"))

(defipc-command "nn::nim::detail::IShopServiceAccessServer" 0 "CreateAccessorInterface"
  :args ((type u8))
  :out-objects ((accessor "nn::nim::detail::IShopServiceAccessor"))
  (misc-give accessor "nn::nim::detail::IShopServiceAccessor"))

;;; ---- irs: shared memory with no IR camera --------------------------------------------------------

(defconstant +irs-shm-size+ #x8000)

(declaim (type (unsigned-byte 32) *irs-shm*))
(defparameter *irs-shm* shm-max)

;; irs's part of SERVICES-RESET (hooks.lisp)
(defun irs-reset ()
  "reset irsensor's shared memory slot to none"
  (setq *irs-shm* shm-max)
  nil)

(defipc-command "nn::irsensor::IIrSensorServer" 303 "DeactivateIrsensor"
  :args ((aruid aruid))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 304 "GetIrsensorSharedMemoryHandle"
  :args ((aruid aruid))
  :out-handles ((shared-memory copy))
  (misc-shm shared-memory *irs-shm* +irs-shm-size+))

(defipc-command "nn::irsensor::IIrSensorServer" 311 "GetNpadIrCameraHandle"
  :args ((npad-id u32))
  :outs ((handle "nn::irsensor::IrCameraHandle"))
  (out-put handle 4 npad-id)
  rc-ok)

;;; ---- btm:u: core and BLE events ------------------------------------------------------------------

(defmacro btm-give-event (success event)
  `(progn (setq ,success 1) (misc-event ,event)))

(defipc-command "nn::btm::IBtmUser" 0 "GetCore"
  :out-objects ((core "nn::btm::IBtmUserCore"))
  (misc-give core "nn::btm::IBtmUserCore"))

(defipc-command "nn::btm::IBtmUserCore" 0 "AcquireBleScanEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))

(defipc-command "nn::btm::IBtmUserCore" 17 "AcquireBleConnectionEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))

(defipc-command "nn::btm::IBtmUserCore" 21 "AcquireBlePairingEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))

(defipc-command "nn::btm::IBtmUserCore" 26 "AcquireBleServiceDiscoveryEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))

(defipc-command "nn::btm::IBtmUserCore" 33 "AcquireBleMtuConfigEvent"
  :outs ((success b8))
  :out-handles ((event copy))
  (btm-give-event success event))

;;; ---- olsc:u: no online backup service ------------------------------------------------------------

(defun olsc-check (self uid)
  "check that session SELF was initialized and UID is non-zero -> rc-ok or error"
  (declare (type (unsigned-byte 32) self) (type (unsigned-byte 64) uid))
  (cond ((= (aref *obj-data* self) 0) rc-olsc-not-initialized)
        ((and (= (wr64 uid) 0) (= (wr64 (+ uid 8)) 0)) rc-olsc-null-argument)
        (t rc-ok)))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 0 "Initialize"
  :args ((pid pid))
  (setf (aref *obj-data* self) 1)
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 10 "VerifySaveDataBackupLicenseAsync"
  :args ((uid "nn::account::Uid"))
  :out-objects ((result "nn::olsc::srv::IAsyncResult"))
  (let ((r (olsc-check self uid)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok)
        r
        (progn
          (when (ipc-say-once (logior (ash (+ (iface-of "nn::olsc::srv::IOlscServiceForApplication") 1) 16) 10))
            (ipc-say 1 "olsc: the game checks the license for save data backups, which no online service gives here: it ends with 2124-5113, membership required"))
          (setq r (misc-give result "nn::olsc::srv::IAsyncResult"))
          (when (= r rc-ok)
            (setf (aref *obj-data* (- result 1)) rc-account-membership-required))
          r))))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 13 "GetSaveDataBackupSetting"
  :args ((uid "nn::account::Uid"))
  :outs ((setting "nn::olsc::SaveDataBackupSetting"))
  (setq setting 0)
  (olsc-check self uid))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 14 "SetSaveDataBackupSettingEnabled"
  :args ((uid "nn::account::Uid") (enabled b8))
  (olsc-check self uid))

(defipc-command "nn::olsc::srv::IAsyncResult" 0 "GetResult"
  (aref *obj-data* self))

(defipc-command "nn::olsc::srv::IAsyncResult" 1 "Cancel"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncResult" 2 "IsAvailable"
  :outs ((available b8))
  (setq available 1)
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncResult" 3 "GetSystemEvent"
  :out-handles ((event copy))
  (misc-event event 1))

;;; the commands with no body here

;;; ---- capsrv, fatalsrv and bcat directory completions + promoted Horizon stubs (UNVERIFIED) -------------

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

(defun fatal-log (result policy)
  "format and log a Horizon fatal result as 2000+module-desc"
  (declare (type (unsigned-byte 32) result policy))
  (ipc-say 0 "fatal: error " (udec (+ 2000 (logand result #x1FF))) "-"
           (udec (logand (ash result -9) #x1FFF))
           " (result 0x" (hex result 8) ", policy " (udec policy) ")")
  nil)

(defipc-command "nn::fatalsrv::IService" 0 "ThrowFatal"
  :args ((result u32) (pid pid))
  (fatal-log result 0)
  rc-ok)

(defipc-command "nn::fatalsrv::IService" 1 "ThrowFatalWithPolicy"
  :args ((result u32) (policy u32) (pid pid))
  (fatal-log result policy)
  rc-ok)

(defipc-command "nn::fatalsrv::IService" 2 "ThrowFatalWithCpuContext"
  :args ((result u32) (policy u32) (pid pid))
  :buffers ((context #x15 (bytes #x248)))
  (fatal-log result policy)
  (when (and (/= context 0) (>= context-size #x108))
    (ipc-say 0 "fatal: fp=0x" (hex (wr64 (+ context #xE8)) 16)
             " lr=0x" (hex (wr64 (+ context #xF0)) 16)
             " sp=0x" (hex (wr64 (+ context #xF8)) 16)
             " pc=0x" (hex (wr64 (+ context #x100)) 16)))
  rc-ok)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService" 0 "Open"
  :args ((directory-name "nn::bcat::DirectoryName"))
  rc-bcat-not-found)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService" 1 "Read"
  :buffers ((entries #x6 (bytes #x38)))
  :outs ((count i32))
  (misc-zero-buf entries entries-size)
  (setq count 0)
  rc-ok)

(defipc-command "nn::bcat::detail::ipc::IDeliveryCacheDirectoryService" 2 "GetCount"
  :outs ((count i32))
  (setq count 0)
  rc-ok)

;;; ---- erpt, pdm, pm, lr, ncm (UNVERIFIED) ---------------------------------------------------------

(defipc-command "nn::erpt::sf::IContext" 0 "SubmitContext"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 1 "CreateReportV0"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 2 "SetInitialLaunchSettingsCompletionTime"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 3 "ClearInitialLaunchSettingsCompletionTime"
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 5 "CreateReportWithAdditionalContext"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5) (buf3 #x5) (buf4 #x5) (buf5 #x5))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 6 "SubmitMultipleContext"
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 7 "RegisterRunningApplicationInfo"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 8 "UnregisterRunningApplicationInfo"
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 9 "SubmitAttachment"
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x14 4)))
  (misc-zero-raw out-raw 20)
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 11 "CreateReportV1"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 12 "CreateReport"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  rc-ok)

(defipc-command "nn::erpt::sf::ISession" 0 "OpenReport"
  :out-objects ((out-obj0 "nn::erpt::sf::IReport"))
  (misc-give out-obj0 "nn::erpt::sf::IReport"))

(defipc-command "nn::erpt::sf::ISession" 1 "OpenManager"
  :out-objects ((out-obj0 "nn::erpt::sf::IManager"))
  (misc-give out-obj0 "nn::erpt::sf::IManager"))

(defipc-command "nn::erpt::sf::ISession" 2 "OpenAttachment"
  :out-objects ((out-obj0 "nn::erpt::sf::IAttachment"))
  (misc-give out-obj0 "nn::erpt::sf::IAttachment"))

(defipc-command "nn::erpt::sf::IManager" 0 "GetReportList"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (misc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::erpt::sf::IManager" 1 "GetEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::pdm::detail::IQueryService" 0 "QueryAppletEvent"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (misc-zero-buf buf0 buf0-size)
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 4 "QueryPlayStatisticsByApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x48 8)))
  (misc-zero-raw out-raw #x48)
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 5 "QueryPlayStatisticsByApplicationIdAndUserAccountId"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x48 8)))
  (misc-zero-raw out-raw #x48)
  rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 8 "QueryPlayEvent"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (misc-zero-buf buf0 buf0-size)
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::pm::detail::IBootModeInterface" 0 "GetBootMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::pm::detail::IInformationInterface" 0 "GetProgramId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *npdm-title*)
  rc-ok)

(defipc-command "nn::lr::ILocationResolverManager" 0 "OpenLocationResolver"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::lr::ILocationResolver"))
  (misc-give out-obj0 "nn::lr::ILocationResolver"))

(defipc-command "nn::lr::ILocationResolverManager" 1 "OpenRegisteredLocationResolver"
  :out-objects ((out-obj0 "nn::lr::IRegisteredLocationResolver"))
  (misc-give out-obj0 "nn::lr::IRegisteredLocationResolver"))

(defipc-command "nn::lr::ILocationResolverManager" 3 "OpenAddOnContentLocationResolver"
  :out-objects ((out-obj0 "nn::lr::IAddOnContentLocationResolver"))
  (misc-give out-obj0 "nn::lr::IAddOnContentLocationResolver"))

(defipc-command "nn::ncm::IContentManager" 4 "OpenContentStorage"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::ncm::IContentStorage"))
  (misc-give out-obj0 "nn::ncm::IContentStorage"))

(defipc-command "nn::ncm::IContentManager" 5 "OpenContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::ncm::IContentMetaDatabase"))
  (misc-give out-obj0 "nn::ncm::IContentMetaDatabase"))

;;; ---- clkrst, spsm, lbl, omm, rtc, ts, tc, fan, bpc, psc, eupld, bgtc (UNVERIFIED) ----------------

(declaim (type (simple-array (unsigned-byte 32) (128)) *clkrst-rates*)
         (type (simple-array (unsigned-byte 8) (128)) *clkrst-enabled*)
         (type (unsigned-byte 32) *lbl-brightness* *fan-speed*)
         (type (unsigned-byte 8) *lbl-backlight-on* *lbl-dimming* *lbl-auto* *tc-mode* *tc-fan-ctrl* *eupld-auto*))
(defparameter *clkrst-rates* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *clkrst-enabled* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *lbl-brightness* #x3F000000)       ; 0.5f default brightness
(defparameter *lbl-backlight-on* 1)
(defparameter *lbl-dimming* 1)
(defparameter *lbl-auto* 0)
(defparameter *fan-speed* 0)
(defparameter *tc-mode* 0)
(defparameter *tc-fan-ctrl* 1)
(defparameter *eupld-auto* 0)

(defun misc-extra-reset ()
  "reset Batch D promoted misc service state"
  (dotimes (i 128) (setf (aref *clkrst-rates* i) 0 (aref *clkrst-enabled* i) 1))
  (setq *lbl-brightness* #x3F000000
        *lbl-backlight-on* 1
        *lbl-dimming* 1
        *lbl-auto* 0
        *fan-speed* 0
        *tc-mode* 0
        *tc-fan-ctrl* 1
        *eupld-auto* 0)
  nil)

(defipc-command "nn::clkrst::IClkrstManager" 0 "OpenSession"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::clkrst::IClkrstSession"))
  (let ((r (misc-give out-obj0 "nn::clkrst::IClkrstSession")))
    (when (= r rc-ok)
      (let ((slot (- out-obj0 1)))
        (declare (type (unsigned-byte 32) slot))
        (setf (aref *clkrst-rates* slot) #x60000000 (aref *clkrst-enabled* slot) 1)))
    r))

(defipc-command "nn::clkrst::IClkrstSession" 0 "EnableClock"
  (when (< self obj-max) (setf (aref *clkrst-enabled* self) 1))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 1 "DisableClock"
  (when (< self obj-max) (setf (aref *clkrst-enabled* self) 0))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 6 "GetModuleState"
  :outs ((out-raw (bytes #xC 4)))
  (misc-zero-raw out-raw 12)
  (out-put out-raw 1 (if (< self obj-max) (aref *clkrst-enabled* self) 1))
  (out-put (+ out-raw 4) 4 (if (< self obj-max) (aref *clkrst-rates* self) #x60000000))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 7 "SetClockRate"
  :args ((in-raw (bytes #x4 4)))
  (when (< self obj-max) (setf (aref *clkrst-rates* self) (wr32 in-raw)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 8 "GetClockRate"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (< self obj-max) (aref *clkrst-rates* self) #x60000000))
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 0 "GetCurrentState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)                         ; Awake
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 4 "GetNotificationMessageEventHandle"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::spsm::detail::IPowerStateInterface" 5 "ReceiveNotificationMessage"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 2 "SetCurrentBrightnessSetting"
  :args ((in-raw (bytes #x4 4)))
  (setq *lbl-brightness* (wr32 in-raw))
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 3 "GetCurrentBrightnessSetting"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *lbl-brightness*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 4 "ApplyCurrentBrightnessSettingToBacklight"
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 5 "GetBrightnessSettingAppliedToBacklight"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *lbl-brightness*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 6 "SwitchBacklightOn"
  :args ((in-raw (bytes #x8 8)))
  (setq *lbl-backlight-on* 1)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 7 "SwitchBacklightOff"
  :args ((in-raw (bytes #x8 8)))
  (setq *lbl-backlight-on* 0)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 8 "GetBacklightSwitchStatus"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *lbl-backlight-on*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 11 "IsDimmingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *lbl-dimming*)
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 14 "IsAutoBrightnessControlEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *lbl-auto*)
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 0 "GetOperationMode"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *am-docked*)
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 1 "GetOperationModeChangeEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::omm::detail::IOperationModeManager" 5 "GetCradleStatus"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *am-docked*)
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 11 "GetDefaultDisplayResolution"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 4 (if (/= *am-docked* 0) 1920 1280))
  (out-put (+ out-raw 4) 4 (if (/= *am-docked* 0) 1080 720))
  rc-ok)

(defipc-command "nn::rtc::IRtcManager" 0 "GetTimeInSeconds"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 (time-wall-seconds))
  rc-ok)

(defipc-command "nn::rtc::IRtcManager" 3 "GetResetDetected"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0)
  rc-ok)

(defipc-command "nn::ts::server::ISession" 0 "GetTemperatureRange"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 4 0)
  (out-put (+ out-raw 4) 4 90000)
  rc-ok)

(defipc-command "nn::ts::server::ISession" 4 "GetTemperature"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 35000)                     ; 35 C in milli-C
  rc-ok)

(defipc-command "nn::tc::IManager" 0 "SetOperationMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *tc-mode* (logand (wr32 in-raw) #xFF))
  rc-ok)

(defipc-command "nn::tc::IManager" 8 "IsFanControlEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *tc-fan-ctrl*)
  rc-ok)

(defipc-command "nn::tc::IManager" 9 "GetSkinTemperatureMilliC"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 35000)
  rc-ok)

(defipc-command "nn::fan::detail::IManager" 0 "OpenController"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fan::detail::IController"))
  (misc-give out-obj0 "nn::fan::detail::IController"))

(defipc-command "nn::fan::detail::IController" 0 "SetRotationSpeedLevel"
  :args ((in-raw (bytes #x4 4)))
  (setq *fan-speed* (wr32 in-raw))
  rc-ok)

(defipc-command "nn::fan::detail::IController" 1 "GetRotationSpeedLevel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *fan-speed*)
  rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 4 "GetAcOk"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1)
  rc-ok)

(defipc-command "nn::psc::sf::IPmService" 0 "GetPmModule"
  :out-objects ((out-obj0 "nn::psc::sf::IPmModule"))
  (misc-give out-obj0 "nn::psc::sf::IPmModule"))

(defipc-command "nn::psc::sf::IPmModule" 0 "Initialize_2"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::eupld::sf::IControl" 3 "SetAutoUpload"
  :args ((in-raw (bytes #x8 8)))
  (setq *eupld-auto* (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

(defipc-command "nn::eupld::sf::IControl" 4 "GetAutoUpload"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *eupld-auto*)
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 0 "Initialize"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0 1))

(defipc-command "nn::bgtc::IStateControlService" 1 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0)
  rc-ok)

(defipc-command "nn::bgtc::IStateControlService" 2 "GetStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::bgtc::ITaskService" 3 "GetTriggerEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::bgtc::ITaskService" 14 "GetScheduleEvent"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0))

(defipc-command "nn::bgtc::ITaskService" 101 "GetOperationMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *am-docked*)
  rc-ok)
