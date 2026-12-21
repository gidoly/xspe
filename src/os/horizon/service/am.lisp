;;;; am.lisp - appletOE and appletAE: the applet manager as the one application sees it, its state and its launch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/am.c ([SCARLETNX]), which
;;;; is ported from Eden (src/core/hle/service/am/, its
;;;; service/common_state_getter.cpp, self_controller.cpp,
;;;; application_functions.cpp, storage_accessor.cpp, am_results.h):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2021, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's am.swipc first declared them (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * The proxy: appletOE's OpenApplicationProxy (0, 10) and appletAE's
;;;;     OpenSystemApplicationProxy (350) give the same IApplicationProxy,
;;;;     and it each controller and function object.
;;;;   * The common state: the application's message queue (16 at most),
;;;;     at the launch FocusStateChanged (15) alone, its event signaled
;;;;     while a message waits; ReceiveMessage takes the oldest (NoMessages
;;;;     when there is none). OperationModeChanged (30) and
;;;;     PerformanceModeChanged (31) come only when the mode changes, as
;;;;     Eden's LifecycleManager has it ([EDEN] at bdfc5a12,
;;;;     lifecycle_manager.cpp and .h: m_has_performance_mode_changed is
;;;;     false at the start, and OnOperationAndPerformanceModeChanged sets
;;;;     it); the mode of a run does not change, so neither is queued. A
;;;;     program that never asked for PerformanceModeChanged may abort on
;;;;     one it did not expect.
;;;;     EnableStartupLogoDisappearedMessage queues StartupLogoDisappeared
;;;;     (95) at once: there is no logo here. The focus is InFocus (1)
;;;;     from the start. The operation mode and the performance mode are
;;;;     Console and Boost (1) while *AM-DOCKED* is 1 (ScarletNX's docked=1,
;;;;     its default), else Handheld and Normal (0); the default display
;;;;     resolution 1920x1080 or 1280x720 to go with them, or 3840x2160 in the
;;;;     dock while *AM-TV-2160* is 1 (a Switch 2's run that asks for it, as
;;;;     ScarletNX's tv_resolution setting does: src/sys/ounce/main.lisp's
;;;;     --tv-resolution; a Switch's stays 0). The performance
;;;;     configuration: apm's, 0x00020003 for both modes at first. HDCP is
;;;;     authenticated (1, as Eden answers), the platform region Global (1).
;;;;     SetCpuBoostMode sets apm's Boost mode configuration (apm.lisp), and
;;;;     GetCurrentPerformanceConfiguration reads apm's for the mode.
;;;;     The VR modes and the sleep lock are kept; each lock accessor is free
;;;;     until TryLock, its event signaled while it is free.
;;;;   * The self controller: Exit ends the run as ExitProcess does.
;;;;     GetGraphicsSupervisor (2000, the Switch 2's) gives a session of gsv
;;;;     on the Switch 2, and the Switch refuses it by name, UnknownMethodId
;;;;     (its body is in gsv.lisp). The
;;;;     managed display layers count from 1. The idle time extension and
;;;;     the auto sleep flag are kept. The library applet launchable event
;;;;     is signaled.
;;;;   * The window controller: the applet resource user id is the
;;;;     process's id (+PROCESS-ID+, as hid and the other services take it).
;;;;   * The audio controller: the expected volumes, 1.0 at first, each
;;;;     clamped to 0 to 1 and kept (for every controller: one application).
;;;;   * The application's functions: PopLaunchParameter's PreselectedUser
;;;;     (kind 2) once, a storage of 0x88 bytes: the magic 0xC79497CA, 1,
;;;;     then acc's user (LaunchParameterAccountPreselectedUser); the user
;;;;     channel (kind 1): the last storage that UnpopToUserChannel copied
;;;;     there (8 at most, else MemoryAllocationFailed), until
;;;;     ClearUserChannel; no other program ran before
;;;;     (GetPreviousProgramIndex -1); any other kind, NotAvailable. From the
;;;;     program's control.nacp (when loaded, else defaults):
;;;;     GetDesiredLanguage answers the system's language or ns's fallback
;;;;     matching SupportedLanguageFlag (0: all), GetDisplayVersion the NACP's
;;;;     display version or "1.0.0", and GetSaveDataSize ExtendSaveData's size
;;;;     else the NACP's account/device sizes (64 MiB without NACP).
;;;;     NotifyRunning: running.
;;;;     The pseudo device id: the title's id is not known to the services
;;;;     yet, so 0, then the first half of acc's uid. Play statistics
;;;;     queries (110, 111) zero the output array and answer 0 entries
;;;;     (no play history is recorded here). Switch 2 startup commands
;;;;     320 and 321 answer success with no inputs or outputs.
;;;;   * The storages: IStorage, IStorageAccessor's size, Read and Write (a
;;;;     range past the end: OutOfBounds, not cut); AM-STORAGE-MAX of
;;;;     AM-STORAGE-BYTES each, kept until their objects go.
;;;;     ILibraryAppletCreator's CreateStorage makes one of zeros (a size
;;;;     below 0: OutOfBounds; past AM-STORAGE-BYTES or with no free slot:
;;;;     MemoryAllocationFailed); CreateTransferMemoryStorage and
;;;;     CreateHandleStorage wrap a guest transfer memory (the handle
;;;;     checked against HANDLE-TMEM and its size against the tmem's),
;;;;     opening as IStorageAccessor or ITransferStorageAccessor
;;;;     respectively (OpenedAsWrongType for the other).
;;;;   * Library applets: ILibraryAppletCreator's CreateLibraryApplet and
;;;;     CreateLibraryAppletEx make an ILibraryAppletAccessor with its four
;;;;     events (state changed, out data, interactive out data, unknown 170)
;;;;     and storage queues. Non-inline applets finish at once with state
;;;;     and out data signaled; PopOutData answers Controller, ProfileSelect,
;;;;     Swkbd (headless), MiiEdit, Web/Shop/OfflineWeb/LoginShare/WebAuth,
;;;;     or a zeroed result storage. Inline software keyboard requests via
;;;;     PushInteractiveInData drive init/calc/finalize and queue replies for
;;;;     PopInteractiveOutData. RequestExit and Terminate mark the applet
;;;;     completed and signal its state event.
;;;;
;;;;   * The movie maker & grc:c (UNVERIFIED): CreateMovieMaker allocates
;;;;     an offscreen layer handle and IMovieMaker hands out grcsrv's
;;;;     IMovieMaker, whose video proxy and offscreen layers open/close on
;;;;     vi's non-shown layer slots (1..7), while recording calls refuse with
;;;;     capsrv's NotSupported (#x7FECE). ExecuteProgram validates kind/index
;;;;     (refusing kind 1 or >= 256 with TitleIdNotFound) and stops execution
;;;;     like Exit (multi-program handover not wired yet). Additional state/
;;;;     control getters, GPU error handler, and Ounce layer/audio flags are
;;;;     ported and marked UNVERIFIED.
;;;;
;;;; Results: Switchbrew "Error codes", module 128.

(in-package :os.horizon.service)

(defconstant rc-am-not-available #x480)            ; 128-2 NotAvailable
(defconstant rc-am-no-messages #x680)              ; 128-3 NoMessages
(defconstant rc-am-exec-title-not-found #x4A80) ; 128-37 TitleIdNotFound (aocsrv.lisp also defines rc-am-title-id-not-found)
(defconstant rc-am-out-of-bounds #x3EE80)          ; 128-503 OutOfBounds
(defconstant rc-am-opened-as-wrong-type #x3FE80)   ; 128-511 OpenedAsWrongType
(defconstant rc-am-memory-allocation-failed #x4B080) ; 128-600 MemoryAllocationFailed
(defconstant rc-capsrv-not-supported #x7FECE)      ; 206-1023 NotSupported (offscreen movie recording)
(defconstant rc-am-vi-op-failed #x272)             ; 114-1 OperationFailed (open offscreen layer)

(defconstant am-msg-focus-state-changed 15)
(defconstant am-msg-performance-mode-changed 31)
(defconstant am-msg-startup-logo-gone 95)
(defconstant am-messages 16)
(defconstant am-preselected-user-magic #xC79497CA)
(defconstant am-default-save-size #x4000000)
(defconstant am-volume-one #x3F800000)             ; 1.0f
(defconstant am-storage-max 32)
(defconstant am-storage-bytes #x2000)
(defconstant am-user-channel 8)                    ; the user channel's storages ([SCARLETNX] AM_USER_CHANNEL)
(defconstant am-display-version #x302E302E31)      ; "1.0.0"

(defconstant am-applet-controller #x0C)
(defconstant am-applet-profile-select #x10)
(defconstant am-applet-swkbd #x11)
(defconstant am-applet-mii-edit #x12)
(defconstant am-applet-web #x13)
(defconstant am-applet-shop #x14)
(defconstant am-applet-offline-web #x17)
(defconstant am-applet-login-share #x18)
(defconstant am-applet-web-auth #x19)
(defconstant am-applet-max 16)
(defconstant am-in-data 8)
(defconstant am-out-data 16)
(defconstant am-swkbd-text-chars #x1FA)
(defconstant am-swkbd-out #x7D8)
(defconstant am-swkbd-units 1003)                  ; (AM-SWKBD-OUT - 4) / 2 - 1
(defconstant am-web-tlv-size #x2000)

(declaim (type (simple-array (unsigned-byte 32) (16)) *am-msgs*)
         (type (unsigned-byte 32) *am-head* *am-count* *am-msg-ev* *am-sleep-ev* *am-launch-ev* *am-res-ev*
               *am-idle-extension* *am-main-volume* *am-library-volume* *am-transparent-vol* *am-docked* *am-tv-2160*
               *am-program* *am-started-by* *am-execute* *am-exit-locked* *am-fatal-section*
               *am-terminate-result* *am-screenshot-perm* *am-album-orient* *am-gpu-err-delay*
               *am-rec-state* *am-rec-flushed* *am-copyright-img-bytes*)
         (type (signed-byte 32) *am-vr-x* *am-vr-y* *am-vr-w* *am-vr-h*
               *am-copyright-x* *am-copyright-y* *am-copyright-w* *am-copyright-h* *am-copyright-mode*)
         (type (unsigned-byte 64) *am-rec-size* *am-copyright-size*)
         (type (unsigned-byte 8) *am-vr* *am-vr3d* *am-auto-sleep-disabled* *am-preselected-popped*
               *am-sleep-allowed* *am-perf-notify* *am-album-notify* *am-fg-rights* *am-win-visible*
               *am-rec-layer* *am-share-layer* *am-copy-layer* *am-rtc-audio* *am-mirror-audio*
               *am-copyright-vis* *am-media-playing* *am-rec-muted*
               *am-sleep-locked* *am-sleep-transient* *am-lcd-backlight-off* *am-ctrl-fw-update*
               *am-exit-to-applet-next* *am-crash-report* *am-crash-dump-all* *am-hdcp-active*
               *am-ap-oof-suspend*)
         (type (unsigned-byte 64) *am-next-layer* *am-movie-layer* *am-gpu-slice*)
         (type (simple-array (unsigned-byte 64) (4)) *am-save-size*)
         (type (simple-array (unsigned-byte 8) (2)) *am-save-extended*)
         (type (simple-array (unsigned-byte 32) (32)) *am-st-refs* *am-st-tmem*)
         (type (simple-array (unsigned-byte 64) (32)) *am-st-size*)
         (type (simple-array (unsigned-byte 8) (32)) *am-st-handle-only*)
         (type (simple-array (unsigned-byte 32) (8)) *am-chan*)
         (type (unsigned-byte 32) *am-chan-count*)
         (type (simple-array (unsigned-byte 8) (262144)) *am-st-bytes*)
         (type (simple-array (unsigned-byte 8) (16)) *am-ap-used* *am-ap-completed* *am-ap-popped* *am-ap-kb-utf8*)
         (type (simple-array (unsigned-byte 32) (16))
               *am-ap-id* *am-ap-mode* *am-ap-state-ev* *am-ap-out-ev* *am-ap-inter-ev* *am-ap-u170-ev*
               *am-ap-nin* *am-ap-nout* *am-ap-kb-state* *am-ap-kb-len*)
         (type (simple-array (signed-byte 32) (16)) *am-ap-kb-cursor*)
         (type (simple-array (unsigned-byte 32) (128)) *am-ap-in*)
         (type (simple-array (unsigned-byte 32) (256)) *am-ap-out*)
         (type (simple-array (unsigned-byte 16) (8096)) *am-ap-kb-text*))
(defparameter *am-docked* 1)                       ; 1: in the dock (TV mode), 0: handheld
(defparameter *am-tv-2160* 0)                      ; 1: the TV in the dock shows 3840x2160 (a Switch 2's run)
(defparameter *am-msgs* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-head* 0)
(defparameter *am-count* 0)
(defparameter *am-msg-ev* 0)
(defparameter *am-sleep-ev* 0)
(defparameter *am-launch-ev* 0)
(defparameter *am-res-ev* 0)
(defparameter *am-idle-extension* 0)
(defparameter *am-main-volume* am-volume-one)
(defparameter *am-library-volume* am-volume-one)
(defparameter *am-vr* 0)
(defparameter *am-vr3d* 0)
(defparameter *am-auto-sleep-disabled* 0)
(defparameter *am-preselected-popped* 0)
(defparameter *am-next-layer* 1)
(defparameter *am-movie-layer* 0)
(defparameter *am-program* 0)
(defparameter *am-started-by* 0)
(defparameter *am-execute* 0)
(defparameter *am-sleep-allowed* 1)
(defparameter *am-perf-notify* 0)
(defparameter *am-exit-locked* 0)
(defparameter *am-fatal-section* 0)
(defparameter *am-terminate-result* 0)
(defparameter *am-screenshot-perm* 0)
(defparameter *am-album-orient* 0)
(defparameter *am-album-notify* 0)
(defparameter *am-fg-rights* 0)
(defparameter *am-win-visible* 1)
(defparameter *am-gpu-slice* 0)
(defparameter *am-gpu-err-delay* 0)
(defparameter *am-copyright-vis* 1)
(defparameter *am-media-playing* 0)
(defparameter *am-rec-muted* 0)
(defparameter *am-rec-layer* 0)
(defparameter *am-share-layer* 0)
(defparameter *am-copy-layer* 0)
(defparameter *am-rtc-audio* 0)
(defparameter *am-mirror-audio* 0)
(defparameter *am-opmode-notify* 0)
(defparameter *am-focus-notify* 0)
(defparameter *am-focus-bg* 0)
(defparameter *am-focus-suspend* 0)
(defparameter *am-restart-msg* 0)
(defparameter *am-oof-suspend* 0)
(defparameter *am-transparent-vol* am-volume-one)
(defparameter *am-sleep-locked* 0)
(defparameter *am-sleep-transient* 0)
(defparameter *am-lcd-backlight-off* 0)
(defparameter *am-ctrl-fw-update* 0)
(defparameter *am-exit-to-applet-next* 0)
(defparameter *am-vr-x* 0)
(defparameter *am-vr-y* 0)
(defparameter *am-vr-w* 0)
(defparameter *am-vr-h* 0)
(defparameter *am-rec-size* 0)
(defparameter *am-rec-state* 0)
(defparameter *am-rec-flushed* 0)
(defparameter *am-crash-report* 0)
(defparameter *am-crash-dump-all* 0)
(defparameter *am-hdcp-active* 0)
(defparameter *am-ap-oof-suspend* 0)
(defparameter *am-copyright-x* 0)
(defparameter *am-copyright-y* 0)
(defparameter *am-copyright-w* 0)
(defparameter *am-copyright-h* 0)
(defparameter *am-copyright-mode* 0)
(defparameter *am-copyright-size* 0)
(defparameter *am-copyright-img-bytes* 0)
(defparameter *am-save-size* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)) ; account, device: normal, journal
(defparameter *am-save-extended* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *am-st-refs* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-st-size* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *am-st-tmem* (make-array 32 :element-type '(unsigned-byte 32) :initial-element tmem-max))
(defparameter *am-st-handle-only* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *am-st-bytes* (make-array 262144 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *am-chan* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)) ; storage slots, last on top
(defparameter *am-chan-count* 0)
(defparameter *am-ap-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *am-ap-id* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-mode* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-state-ev* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-out-ev* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-inter-ev* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-u170-ev* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-completed* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *am-ap-popped* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *am-ap-nin* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-nout* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-in* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-out* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-kb-state* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-kb-len* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-ap-kb-cursor* (make-array 16 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *am-ap-kb-utf8* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *am-ap-kb-text* (make-array 8096 :element-type '(unsigned-byte 16) :initial-element 0))

;;; ---- the message queue -----------------------------------------------------------------------------

(defun am-push (m)
  "message M queued (dropped when the queue is full), the event signaled"
  (declare (type (unsigned-byte 32) m))
  (when (< *am-count* am-messages)
    (setf (aref *am-msgs* (mod (+ *am-head* *am-count*) am-messages)) m)
    (setq *am-count* (+ *am-count* 1)))
  (event-signal *am-msg-ev*)
  nil)

;; am's part of SERVICES-RESET (hooks.lisp): the application in focus from the start, and told so
(defun am-reset ()
  (setq *am-head* 0 *am-count* 0 *am-idle-extension* 0 *am-vr* 0 *am-vr3d* 0 *am-auto-sleep-disabled* 0
        *am-preselected-popped* 0 *am-chan-count* 0 *am-next-layer* 1 *am-movie-layer* 0
        *am-program* 0 *am-started-by* 0 *am-execute* 0 *am-sleep-allowed* 1 *am-perf-notify* 0
        *am-exit-locked* 0 *am-fatal-section* 0 *am-terminate-result* 0 *am-screenshot-perm* 0
        *am-album-orient* 0 *am-album-notify* 0 *am-fg-rights* 0 *am-win-visible* 1 *am-gpu-slice* 0
        *am-gpu-err-delay* 0 *am-copyright-vis* 1 *am-media-playing* 0 *am-rec-muted* 0
        *am-rec-layer* 0 *am-share-layer* 0 *am-copy-layer* 0 *am-rtc-audio* 0 *am-mirror-audio* 0
        *am-opmode-notify* 0 *am-focus-notify* 0 *am-focus-bg* 0 *am-focus-suspend* 0
        *am-restart-msg* 0 *am-oof-suspend* 0
        *am-main-volume* am-volume-one *am-library-volume* am-volume-one *am-transparent-vol* am-volume-one
        *am-sleep-locked* 0 *am-sleep-transient* 0 *am-lcd-backlight-off* 0 *am-ctrl-fw-update* 0
        *am-exit-to-applet-next* 0 *am-vr-x* 0 *am-vr-y* 0 *am-vr-w* 0 *am-vr-h* 0
        *am-rec-size* 0 *am-rec-state* 0 *am-rec-flushed* 0 *am-crash-report* 0 *am-crash-dump-all* 0
        *am-hdcp-active* 0 *am-ap-oof-suspend* 0 *am-copyright-x* 0 *am-copyright-y* 0
        *am-copyright-w* 0 *am-copyright-h* 0 *am-copyright-mode* 0 *am-copyright-size* 0
        *am-copyright-img-bytes* 0)
  (dotimes (i 4) (setf (aref *am-save-size* i) 0))
  (dotimes (i 2) (setf (aref *am-save-extended* i) 0))
  (dotimes (i am-storage-max)
    (setf (aref *am-st-refs* i) 0 (aref *am-st-size* i) 0
          (aref *am-st-tmem* i) tmem-max (aref *am-st-handle-only* i) 0))
  (dotimes (i am-applet-max)
    (setf (aref *am-ap-used* i) 0 (aref *am-ap-completed* i) 0 (aref *am-ap-popped* i) 0
          (aref *am-ap-nin* i) 0 (aref *am-ap-nout* i) 0
          (aref *am-ap-state-ev* i) event-max (aref *am-ap-out-ev* i) event-max
          (aref *am-ap-inter-ev* i) event-max (aref *am-ap-u170-ev* i) event-max
          (aref *am-ap-kb-state* i) 0 (aref *am-ap-kb-len* i) 0 (aref *am-ap-kb-cursor* i) 0
          (aref *am-ap-kb-utf8* i) 0))
  (setq *am-msg-ev* +ev-am+ *am-sleep-ev* (+ +ev-am+ 1) *am-launch-ev* (+ +ev-am+ 2) *am-res-ev* (+ +ev-am+ 3))
  (dotimes (i +am-events+) (event-clear (+ +ev-am+ i)))
  (event-signal *am-launch-ev*)
  (am-push am-msg-focus-state-changed)
  nil)

;;; ---- the objects ----------------------------------------------------------------------------------

;; an object of IFACE out into VAR whose data is DATA -> the result
(defmacro am-give (var iface &optional (data 0))
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) (aref *obj-name* self))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max)
           rc-out-of-handles
           (progn (setf (aref *obj-data* ,o) ,data) (setq ,var (+ ,o 1)) rc-ok)))))

;; a handle to am's event E into VAR -> the result
(defmacro am-event (var e)
  `(progn (setq ,var (event-new-handle ,e)) (if (= ,var 0) rc-out-of-handles rc-ok)))

;; a new event for one handle into VAR -> the result
(defmacro am-new-event (var signaled)
  `(progn (setq ,var (event-give ,signaled)) (if (= ,var 0) rc-out-of-handles rc-ok)))

;;; ---- the storages ---------------------------------------------------------------------------------

(defun am-storage-new (size)
  "a storage of SIZE zeros -> its slot, or AM-STORAGE-MAX"
  (declare (type (unsigned-byte 64) size))
  (if (> size am-storage-bytes)
      am-storage-max
      (dotimes (s am-storage-max am-storage-max)
        (when (= (aref *am-st-refs* s) 0)
          (setf (aref *am-st-refs* s) 1 (aref *am-st-size* s) size
                (aref *am-st-tmem* s) tmem-max (aref *am-st-handle-only* s) 0)
          (dotimes (i size) (setf (aref *am-st-bytes* (+ (* s am-storage-bytes) i)) 0))
          (return s)))))

(defun am-st-get8 (s off)
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) off))
  (let ((m (aref *am-st-tmem* s)))
    (declare (type (unsigned-byte 32) m))
    (if (< m tmem-max)
        (wr8 (+ (tmem-at m) off))
        (aref *am-st-bytes* (+ (* s am-storage-bytes) off)))))

(defun am-st-set8 (s off v)
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) off) (type (unsigned-byte 8) v))
  (let ((m (aref *am-st-tmem* s)))
    (declare (type (unsigned-byte 32) m))
    (if (< m tmem-max)
        (ww8 (+ (tmem-at m) off) v)
        (setf (aref *am-st-bytes* (+ (* s am-storage-bytes) off)) v)))
  nil)

(defun am-st-get16 (s off)
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) off))
  (logior (am-st-get8 s off) (ash (am-st-get8 s (+ off 1)) 8)))

(defun am-st-get32 (s off)
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) off))
  (logior (am-st-get8 s off) (ash (am-st-get8 s (+ off 1)) 8)
          (ash (am-st-get8 s (+ off 2)) 16) (ash (am-st-get8 s (+ off 3)) 24)))

(defun am-storage-put32 (s off v)
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) off) (type (unsigned-byte 32) v))
  (dotimes (i 4) (am-st-set8 s (+ off i) (ldb (byte 8 (* 8 i)) v)))
  nil)

(defun am-storage-put64 (s off v)
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) off v))
  (dotimes (i 8) (am-st-set8 s (+ off i) (ldb (byte 8 (* 8 i)) v)))
  nil)

(defun am-storage-unref (s)
  (declare (type (unsigned-byte 32) s))
  (when (and (< s am-storage-max) (> (aref *am-st-refs* s) 0))
    (setf (aref *am-st-refs* s) (- (aref *am-st-refs* s) 1))
    (when (= (aref *am-st-refs* s) 0)
      (when (< (aref *am-st-tmem* s) tmem-max) (tmem-unref (aref *am-st-tmem* s)))
      (setf (aref *am-st-tmem* s) tmem-max (aref *am-st-handle-only* s) 0)))
  nil)

(defun am-storage-copy (s)
  "a new storage with the size and the bytes of storage S -> its slot, or AM-STORAGE-MAX"
  (declare (type (unsigned-byte 32) s))
  (let ((c (am-storage-new (aref *am-st-size* s))))
    (declare (type (unsigned-byte 32) c))
    (when (< c am-storage-max)
      (dotimes (i (aref *am-st-size* s))
        (setf (aref *am-st-bytes* (+ (* c am-storage-bytes) i)) (am-st-get8 s i))))
    c))

(defun am-storage-tmem (size m handle-only)
  "allocate a storage slot over transfer memory M (caller checked SIZE <= TMEM-SIZE) -> slot or AM-STORAGE-MAX"
  (declare (type (unsigned-byte 64) size) (type (unsigned-byte 32) m) (type (unsigned-byte 8) handle-only))
  (dotimes (s am-storage-max am-storage-max)
    (when (= (aref *am-st-refs* s) 0)
      (tmem-ref m)
      (setf (aref *am-st-refs* s) 1 (aref *am-st-size* s) size
            (aref *am-st-tmem* s) m (aref *am-st-handle-only* s) handle-only)
      (return s))))

(defun am-inline-p (a)
  (declare (type (unsigned-byte 32) a))
  (and (= (aref *am-ap-id* a) am-applet-swkbd)
       (or (= (aref *am-ap-mode* a) 1) (= (aref *am-ap-mode* a) 3))))

(defun am-applet-finish (a)
  (declare (type (unsigned-byte 32) a))
  (setf (aref *am-ap-completed* a) 1)
  (event-signal (aref *am-ap-state-ev* a))
  nil)

(defun am-applet-free (a)
  (declare (type (unsigned-byte 32) a))
  (when (and (< a am-applet-max) (= (aref *am-ap-used* a) 1))
    (dotimes (i (aref *am-ap-nin* a))
      (am-storage-unref (aref *am-ap-in* (+ (* a am-in-data) i))))
    (dotimes (i (aref *am-ap-nout* a))
      (am-storage-unref (aref *am-ap-out* (+ (* a am-out-data) i))))
    (when (< (aref *am-ap-state-ev* a) event-max) (event-unref (aref *am-ap-state-ev* a)))
    (when (< (aref *am-ap-out-ev* a) event-max) (event-unref (aref *am-ap-out-ev* a)))
    (when (< (aref *am-ap-inter-ev* a) event-max) (event-unref (aref *am-ap-inter-ev* a)))
    (when (< (aref *am-ap-u170-ev* a) event-max) (event-unref (aref *am-ap-u170-ev* a)))
    (setf (aref *am-ap-used* a) 0 (aref *am-ap-nin* a) 0 (aref *am-ap-nout* a) 0
          (aref *am-ap-state-ev* a) event-max (aref *am-ap-out-ev* a) event-max
          (aref *am-ap-inter-ev* a) event-max (aref *am-ap-u170-ev* a) event-max))
  nil)

(defun am-applet-new (applet-id mode)
  "allocate a library applet slot with its four events -> slot, or AM-APPLET-MAX"
  (declare (type (unsigned-byte 32) applet-id mode))
  (when (= (ash applet-id -24) 1) (setq applet-id (logand applet-id #xFF)))
  (dotimes (a am-applet-max am-applet-max)
    (when (= (aref *am-ap-used* a) 0)
      (let ((e0 (event-new 0)) (e1 (event-new 0)) (e2 (event-new 0)) (e3 (event-new 0)))
        (declare (type (unsigned-byte 32) e0 e1 e2 e3))
        (when (or (= e0 event-max) (= e1 event-max) (= e2 event-max) (= e3 event-max))
          (when (< e0 event-max) (event-unref e0))
          (when (< e1 event-max) (event-unref e1))
          (when (< e2 event-max) (event-unref e2))
          (when (< e3 event-max) (event-unref e3))
          (return am-applet-max))
        (setf (aref *am-ap-used* a) 1 (aref *am-ap-id* a) applet-id (aref *am-ap-mode* a) mode
              (aref *am-ap-state-ev* a) e0 (aref *am-ap-out-ev* a) e1
              (aref *am-ap-inter-ev* a) e2 (aref *am-ap-u170-ev* a) e3
              (aref *am-ap-completed* a) 0 (aref *am-ap-popped* a) 0
              (aref *am-ap-nin* a) 0 (aref *am-ap-nout* a) 0
              (aref *am-ap-kb-state* a) 0 (aref *am-ap-kb-len* a) 0
              (aref *am-ap-kb-cursor* a) 0 (aref *am-ap-kb-utf8* a) 0)
        (unless (am-inline-p a)
          (am-applet-finish a)
          (event-signal e1))
        (return a)))))

(defun am-obj-freed (o)
  "the last reference to object O went: a storage's, accessor's, lock accessor's or library applet's resources"
  (declare (type (unsigned-byte 32) o))
  (let ((i (aref *obj-iface* o)) (d (aref *obj-data* o)))
    (cond ((or (= i (iface-of "nn::am::service::IStorage"))
               (= i (iface-of "nn::am::service::IStorageAccessor"))
               (= i (iface-of "nn::am::service::ITransferStorageAccessor")))
           (am-storage-unref d))
          ((= i (iface-of "nn::am::service::ILockAccessor")) (event-unref (logand d #xFFFF)))
          ((= i (iface-of "nn::am::service::ILibraryAppletAccessor")) (am-applet-free d))))
  nil)

(defun am-range-ok (s offset size)
  (declare (type (unsigned-byte 32) s) (type (signed-byte 64) offset) (type (unsigned-byte 64) size))
  (and (>= offset 0) (<= offset (aref *am-st-size* s)) (<= size (- (aref *am-st-size* s) offset))))

;;; ---- the interfaces -------------------------------------------------------------------------------

(defipc-command "nn::am::service::IApplicationProxyService" 0 "OpenApplicationProxy"
  :args ((pid pid))
  :handles ((process copy))
  :out-objects ((proxy "nn::am::service::IApplicationProxy"))
  (am-give proxy "nn::am::service::IApplicationProxy"))

(defipc-command "nn::am::service::IApplicationProxyService" 10 "OpenApplicationProxy2"
  :args ((version u32) (pid pid))
  :handles ((process copy))
  :out-objects ((proxy "nn::am::service::IApplicationProxy"))
  (am-give proxy "nn::am::service::IApplicationProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 350 "OpenSystemApplicationProxy"
  :args ((pid pid))
  :handles ((process copy))
  :out-objects ((proxy "nn::am::service::IApplicationProxy"))
  (am-give proxy "nn::am::service::IApplicationProxy"))

(defipc-command "nn::am::service::IApplicationProxy" 0 "GetCommonStateGetter"
  :out-objects ((getter "nn::am::service::ICommonStateGetter"))
  (am-give getter "nn::am::service::ICommonStateGetter"))

(defipc-command "nn::am::service::IApplicationProxy" 1 "GetSelfController"
  :out-objects ((controller "nn::am::service::ISelfController"))
  (am-give controller "nn::am::service::ISelfController"))

(defipc-command "nn::am::service::IApplicationProxy" 2 "GetWindowController"
  :out-objects ((controller "nn::am::service::IWindowController"))
  (am-give controller "nn::am::service::IWindowController"))

(defipc-command "nn::am::service::IApplicationProxy" 3 "GetAudioController"
  :out-objects ((controller "nn::am::service::IAudioController"))
  (am-give controller "nn::am::service::IAudioController"))

(defipc-command "nn::am::service::IApplicationProxy" 4 "GetDisplayController"
  :out-objects ((controller "nn::am::service::IDisplayController"))
  (am-give controller "nn::am::service::IDisplayController"))

(defipc-command "nn::am::service::IApplicationProxy" 10 "GetProcessWindingController"
  :out-objects ((controller "nn::am::service::IProcessWindingController"))
  (am-give controller "nn::am::service::IProcessWindingController"))

(defipc-command "nn::am::service::IApplicationProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((creator "nn::am::service::ILibraryAppletCreator"))
  (am-give creator "nn::am::service::ILibraryAppletCreator"))

(defipc-command "nn::am::service::IApplicationProxy" 20 "GetApplicationFunctions"
  :out-objects ((functions "nn::am::service::IApplicationFunctions"))
  (am-give functions "nn::am::service::IApplicationFunctions"))

(defipc-command "nn::am::service::IApplicationProxy" 40 "GetPerformanceFunctions"
  :out-objects ((functions "nn::am::service::IPerformanceFunctions"))
  (am-give functions "nn::am::service::IPerformanceFunctions"))

(defipc-command "nn::am::service::IApplicationProxy" 60 "GetGraphicsScalingParametersFunctions"
  :out-objects ((functions "nn::am::service::IGraphicsScalingParametersFunctions"))
  (am-give functions "nn::am::service::IGraphicsScalingParametersFunctions"))

(defipc-command "nn::am::service::IApplicationProxy" 1000 "GetDebugFunctions"
  :out-objects ((functions "nn::am::service::IDebugFunctions"))
  (am-give functions "nn::am::service::IDebugFunctions"))

;; Eden's prototype policy: the lowest SDK scale (10, the public scale 0), a unit screen ratio
(defipc-command "nn::am::service::IGraphicsScalingParametersFunctions" 10 "GetGraphicsScalingParameters"
  :outs ((graphics-scale u32) (screen-ratio-numerator u32) (screen-ratio-denominator u32))
  (setq graphics-scale 10 screen-ratio-numerator 1 screen-ratio-denominator 1)
  rc-ok)

(defipc-command "nn::am::service::IGraphicsScalingParametersFunctions" 1050 "SetGraphicsScaleChangedNotificationEnabled"
  :args ((enabled b8))
  rc-ok)

;; a lock accessor: its data is its event and, at bit 16, the lock
(defun am-lock-new ()
  "a lock accessor's data: a new event, signaled (free), or AM's refusal: #xFFFFFFFF"
  (let ((e (event-new 1)))
    (declare (type (unsigned-byte 32) e))
    (if (= e event-max) #xFFFFFFFF e)))

(defmacro am-give-lock (var)
  (let ((d (gensym "DATA")) (r (gensym "RC")))
    `(let ((,d (am-lock-new)))
       (declare (type (unsigned-byte 32) ,d))
       (if (= ,d #xFFFFFFFF)
           rc-out-of-handles
           (let ((,r (am-give ,var "nn::am::service::ILockAccessor" ,d)))
             (declare (type (unsigned-byte 32) ,r))
             (unless (= ,r rc-ok) (event-unref ,d))
             ,r)))))

(defipc-command "nn::am::service::ICommonStateGetter" 0 "GetEventHandle"
  :out-handles ((event copy))
  (am-event event *am-msg-ev*))

(defipc-command "nn::am::service::ICommonStateGetter" 1 "ReceiveMessage"
  :outs ((message "nn::am::AppletMessage"))
  (if (= *am-count* 0)
      rc-am-no-messages
      (progn (setq message (aref *am-msgs* *am-head*))
             (setq *am-head* (mod (+ *am-head* 1) am-messages) *am-count* (- *am-count* 1))
             (when (= *am-count* 0) (event-clear *am-msg-ev*))
             rc-ok)))

(defipc-command "nn::am::service::ICommonStateGetter" 2 "GetThisAppletKind"
  :outs ((kind "nn::am::service::AppletKind"))
  ;; UNVERIFIED: normal application applet kind (0)
  (setq kind 0) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 5 "GetOperationMode"
  :outs ((mode u8))
  (setq mode *am-docked*) rc-ok)

; nn::oe::OperationMode: Handheld, Console
(defipc-command "nn::am::service::ICommonStateGetter" 6 "GetPerformanceMode"
  :outs ((mode u32))
  (setq mode *am-docked*) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 8 "GetBootMode"
  :outs ((mode u8))
  ;; UNVERIFIED: normal boot mode (0)
  (setq mode 0) rc-ok)

; Normal, Boost: Boost when docked, as apm says
(defipc-command "nn::am::service::ICommonStateGetter" 9 "GetCurrentFocusState"
  :outs ((state u8))
  (setq state 1) rc-ok)

; nn::am::service::FocusState::InFocus
(defipc-command "nn::am::service::ICommonStateGetter" 10 "RequestToAcquireSleepLock"
  (event-signal *am-sleep-ev*) rc-ok)

;; UNVERIFIED: release sleep lock / transient sleep lock updates lock flags
(defipc-command "nn::am::service::ICommonStateGetter" 11 "ReleaseSleepLock"
  (setq *am-sleep-locked* 0 *am-sleep-transient* 0)
  (event-clear *am-sleep-ev*)
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 12 "ReleaseSleepLockTransiently"
  (setq *am-sleep-transient* 1)
  (event-signal *am-sleep-ev*)
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 13 "GetAcquiredSleepLockEvent"
  :out-handles ((event copy))
  (am-event event *am-sleep-ev*))

(defipc-command "nn::am::service::ICommonStateGetter" 30 "GetHomeButtonReaderLockAccessor"
  :out-objects ((accessor "nn::am::service::ILockAccessor"))
  (am-give-lock accessor))

(defipc-command "nn::am::service::ICommonStateGetter" 31 "GetReaderLockAccessorEx"
  :args ((button-type u32))
  :out-objects ((accessor "nn::am::service::ILockAccessor"))
  (am-give-lock accessor))

(defipc-command "nn::am::service::ICommonStateGetter" 32 "GetWriterLockAccessorEx"
  :args ((button-type u32))
  :out-objects ((accessor "nn::am::service::ILockAccessor"))
  (am-give-lock accessor))

(defipc-command "nn::am::service::ICommonStateGetter" 50 "IsVrModeEnabled"
  :outs ((enabled b8))
  (setq enabled *am-vr*) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 51 "SetVrModeEnabled"
  :args ((enabled b8))
  (setq *am-vr* (if (= enabled 0) 0 1)) rc-ok)

;; UNVERIFIED: track LCD backlight-off flag
(defipc-command "nn::am::service::ICommonStateGetter" 52 "SetLcdBacklighOffEnabled"
  :args ((enabled b8))
  (setq *am-lcd-backlight-off* (if (= enabled 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 53 "BeginVrModeEx"
  (setq *am-vr* 1) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 54 "EndVrModeEx"
  (setq *am-vr* 0) rc-ok)

;; UNVERIFIED: controller firmware update section & VR debug rect tracking
(defipc-command "nn::am::service::ICommonStateGetter" 55 "IsInControllerFirmwareUpdateSection"
  :outs ((in-section b8))
  (setq in-section *am-ctrl-fw-update*) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 59 "SetVrPositionForDebug"
  :args ((x i32) (y i32) (width i32) (height i32))
  (setq *am-vr-x* x *am-vr-y* y *am-vr-w* width *am-vr-h* height) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 60 "GetDefaultDisplayResolution"
  :outs ((width i32) (height i32))
  (cond ((= *am-docked* 0) (setq width 1280 height 720))
        ((= *am-tv-2160* 1) (setq width 3840 height 2160))
        (t (setq width 1920 height 1080)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 61 "GetDefaultDisplayResolutionChangeEvent"
  :out-handles ((event copy))
  (am-event event *am-res-ev*))

(defipc-command "nn::am::service::ICommonStateGetter" 62 "GetHdcpAuthenticationState"
  :outs ((state i32))
  (setq state 1) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 63 "GetHdcpAuthenticationStateChangeEvent"
  :out-handles ((event copy))
  (am-event event *am-res-ev*))

;; the clocks a program asks for around its loading screens: apm keeps them as Boost mode's (apm.lisp)
(defipc-command "nn::am::service::ICommonStateGetter" 66 "SetCpuBoostMode"
  :args ((mode u32))
  (apm-cpu-boost mode) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 67 "CancelCpuBoostMode"
  ;; UNVERIFIED: reset Boost mode configuration back to Normal (Config7)
  (apm-cpu-boost 0) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 68 "GetBuiltInDisplayType"
  :outs ((type i32))
  ;; UNVERIFIED: standard built-in display type (0)
  (setq type 0) rc-ok)

;; apm's configuration of the mode the console runs in
(defipc-command "nn::am::service::ICommonStateGetter" 91 "GetCurrentPerformanceConfiguration"
  :outs ((configuration u32))
  (setq configuration (apm-configuration-of *am-docked*)) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 130 "EnableStartupLogoDisappearedMessage"
  (am-push am-msg-startup-logo-gone) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 300 "GetSettingsPlatformRegion"
  :outs ((region u32))
  (setq region 1) rc-ok)

;; UNVERIFIED: record exit-to-library-applet flag for next program handover
(defipc-command "nn::am::service::ICommonStateGetter" 900 "SetRequestExitToLibraryAppletAtExecuteNextProgramEnabled"
  (setq *am-exit-to-applet-next* 1) rc-ok)

; Global
(defipc-command "nn::am::service::ICommonStateGetter" 1000 "BeginVrMode3d"
  (setq *am-vr3d* 1) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 1001 "EndVrMode3d"
  (setq *am-vr3d* 0) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 1002 "IsVrModeEnabled3d"
  :outs ((enabled b8))
  (setq enabled *am-vr3d*) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 3 "AllowToEnterSleep"
  (setq *am-sleep-allowed* 1) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 4 "DisallowToEnterSleep"
  (setq *am-sleep-allowed* 0) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 7 "GetCradleStatus"
  :outs ((out-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 14 "GetWakeupCount"
  :outs ((out-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 20 "PushToGeneralChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 90 "SetPerformanceConfigurationChangedNotification"
  :args ((in-raw (bytes #x1 1)))
  (setq *am-perf-notify* (if (= (wr8 in-raw) 0) 0 1))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 100 "SetHandlingHomeButtonShortPressedEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 110 "OpenMyGpuErrorHandler"
  :out-objects ((out-obj0 "nn::am::service::IGpuErrorHandler"))
  (am-give out-obj0 "nn::am::service::IGpuErrorHandler"))

(defipc-command "nn::am::service::ICommonStateGetter" 200 "GetOperationModeSystemInfo"
  :outs ((out-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 502 "IsSleepEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *am-sleep-allowed*)
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 503 "IsDisablingSleepSuppressed"
  :outs ((out-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IGpuErrorHandler" 100 "GetManualGpuErrorInfoSize"
  :outs ((out-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IGpuErrorHandler" 101 "GetManualGpuErrorInfo"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IGpuErrorHandler" 102 "GetManualGpuErrorDetectionSystemEvent"
  :out-handles ((out-handle0 copy))
  (am-new-event out-handle0 0))

(defipc-command "nn::am::service::IGpuErrorHandler" 103 "FinishManualGpuErrorHandling"
  rc-ok)

(defipc-command "nn::am::service::ILockAccessor" 1 "TryLock"
  :args ((return-handle b8))
  :outs ((is-locked b8))
  :out-handles ((event copy))
  (let ((d (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) d))
    (setq is-locked (if (logbitp 16 d) 0 1))
    (setf (aref *obj-data* self) (logior d #x10000))
    (if (= return-handle 0)
        rc-ok
        (progn (setq event (event-new-handle (logand d #xFFFF))) (if (= event 0) rc-out-of-handles rc-ok)))))

(defipc-command "nn::am::service::ILockAccessor" 2 "Unlock"
  (setf (aref *obj-data* self) (logand (aref *obj-data* self) #xFFFF))
  (event-signal (logand (aref *obj-data* self) #xFFFF))
  rc-ok)

(defipc-command "nn::am::service::ILockAccessor" 3 "GetEvent"
  :out-handles ((event copy))
  (am-event event (logand (aref *obj-data* self) #xFFFF)))

(defipc-command "nn::am::service::ILockAccessor" 4 "IsLocked"
  :outs ((is-locked b8))
  (setq is-locked (if (logbitp 16 (aref *obj-data* self)) 1 0)) rc-ok)

;; the application ends, as with ExitProcess
(defipc-command "nn::am::service::ISelfController" 0 "Exit"
  (ipc-say 1 "am: the application exited") (setq *k-exit* 1) (sched-kill-all) rc-ok)

(defipc-command "nn::am::service::ISelfController" 1 "LockExit"
  (setq *am-exit-locked* (+ *am-exit-locked* 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 2 "UnlockExit"
  (when (> *am-exit-locked* 0) (setq *am-exit-locked* (- *am-exit-locked* 1))) rc-ok)

(defipc-command "nn::am::service::ISelfController" 3 "EnterFatalSection"
  (setq *am-fatal-section* (+ *am-fatal-section* 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 4 "LeaveFatalSection"
  (when (> *am-fatal-section* 0) (setq *am-fatal-section* (- *am-fatal-section* 1))) rc-ok)

(defipc-command "nn::am::service::ISelfController" 9 "GetLibraryAppletLaunchableEvent"
  :out-handles ((event copy))
  (am-event event *am-launch-ev*))

(defipc-command "nn::am::service::ISelfController" 10 "SetScreenShotPermission"
  :args ((permission u32))
  (setq *am-screenshot-perm* permission) rc-ok)

(defipc-command "nn::am::service::ISelfController" 11 "SetOperationModeChangedNotification"
  :args ((enabled b8))
  (setq *am-opmode-notify* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 12 "SetPerformanceModeChangedNotification"
  :args ((enabled b8))
  (setq *am-perf-notify* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 13 "SetFocusHandlingMode"
  :args ((notify b8) (background b8) (suspend b8))
  (setq *am-focus-notify* (if (/= notify 0) 1 0)
        *am-focus-bg* (if (/= background 0) 1 0)
        *am-focus-suspend* (if (/= suspend 0) 1 0))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 14 "SetRestartMessageEnabled"
  :args ((enabled b8))
  (setq *am-restart-msg* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 16 "SetOutOfFocusSuspendingEnabled"
  :args ((enabled b8))
  (setq *am-oof-suspend* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 19 "SetAlbumImageOrientation"
  :args ((orientation u32))
  (setq *am-album-orient* orientation) rc-ok)

(defipc-command "nn::am::service::ISelfController" 40 "CreateManagedDisplayLayer"
  :outs ((layer-id u64))
  (setq layer-id *am-next-layer*) (setq *am-next-layer* (+ *am-next-layer* 1)) rc-ok)

;; UNVERIFIED: no system buffer sharing active in offline HLE
(defipc-command "nn::am::service::ISelfController" 41 "IsSystemBufferSharingEnabled"
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 44 "CreateManagedDisplaySeparableLayer"
  :outs ((layer-id u64) (recording-layer-id u64))
  (setq layer-id *am-next-layer* recording-layer-id (+ *am-next-layer* 1))
  (setq *am-next-layer* (+ *am-next-layer* 2))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 62 "SetIdleTimeDetectionExtension"
  :args ((extension u32))
  (setq *am-idle-extension* extension) rc-ok)

(defipc-command "nn::am::service::ISelfController" 63 "GetIdleTimeDetectionExtension"
  :outs ((extension u32))
  (setq extension *am-idle-extension*) rc-ok)

(defipc-command "nn::am::service::ISelfController" 68 "SetAutoSleepDisabled"
  :args ((disabled b8))
  (setq *am-auto-sleep-disabled* (if (= disabled 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 69 "IsAutoSleepDisabled"
  :outs ((disabled b8))
  (setq disabled *am-auto-sleep-disabled*) rc-ok)

;; UNVERIFIED: no system suspend accumulation in HLE; return 0 ticks deterministically
(defipc-command "nn::am::service::ISelfController" 90 "GetAccumulatedSuspendedTickValue"
  :outs ((tick u64))
  (setq tick 0) rc-ok)

(defipc-command "nn::am::service::ISelfController" 91 "GetAccumulatedSuspendedTickChangedEvent"
  :out-handles ((event copy))
  (am-new-event event 1))

(defipc-command "nn::am::service::ISelfController" 100 "SetAlbumImageTakenNotificationEnabled"
  :args ((enabled b8))
  (setq *am-album-notify* (if (= enabled 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 110 "SetApplicationAlbumUserData"
  :buffers ((data #x21))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 120 "SaveCurrentScreenshot"
  :args ((option i32))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 61 "SetMediaPlaybackState"
  :args ((in-raw (bytes #x1 1)))
  (setq *am-media-playing* (if (= (wr8 in-raw) 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 65 "ReportUserIsActive"
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 66 "GetCurrentIlluminance"
  :outs ((out-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 67 "IsIlluminanceAvailable"
  :outs ((out-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 130 "SetRecordVolumeMuted"
  :args ((in-raw (bytes #x1 1)))
  (setq *am-rec-muted* (if (= (wr8 in-raw) 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 2100 "SetRecordingLayerEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *am-rec-layer* (if (= (wr8 in-raw) 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 2200 "SetSharingLayerEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *am-share-layer* (if (= (wr8 in-raw) 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 2300 "SetCopyrightLayerEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *am-copy-layer* (if (= (wr8 in-raw) 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 2400 "SetRtcScreenSharingAudioEnabled"
  :args ((enabled b8))
  (setq *am-rtc-audio* (if (= enabled 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ISelfController" 2401 "SetStreamPlayMirroringAudioEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *am-mirror-audio* (if (= (wr8 in-raw) 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::IWindowController" 1 "GetAppletResourceUserId"
  :outs ((aruid "nn::applet::AppletResourceUserId"))
  (setq aruid +process-id+) rc-ok)

; UNVERIFIED: tracked foreground rights, window visibility, GPU time slice
(defipc-command "nn::am::service::IWindowController" 2 "GetAppletResourceUserIdOfCallerApplet"
  :outs ((out-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IWindowController" 10 "AcquireForegroundRights"
  (setq *am-fg-rights* 1) rc-ok)

(defipc-command "nn::am::service::IWindowController" 11 "ReleaseForegroundRights"
  (setq *am-fg-rights* 0) rc-ok)

(defipc-command "nn::am::service::IWindowController" 12 "RejectToChangeIntoBackground"
  rc-ok)

(defipc-command "nn::am::service::IWindowController" 20 "SetAppletWindowVisibility"
  :args ((in-raw (bytes #x1 1)))
  (setq *am-win-visible* (if (= (wr8 in-raw) 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::IWindowController" 21 "SetAppletGpuTimeSlice"
  :args ((in-raw (bytes #x8 8)))
  (setq *am-gpu-slice* (wr64 in-raw)) rc-ok)

(defun am-volume (v)
  "the f32 V's bits clamped to 0.0 to 1.0 (a NaN or a negative to 0)"
  (declare (type (unsigned-byte 32) v))
  (cond ((logbitp 31 v) 0)
        ((> v #x7F800000) 0)
        ((> v am-volume-one) am-volume-one)
        (t v)))

(defipc-command "nn::am::service::IAudioController" 0 "SetExpectedMasterVolume"
  :args ((main-volume f32) (library-volume f32))
  (setq *am-main-volume* (am-volume main-volume) *am-library-volume* (am-volume library-volume))
  rc-ok)

(defipc-command "nn::am::service::IAudioController" 1 "GetMainAppletExpectedMasterVolume"
  :outs ((volume f32))
  (setq volume *am-main-volume*) rc-ok)

(defipc-command "nn::am::service::IAudioController" 2 "GetLibraryAppletExpectedMasterVolume"
  :outs ((volume f32))
  (setq volume *am-library-volume*) rc-ok)

;; the fade is not played: nothing here plays the game at its expected volume
(defipc-command "nn::am::service::IAudioController" 3 "ChangeMainAppletMasterVolume"
  :args ((volume f32) (fade-time-ns i64))
  (setq *am-main-volume* (am-volume volume)) rc-ok)

;; UNVERIFIED: store clamped transparent volume rate
(defipc-command "nn::am::service::IAudioController" 4 "SetTransparentVolumeRate"
  :args ((rate f32))
  (setq *am-transparent-vol* (am-volume rate)) rc-ok)

(defun am-save-size (type journal)
  "the save data's size of TYPE (1 the account's, 3 the device's): ExtendSaveData's, else the control.nacp's
   account/device save size when loaded, else 64 MiB with no NACP"
  (declare (type (unsigned-byte 32) type journal))
  (let ((d (if (= type 3) 1 0)))
    (cond ((and (or (= type 1) (= type 3)) (= (aref *am-save-extended* d) 1))
           (aref *am-save-size* (+ (* d 2) journal)))
          ((not (nacp-present-p)) am-default-save-size)
          ((or (= type 1) (= type 3))
           (nacp-u64 (+ #x3080 (if (= type 3) 16 0) (* journal 8))))
          (t 0))))

(declaim (type (simple-array (signed-byte 8) (18)) *am-app-language* *am-settings-language*)
         (type (simple-array (signed-byte 8) (288)) *am-lang-priority*))
(defparameter *am-app-language*
  (make-array 18 :element-type '(signed-byte 8)
                 :initial-contents '(2 0 3 4 7 6 14 12 8 10 11 13 1 9 5 14 13 15)))
(defparameter *am-settings-language*
  (make-array 18 :element-type '(signed-byte 8)
                 :initial-contents '(1 12 0 2 3 14 5 4 8 13 9 10 7 16 15 17 -1 -1)))
(defparameter *am-lang-priority*
  (make-array 288 :element-type '(signed-byte 8)
                  :initial-contents
                  '(0 1 5 9 3 4 6 7 8 10 11 2 14 13 12 16 17 -1
                    1 0 3 4 6 7 8 10 11 5 9 2 14 13 12 16 17 -1
                    2 0 1 5 9 3 4 6 7 8 10 11 14 13 12 16 17 -1
                    3 9 1 0 4 6 7 8 10 11 5 2 14 13 12 16 17 -1
                    4 1 0 3 6 7 8 10 11 5 9 2 14 13 12 16 17 -1
                    5 6 0 1 10 9 3 7 4 8 11 2 14 13 12 16 17 -1
                    6 5 1 0 3 4 7 8 10 11 9 2 14 13 12 16 17 -1
                    7 1 0 3 4 6 8 10 11 5 9 2 14 13 12 16 17 -1
                    8 1 0 3 4 6 7 10 11 5 9 2 14 13 12 16 17 -1
                    9 3 0 1 5 6 4 7 8 10 11 2 14 13 12 16 17 -1
                    10 1 0 3 4 6 7 8 11 5 9 2 14 13 12 16 17 -1
                    11 1 0 3 4 6 7 8 10 5 9 2 14 13 12 16 17 -1
                    12 0 1 5 9 3 4 6 7 8 10 11 2 14 13 16 17 -1
                    13 14 0 1 2 5 9 3 4 6 7 8 10 11 12 16 17 -1
                    14 13 0 1 2 5 9 3 4 6 7 8 10 11 12 16 17 -1
                    15 10 5 0 1 2 3 4 6 7 8 9 11 12 14 13 16 17)))

(defun am-desired-language (lang supported)
  "the settings language shown for SupportedLanguageFlag bits SUPPORTED: system LANG if supported (or flags 0),
   else the first supported fallback in ns's priority table ([SCARLETNX] am.c)"
  (declare (type (unsigned-byte 32) lang supported))
  (let* ((l (if (>= lang set-languages) 1 lang))
         (row (* (aref *am-app-language* l) 18)))
    (declare (type (unsigned-byte 32) l) (type (signed-byte 32) row))
    (dotimes (i 18 l)
      (let ((app (aref *am-lang-priority* (+ row i))))
        (when (< app 0) (return l))
        (let ((sl (aref *am-settings-language* app)))
          (when (and (>= sl 0) (or (= supported 0) (logbitp app supported)))
            (return (if (= i 0) l sl))))))))

(defun am-write-display-version (dst)
  "write the 16-byte NUL-terminated DisplayVersion into DST: from control.nacp (#x3060), else \"1.0.0\""
  (declare (type (unsigned-byte 32) dst))
  (if (<= #x3070 *nacp-size*)
      (progn (dotimes (i 15) (out-put (+ dst i) 1 (nacp-u8 (+ #x3060 i))))
             (out-put (+ dst 15) 1 0))
      (progn (out-put dst 8 am-display-version)
             (out-put (+ dst 8) 8 0)))
  nil)

(defun am-clear-play-statistics (statistics statistics-size)
  "zero the ApplicationPlayStatistics output buffer when non-zero -> 0 entries"
  (declare (type (unsigned-byte 64) statistics) (type (unsigned-byte 32) statistics-size))
  (when (/= statistics 0)
    (dotimes (i statistics-size) (ww8 (+ statistics i) 0)))
  0)

(defipc-command "nn::am::service::IApplicationFunctions" 1 "PopLaunchParameter"
  :args ((kind u32))
  :out-objects ((storage "nn::am::service::IStorage"))
  (cond ((= kind 1)                              ; the user channel: the last storage unpopped, with its reference
         (if (= *am-chan-count* 0)
             rc-am-not-available
             (let ((r (am-give storage "nn::am::service::IStorage" (aref *am-chan* (- *am-chan-count* 1)))))
               (declare (type (unsigned-byte 32) r))
               (when (= r rc-ok) (setq *am-chan-count* (- *am-chan-count* 1)))
               r)))
        ((/= kind 2) rc-am-not-available)        ; PreselectedUser (2) is the only other kind with data
        ((= *am-preselected-popped* 1) rc-am-not-available)
        (t (let ((s (am-storage-new #x88)))
             (declare (type (unsigned-byte 32) s))
             (if (= s am-storage-max)
                 rc-out-of-handles
                 (let ((r (am-give storage "nn::am::service::IStorage" s)))
                   (declare (type (unsigned-byte 32) r))
                   (if (/= r rc-ok)
                       (progn (am-storage-unref s) r)
                       (progn (setq *am-preselected-popped* 1)
                              (am-storage-put32 s 0 am-preselected-user-magic)
                              (am-storage-put32 s 4 1)
                              (am-storage-put32 s 8 (ldb (byte 32 0) +acc-uid0+))
                              (am-storage-put32 s 12 (ldb (byte 32 32) +acc-uid0+))
                              (am-storage-put32 s 16 (ldb (byte 32 0) +acc-uid1+))
                              (am-storage-put32 s 20 (ldb (byte 32 32) +acc-uid1+))
                              rc-ok))))))))

(defipc-command "nn::am::service::IApplicationFunctions" 20 "EnsureSaveData"
  :args ((uid "nn::account::Uid"))
  :outs ((required-size u64))
  (setq required-size 0) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 21 "GetDesiredLanguage"
  :outs ((code "nn::settings::LanguageCode"))
  (out-put code 8 (aref *set-code* (am-desired-language (set-language) (nacp-u32 #x302C))))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 22 "SetTerminateResult"
  :args ((result u32))
  (setq *am-terminate-result* result) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 23 "GetDisplayVersion"
  :outs ((version "nn::oe::DisplayVersion"))
  (am-write-display-version version)
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 25 "ExtendSaveData"
  :args ((type u8) (uid "nn::account::Uid") (normal-size i64) (journal-size i64))
  :outs ((required-size i64))
  (when (or (= type 1) (= type 3))
    (let ((d (if (= type 3) 1 0)))
      (setf (aref *am-save-size* (* d 2)) (ldb (byte 64 0) normal-size)
            (aref *am-save-size* (+ (* d 2) 1)) (ldb (byte 64 0) journal-size)
            (aref *am-save-extended* d) 1)))
  (setq required-size 0)                       ; the space still missing: there always is enough
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 26 "GetSaveDataSize"
  :args ((type u8) (uid "nn::account::Uid"))
  :outs ((normal-size i64) (journal-size i64))
  (setq normal-size (am-save-size type 0) journal-size (am-save-size type 1))
  rc-ok)

;; no cache storage is kept, so nothing is required, as Eden's stub answers; Nand
(defipc-command "nn::am::service::IApplicationFunctions" 27 "CreateCacheStorage"
  :args ((index u16) (normal-size i64) (journal-size i64))
  :outs ((target-media u32) (required-size i64))
  (setq target-media 1 required-size 0) rc-ok)

;; the largest save data the console allows, as Eden answers
(defipc-command "nn::am::service::IApplicationFunctions" 28 "GetSaveDataSizeMax"
  :outs ((normal-size i64) (journal-size i64))
  (setq normal-size #xFFFFFFF journal-size #xFFFFFFF) rc-ok)

; UNVERIFIED: home-button blocking, license selection, device save max
(defipc-command "nn::am::service::IApplicationFunctions" 29 "GetCacheStorageMax"
  :outs ((out-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 30 "BeginBlockingHomeButtonShortAndLongPressed"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 31 "EndBlockingHomeButtonShortAndLongPressed"
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 32 "BeginBlockingHomeButton"
  :args ((timeout-ns i64))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 33 "EndBlockingHomeButton"
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 34 "SelectApplicationLicense"
  :buffers ((types #x5))
  :outs ((type "nn::oe::ApplicationLicenseType"))
  (setq type 0) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 35 "GetDeviceSaveDataSizeMax"
  :outs ((normal-size i64) (journal-size i64))
  (setq normal-size #xFFFFFFF journal-size #xFFFFFFF) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 36 "GetLimitedApplicationLicense"
  :outs ((out-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 37 "GetLimitedApplicationLicenseUpgradableEvent"
  :out-handles ((event copy))
  (am-new-event event 0))

(defipc-command "nn::am::service::IApplicationFunctions" 40 "NotifyRunning"
  :outs ((became-running b8))
  (setq became-running 1) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 50 "GetPseudoDeviceId"
  :outs ((id "nn::util::Uuid"))
  (out-put id 8 0)
  (out-put (+ id 8) 8 +acc-uid0+)
  rc-ok)

;; UNVERIFIED: stateful media playback, gameplay recording, crash-report, and copyright overlay controls
(defipc-command "nn::am::service::IApplicationFunctions" 60 "SetMediaPlaybackStateForApplication"
  :args ((playing b8))
  (setq *am-media-playing* (if (= playing 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 66 "InitializeGamePlayRecording"
  :args ((size u64))
  :handles ((transfer-memory copy))
  (setq *am-rec-size* size *am-rec-state* 1) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 67 "SetGamePlayRecordingState"
  :args ((state u32))
  (setq *am-rec-state* state) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 68 "RequestFlushGamePlayingMovieForDebug"
  (setq *am-rec-flushed* (+ *am-rec-flushed* 1)) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 90 "EnableApplicationCrashReport"
  :args ((enabled b8))
  (setq *am-crash-report* (if (= enabled 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 100 "InitializeApplicationCopyrightFrameBuffer"
  :args ((width i32) (height i32) (size u64))
  :handles ((transfer-memory copy))
  (setq *am-copyright-w* width *am-copyright-h* height *am-copyright-size* size) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 101 "SetApplicationCopyrightImage"
  :args ((x i32) (y i32) (width i32) (height i32) (window-origin-mode i32))
  :buffers ((image #x45))
  (setq *am-copyright-x* x *am-copyright-y* y *am-copyright-w* width *am-copyright-h* height
        *am-copyright-mode* window-origin-mode *am-copyright-img-bytes* image-size)
  rc-ok)

; UNVERIFIED: shutdown/reboot/thanks exit cleanly (unexercised handover paths)
(defipc-command "nn::am::service::IApplicationFunctions" 65 "IsGamePlayRecordingSupported"
  :outs ((out-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 70 "RequestToShutdown"
  (ipc-say 1 "am: RequestToShutdown") (setq *k-exit* 1) (sched-kill-all) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 71 "RequestToReboot"
  (ipc-say 1 "am: RequestToReboot") (setq *k-exit* 1) (sched-kill-all) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 80 "ExitAndRequestToShowThanksMessage"
  (ipc-say 1 "am: ExitAndRequestToShowThanksMessage") (setq *k-exit* 1) (sched-kill-all) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 102 "SetApplicationCopyrightVisibility"
  :args ((in-raw (bytes #x1 1)))
  (setq *am-copyright-vis* (if (= (wr8 in-raw) 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 110 "QueryApplicationPlayStatistics"
  :buffers ((statistics #x6 (bytes #x18)) (application-ids #x5 (bytes 8)))
  :outs ((count i32))
  (setq count (am-clear-play-statistics statistics statistics-size))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 111 "QueryApplicationPlayStatisticsByUid"
  :args ((uid "nn::account::Uid"))
  :buffers ((statistics #x6 (bytes #x18)) (application-ids #x5 (bytes 8)))
  :outs ((count i32))
  (setq count (am-clear-play-statistics statistics statistics-size))
  rc-ok)

; UNVERIFIED: multi-program handover launcher not wired yet; kind 0 (< 256) and kind 2 record target program index and stop the current run like Exit, while kind 1 and out-of-range kinds return rc-am-title-id-not-found
(defipc-command "nn::am::service::IApplicationFunctions" 120 "ExecuteProgram"
  :args ((kind u32) (value u64))
  (cond ((or (and (= kind 0) (< value 256)) (= kind 2))
         (let ((idx (if (= kind 2) *am-program* value)))
           (declare (type (unsigned-byte 64) idx))
           (setq *am-execute* (+ idx 1))
           (ipc-say 1 "am: program " (udec *am-program*) " requests program " (udec idx)
                    " (ExecuteProgram kind " (udec kind) "); ending run")
           (setq *k-exit* 1)
           (sched-kill-all)
           rc-ok))
        (t
         (ipc-say 1 "am: ExecuteProgram kind " (udec kind) " value " (udec value) " refused (TitleIdNotFound)")
         rc-am-exec-title-not-found)))

(defipc-command "nn::am::service::IApplicationFunctions" 121 "ClearUserChannel"
  (dotimes (i *am-chan-count*) (am-storage-unref (aref *am-chan* i)))
  (setq *am-chan-count* 0)
  rc-ok)

;; a copy, as ScarletNX and Eden keep one: the program may write its storage again after
(defipc-command "nn::am::service::IApplicationFunctions" 122 "UnpopToUserChannel"
  :objects ((storage "nn::am::service::IStorage"))
  (if (or (= storage 0) (/= (aref *obj-iface* (- storage 1)) (iface-of "nn::am::service::IStorage")))
      rc-ok
      (let ((c (am-storage-copy (aref *obj-data* (- storage 1)))))
        (declare (type (unsigned-byte 32) c))
        (cond ((= c am-storage-max) rc-am-memory-allocation-failed)
              ((= *am-chan-count* am-user-channel)
               (am-storage-unref c)
               (ipc-say 1 "am: the user channel holds 8 storages, no more")
               rc-am-memory-allocation-failed)
              (t (setf (aref *am-chan* *am-chan-count*) c)
                 (setq *am-chan-count* (+ *am-chan-count* 1))
                 rc-ok)))))

(defipc-command "nn::am::service::IApplicationFunctions" 123 "GetPreviousProgramIndex"
  :outs ((index i32))
  (setq index (- *am-started-by* 1)) rc-ok)

;; UNVERIFIED: record all-thread crash dump preference
(defipc-command "nn::am::service::IApplicationFunctions" 124 "EnableApplicationAllThreadDumpOnCrash"
  :args ((enabled b8))
  (setq *am-crash-dump-all* (if (= enabled 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 130 "GetGpuErrorDetectedSystemEvent"
  :out-handles ((event copy))
  (am-new-event event 0))

(defipc-command "nn::am::service::IApplicationFunctions" 131 "SetDelayTimeToAbortOnGpuError"
  :args ((in-raw (bytes #x8 8)))
  (setq *am-gpu-err-delay* (wr32 in-raw)) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 140 "GetFriendInvitationStorageChannelEvent"
  :out-handles ((event copy))
  (am-new-event event 0))

(defipc-command "nn::am::service::IApplicationFunctions" 141 "TryPopFromFriendInvitationStorageChannel"
  :out-objects ((storage "nn::am::service::IStorage"))
  rc-am-not-available)

(defipc-command "nn::am::service::IApplicationFunctions" 150 "GetNotificationStorageChannelEvent"
  :out-handles ((event copy))
  (am-new-event event 0))

(defipc-command "nn::am::service::IApplicationFunctions" 151 "TryPopFromNotificationStorageChannel"
  :out-objects ((storage "nn::am::service::IStorage"))
  rc-am-not-available)

(defipc-command "nn::am::service::IApplicationFunctions" 160 "GetHealthWarningDisappearedSystemEvent"
  :out-handles ((event copy))
  (am-new-event event 0))

;; UNVERIFIED: track HDCP activation preference
(defipc-command "nn::am::service::IApplicationFunctions" 170 "SetHdcpAuthenticationActivated"
  :args ((activated b8))
  (setq *am-hdcp-active* (if (= activated 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 200 "GetLastApplicationExitReason"
  :outs ((out-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 210 "GetUnknownEvent210"
  :out-handles ((event copy))
  (am-new-event event 0))

(defipc-command "nn::am::service::IApplicationFunctions" 320 "Unknown320"
  :outs ((out-raw (bytes #x2 2)))
  ;; UNVERIFIED: ns1/23.0.1 dump expects 2-byte raw output; zero it
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 321 "Unknown321"
  :outs ((out-raw (bytes #x1 1)))
  ;; UNVERIFIED: ns2/23.0.1 dump expects 1-byte raw output; zero it
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 330 "IsLanguageSelectionLimited"
  :outs ((limited b8))
  (setq limited 0) rc-ok)

;; nn::album::InitializeMovieMaker (ScarletNX am.c): checks transfer memory, allocates an offscreen layer handle
(defipc-command "nn::am::service::IApplicationFunctions" 1000 "CreateMovieMaker"
  :args ((size u64))
  :handles ((transfer-memory copy))
  :out-objects ((movie-maker "nn::am::service::IMovieMaker"))
  (let ((m (handle-object transfer-memory handle-tmem)))
    (declare (type (unsigned-byte 32) m))
    (if (= m handle-none)
        rc-invalid-handle
        (progn (setq *am-movie-layer* *am-next-layer* *am-next-layer* (+ *am-next-layer* 1))
               (am-give movie-maker "nn::am::service::IMovieMaker")))))

(defmacro am-give-applet (var id mode)
  (let ((a (gensym "APPLET")) (r (gensym "RC")))
    `(let ((,a (am-applet-new ,id ,mode)))
       (declare (type (unsigned-byte 32) ,a))
       (if (= ,a am-applet-max)
           rc-out-of-handles
           (let ((,r (am-give ,var "nn::am::service::ILibraryAppletAccessor" ,a)))
             (declare (type (unsigned-byte 32) ,r))
             (unless (= ,r rc-ok) (am-applet-free ,a))
             ,r)))))

(defmacro am-give-tmem-storage (var size handle handle-only)
  (let ((m (gensym "TMEM")) (s (gensym "ST")) (r (gensym "RC")))
    `(let ((,m (handle-object ,handle handle-tmem)))
       (declare (type (unsigned-byte 32) ,m))
       (cond ((= ,m handle-none) rc-invalid-handle)
             ((or (< ,size 0) (> (wrap 64 ,size) (tmem-size ,m))) rc-am-out-of-bounds)
             (t (let ((,s (am-storage-tmem (wrap 64 ,size) ,m ,handle-only)))
                  (declare (type (unsigned-byte 32) ,s))
                  (if (= ,s am-storage-max)
                      rc-am-memory-allocation-failed
                      (let ((,r (am-give ,var "nn::am::service::IStorage" ,s)))
                        (declare (type (unsigned-byte 32) ,r))
                        (unless (= ,r rc-ok) (am-storage-unref ,s))
                        ,r))))))))

(defipc-command "nn::am::service::ILibraryAppletCreator" 0 "CreateLibraryApplet"
  :args ((applet-id u32) (library-applet-mode u32))
  :out-objects ((accessor "nn::am::service::ILibraryAppletAccessor"))
  (am-give-applet accessor applet-id library-applet-mode))

(defipc-command "nn::am::service::ILibraryAppletCreator" 1 "TerminateAllLibraryApplets"
  (dotimes (a am-applet-max)
    (when (= (aref *am-ap-used* a) 1) (am-applet-finish a)))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletCreator" 2 "AreAnyLibraryAppletsLeft"
  :outs ((out-raw (bytes #x1 1)))
  (let ((left 0))
    (declare (type (unsigned-byte 8) left))
    (dotimes (a am-applet-max)
      (when (and (= (aref *am-ap-used* a) 1) (= (aref *am-ap-completed* a) 0))
        (setq left 1)))
    (out-put out-raw 1 left))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletCreator" 3 "CreateLibraryAppletEx"
  :args ((applet-id u32) (library-applet-mode u32) (thread-id u64))
  :out-objects ((accessor "nn::am::service::ILibraryAppletAccessor"))
  (am-give-applet accessor applet-id library-applet-mode))

(defipc-command "nn::am::service::ILibraryAppletCreator" 10 "CreateStorage"
  :args ((size i64))
  :out-objects ((storage "nn::am::service::IStorage"))
  (if (< size 0)
      rc-am-out-of-bounds
      (let* ((usz (wrap 64 size))
             (s (if (> usz am-storage-bytes) am-storage-max (am-storage-new usz))))
        (declare (type (unsigned-byte 64) usz) (type (unsigned-byte 32) s))
        (if (= s am-storage-max)
            rc-am-memory-allocation-failed
            (let ((r (am-give storage "nn::am::service::IStorage" s)))
              (declare (type (unsigned-byte 32) r))
              (unless (= r rc-ok) (am-storage-unref s))
              r)))))

(defipc-command "nn::am::service::ILibraryAppletCreator" 11 "CreateTransferMemoryStorage"
  :args ((is-writable b8) (size i64))
  :handles ((transfer-memory copy))
  :out-objects ((storage "nn::am::service::IStorage"))
  (am-give-tmem-storage storage size transfer-memory 0))

(defipc-command "nn::am::service::ILibraryAppletCreator" 12 "CreateHandleStorage"
  :args ((size i64))
  :handles ((transfer-memory copy))
  :out-objects ((storage "nn::am::service::IStorage"))
  (am-give-tmem-storage storage size transfer-memory 1))

(defun am-controller-out (a)
  "Controller applet result storage (0xC bytes): connected player count, Npad id, and Ok/Cancel ([SCARLETNX])."
  (declare (type (unsigned-byte 32) a))
  (let ((nin (aref *am-ap-nin* a)) (priv am-storage-max) (arg am-storage-max)
        (ver 0) (mode 0) (min-p 1) (max-p 1) (single 0) (s (am-storage-new #xC)))
    (declare (type (unsigned-byte 32) nin priv arg ver mode s) (type (signed-byte 32) min-p max-p)
             (type (unsigned-byte 8) single))
    (when (= s am-storage-max) (return-from am-controller-out am-storage-max))
    (when (> nin 0)
      (let ((c (aref *am-ap-in* (* a am-in-data))))
        (declare (type (unsigned-byte 32) c))
        (when (>= (aref *am-st-size* c) 12) (setq ver (am-st-get32 c 8)))))
    (dotimes (i nin)
      (let* ((st (aref *am-ap-in* (+ (* a am-in-data) i)))
             (sz (aref *am-st-size* st)))
        (declare (type (unsigned-byte 32) st) (type (unsigned-byte 64) sz))
        (cond ((= i (- nin 1)) (setq arg st))
              ((and (>= sz #x14) (= (am-st-get32 st 0) #x14) (= priv am-storage-max)) (setq priv st)))))
    (when (< priv am-storage-max)
      (let ((pm (am-st-get8 priv #xA)))
        (declare (type (unsigned-byte 32) pm))
        (setq mode (cond ((or (= pm 3) (= pm 4)) 2) ((<= pm 4) pm) (t 0)))))
    (when (= mode 0)
      (when (and (< arg am-storage-max) (>= (aref *am-st-size* arg) 7))
        (let* ((asz (aref *am-st-size* arg))
               (n (cond ((>= asz (+ 8 (* 8 (+ 4 #x81)))) 8)
                        ((>= asz (+ 8 (* 4 (+ 4 #x81)))) 4)
                        ((>= ver 7) 8)
                        (t 4)))
               (lo (sext 8 (am-st-get8 arg 0)))
               (hi (sext 8 (am-st-get8 arg 1))))
          (declare (type (unsigned-byte 64) asz) (type (signed-byte 32) n lo hi))
          (setq min-p (max 0 (min lo n))
                max-p (max (max min-p 1) (min hi n))
                single (if (= (am-st-get8 arg 5) 0) 0 1))
          (when (= single 1) (setq min-p 1 max-p 1)))))
    (let* ((players (if (or (= single 1) (/= mode 0)) 1 (min 1 max-p)))
           (npad (if (and (= *am-docked* 0) (= (aref *hid-style* 0) 0)) #x20 0))
           (cancelled (if (and (= mode 0) (< 1 min-p)) 2 0)))
      (declare (type (unsigned-byte 32) players npad cancelled))
      (am-st-set8 s 0 (wrap 8 players))
      (am-storage-put32 s 4 npad)
      (am-storage-put32 s 8 cancelled))
    s))

(defun am-swkbd-out (a)
  "Whole-applet software keyboard reply storage (0x7D8 bytes): answers Player or initial text when headless."
  (declare (type (unsigned-byte 32) a))
  (let ((s (am-storage-new am-swkbd-out)) (nin (aref *am-ap-nin* a))
        (min-c 0) (max-c am-swkbd-units) (utf8 0) (off 0) (len 0) (n 0) (cancel 0))
    (declare (type (unsigned-byte 32) s nin min-c max-c utf8 off len n cancel))
    (when (= s am-storage-max) (return-from am-swkbd-out am-storage-max))
    (when (> nin 1)
      (let* ((cfg (aref *am-ap-in* (+ (* a am-in-data) 1))) (csz (aref *am-st-size* cfg)))
        (declare (type (unsigned-byte 32) cfg) (type (unsigned-byte 64) csz))
        (when (>= csz #x3B4)
          (let ((mv (am-st-get32 cfg #x3AC)))
            (declare (type (unsigned-byte 32) mv))
            (when (and (/= mv 0) (< mv max-c)) (setq max-c mv)))
          (setq min-c (am-st-get32 cfg #x3B0)))
        (when (>= csz #x3D4)
          (let ((gen2 (>= csz #x530)))
            (setq utf8 (am-st-get8 cfg (if gen2 #x3AA #x3BD))
                  off (am-st-get32 cfg (if gen2 #x3BC #x3C0))
                  len (am-st-get32 cfg (if gen2 #x3C0 #x3C4)))))))
    (when (> min-c max-c) (setq min-c max-c))
    (when (and (> len 0) (> nin 2))
      (let* ((work (aref *am-ap-in* (+ (* a am-in-data) 2))) (wsz (aref *am-st-size* work)))
        (declare (type (unsigned-byte 32) work) (type (unsigned-byte 64) wsz))
        (when (and (< off wsz) (<= len (ash (- wsz off) -1)) (<= len max-c))
          (dotimes (i len)
            (let ((u (am-st-get16 work (+ off (* 2 i)))))
              (declare (type (unsigned-byte 16) u))
              (when (= u 0) (return))
              (if (/= utf8 0) (am-st-set8 s (+ 4 i) (wrap 8 u)) (am-st-set8 s (+ 4 (* 2 i)) (ldb (byte 8 0) u)))
              (when (= utf8 0) (am-st-set8 s (+ 4 (* 2 i) 1) (ldb (byte 8 8) u)))
              (setq n (+ n 1)))))))
    (when (= n 0)
      (setq n (min 6 max-c))
      (dotimes (i n)
        (let ((ch (ldb (byte 8 (* 8 i)) +acc-nickname+)))
          (declare (type (unsigned-byte 8) ch))
          (if (/= utf8 0) (am-st-set8 s (+ 4 i) ch) (am-st-set8 s (+ 4 (* 2 i)) ch)))))
    (when (< n min-c)
      (setq cancel 1)
      (dotimes (i (- am-swkbd-out 4)) (am-st-set8 s (+ 4 i) 0)))
    (am-storage-put32 s 0 cancel)
    s))

(defun am-mii-edit-out (a)
  "Mii editor reply storage: edits pass CharInfo unchanged, shows succeed, create/append cancel."
  (declare (type (unsigned-byte 32) a))
  (let ((nin (aref *am-ap-nin* a)) (in am-storage-max) (mode 1))
    (declare (type (unsigned-byte 32) nin in mode))
    (dotimes (i nin)
      (let ((st (aref *am-ap-in* (+ (* a am-in-data) i))))
        (declare (type (unsigned-byte 32) st))
        (when (and (= in am-storage-max) (>= (aref *am-st-size* st) #x100)) (setq in st))))
    (when (< in am-storage-max) (setq mode (am-st-get32 in 4)))
    (if (or (= mode 4) (= mode 5))
        (let ((s (am-storage-new #x80)) (res (if (and (= mode 5) (< in am-storage-max)) 0 1)))
          (declare (type (unsigned-byte 32) s res))
          (when (= s am-storage-max) (return-from am-mii-edit-out am-storage-max))
          (am-storage-put32 s 0 res)
          (when (= res 0) (dotimes (i #x58) (am-st-set8 s (+ 4 i) (am-st-get8 in (+ #xC i)))))
          s)
        (let ((s (am-storage-new #x20)))
          (declare (type (unsigned-byte 32) s))
          (when (= s am-storage-max) (return-from am-mii-edit-out am-storage-max))
          (am-storage-put32 s 0 (if (or (= mode 1) (> mode 5)) 1 0))
          s))))

(defun am-web-out (a)
  "Web applet reply storage: newer TLV exit reason (0) or WebCommonReturnValue (0x1010 zeros)."
  (declare (type (unsigned-byte 32) a))
  (let ((nin (aref *am-ap-nin* a)) (ver 0) (shim 0))
    (declare (type (unsigned-byte 32) nin ver shim))
    (when (> nin 0)
      (let ((in0 (aref *am-ap-in* (* a am-in-data))))
        (declare (type (unsigned-byte 32) in0))
        (when (>= (aref *am-st-size* in0) 12) (setq ver (am-st-get32 in0 8)))))
    (when (> nin 1)
      (let ((in1 (aref *am-ap-in* (+ (* a am-in-data) 1))))
        (declare (type (unsigned-byte 32) in1))
        (when (>= (aref *am-st-size* in1) 8) (setq shim (am-st-get32 in1 4)))))
    (if (or (and (= shim 5) (>= ver #x80000)) (and (= shim 4) (>= ver #x30000)))
        (let ((s (am-storage-new am-web-tlv-size)))
          (declare (type (unsigned-byte 32) s))
          (when (= s am-storage-max) (return-from am-web-out am-storage-max))
          (am-st-set8 s 0 1)
          (am-storage-put32 s 4 shim)
          (am-st-set8 s 8 1)
          (am-st-set8 s 10 4)
          s)
        (am-storage-new #x1010))))

(defun am-kb-push-reply (a type size)
  "queue a software keyboard interactive reply storage and signal the interactive event -> storage slot or AM-STORAGE-MAX"
  (declare (type (unsigned-byte 32) a type size))
  (if (>= (aref *am-ap-nout* a) am-out-data)
      am-storage-max
      (let ((s (am-storage-new size)))
        (declare (type (unsigned-byte 32) s))
        (when (< s am-storage-max)
          (am-storage-put32 s 0 (aref *am-ap-kb-state* a))
          (am-storage-put32 s 4 type)
          (setf (aref *am-ap-out* (+ (* a am-out-data) (aref *am-ap-nout* a))) s
                (aref *am-ap-nout* a) (+ (aref *am-ap-nout* a) 1))
          (event-signal (aref *am-ap-inter-ev* a)))
        s)))

(defun am-kb-push-text (a decided)
  (declare (type (unsigned-byte 32) a) (type (unsigned-byte 8) decided))
  (let* ((utf8 (aref *am-ap-kb-utf8* a))
         (rtype (cond ((/= decided 0) (if (/= utf8 0) 9 5)) (t (if (/= utf8 0) 7 2))))
         (tb (if (/= utf8 0) #x7D4 #x3EC))
         (extra (if (/= decided 0) 4 12))
         (s (am-kb-push-reply a rtype (+ 8 tb extra)))
         (len (aref *am-ap-kb-len* a)))
    (declare (type (unsigned-byte 32) utf8 rtype tb extra s len))
    (when (< s am-storage-max)
      (dotimes (i (min len am-swkbd-text-chars))
        (let ((ch (aref *am-ap-kb-text* (+ (* a am-swkbd-text-chars) i))))
          (declare (type (unsigned-byte 16) ch))
          (if (/= utf8 0)
              (am-st-set8 s (+ 8 i) (wrap 8 ch))
              (progn (am-st-set8 s (+ 8 (* 2 i)) (ldb (byte 8 0) ch))
                     (am-st-set8 s (+ 8 (* 2 i) 1) (ldb (byte 8 8) ch))))))
      (am-storage-put32 s (+ 8 tb) len)
      (when (= decided 0)
        (am-storage-put32 s (+ 8 tb 4) #xFFFFFFFF)
        (am-storage-put32 s (+ 8 tb 8) (wrap 32 (aref *am-ap-kb-cursor* a))))))
  nil)

(defun am-kb-calc (a req size)
  (declare (type (unsigned-byte 32) a req) (type (unsigned-byte 64) size))
  (let ((cursor 0) (text 0))
    (declare (type (unsigned-byte 32) cursor text))
    (cond ((>= size (+ 4 #x4E8)) (setq cursor #x3C text #x90))
          ((>= size (+ 4 #x4A0)) (setq cursor #x1C text #x68))
          (t (return-from am-kb-calc nil)))
    (let ((flags (am-st-get32 req 4)))
      (declare (type (unsigned-byte 32) flags))
      (when (logbitp 3 flags)
        (let ((n 0))
          (declare (type (unsigned-byte 32) n))
          (dotimes (i (- am-swkbd-text-chars 1))
            (let ((ch (am-st-get16 req (+ text (* 2 i)))))
              (declare (type (unsigned-byte 16) ch))
              (setf (aref *am-ap-kb-text* (+ (* a am-swkbd-text-chars) i)) ch)
              (when (= ch 0) (return))
              (setq n (+ n 1))))
          (setf (aref *am-ap-kb-len* a) n)))
      (when (logbitp 4 flags) (setf (aref *am-ap-kb-cursor* a) (sext 32 (am-st-get32 req cursor))))
      (when (logbitp 5 flags) (setf (aref *am-ap-kb-utf8* a) (if (/= (am-st-get8 req (+ text (* 2 am-swkbd-text-chars))) 0) 1 0)))
      (when (and (= (aref *am-ap-kb-state* a) 0) (logbitp 0 flags))
        (setf (aref *am-ap-kb-state* a) 1)
        (am-kb-push-reply a 0 9))
      (when (and (not (logbitp 0 flags)) (or (logbitp 3 flags) (logbitp 4 flags)) (/= (aref *am-ap-kb-state* a) 0))
        (am-kb-push-text a 0))
      (cond ((and (= (aref *am-ap-kb-state* a) 1) (logbitp 2 flags))
             (when (= (aref *am-ap-kb-len* a) 0)
               (dotimes (i 6) (setf (aref *am-ap-kb-text* (+ (* a am-swkbd-text-chars) i)) (ldb (byte 8 (* 8 i)) +acc-nickname+)))
               (setf (aref *am-ap-kb-len* a) 6))
             (setf (aref *am-ap-kb-state* a) 1)
             (am-kb-push-text a 1))
            ((and (= (aref *am-ap-kb-state* a) 3) (logbitp 7 flags))
             (setf (aref *am-ap-kb-state* a) 1)
             (am-kb-push-reply a 1 8))))
    nil))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 0 "GetAppletStateChangedEvent"
  :out-handles ((event copy))
  (am-event event (aref *am-ap-state-ev* (aref *obj-data* self))))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 1 "IsCompleted"
  :outs ((completed b8))
  (setq completed (aref *am-ap-completed* (aref *obj-data* self))) rc-ok)

;; UNVERIFIED: ensure non-inline applets finish and signal out-data on Start; GetResult returns rc-ok
(defipc-command "nn::am::service::ILibraryAppletAccessor" 10 "Start"
  (let ((a (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) a))
    (unless (am-inline-p a)
      (am-applet-finish a)
      (event-signal (aref *am-ap-out-ev* a)))
    rc-ok))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 20 "RequestExit"
  (am-applet-finish (aref *obj-data* self)) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 25 "Terminate"
  (am-applet-finish (aref *obj-data* self)) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 30 "GetResult"
  rc-ok)

;; UNVERIFIED: stateful applet accessor preferences
(defipc-command "nn::am::service::ILibraryAppletAccessor" 50 "SetOutOfFocusApplicationSuspendingEnabled"
  :args ((enabled b8))
  (setq *am-ap-oof-suspend* (if (= enabled 0) 0 1)) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 60 "PresetLibraryAppletGpuTimeSliceZero"
  (setq *am-gpu-slice* 0) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 90 "Unknown90"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 100 "PushInData"
  :objects ((storage "nn::am::service::IStorage"))
  (let ((a (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) a))
    (when (and (> storage 0)
               (= (aref *obj-iface* (- storage 1)) (iface-of "nn::am::service::IStorage"))
               (< (aref *am-ap-nin* a) am-in-data))
      (let ((s (aref *obj-data* (- storage 1))))
        (declare (type (unsigned-byte 32) s))
        (setf (aref *am-st-refs* s) (+ (aref *am-st-refs* s) 1)
              (aref *am-ap-in* (+ (* a am-in-data) (aref *am-ap-nin* a))) s
              (aref *am-ap-nin* a) (+ (aref *am-ap-nin* a) 1))))
    rc-ok))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 101 "PopOutData"
  :out-objects ((storage "nn::am::service::IStorage"))
  (let ((a (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) a))
    (if (or (= (aref *am-ap-popped* a) 1) (am-inline-p a))
        rc-am-not-available
        (let* ((id (aref *am-ap-id* a))
               (s (cond ((= id am-applet-controller) (am-controller-out a))
                        ((= id am-applet-profile-select)
                         (let ((st (am-storage-new #x18)))
                           (declare (type (unsigned-byte 32) st))
                           (when (< st am-storage-max)
                             (am-storage-put64 st 8 +acc-uid0+)
                             (am-storage-put64 st 16 +acc-uid1+))
                           st))
                        ((= id am-applet-swkbd) (am-swkbd-out a))
                        ((= id am-applet-mii-edit) (am-mii-edit-out a))
                        ((or (= id am-applet-web) (= id am-applet-shop) (= id am-applet-offline-web)
                             (= id am-applet-login-share) (= id am-applet-web-auth))
                         (am-web-out a))
                        (t (am-storage-new #x10)))))
          (declare (type (unsigned-byte 32) id s))
          (if (= s am-storage-max)
              rc-am-memory-allocation-failed
              (let ((r (am-give storage "nn::am::service::IStorage" s)))
                (declare (type (unsigned-byte 32) r))
                (if (/= r rc-ok)
                    (progn (am-storage-unref s) r)
                    (progn (setf (aref *am-ap-popped* a) 1)
                           (event-clear (aref *am-ap-out-ev* a))
                           rc-ok))))))))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 103 "PushInteractiveInData"
  :objects ((storage "nn::am::service::IStorage"))
  (let ((a (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) a))
    (when (and (> storage 0) (am-inline-p a)
               (= (aref *obj-iface* (- storage 1)) (iface-of "nn::am::service::IStorage")))
      (let ((s (aref *obj-data* (- storage 1))))
        (declare (type (unsigned-byte 32) s))
        (when (>= (aref *am-st-size* s) 4)
          (let ((cmd (am-st-get32 s 0)))
            (declare (type (unsigned-byte 32) cmd))
            (cond ((= cmd 4) (setf (aref *am-ap-kb-state* a) 0) (am-applet-finish a))
                  ((= cmd #xA) (am-kb-calc a s (aref *am-st-size* s)))
                  ((= cmd 6) (am-kb-push-reply a #xB 8))
                  ((= cmd #xC) (am-kb-push-reply a #xC 8)))))))
    rc-ok))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 104 "PopInteractiveOutData"
  :out-objects ((storage "nn::am::service::IStorage"))
  (let ((a (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) a))
    (if (= (aref *am-ap-nout* a) 0)
        rc-am-not-available
        (let* ((base (* a am-out-data))
               (s (aref *am-ap-out* base))
               (r (am-give storage "nn::am::service::IStorage" s)))
          (declare (type (unsigned-byte 32) base s r))
          (when (= r rc-ok)
            (let ((n (- (aref *am-ap-nout* a) 1)))
              (declare (type (unsigned-byte 32) n))
              (dotimes (i n) (setf (aref *am-ap-out* (+ base i)) (aref *am-ap-out* (+ base i 1))))
              (setf (aref *am-ap-nout* a) n)
              (when (= n 0) (event-clear (aref *am-ap-inter-ev* a)))))
          r))))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 105 "GetPopOutDataEvent"
  :out-handles ((event copy))
  (am-event event (aref *am-ap-out-ev* (aref *obj-data* self))))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 106 "GetPopInteractiveOutDataEvent"
  :out-handles ((event copy))
  (am-event event (aref *am-ap-inter-ev* (aref *obj-data* self))))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 120 "GetLibraryAppletInfo"
  :outs ((info "nn::am::service::LibraryAppletInfo"))
  (let ((a (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) a))
    (out-put info 4 (aref *am-ap-id* a))
    (out-put (+ info 4) 4 (aref *am-ap-mode* a))
    rc-ok))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 110 "NeedsToExitProcess"
  :outs ((out-raw (bytes #x1 1)))
  rc-ok)

;; UNVERIFIED: grant foreground rights to requesting applet
(defipc-command "nn::am::service::ILibraryAppletAccessor" 150 "RequestForAppletToGetForeground"
  (setq *am-fg-rights* 1) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 160 "GetIndirectLayerConsumerHandle"
  :args ((pid pid))
  :outs ((out-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 170 "GetUnknown170Event"
  :out-handles ((event copy))
  (am-event event (aref *am-ap-u170-ev* (aref *obj-data* self))))

(defipc-command "nn::am::service::IStorage" 0 "Open"
  :out-objects ((accessor "nn::am::service::IStorageAccessor"))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (/= (aref *am-st-handle-only* s) 0)
        rc-am-opened-as-wrong-type
        (progn
          (setf (aref *am-st-refs* s) (+ (aref *am-st-refs* s) 1))
          (let ((r (am-give accessor "nn::am::service::IStorageAccessor" s)))
            (declare (type (unsigned-byte 32) r))
            (unless (= r rc-ok) (am-storage-unref s))
            r)))))

(defipc-command "nn::am::service::IStorage" 1 "OpenTransferStorage"
  :out-objects ((accessor "nn::am::service::ITransferStorageAccessor"))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *am-st-handle-only* s) 0)
        rc-am-opened-as-wrong-type
        (progn
          (setf (aref *am-st-refs* s) (+ (aref *am-st-refs* s) 1))
          (let ((r (am-give accessor "nn::am::service::ITransferStorageAccessor" s)))
            (declare (type (unsigned-byte 32) r))
            (unless (= r rc-ok) (am-storage-unref s))
            r)))))

(defipc-command "nn::am::service::IStorageAccessor" 0 "GetSize"
  :outs ((size i64))
  (setq size (aref *am-st-size* (aref *obj-data* self))) rc-ok)

(defipc-command "nn::am::service::IStorageAccessor" 10 "Write"
  :args ((offset i64))
  :buffers ((data #x21))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (not (am-range-ok s offset data-size))
        rc-am-out-of-bounds
        (progn (dotimes (i data-size) (am-st-set8 s (+ offset i) (wr8 (+ data i))))
               rc-ok))))

;; the whole buffer, as Eden checks a read: one that runs past the end is refused, not cut
(defipc-command "nn::am::service::IStorageAccessor" 11 "Read"
  :args ((offset i64))
  :buffers ((data #x22))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (not (am-range-ok s offset data-size))
        rc-am-out-of-bounds
        (progn (dotimes (i data-size) (ww8 (+ data i) (am-st-get8 s (+ offset i))))
               rc-ok))))

(defipc-command "nn::am::service::ITransferStorageAccessor" 0 "GetSize"
  :outs ((size i64))
  (setq size (aref *am-st-size* (aref *obj-data* self))) rc-ok)

(defipc-command "nn::am::service::ITransferStorageAccessor" 1 "GetHandle"
  :outs ((size i64))
  :out-handles ((transfer-memory copy))
  (let* ((s (aref *obj-data* self))
         (m (aref *am-st-tmem* s))
         (h (if (< m tmem-max) (handle-new-kind handle-tmem m) 0)))
    (declare (type (unsigned-byte 32) s m h))
    (if (= h 0)
        rc-out-of-handles
        (progn (tmem-ref m)
               (setq size (aref *am-st-size* s) transfer-memory h)
               rc-ok))))

;;; ---- movie maker and grc:c (offscreen layers; recording refused with capsrv NotSupported) -------

(defun am-movie-refused (command layer-handle)
  "a movie recording command refused with capsrv's NotSupported (ScarletNX am_movie_refused)"
  (declare (type string command) (type (unsigned-byte 64) layer-handle))
  (when (ipc-say-once #x47524301)
    (ipc-say 1 "am: no movie is recorded here: " (host-write-string command) " of layer " (udec layer-handle)
             " answers capsrv's NotSupported"))
  rc-capsrv-not-supported)

(defipc-command "nn::am::service::IMovieMaker" 0 "GetGrcMovieMaker"
  :out-objects ((movie-maker "nn::grcsrv::IMovieMaker"))
  (am-give movie-maker "nn::grcsrv::IMovieMaker"))

(defipc-command "nn::am::service::IMovieMaker" 1 "GetLayerHandle"
  :outs ((layer-handle u64))
  (setq layer-handle *am-movie-layer*) rc-ok)

(defipc-command "nn::grcsrv::IMovieMaker" 2 "CreateVideoProxy"
  :out-objects ((proxy "nns::hosbinder::IHOSBinderDriver"))
  (am-give proxy "nns::hosbinder::IHOSBinderDriver"))

(defipc-command "nn::grcsrv::IMovieMaker" 9 "SetAlbumShimLibraryVersion"
  :args ((version u64))
  rc-ok)

(defipc-command "nn::grcsrv::IMovieMaker" 10 "OpenOffscreenLayer"
  :args ((layer-handle u64))
  :outs ((binder-id i32))
  (let ((b (vi-offscreen-layer-open layer-handle)))
    (declare (type (unsigned-byte 32) b))
    (if (= b 0)
        (progn (ipc-say 1 "am: no vi layer place free for movie maker layer " (udec layer-handle))
               rc-am-vi-op-failed)
        (progn (setq binder-id b) rc-ok))))

(defipc-command "nn::grcsrv::IMovieMaker" 11 "CloseOffscreenLayer"
  :args ((layer-handle u64))
  (vi-offscreen-layer-close layer-handle) rc-ok)

(defipc-command "nn::grcsrv::IMovieMaker" 20 "StartOffscreenRecording"
  :args ((layer-handle u64))
  (am-movie-refused "StartOffscreenRecording" layer-handle))

(defipc-command "nn::grcsrv::IMovieMaker" 21 "AbortOffscreenRecording"
  :args ((layer-handle u64))
  (am-movie-refused "AbortOffscreenRecording" layer-handle))

(defipc-command "nn::grcsrv::IMovieMaker" 22 "RequestOffscreenRecordingFinishReady"
  :args ((layer-handle u64))
  (am-movie-refused "RequestOffscreenRecordingFinishReady" layer-handle))

(defipc-command "nn::grcsrv::IMovieMaker" 23 "CompleteOffscreenRecordingFinish"
  :args ((layer-handle u64))
  :buffers ((data #x5))
  (am-movie-refused "CompleteOffscreenRecordingFinish" layer-handle))

(defipc-command "nn::grcsrv::IMovieMaker" 24 "StartOffscreenRecordingEx"
  :args ((layer-handle u64) (parameter "nn::grcsrv::OffscreenRecordingParameter"))
  (am-movie-refused "StartOffscreenRecordingEx" layer-handle))

(defipc-command "nn::grcsrv::IMovieMaker" 25 "CompleteOffscreenRecordingFinishEx0"
  :args ((layer-handle u64) (thumbnail-width i32) (thumbnail-height i32))
  :buffers ((data #x5) (thumbnail #x5))
  (am-movie-refused "CompleteOffscreenRecordingFinishEx0" layer-handle))

(defipc-command "nn::grcsrv::IMovieMaker" 26 "CompleteOffscreenRecordingFinishEx1"
  :args ((layer-handle u64) (thumbnail-width i32) (thumbnail-height i32))
  :buffers ((data #x5) (thumbnail #x5))
  :outs ((entry (bytes #x20 8)))
  (am-movie-refused "CompleteOffscreenRecordingFinishEx1" layer-handle))

(defipc-command "nn::grcsrv::IMovieMaker" 30 "GetOffscreenLayerError"
  :args ((layer-handle u64))
  rc-ok)

(defipc-command "nn::grcsrv::IMovieMaker" 41 "EncodeOffscreenLayerAudioSample"
  :args ((layer-handle u64))
  :buffers ((sample #x5))
  :outs ((encoded-size u64))
  (am-movie-refused "EncodeOffscreenLayerAudioSample" layer-handle))

(defipc-command "nn::grcsrv::IMovieMaker" 50 "GetOffscreenLayerRecordingFinishReadyEvent"
  :args ((layer-handle u64))
  :out-handles ((event copy))
  (am-new-event event 0))

(defipc-command "nn::grcsrv::IMovieMaker" 52 "GetOffscreenLayerAudioEncodeReadyEvent"
  :args ((layer-handle u64))
  :out-handles ((event copy))
  (am-new-event event 0))

; UNVERIFIED: grc:c service sub-interfaces and offscreen recorder commands ported from stubs/grcsrv
(defipc-command "nn::grcsrv::IGrcService" 1 "OpenContinuousRecorder"
  :args ((in-raw (bytes #x28 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IContinuousRecorder"))
  (am-give out-obj0 "nn::grcsrv::IContinuousRecorder"))

(defipc-command "nn::grcsrv::IGrcService" 2 "OpenGameMovieTrimmer"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IGameMovieTrimmer"))
  (am-give out-obj0 "nn::grcsrv::IGameMovieTrimmer"))

(defipc-command "nn::grcsrv::IGrcService" 3 "OpenOffscreenRecorder"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IOffscreenRecorder"))
  (am-give out-obj0 "nn::grcsrv::IOffscreenRecorder"))

(defipc-command "nn::grcsrv::IGrcService" 10 "Cmd10"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::grcsrv::IContinuousRecorder"))
  (am-give out-obj0 "nn::grcsrv::IContinuousRecorder"))

(defipc-command "nn::grcsrv::IGrcService" 101 "CreateMovieMaker"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::grcsrv::IMovieMaker"))
  (am-give out-obj0 "nn::grcsrv::IMovieMaker"))

(defipc-command "nn::grcsrv::IGrcService" 9903 "SetOffscreenRecordingMarker"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IOffscreenRecorder" 201 "CreateOffscreenLayer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (let* ((layer *am-next-layer*)
         (b (progn (setq *am-next-layer* (+ *am-next-layer* 1))
                   (vi-offscreen-layer-open layer))))
    (declare (type (unsigned-byte 64) layer) (type (unsigned-byte 32) b))
    (if (= b 0)
        rc-am-vi-op-failed
        (progn (out-put out-raw 8 layer) rc-ok))))

(defipc-command "nn::grcsrv::IOffscreenRecorder" 202 "DestroyOffscreenLayer"
  :args ((in-raw (bytes #x8 8)))
  (vi-offscreen-layer-close (wr64 in-raw)) rc-ok)

(defipc-command "nn::grcsrv::IContinuousRecorder" 2 "StopRecording"
  rc-ok)

(defipc-command "nn::grcsrv::IContinuousRecorder" 4 "UpdateRecordingStartTick"
  rc-ok)

(defipc-command "nn::grcsrv::IContinuousRecorder" 10 "GetNotFlushingEvent"
  :out-handles ((out-handle0 copy))
  (am-new-event out-handle0 1))

(defipc-command "nn::grcsrv::IContinuousRecorder" 11 "StartFlush"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::grcsrv::IContinuousRecorder" 12 "CancelFlush"
  rc-ok)

(defipc-command "nn::grcsrv::IContinuousRecorder" 13 "ResetFlushTime"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IContinuousRecorder" 14 "StartFlushWithEvent"
  :buffers ((buf0 #x15))
  :out-handles ((out-handle0 copy))
  (am-new-event out-handle0 1))

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 1 "BeginTrim"
  :args ((in-raw (bytes #x48 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 2 "EndTrim"
  :outs ((out-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 10 "GetNotTrimmingEvent"
  :out-handles ((out-handle0 copy))
  (am-new-event out-handle0 1))

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 20 "SetThumbnailRgba"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  rc-ok)

;;; ---- promoted am family commands [UNVERIFIED] --------------------------------------------

(defconstant +am-dbg-map-cap+ 16)
(defconstant +am-dbg-bound-cap+ 8)
(defconstant +am-dbg-gen-cap+ 4096)

(declaim
  (type (unsigned-byte 8) *si-kv-1* *am-dbg-alarm-reserved* *am-dbg-friend-param* *am-dbg-power-restricted*
        *am-dbg-applet-launched*)
  (type (unsigned-byte 32) *am-dbg-last-msg* *am-dbg-last-btn* *am-dbg-transition-inv*
        *am-dbg-map-count* *am-dbg-confirmed-count* *am-dbg-cpu-boost* *am-dbg-bound-count*
        *am-dbg-alarm-pushed* *am-dbg-friend-pushed* *am-dbg-term-count* *am-dbg-gen-size*
        *am-dbg-cmd431*
        *am-applet-state-ev* *am-app-state-ev* *am-app-rec-flush-ev* *am-app-obs-cmd1-ev*
        *am-csg-cmd15-ev* *am-cradle-prog-ev* *am-gsc-hdcp-fail-ev* *am-hmf-pop-ev*
        *am-lasa-pop-in-ev* *am-lasa-pop-inter-ev* *am-lasa-pop-extra-ev* *am-lasa-gpu-err-ev*
        *am-notif-rx-ev* *am-nxcompat-gfx-ev* *am-nxcompat-vsync-ev* *am-stchan-pop-ev*)
  (type (unsigned-byte 64) *am-dbg-launch-prog* *am-dbg-alarm-id* *am-dbg-friend-id* *am-dbg-gen-id*)
  (type (simple-array (unsigned-byte 32) (16)) *am-dbg-map-aid* *am-dbg-map-mode* *am-dbg-confirmed-aid*)
  (type (simple-array (unsigned-byte 64) (16)) *am-dbg-map-pid*)
  (type (simple-array (unsigned-byte 32) (8)) *am-dbg-bound-chan* *am-dbg-bound-slot*)
  (type (simple-array (unsigned-byte 8) (4096)) *am-dbg-gen-buf*))

(defparameter *si-kv-1* 0)
(defparameter *am-dbg-last-msg* 0)
(defparameter *am-dbg-last-btn* 0)
(defparameter *am-dbg-transition-inv* 0)
(defparameter *am-dbg-launch-prog* 0)
(defparameter *am-dbg-map-count* 0)
(defparameter *am-dbg-map-aid* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-dbg-map-mode* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-dbg-map-pid* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *am-dbg-confirmed-count* 0)
(defparameter *am-dbg-confirmed-aid* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-dbg-cpu-boost* 0)
(defparameter *am-dbg-bound-count* 0)
(defparameter *am-dbg-bound-chan* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-dbg-bound-slot* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *am-dbg-alarm-reserved* 0)
(defparameter *am-dbg-alarm-id* 0)
(defparameter *am-dbg-alarm-pushed* 0)
(defparameter *am-dbg-friend-param* 0)
(defparameter *am-dbg-friend-id* 0)
(defparameter *am-dbg-friend-pushed* 0)
(defparameter *am-dbg-power-restricted* 0)
(defparameter *am-dbg-term-count* 0)
(defparameter *am-dbg-gen-size* 0)
(defparameter *am-dbg-gen-id* 0)
(defparameter *am-dbg-gen-buf* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *am-dbg-cmd431* 0)
(defparameter *am-dbg-applet-launched* 0)
(defparameter *am-applet-state-ev* event-max)
(defparameter *am-app-state-ev* event-max)
(defparameter *am-app-rec-flush-ev* event-max)
(defparameter *am-app-obs-cmd1-ev* event-max)
(defparameter *am-csg-cmd15-ev* event-max)
(defparameter *am-cradle-prog-ev* event-max)
(defparameter *am-gsc-hdcp-fail-ev* event-max)
(defparameter *am-hmf-pop-ev* event-max)
(defparameter *am-lasa-pop-in-ev* event-max)
(defparameter *am-lasa-pop-inter-ev* event-max)
(defparameter *am-lasa-pop-extra-ev* event-max)
(defparameter *am-lasa-gpu-err-ev* event-max)
(defparameter *am-notif-rx-ev* event-max)
(defparameter *am-nxcompat-gfx-ev* event-max)
(defparameter *am-nxcompat-vsync-ev* event-max)
(defparameter *am-stchan-pop-ev* event-max)

(defun am-extra-reset ()
  "reset am batch HLE and debug functions state at boot (services-reset, hooks.lisp)"
  (setq *si-kv-1* 0 *am-dbg-last-msg* 0 *am-dbg-last-btn* 0 *am-dbg-transition-inv* 0
        *am-dbg-launch-prog* 0 *am-dbg-map-count* 0 *am-dbg-confirmed-count* 0
        *am-dbg-cpu-boost* 0 *am-dbg-bound-count* 0 *am-dbg-alarm-reserved* 0 *am-dbg-alarm-id* 0
        *am-dbg-alarm-pushed* 0 *am-dbg-friend-param* 0 *am-dbg-friend-id* 0 *am-dbg-friend-pushed* 0
        *am-dbg-power-restricted* 0 *am-dbg-term-count* 0 *am-dbg-gen-size* 0 *am-dbg-gen-id* 0
        *am-dbg-cmd431* 0 *am-dbg-applet-launched* 0
        *am-applet-state-ev* event-max *am-app-state-ev* event-max
        *am-app-rec-flush-ev* event-max *am-app-obs-cmd1-ev* event-max
        *am-csg-cmd15-ev* event-max *am-cradle-prog-ev* event-max
        *am-gsc-hdcp-fail-ev* event-max *am-hmf-pop-ev* event-max
        *am-lasa-pop-in-ev* event-max *am-lasa-pop-inter-ev* event-max
        *am-lasa-pop-extra-ev* event-max *am-lasa-gpu-err-ev* event-max
        *am-notif-rx-ev* event-max *am-nxcompat-gfx-ev* event-max
        *am-nxcompat-vsync-ev* event-max *am-stchan-pop-ev* event-max)
  (dotimes (i +am-dbg-map-cap+)
    (setf (aref *am-dbg-map-aid* i) 0 (aref *am-dbg-map-mode* i) 0
          (aref *am-dbg-map-pid* i) 0 (aref *am-dbg-confirmed-aid* i) 0))
  (dotimes (i +am-dbg-bound-cap+)
    (setf (aref *am-dbg-bound-chan* i) 0 (aref *am-dbg-bound-slot* i) 0))
  nil)

(defmacro am-give-event (out-handle slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles (progn (setq ,out-handle ,h) rc-ok)))))))

(defun am-dbg-map-find (aid mode use-mode)
  "find debug program-id mapping by applet id (and mode when USE-MODE /= 0) -> slot or +AM-DBG-MAP-CAP+"
  (declare (type (unsigned-byte 32) aid mode) (type (unsigned-byte 8) use-mode))
  (dotimes (i *am-dbg-map-count* +am-dbg-map-cap+)
    (when (and (= (aref *am-dbg-map-aid* i) aid)
               (or (= use-mode 0) (= (aref *am-dbg-map-mode* i) mode)))
      (return i))))

;; UNVERIFIED: promoted Switch 1 nn::am::service::IDebugFunctions handlers
(defipc-command "nn::am::service::IDebugFunctions" 0 "NotifyMessageToHomeMenuForDebug"
  :args ((in-raw (bytes #x4 4)))
  (let ((msg (wr32 in-raw)))
    (declare (type (unsigned-byte 32) msg))
    (setq *am-dbg-last-msg* msg)
    (am-push msg)
    rc-ok))

(defipc-command "nn::am::service::IDebugFunctions" 10 "PerformSystemButtonPressing"
  :args ((in-raw (bytes #x4 4)))
  (setq *am-dbg-last-btn* (wr32 in-raw)) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 20 "InvalidateTransitionLayer"
  (setq *am-dbg-transition-inv* (+ *am-dbg-transition-inv* 1)) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 30 "RequestLaunchApplicationWithUserAndArgumentForDebug"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  (setq *am-dbg-launch-prog* (wr64 in-raw)) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 31 "RequestLaunchApplicationByApplicationLaunchInfoForDebug"
  :args ((in-raw (bytes #x88 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  (setq *am-dbg-launch-prog* (wr64 in-raw)) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 40 "GetAppletResourceUsageInfo"
  :outs ((out-raw (bytes #x20 8)))
  (let ((applets 0) (storages 0))
    (declare (type (unsigned-byte 32) applets storages))
    (dotimes (i am-applet-max) (when (/= (aref *am-ap-used* i) 0) (setq applets (+ applets 1))))
    (dotimes (i am-storage-max) (when (> (aref *am-st-refs* i) 0) (setq storages (+ storages 1))))
    (sysh-zero-out out-raw #x20)
    (out-put out-raw 4 applets)
    (out-put (+ out-raw 4) 4 storages)
    rc-ok))

(defipc-command "nn::am::service::IDebugFunctions" 50 "AddSystemProgramIdAndAppletIdForDebug"
  :args ((in-raw (bytes #x10 8)))
  (let* ((pid (wr64 in-raw))
         (aid (wr32 (+ in-raw 8)))
         (idx (am-dbg-map-find aid 0 0)))
    (declare (type (unsigned-byte 64) pid) (type (unsigned-byte 32) aid idx))
    (when (and (= idx +am-dbg-map-cap+) (< *am-dbg-map-count* +am-dbg-map-cap+))
      (setq idx *am-dbg-map-count* *am-dbg-map-count* (+ *am-dbg-map-count* 1)))
    (when (< idx +am-dbg-map-cap+)
      (setf (aref *am-dbg-map-aid* idx) aid (aref *am-dbg-map-mode* idx) 0
            (aref *am-dbg-map-pid* idx) pid))
    rc-ok))

(defipc-command "nn::am::service::IDebugFunctions" 51 "AddOperationConfirmedLibraryAppletIdForDebug"
  :args ((in-raw (bytes #x4 4)))
  (let ((aid (wr32 in-raw)) (seen 0))
    (declare (type (unsigned-byte 32) aid) (type (unsigned-byte 8) seen))
    (dotimes (i *am-dbg-confirmed-count*)
      (when (= (aref *am-dbg-confirmed-aid* i) aid) (setq seen 1)))
    (when (and (= seen 0) (< *am-dbg-confirmed-count* +am-dbg-map-cap+))
      (setf (aref *am-dbg-confirmed-aid* *am-dbg-confirmed-count*) aid)
      (setq *am-dbg-confirmed-count* (+ *am-dbg-confirmed-count* 1)))
    rc-ok))

(defipc-command "nn::am::service::IDebugFunctions" 52 "GetProgramIdFromAppletIdForDebug"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (let ((idx (am-dbg-map-find (wr32 in-raw) 0 0)))
    (declare (type (unsigned-byte 32) idx))
    (if (= idx +am-dbg-map-cap+)
        (progn (out-put out-raw 8 0) rc-am-exec-title-not-found)
        (progn (out-put out-raw 8 (aref *am-dbg-map-pid* idx)) rc-ok))))

(defipc-command "nn::am::service::IDebugFunctions" 53 "GetProgramIdFromAppletIdAndLibraryAppletModeForDebug"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (let* ((aid (wr32 in-raw))
         (mode (wr32 (+ in-raw 4)))
         (idx (am-dbg-map-find aid mode 1)))
    (declare (type (unsigned-byte 32) aid mode idx))
    (when (= idx +am-dbg-map-cap+) (setq idx (am-dbg-map-find aid 0 0)))
    (if (= idx +am-dbg-map-cap+)
        (progn (out-put out-raw 8 0) rc-am-exec-title-not-found)
        (progn (out-put out-raw 8 (aref *am-dbg-map-pid* idx)) rc-ok))))

(defipc-command "nn::am::service::IDebugFunctions" 100 "SetCpuBoostModeForApplet"
  :args ((in-raw (bytes #x4 4)))
  (let ((mode (wr32 in-raw)))
    (declare (type (unsigned-byte 32) mode))
    (setq *am-dbg-cpu-boost* mode)
    (apm-cpu-boost mode)
    rc-ok))

(defipc-command "nn::am::service::IDebugFunctions" 101 "CancelCpuBoostModeForApplet"
  (setq *am-dbg-cpu-boost* 0)
  (apm-cpu-boost 0)
  rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 110 "PushToAppletBoundChannelForDebug"
  :args ((in-raw (bytes #x4 4)))
  :objects ((obj0 "xspe::stub::IObject"))
  (let ((chan (wr32 in-raw)))
    (declare (type (unsigned-byte 32) chan))
    (cond ((and (> obj0 0) (= (aref *obj-iface* (- obj0 1)) (iface-of "nn::am::service::IStorage")))
           (let ((c (am-storage-copy (aref *obj-data* (- obj0 1)))))
             (declare (type (unsigned-byte 32) c))
             (cond ((= c am-storage-max) rc-am-memory-allocation-failed)
                   ((>= *am-dbg-bound-count* +am-dbg-bound-cap+)
                    (am-storage-unref c) rc-am-memory-allocation-failed)
                   (t (setf (aref *am-dbg-bound-chan* *am-dbg-bound-count*) chan
                            (aref *am-dbg-bound-slot* *am-dbg-bound-count*) c)
                      (setq *am-dbg-bound-count* (+ *am-dbg-bound-count* 1))
                      rc-ok))))
          (t rc-ok))))

(defipc-command "nn::am::service::IDebugFunctions" 111 "TryPopFromAppletBoundChannelForDebug"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (let ((chan (wr32 in-raw)) (found +am-dbg-bound-cap+))
    (declare (type (unsigned-byte 32) chan found))
    (dotimes (i *am-dbg-bound-count*)
      (when (= (aref *am-dbg-bound-chan* i) chan) (setq found i)))
    (if (= found +am-dbg-bound-cap+)
        rc-am-not-available
        (let* ((s (aref *am-dbg-bound-slot* found))
               (r (am-give out-obj0 "nn::am::service::IStorage" s)))
          (declare (type (unsigned-byte 32) s r))
          (when (= r rc-ok)
            (let ((n (- *am-dbg-bound-count* 1)))
              (declare (type (unsigned-byte 32) n))
              (do ((j found (+ j 1))) ((>= j n))
                (setf (aref *am-dbg-bound-chan* j) (aref *am-dbg-bound-chan* (+ j 1))
                      (aref *am-dbg-bound-slot* j) (aref *am-dbg-bound-slot* (+ j 1))))
              (setq *am-dbg-bound-count* n)))
          r))))

(defipc-command "nn::am::service::IDebugFunctions" 120 "AlarmSettingNotificationEnableAppEventReserve"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  (setq *am-dbg-alarm-reserved* 1 *am-dbg-alarm-id* (wr64 in-raw)) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 121 "AlarmSettingNotificationDisableAppEventReserve"
  (setq *am-dbg-alarm-reserved* 0) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 122 "AlarmSettingNotificationPushAppEventNotify"
  :objects ((obj0 "xspe::stub::IObject"))
  (setq *am-dbg-alarm-pushed* (+ *am-dbg-alarm-pushed* 1)) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 130 "FriendInvitationSetApplicationParameter"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  (setq *am-dbg-friend-param* 1 *am-dbg-friend-id* (wr64 in-raw)) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 131 "FriendInvitationClearApplicationParameter"
  (setq *am-dbg-friend-param* 0) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 132 "FriendInvitationPushApplicationParameter"
  :objects ((obj0 "xspe::stub::IObject"))
  (setq *am-dbg-friend-pushed* (+ *am-dbg-friend-pushed* 1)) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 140 "RestrictPowerOperationForSecureLaunchModeForDebug"
  (setq *am-dbg-power-restricted* 1) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 150 "Cmd150"
  rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 200 "CreateFloatingLibraryAppletAccepterForDebug"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::am::service::IAllSystemAppletProxiesService"))
  (sysmisc-give out-obj0 "nn::am::service::IAllSystemAppletProxiesService"))

(defipc-command "nn::am::service::IDebugFunctions" 300 "TerminateAllRunningApplicationsForDebug"
  (dotimes (i am-applet-max)
    (when (/= (aref *am-ap-used* i) 0) (am-applet-finish i)))
  (setq *am-dbg-term-count* (+ *am-dbg-term-count* 1))
  rc-ok)

;; UNVERIFIED: promoted Ounce nn::am::service::IDebugFunctions debug applet state
(defipc-command "nn::am::service::IDebugFunctions" 400 "LaunchDebugAppletForDebug"
  (setq *am-dbg-applet-launched* 1) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 401 "TerminateDebugAppletForDebug"
  (setq *am-dbg-applet-launched* 0) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 402 "IsDebugAppletLaunchedForDebug"
  :outs ((launched b8))
  (setq launched *am-dbg-applet-launched*) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 410 "CreateGeneralStorageForDebug"
  :args ((in-raw (bytes #x10 8)))
  (let ((size (wr64 in-raw))
        (gid (wr64 (+ in-raw 8))))
    (declare (type (unsigned-byte 64) size gid))
    (if (> size +am-dbg-gen-cap+)
        rc-am-memory-allocation-failed
        (progn
          (setq *am-dbg-gen-size* (wrap 32 size) *am-dbg-gen-id* gid)
          (dotimes (i *am-dbg-gen-size*) (setf (aref *am-dbg-gen-buf* i) 0))
          rc-ok))))

(defipc-command "nn::am::service::IDebugFunctions" 411 "ReadGeneralStorageForDebug"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (let ((off (wr64 in-raw))
        (sz (wr64 (+ in-raw 8))))
    (declare (type (unsigned-byte 64) off sz))
    (if (> off *am-dbg-gen-size*)
        (progn (out-put out-raw 8 0) rc-am-out-of-bounds)
        (let* ((avail (- *am-dbg-gen-size* off))
               (n (min sz buf0-size avail)))
          (declare (type (unsigned-byte 64) avail n))
          (dotimes (i n) (ww8 (+ buf0 i) (aref *am-dbg-gen-buf* (+ off i))))
          (out-put out-raw 8 n)
          rc-ok))))

(defipc-command "nn::am::service::IDebugFunctions" 412 "WriteGeneralStorageForDebug"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21))
  (let ((off (wr64 in-raw))
        (sz (wr64 (+ in-raw 8))))
    (declare (type (unsigned-byte 64) off sz))
    (let ((n (min sz buf0-size)))
      (declare (type (unsigned-byte 64) n))
      (if (or (> off *am-dbg-gen-size*) (> n (- *am-dbg-gen-size* off)))
          rc-am-out-of-bounds
          (progn
            (dotimes (i n) (setf (aref *am-dbg-gen-buf* (+ off i)) (wr8 (+ buf0 i))))
            rc-ok)))))

(defipc-command "nn::am::service::IDebugFunctions" 430 "Cmd430"
  rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 431 "Cmd431"
  :args ((in-raw (bytes #x4 4)))
  (setq *am-dbg-cmd431* (wr32 in-raw)) rc-ok)

(defipc-command "nn::am::service::IDebugFunctions" 900 "GetGrcProcessLaunchedSystemEvent"
  :out-handles ((out-handle0 copy))
  (am-new-event out-handle0 0))

(defipc-command "nn::am::service::IDebugFunctions" 910 "Cmd910"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (dotimes (i buf0-size) (ww8 (+ buf0 i) 0))
  (out-put out-raw 4 0)
  rc-ok)

(defipc-interface "nn::am::service::IApmManager" :prefix "si-am-iapmmanage" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApmSession" :prefix "si-am-iapmsessio" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletAccessor" :prefix "si-am-iappletacc" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletAlternativeFunctions" :prefix "si-am-iappletalt" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletCommonFunctions" :prefix "si-am-iappletcom" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationAccessor" :prefix "si-am-iapplicati" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationCreator" :prefix "si-am-iapplicati-2" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationObserver" :prefix "si-am-iapplicati-3" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationProxyServiceForNxCompat" :prefix "si-am-iapplicati-4" :fallback "stub_ok")

;; UNVERIFIED: promoted Ounce nn::am::service::IApplicationProxyServiceForNxCompat
(defipc-command "nn::am::service::IApplicationProxyServiceForNxCompat" 0 "OpenApplicationProxy"
  :args ((pid pid))
  :handles ((process copy))
  :out-objects ((proxy "nn::am::service::IApplicationProxy"))
  (am-give proxy "nn::am::service::IApplicationProxy"))

(defipc-command "nn::am::service::IApplicationProxyServiceForNxCompat" 2000 "OpenCompatApplicationFunctions"
  :out-objects ((functions "nn::am::service::INxCompatApplicationFunctions"))
  (am-give functions "nn::am::service::INxCompatApplicationFunctions"))
(defipc-interface "nn::am::service::ICradleFirmwareUpdater" :prefix "si-am-icradlefir" :fallback "stub_ok")
(defipc-interface "nn::am::service::IGlobalStateController" :prefix "si-am-iglobalsta" :fallback "stub_ok")
(defipc-interface "nn::am::service::IHomeMenuFunctions" :prefix "si-am-ihomemenuf" :fallback "stub_ok")
(defipc-interface "nn::am::service::ILibraryAppletProxy" :prefix "si-am-ilibraryap" :fallback "stub_ok")
(defipc-interface "nn::am::service::ILibraryAppletSelfAccessor" :prefix "si-am-ilibraryap-2" :fallback "stub_ok")
(defipc-interface "nn::am::service::IMovieWriter" :prefix "si-am-imoviewrit" :fallback "stub_ok")
(defipc-interface "nn::am::service::INotificationReceiver" :prefix "si-am-inotificat" :fallback "stub_ok")
(defipc-interface "nn::am::service::INotificationSender" :prefix "si-am-inotificat-2" :fallback "stub_ok")
(defipc-interface "nn::am::service::INxCompatApplicationFunctions" :prefix "si-am-inxcompata" :fallback "stub_ok")
(defipc-interface "nn::am::service::IOverlayAppletProxy" :prefix "si-am-ioverlayap" :fallback "stub_ok")
(defipc-interface "nn::am::service::IOverlayFunctions" :prefix "si-am-ioverlayfu" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISenderService" :prefix "si-am-isenderser" :fallback "stub_ok")
(defipc-interface "nn::am::service::IStorageChannel" :prefix "si-am-istoragech" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemAppletControllerForDebug" :prefix "si-am-isystemapp" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemAppletProxy" :prefix "si-am-isystemapp-2" :fallback "stub_ok")

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 100 "OpenSystemAppletProxyOld"
  :args ((pid pid))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ISystemAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::ISystemAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 110 "OpenSystemAppletProxy"
  :args ((pid pid))
  :buffers ((buf0 #x15))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ISystemAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::ISystemAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 200 "OpenLibraryAppletProxyOld"
  :args ((pid pid))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 201 "OpenLibraryAppletProxy"
  :args ((pid pid))
  :buffers ((buf0 #x15))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 300 "OpenOverlayAppletProxy"
  :args ((pid pid))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::IOverlayAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::IOverlayAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 400 "CreateSelfLibraryAppletCreatorForDevelop"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletCreator"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 410 "GetSystemAppletControllerForDebug"
  :out-objects ((out-obj0 "nn::am::service::ISystemAppletControllerForDebug"))
  (sysmisc-give out-obj0 "nn::am::service::ISystemAppletControllerForDebug"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 450 "GetSystemProcessCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::ISystemProcessCommonFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::ISystemProcessCommonFunctions"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 460 "Cmd460"
  :out-objects ((out-obj0 "nn::am::service::IAppletAlternativeFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletAlternativeFunctions"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IDebugFunctions"))

(defipc-command "nn::am::service::IApmManager" 0 "OpenSession"
  :out-objects ((out-obj0 "nn::am::service::IApmSession"))
  (sysmisc-give out-obj0 "nn::am::service::IApmSession"))

(defipc-command "nn::am::service::IApmManager" 1 "GetPerformanceMode"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApmManager" 6 "IsCpuOverclockEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApmSession" 0 "SetPerformanceConfiguration"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IApmSession" 1 "GetPerformanceConfiguration"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApmSession" 2 "SetCpuOverclockEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::IAppletAccessor" 0 "GetAppletStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-applet-state-ev*))

(defipc-command "nn::am::service::IAppletAccessor" 1 "IsCompleted"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletAccessor" 10 "Start"
  rc-ok)

(defipc-command "nn::am::service::IAppletAccessor" 20 "RequestExit"
  rc-ok)

(defipc-command "nn::am::service::IAppletAccessor" 25 "Terminate"
  rc-ok)

(defipc-command "nn::am::service::IAppletAccessor" 30 "GetResult"
  rc-ok)

(defipc-command "nn::am::service::IAppletAlternativeFunctions" 0 "Cmd0"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IAppletAlternativeFunctions" 1 "Cmd1"
  :args ((in-raw (bytes #xc 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IAppletAlternativeFunctions" 2 "Cmd2"
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 0 "SetTerminateResult"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 10 "ReadThemeStorage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 11 "WriteThemeStorage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 20 "PushToAppletBoundChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 21 "TryPopFromAppletBoundChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 40 "GetDisplayLogicalResolution"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 42 "SetDisplayMagnification"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 50 "SetHomeButtonDoubleClickEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-1* (wr8 in-raw)) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 51 "GetHomeButtonDoubleClickEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-1*) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 52 "IsHomeButtonShortPressedBlocked"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 60 "IsVrModeCurtainRequired"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 61 "IsSleepRequiredByHighTemperature"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 62 "IsSleepRequiredByLowBattery"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 70 "SetCpuBoostRequestPriority"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 80 "SetHandlingCaptureButtonShortPressedMessageEnabledForApplet"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 81 "SetHandlingCaptureButtonLongPressedMessageEnabledForApplet"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 82 "SetBlockingCaptureButtonInEntireSystem"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 90 "OpenNamedChannelAsParent"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  (sysmisc-give out-obj0 "nn::am::service::IStorageChannel"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 91 "OpenNamedChannelAsChild"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  (sysmisc-give out-obj0 "nn::am::service::IStorageChannel"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 100 "SetApplicationCoreUsageMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 160 "GetNotificationReceiverService"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 161 "GetNotificationSenderService"
  :out-objects ((out-obj0 "nn::am::service::ISenderService"))
  (sysmisc-give out-obj0 "nn::am::service::ISenderService"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 300 "GetCurrentApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 310 "IsSystemAppletHomeMenu"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 311 "Cmd311"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 320 "SetGpuTimeSliceBoost"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 321 "SetGpuTimeSliceBoostDueToApplication"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 322 "Cmd322"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 330 "Cmd330"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 340 "Cmd340"
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 341 "Cmd341"
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 342 "Cmd342"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 350 "Cmd350"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 360 "Cmd360"
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::IApplicationAccessor" 0 "GetAppletStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-app-state-ev*))

(defipc-command "nn::am::service::IApplicationAccessor" 1 "IsCompleted"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 10 "Start"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 20 "RequestExit"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 25 "Terminate"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 30 "GetResult"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 101 "RequestForApplicationToGetForeground"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 110 "TerminateAllLibraryApplets"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 111 "AreAnyLibraryAppletsLeft"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 112 "GetCurrentLibraryApplet"
  :out-objects ((out-obj0 "nn::am::service::IAppletAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletAccessor"))

(defipc-command "nn::am::service::IApplicationAccessor" 120 "GetApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 121 "PushLaunchParameter"
  :args ((in-raw (bytes #x4 4)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 122 "GetApplicationControlProperty"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 123 "GetApplicationLaunchProperty"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 124 "GetApplicationLaunchRequestInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 130 "SetUsers"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 131 "CheckRightsEnvironmentAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 132 "GetNsRightsEnvironmentHandle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 140 "GetDesirableUids"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 150 "ReportApplicationExitTimeout"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 160 "SetApplicationAttribute"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 170 "HasSaveDataAccessPermission"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 180 "PushToFriendInvitationStorageChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 190 "PushToNotificationStorageChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 200 "RequestApplicationSoftReset"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 201 "RestartApplicationTimer"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 300 "Cmd300"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 301 "Cmd301"
  :outs ((out-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysh-zero-out out-raw 32) (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::IApplicationAccessor" 310 "Cmd310"
  rc-ok)

(defipc-command "nn::am::service::IApplicationCreator" 0 "CreateApplication"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationAccessor"))

(defipc-command "nn::am::service::IApplicationCreator" 1 "PopLaunchRequestedApplication"
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationAccessor"))

(defipc-command "nn::am::service::IApplicationCreator" 10 "CreateSystemApplication"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationAccessor"))

(defipc-command "nn::am::service::IApplicationCreator" 100 "PopFloatingApplicationForDevelopment"
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationAccessor"))

(defipc-command "nn::am::service::IApplicationFunctions" 10 "CreateApplicationAndPushAndRequestToStart"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 11 "CreateApplicationAndPushAndRequestToStartForQuest"
  :args ((in-raw (bytes #x10 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 12 "CreateApplicationAndRequestToStart"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 13 "CreateApplicationAndRequestToStartForQuest"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 14 "CreateApplicationWithAttributeAndPushAndRequestToStartForQuest"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 15 "CreateApplicationWithAttributeAndRequestToStartForQuest"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 24 "GetLaunchStorageInfoForDebug"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 72 "RequestToSleep"
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 112 "Cmd112"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 113 "Cmd113"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 180 "GetLaunchRequiredVersion"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 181 "UpgradeLaunchRequiredVersion"
  :args ((pid pid) (in-raw (bytes #x48 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 190 "SendServerMaintenanceOverlayNotification"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 220 "SetAudioOutputPolicy"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 300 "CreateMovieWriter"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::IMovieWriter"))
  (sysmisc-give out-obj0 "nn::am::service::IMovieWriter"))

(defipc-command "nn::am::service::IApplicationFunctions" 310 "RequestExitApplicationAndTryPopMessage"
  :args ((in-raw (bytes #x18 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::IApplicationFunctions" 500 "StartContinuousRecordingFlushForDebug"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-app-rec-flush-ev*))

(defipc-command "nn::am::service::IApplicationFunctions" 1001 "PrepareForJit"
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::IApplicationObserver" 1 "Cmd1"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-app-obs-cmd1-ev*))

(defipc-command "nn::am::service::IApplicationObserver" 2 "Cmd2"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApplicationObserver" 10 "Cmd10"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::IApplicationObserver" 20 "Cmd20"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IApplicationObserver" 30 "Cmd30"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IAudioController" 5 "Cmd5"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::ICommonStateGetter" 15 "Cmd15"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-csg-cmd15-ev*))

(defipc-command "nn::am::service::ICommonStateGetter" 40 "GetCradleFwVersion"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 64 "SetTvPowerStateMatchingMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 65 "GetApplicationIdByContentActionName"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 80 "PerformSystemButtonPressingIfInFocus"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 120 "GetAppletLaunchedHistory"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 400 "ActivateMigrationService"
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 401 "DeactivateMigrationService"
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 500 "DisableSleepTillShutdown"
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 501 "SuppressDisablingSleepTemporarily"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 600 "SetHidInputMagnificationForApplication"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 610 "Cmd610"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 611 "Cmd611"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 910 "GetLaunchRequiredTick"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 1003 "GetVrLaboGoggleViewport"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 1004 "GetPanelPhysicalSizeForSpecificTitle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 1005 "GetPanelResolutionForSpecificTitle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 0 "StartUpdate"
  rc-ok)

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 1 "FinishUpdate"
  rc-ok)

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 2 "GetUpdateDeviceStatus"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::ICradleFirmwareUpdater" 3 "GetUpdateProgress"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-cradle-prog-ev*))

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 4 "GetUpdateProgressInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 5 "GetUpdateProgress2"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 0 "RequestToEnterSleep"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 1 "EnterSleep"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 2 "StartSleepSequence"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 3 "StartShutdownSequence"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 4 "StartRebootSequence"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 9 "IsAutoPowerDownRequested"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 10 "LoadAndApplyIdlePolicySettings"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 11 "NotifyCecSettingsChanged"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 12 "SetDefaultHomeButtonLongPressTime"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 13 "UpdateDefaultDisplayResolution"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 14 "ShouldSleepOnBoot"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::IGlobalStateController" 15 "GetHdcpAuthenticationFailedEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-gsc-hdcp-fail-ev*))

(defipc-command "nn::am::service::IGlobalStateController" 30 "OpenCradleFirmwareUpdater"
  :out-objects ((out-obj0 "nn::am::service::ICradleFirmwareUpdater"))
  (sysmisc-give out-obj0 "nn::am::service::ICradleFirmwareUpdater"))

(defipc-command "nn::am::service::IHomeMenuFunctions" 10 "RequestToGetForeground"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 11 "LockForeground"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 12 "UnlockForeground"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 20 "PopFromGeneralChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::IHomeMenuFunctions" 21 "GetPopFromGeneralChannelEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-hmf-pop-ev*))

(defipc-command "nn::am::service::IHomeMenuFunctions" 30 "GetHomeButtonWriterLockAccessor"
  :out-objects ((out-obj0 "nn::am::service::ILockAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::ILockAccessor"))

(defipc-command "nn::am::service::IHomeMenuFunctions" 31 "GetWriterLockAccessorEx"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::am::service::ILockAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::ILockAccessor"))

(defipc-command "nn::am::service::IHomeMenuFunctions" 40 "IsSleepEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 41 "IsRebootEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 50 "LaunchSystemApplet"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 51 "LaunchStarter"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 60 "Cmd60"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 61 "Cmd61"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 100 "PopRequestLaunchApplicationForDebug"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 110 "IsForceTerminateApplicationDisabledForDebug"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 200 "LaunchDevMenu"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 1000 "SetLastApplicationExitReason"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 80 "RequestForLibraryAppletToGetForeground"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 81 "GetCurrentChildLibraryApplet"
  :out-objects ((out-obj0 "nn::am::service::IAppletAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletAccessor"))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 102 "PushExtraStorage"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletProxy" 0 "GetCommonStateGetter"
  :out-objects ((out-obj0 "nn::am::service::ICommonStateGetter"))
  (sysmisc-give out-obj0 "nn::am::service::ICommonStateGetter"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 1 "GetSelfController"
  :out-objects ((out-obj0 "nn::am::service::ISelfController"))
  (sysmisc-give out-obj0 "nn::am::service::ISelfController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 2 "GetWindowController"
  :out-objects ((out-obj0 "nn::am::service::IWindowController"))
  (sysmisc-give out-obj0 "nn::am::service::IWindowController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 3 "GetAudioController"
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  (sysmisc-give out-obj0 "nn::am::service::IAudioController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 4 "GetDisplayController"
  :out-objects ((out-obj0 "nn::am::service::IDisplayController"))
  (sysmisc-give out-obj0 "nn::am::service::IDisplayController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 10 "GetProcessWindingController"
  :out-objects ((out-obj0 "nn::am::service::IProcessWindingController"))
  (sysmisc-give out-obj0 "nn::am::service::IProcessWindingController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletCreator"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 20 "OpenLibraryAppletSelfAccessor"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletSelfAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletSelfAccessor"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 21 "GetAppletCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::IAppletCommonFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletCommonFunctions"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 22 "GetHomeMenuFunctions"
  :out-objects ((out-obj0 "nn::am::service::IHomeMenuFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IHomeMenuFunctions"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 23 "GetGlobalStateController"
  :out-objects ((out-obj0 "nn::am::service::IGlobalStateController"))
  (sysmisc-give out-obj0 "nn::am::service::IGlobalStateController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IDebugFunctions"))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 0 "PopInData"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 1 "PushOutData"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 2 "PopInteractiveInData"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 3 "PushInteractiveOutData"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 5 "GetPopInDataEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-lasa-pop-in-ev*))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 6 "GetPopInteractiveInDataEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-lasa-pop-inter-ev*))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 10 "ExitProcessAndReturn"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 11 "GetLibraryAppletInfo"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 12 "GetMainAppletIdentityInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 13 "CanUseApplicationCore"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 14 "GetCallerAppletIdentityInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 15 "GetMainAppletApplicationControlProperty"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 16 "GetMainAppletStorageId"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 17 "GetCallerAppletIdentityInfoStack"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 18 "GetNextReturnDestinationAppletIdentityInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 19 "GetDesirableKeyboardLayout"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 20 "PopExtraStorage"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 25 "GetPopExtraStorageEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-lasa-pop-extra-ev*))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 30 "UnpopInData"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 31 "UnpopExtraStorage"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 40 "GetIndirectLayerProducerHandle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 50 "ReportVisibleError"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 51 "ReportVisibleErrorWithErrorContext"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 60 "GetMainAppletApplicationDesiredLanguage"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 70 "GetCurrentApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 80 "RequestExitToSelf"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 90 "CreateApplicationAndPushAndRequestToLaunch"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 100 "CreateGameMovieTrimmer"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IGameMovieTrimmer"))
  (sysmisc-give out-obj0 "nn::grcsrv::IGameMovieTrimmer"))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 101 "ReserveResourceForMovieOperation"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 102 "UnreserveResourceForMovieOperation"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 110 "GetMainAppletAvailableUsers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 120 "GetLaunchStorageInfoForDebug"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 130 "GetGpuErrorDetectedSystemEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-lasa-gpu-err-ev*))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 140 "SetApplicationMemoryReservation"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 150 "ShouldSetGpuTimeSliceManually"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 160 "GetLibraryAppletInfoEx"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IMovieWriter" 0 "CreateAmInterface"
  :out-objects ((out-obj0 "nn::grcsrv::IMovieWriter"))
  (sysmisc-give out-obj0 "nn::grcsrv::IMovieWriter"))

(defipc-command "nn::am::service::INotificationReceiver" 0 "AddSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::INotificationReceiver" 1 "RemoveSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::INotificationReceiver" 2 "GetEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-notif-rx-ev*))

(defipc-command "nn::am::service::INotificationReceiver" 3 "Receive"
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::am::service::INotificationReceiver" 4 "ReceiveWithTick"
  :outs ((out-raw (bytes #x88 8)))
  (sysh-zero-out out-raw 136) rc-ok)

(defipc-command "nn::am::service::INotificationSender" 0 "Send"
  :args ((in-raw (bytes #x88 8)))
  rc-ok)

(defipc-command "nn::am::service::INotificationSender" 1 "GetUnreceivedMessageCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2000 "GetGraphicsInterfaceForNxCompat"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-nxcompat-gfx-ev*))

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2001 "Cmd2001"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2002 "Cmd2002"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2003 "SetCopyright"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2004 "Cmd2004"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2010 "Cmd2010"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2020 "Initialize"
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2030 "GetVsyncEvent"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-nxcompat-vsync-ev*))

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2040 "GetVsyncTimestamp"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2050 "Cmd2050"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2060 "Cmd2060"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2070 "CreateMovieMaker"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::IMovieMaker"))
  (sysmisc-give out-obj0 "nn::am::service::IMovieMaker"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 0 "GetCommonStateGetter"
  :out-objects ((out-obj0 "nn::am::service::ICommonStateGetter"))
  (sysmisc-give out-obj0 "nn::am::service::ICommonStateGetter"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 1 "GetSelfController"
  :out-objects ((out-obj0 "nn::am::service::ISelfController"))
  (sysmisc-give out-obj0 "nn::am::service::ISelfController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 2 "GetWindowController"
  :out-objects ((out-obj0 "nn::am::service::IWindowController"))
  (sysmisc-give out-obj0 "nn::am::service::IWindowController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 3 "GetAudioController"
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  (sysmisc-give out-obj0 "nn::am::service::IAudioController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 4 "GetDisplayController"
  :out-objects ((out-obj0 "nn::am::service::IDisplayController"))
  (sysmisc-give out-obj0 "nn::am::service::IDisplayController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 10 "GetProcessWindingController"
  :out-objects ((out-obj0 "nn::am::service::IProcessWindingController"))
  (sysmisc-give out-obj0 "nn::am::service::IProcessWindingController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletCreator"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 20 "GetOverlayFunctions"
  :out-objects ((out-obj0 "nn::am::service::IOverlayFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IOverlayFunctions"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 21 "GetAppletCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::IAppletCommonFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletCommonFunctions"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 23 "GetGlobalStateController"
  :out-objects ((out-obj0 "nn::am::service::IGlobalStateController"))
  (sysmisc-give out-obj0 "nn::am::service::IGlobalStateController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IDebugFunctions"))

(defipc-command "nn::am::service::IOverlayFunctions" 0 "BeginToWatchShortHomeButtonMessage"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 1 "EndToWatchShortHomeButtonMessage"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 2 "GetApplicationIdForLogo"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 3 "SetGpuTimeSliceBoost"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 4 "SetAutoSleepTimeAndDimmingTimeEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 5 "TerminateApplicationAndSetReason"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 6 "SetScreenShotPermissionGlobally"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 10 "StartShutdownSequenceForOverlay"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 11 "StartRebootSequenceForOverlay"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 20 "SetHandlingHomeButtonShortPressedEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 21 "SetHandlingTouchScreenInputEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 30 "SetHealthWarningShowingState"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 31 "IsHealthWarningRequired"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 40 "GetApplicationNintendoLogo"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 41 "GetApplicationStartupMovie"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 50 "SetGpuTimeSliceBoostForApplication"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 60 "Cmd60"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 70 "Cmd70"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 71 "Cmd71"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 75 "Cmd75"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 90 "SetRequiresGpuResourceUse"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 101 "BeginToObserveHidInputForDevelop"
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 15 "SetScreenShotAppletIdentityInfo"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 17 "SetControllerFirmwareUpdateSection"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 18 "SetRequiresCaptureButtonShortPressedMessage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 20 "SetDesirableKeyboardLayout"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 21 "GetScreenShotProgramId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ISelfController" 22 "GetScreenShotAcdIndex"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ISelfController" 23 "GetScreenShotApparentPlatform"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ISelfController" 24 "GetScreenShotApplicationProperty"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ISelfController" 42 "GetSystemSharedLayerHandle"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ISelfController" 43 "GetSystemSharedBufferHandle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ISelfController" 45 "SetManagedDisplayLayerSeparationMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 46 "SetRecordingLayerCompositionEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 50 "SetHandlesRequestToDisplay"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 51 "ApproveToDisplay"
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 60 "OverrideAutoSleepTimeAndDimmingTime"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 64 "SetInputDetectionSourceSet"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 70 "ReportMultimediaError"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 71 "GetCurrentIlluminanceEx"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ISelfController" 72 "SetInputDetectionPolicy"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 73 "Cmd73"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 80 "SetWirelessPriorityMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 200 "Cmd200"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 210 "Cmd210"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 211 "Cmd211"
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 220 "Cmd220"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 221 "Cmd221"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 230 "Cmd230"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::ISelfController" 1000 "GetDebugStorageChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  (sysmisc-give out-obj0 "nn::am::service::IStorageChannel"))

(defipc-command "nn::am::service::ISelfController" 2402 "Cmd2402"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::am::service::ISenderService" 0 "OpenSender"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::am::service::INotificationSender"))
  (sysmisc-give out-obj0 "nn::am::service::INotificationSender"))

(defipc-command "nn::am::service::IStorageChannel" 0 "Push"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IStorageChannel" 1 "Unpop"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IStorageChannel" 2 "Pop"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::am::service::IStorageChannel" 3 "GetPopEventHandle"
  :out-handles ((out-handle0 copy))
  (am-give-event out-handle0 *am-stchan-pop-ev*))

(defipc-command "nn::am::service::IStorageChannel" 4 "Clear"
  rc-ok)

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 1 "RequestLaunchApplicationForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 2 "GetDebugStorageChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  (sysmisc-give out-obj0 "nn::am::service::IStorageChannel"))

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 3 "CreateStorageForDebug"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 4 "CreateCradleFirmwareUpdaterForDebug"
  :out-objects ((out-obj0 "nn::am::service::ICradleFirmwareUpdater"))
  (sysmisc-give out-obj0 "nn::am::service::ICradleFirmwareUpdater"))

(defipc-command "nn::am::service::ISystemAppletProxy" 0 "GetCommonStateGetter"
  :out-objects ((out-obj0 "nn::am::service::ICommonStateGetter"))
  (sysmisc-give out-obj0 "nn::am::service::ICommonStateGetter"))

(defipc-command "nn::am::service::ISystemAppletProxy" 1 "GetSelfController"
  :out-objects ((out-obj0 "nn::am::service::ISelfController"))
  (sysmisc-give out-obj0 "nn::am::service::ISelfController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 2 "GetWindowController"
  :out-objects ((out-obj0 "nn::am::service::IWindowController"))
  (sysmisc-give out-obj0 "nn::am::service::IWindowController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 3 "GetAudioController"
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  (sysmisc-give out-obj0 "nn::am::service::IAudioController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 4 "GetDisplayController"
  :out-objects ((out-obj0 "nn::am::service::IDisplayController"))
  (sysmisc-give out-obj0 "nn::am::service::IDisplayController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 10 "GetProcessWindingController"
  :out-objects ((out-obj0 "nn::am::service::IProcessWindingController"))
  (sysmisc-give out-obj0 "nn::am::service::IProcessWindingController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletCreator"))

(defipc-command "nn::am::service::ISystemAppletProxy" 20 "GetHomeMenuFunctions"
  :out-objects ((out-obj0 "nn::am::service::IHomeMenuFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IHomeMenuFunctions"))

(defipc-command "nn::am::service::ISystemAppletProxy" 21 "GetGlobalStateController"
  :out-objects ((out-obj0 "nn::am::service::IGlobalStateController"))
  (sysmisc-give out-obj0 "nn::am::service::IGlobalStateController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 22 "GetApplicationCreator"
  :out-objects ((out-obj0 "nn::am::service::IApplicationCreator"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationCreator"))

(defipc-command "nn::am::service::ISystemAppletProxy" 23 "GetAppletCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::IAppletCommonFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletCommonFunctions"))

(defipc-command "nn::am::service::ISystemAppletProxy" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IDebugFunctions"))

(defipc-command "nn::am::service::IWindowController" 0 "CreateWindow"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  (sysmisc-give out-obj0 "nn::am::service::IAudioController"))

;;; ---- IDisplayController and IProcessWindingController promoted from stubs/am.lisp [UNVERIFIED] ----

(defipc-command "nn::am::service::IDisplayController" 0 "GetLastForegroundCaptureImage"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::IDisplayController" 1 "UpdateLastForegroundCaptureImage"
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 2 "GetLastApplicationCaptureImage"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::IDisplayController" 3 "GetCallerAppletCaptureImage"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::IDisplayController" 4 "UpdateCallerAppletCaptureImage"
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 5 "GetLastForegroundCaptureImageEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IDisplayController" 6 "GetLastApplicationCaptureImageEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IDisplayController" 7 "GetCallerAppletCaptureImageEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IDisplayController" 8 "TakeScreenShotOfOwnLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 9 "CopyBetweenCaptureBuffers"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 10 "AcquireLastApplicationCaptureBuffer"
  :out-handles ((out-handle0 copy))
  (am-new-event out-handle0 0))

(defipc-command "nn::am::service::IDisplayController" 11 "ReleaseLastApplicationCaptureBuffer"
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 12 "AcquireLastForegroundCaptureBuffer"
  :out-handles ((out-handle0 copy))
  (am-new-event out-handle0 0))

(defipc-command "nn::am::service::IDisplayController" 13 "ReleaseLastForegroundCaptureBuffer"
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 14 "AcquireCallerAppletCaptureBuffer"
  :out-handles ((out-handle0 copy))
  (am-new-event out-handle0 0))

(defipc-command "nn::am::service::IDisplayController" 15 "ReleaseCallerAppletCaptureBuffer"
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 16 "AcquireLastApplicationCaptureBufferEx"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (am-new-event out-handle0 0))

(defipc-command "nn::am::service::IDisplayController" 17 "AcquireLastForegroundCaptureBufferEx"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (am-new-event out-handle0 0))

(defipc-command "nn::am::service::IDisplayController" 18 "AcquireCallerAppletCaptureBufferEx"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (am-new-event out-handle0 0))

(defipc-command "nn::am::service::IDisplayController" 20 "ClearCaptureBuffer"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 21 "ClearAppletTransitionBuffer"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 22 "AcquireLastApplicationCaptureSharedBuffer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IDisplayController" 23 "ReleaseLastApplicationCaptureSharedBuffer"
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 24 "AcquireLastForegroundCaptureSharedBuffer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IDisplayController" 25 "ReleaseLastForegroundCaptureSharedBuffer"
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 26 "AcquireCallerAppletCaptureSharedBuffer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IDisplayController" 27 "ReleaseCallerAppletCaptureSharedBuffer"
  rc-ok)

(defipc-command "nn::am::service::IDisplayController" 28 "TakeScreenShotOfOwnLayerEx"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IProcessWindingController" 0 "GetLaunchReason"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IProcessWindingController" 11 "OpenCallingLibraryApplet"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletAccessor"))
  (am-give out-obj0 "nn::am::service::ILibraryAppletAccessor"))

(defipc-command "nn::am::service::IProcessWindingController" 21 "PushContext"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IProcessWindingController" 22 "PopContext"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (am-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::IProcessWindingController" 23 "CancelWindingReservation"
  rc-ok)

(defipc-command "nn::am::service::IProcessWindingController" 30 "WindAndDoReserved"
  rc-ok)

(defipc-command "nn::am::service::IProcessWindingController" 40 "ReserveToStartAndWaitAndUnwindThis"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IProcessWindingController" 41 "ReserveToStartAndWait"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)
