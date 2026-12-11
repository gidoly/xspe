;;;; sysmisc.lisp - Batch E/F promoted system services (audctl, bsdcfg, ectx:r/w, arp, dauth, fgm, npns, mnpp, srepo, news, notif, ovln, time:m/al/p, ldr:pm/dmnt/shel, bt, cec, capmtp, es, apm:sys, aud:a/d, audrec:u, audsnoop, clkrst:a, fatal:p, i2c, idle:sys, ins, irs:sys, jit:u, ldn:m/s, pcv, psc:c/l, ro:dmnt, dns:priv, chat:wu shim).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: HLE state and offline/default responses promoted from service/stubs for both nx and ounce.

(in-package :sys.horizon.service)

;;; ---- shared state -------------------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 32) (16)) *audctl-vol*)
         (type (simple-array (unsigned-byte 8) (16)) *audctl-mute*)
         (type (simple-array (unsigned-byte 32) (4)) *audctl-mode*)
         (type (unsigned-byte 32) *audctl-default-target* *audctl-output-target* *audctl-hp-level*
               *bt-enabled* *npns-state* *dauth-elic-unused* *audrec-state* *audsnoop-cnt*
               *pscc-state* *apmsys-mode*)
         (type (unsigned-byte 8) *audctl-input-force* *audctl-mono* *timeal-enabled* *capmtp-enabled*
               *capmtp-connected* *ldrpm-verify* *pscl-locked* *ldnm-init*)
         (type (unsigned-byte 64) *arp-next-id* *arp-last-id* *arp-launch-0* *arp-launch-1*
               *arp-proc-0* *arp-proc-1* *mnpp-pid* *notifa-pid* *ldr-arg-size* *srepo-wd-id*
               *audrec-last-tag*))

(defparameter *audctl-vol* (make-array 16 :element-type '(unsigned-byte 32) :initial-element #x3F800000))
(defparameter *audctl-mute* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *audctl-mode* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *audctl-default-target* 1)
(defparameter *audctl-output-target* 1)
(defparameter *audctl-hp-level* 0)
(defparameter *audctl-input-force* 0)
(defparameter *audctl-mono* 0)
(defparameter *bt-enabled* 0)
(defparameter *npns-state* 0)
(defparameter *dauth-elic-unused* 0)
(defparameter *audrec-state* 1)
(defparameter *audsnoop-cnt* 0)
(defparameter *pscc-state* 0)
(defparameter *apmsys-mode* 0)
(defparameter *timeal-enabled* 0)
(defparameter *capmtp-enabled* 0)
(defparameter *capmtp-connected* 0)
(defparameter *ldrpm-verify* 1)
(defparameter *pscl-locked* 0)
(defparameter *ldnm-init* 0)
(defparameter *arp-next-id* 0)
(defparameter *arp-last-id* 0)
(defparameter *arp-launch-0* 0)
(defparameter *arp-launch-1* 0)
(defparameter *arp-proc-0* 0)
(defparameter *arp-proc-1* 0)
(defparameter *mnpp-pid* 0)
(defparameter *notifa-pid* 0)
(defparameter *ldr-arg-size* 0)
(defparameter *srepo-wd-id* 0)
(defparameter *audrec-last-tag* 0)

(defun sysmisc-reset ()
  "reset Batch E/F system service state at boot (services-reset, hooks.lisp)"
  (dotimes (i 16)
    (setf (aref *audctl-vol* i) #x3F800000
          (aref *audctl-mute* i) 0))
  (dotimes (i 4) (setf (aref *audctl-mode* i) 1))
  (setq *audctl-default-target* 1 *audctl-output-target* 1 *audctl-hp-level* 0
        *audctl-input-force* 0 *audctl-mono* 0 *bt-enabled* 0 *npns-state* 0
        *dauth-elic-unused* 0 *audrec-state* 1 *audsnoop-cnt* 0 *pscc-state* 0
        *apmsys-mode* 0 *timeal-enabled* 0 *capmtp-enabled* 0 *capmtp-connected* 0
        *ldrpm-verify* 1 *pscl-locked* 0 *ldnm-init* 0 *arp-next-id* 0 *arp-last-id* 0
        *arp-launch-0* 0 *arp-launch-1* 0 *arp-proc-0* 0 *arp-proc-1* 0
        *mnpp-pid* 0 *notifa-pid* 0 *ldr-arg-size* 0 *srepo-wd-id* 0
        *audrec-last-tag* 0)
  nil)

(defmacro sysmisc-give (var iface &optional obj-name)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) ,(or obj-name '(aref *obj-name* self)))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max) rc-out-of-handles (progn (setq ,var (+ ,o 1)) rc-ok)))))

(defmacro sysmisc-event (var signaled)
  `(progn (setq ,var (event-give ,signaled)) (if (= ,var 0) rc-out-of-handles rc-ok)))

(defun sysmisc-zero-buf (a size)
  (declare (type (unsigned-byte 64) a size))
  (when (/= a 0) (dotimes (i size) (ww8 (+ a i) 0)))
  nil)

;;; ---- bsdcfg (nn::bsdsocket::cfg::ServerInterface) [UNVERIFIED] ----------------------------------

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 0 "SetIfUp"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 1 "SetIfUpWithEvent"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 3 "SetIfDown"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 4 "GetIfState"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :unsorted t
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 5 "DhcpRenew"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

;;; ---- audctl (nn::audioctrl::detail::IAudioController) [UNVERIFIED] ------------------------------

(defipc-command "nn::audioctrl::detail::IAudioController" 0 "GetTargetVolume"
  :args ((target u32))
  :outs ((volume f32))
  (setq volume (if (< target 16) (aref *audctl-vol* target) #x3F800000)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 1 "SetTargetVolume"
  :args ((target u32) (volume f32))
  (when (< target 16) (setf (aref *audctl-vol* target) volume)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 2 "GetTargetVolumeMin"
  :outs ((volume f32))
  (setq volume 0) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 3 "GetTargetVolumeMax"
  :outs ((volume f32))
  (setq volume #x3F800000) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 4 "IsTargetMute"
  :args ((target u32))
  :outs ((mute b8))
  (setq mute (if (< target 16) (aref *audctl-mute* target) 0)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 5 "SetTargetMute"
  :args ((in-raw (bytes #x8 8)))
  (let ((target (wr32 in-raw)) (mute (wr8 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) target) (type (unsigned-byte 8) mute))
    (when (< target 16) (setf (aref *audctl-mute* target) (if (/= mute 0) 1 0)))
    rc-ok))

(defipc-command "nn::audioctrl::detail::IAudioController" 7 "SetDefaultTarget"
  :args ((in-raw (bytes #x18 8)))
  (setq *audctl-default-target* (wr32 in-raw)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 8 "GetDefaultTarget"
  :outs ((target u32))
  (setq target *audctl-default-target*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 9 "GetAudioOutputMode"
  :args ((target u32))
  :outs ((mode u32))
  (setq mode (if (< target 4) (aref *audctl-mode* target) 1)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 10 "SetAudioOutputMode"
  :args ((in-raw (bytes #x8 8)))
  (let ((target (wr32 in-raw)) (mode (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) target mode))
    (when (< target 4) (setf (aref *audctl-mode* target) mode))
    rc-ok))

(defipc-command "nn::audioctrl::detail::IAudioController" 13 "GetOutputModeSetting"
  :args ((target u32))
  :outs ((mode u32))
  (setq mode (if (< target 4) (aref *audctl-mode* target) 1)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 14 "SetOutputModeSetting"
  :args ((in-raw (bytes #x8 8)))
  (let ((target (wr32 in-raw)) (mode (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) target mode))
    (when (< target 4) (setf (aref *audctl-mode* target) mode))
    rc-ok))

(defipc-command "nn::audioctrl::detail::IAudioController" 15 "SetOutputTarget"
  :args ((target u32))
  (setq *audctl-output-target* target) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 16 "SetInputTargetForceEnabled"
  :args ((enabled b8))
  (setq *audctl-input-force* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 17 "SetHeadphoneOutputLevelMode"
  :args ((mode u32))
  (setq *audctl-hp-level* mode) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 18 "GetHeadphoneOutputLevelMode"
  :outs ((mode u32))
  (setq mode *audctl-hp-level*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 19 "SetForceMonauralOutputModeEnabled"
  :args ((enabled b8))
  (setq *audctl-mono* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 20 "IsForceMonauralOutputModeEnabled"
  :outs ((enabled b8))
  (setq enabled *audctl-mono*) rc-ok)

;;; ---- err: ectx:r, ectx:w [UNVERIFIED] -----------------------------------------------------------

(defipc-command "nn::err::context::IReaderForSystem" 0 "GetContextInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::err::context::IReaderForSystem" 1 "PullContext"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #xC 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 4 0) rc-ok)

(defipc-command "nn::err::context::IReaderForSystem" 2 "ListContextDescriptorWithResultForDebug"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::err::context::IWriterForSystem" 0 "CreateContextRegistrar"
  :out-objects ((out-obj0 "nn::err::context::IContextRegistrar"))
  (sysmisc-give out-obj0 "nn::err::context::IContextRegistrar"))

(defipc-command "nn::err::context::IWriterForSystem" 1 "CommitContext"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::err::context::IWriterForSystem" 2 "RemoveContext"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

;;; ---- arp (arp:r, arp:w, IRegistrar, IUpdater, IUnregistrationNotifier) [UNVERIFIED] ------------

(defipc-command "nn::arp::detail::IWriter" 0 "AcquireRegistrar"
  :out-objects ((out-obj0 "nn::arp::detail::IRegistrar"))
  (sysmisc-give out-obj0 "nn::arp::detail::IRegistrar"))

(defipc-command "nn::arp::detail::IWriter" 1 "UnregisterApplicationInstance"
  :args ((in-raw (bytes #x8 8)))
  (when (= (wr64 in-raw) *arp-last-id*) (setq *arp-last-id* 0)) rc-ok)

(defipc-command "nn::arp::detail::IWriter" 2 "AcquireApplicationProcessPropertyUpdater"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::arp::detail::IUpdater"))
  (sysmisc-give out-obj0 "nn::arp::detail::IUpdater"))

(defipc-command "nn::arp::detail::IRegistrar" 0 "Issue"
  :outs ((out-raw (bytes #x8 8)))
  (setq *arp-next-id* (+ *arp-next-id* 1) *arp-last-id* *arp-next-id*)
  (out-put out-raw 8 *arp-last-id*) rc-ok)

(defipc-command "nn::arp::detail::IRegistrar" 1 "SetApplicationLaunchProperty"
  :args ((in-raw (bytes #x10 8)))
  (setq *arp-launch-0* (wr64 in-raw) *arp-launch-1* (wr64 (+ in-raw 8))) rc-ok)

(defipc-command "nn::arp::detail::IUpdater" 0 "Issue_2"
  rc-ok)

(defipc-command "nn::arp::detail::IUpdater" 1 "SetApplicationProcessProperty"
  :args ((in-raw (bytes #x18 8)))
  (setq *arp-proc-0* (wr64 (+ in-raw 8)) *arp-proc-1* (wr64 (+ in-raw 16))) rc-ok)

(defipc-command "nn::arp::detail::IUpdater" 2 "DeleteApplicationProcessProperty"
  rc-ok)

(defipc-command "nn::arp::detail::IUpdater" 3 "SetApplicationCertificate"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::arp::detail::IUnregistrationNotifier" 0 "GetReadableHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::arp::detail::IReader" 0 "GetApplicationLaunchProperty"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *arp-launch-0*) (out-put (+ out-raw 8) 8 *arp-launch-1*) rc-ok)

(defipc-command "nn::arp::detail::IReader" 1 "GetApplicationControlProperty"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::arp::detail::IReader" 2 "GetApplicationProcessProperty"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *arp-proc-0*) (out-put (+ out-raw 8) 8 *arp-proc-1*) rc-ok)

(defipc-command "nn::arp::detail::IReader" 3 "GetApplicationInstanceId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *arp-last-id*) rc-ok)

(defipc-command "nn::arp::detail::IReader" 4 "GetApplicationInstanceUnregistrationNotifier"
  :out-objects ((out-obj0 "nn::arp::detail::IUnregistrationNotifier"))
  (sysmisc-give out-obj0 "nn::arp::detail::IUnregistrationNotifier"))

(defipc-command "nn::arp::detail::IReader" 5 "ListApplicationInstanceId"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let ((n (if (and (/= *arp-last-id* 0) (/= buf0 0) (>= buf0-size 8))
               (progn (ww64 buf0 *arp-last-id*) 1)
               0)))
    (declare (type (unsigned-byte 32) n))
    (out-put out-raw 4 n) rc-ok))

(defipc-command "nn::arp::detail::IReader" 6 "GetMicroApplicationInstanceId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *arp-last-id*) rc-ok)

(defipc-command "nn::arp::detail::IReader" 7 "GetApplicationCertificate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

;;; ---- dauth:0 [UNVERIFIED] -----------------------------------------------------------------------

(defipc-command "nn::dauth::detail::IAsyncResult" 0 "GetResult"
  rc-ok)

(defipc-command "nn::dauth::detail::IAsyncResult" 1 "Cancel"
  rc-ok)

(defipc-command "nn::dauth::detail::IAsyncResult" 2 "IsAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::dauth::detail::IAsyncResult" 3 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::dauth::detail::IService" 0 "EnsureAuthenticationTokenCacheAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::dauth::detail::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::dauth::detail::IAsyncResult"))

(defipc-command "nn::dauth::detail::IService" 1 "LoadAuthenticationTokenCache"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 2 "InvalidateAuthenticationTokenCache"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 3 "IsDeviceAuthenticationTokenCacheAvailable"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 10 "EnsureEdgeTokenCacheAsync"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::dauth::detail::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::dauth::detail::IAsyncResult"))

(defipc-command "nn::dauth::detail::IService" 11 "LoadEdgeTokenCache"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 12 "InvalidateEdgeTokenCache"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 13 "IsEdgeTokenCacheAvailable"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 20 "EnsureApplicationAuthenticationCacheAsync"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::dauth::detail::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::dauth::detail::IAsyncResult"))

(defipc-command "nn::dauth::detail::IService" 21 "LoadApplicationAuthenticationTokenCache"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 23 "IsApplicationAuthenticationCacheAvailable"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 24 "InvalidateApplicationAuthenticationCache"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 1000 "GetInactiveElicenseUsedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

;;; ---- npns:u / npns:s [UNVERIFIED] ---------------------------------------------------------------

(defipc-command "nn::npns::ICreateTokenAsyncContext" 1 "GetFinishEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::npns::ICreateTokenAsyncContext" 2 "Cancel"
  rc-ok)

(defipc-command "nn::npns::ICreateTokenAsyncContext" 3 "GetResult"
  rc-ok)

(defipc-command "nn::npns::ICreateTokenAsyncContext" 10 "GetToken"
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 1 "ListenTo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 2 "ListenToMyApplicationId"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 3 "Receive"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 4 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsUser" 1 "ListenAll"
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 2 "ListenTo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 3 "Receive"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsUser" 4 "ReceiveRaw"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsUser" 5 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsUser" 7 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsUser" 21 "CreateToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x28 8)))
  :unsorted t
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::npns::INpnsUser" 23 "DestroyToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :unsorted t
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 25 "QueryIsTokenValid"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::npns::INpnsUser" 26 "ListenToMyApplicationId"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 101 "Suspend"
  (setq *npns-state* 1) rc-ok)

(defipc-command "nn::npns::INpnsUser" 102 "Resume"
  (setq *npns-state* 0) rc-ok)

(defipc-command "nn::npns::INpnsUser" 103 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *npns-state*) rc-ok)

(defipc-command "nn::npns::INpnsUser" 120 "CreateNotificationReceiver"
  :out-objects ((out-obj0 "nn::npns::INotificationReceiver"))
  (sysmisc-give out-obj0 "nn::npns::INotificationReceiver"))

(defipc-command "nn::npns::INpnsUser" 154 "CreateTokenAsync"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::npns::ICreateTokenAsyncContext"))
  :unsorted t
  (sysmisc-give out-obj0 "nn::npns::ICreateTokenAsyncContext"))

(defipc-command "nn::npns::INpnsSystem" 1 "ListenAll"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 5 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsSystem" 7 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsSystem" 103 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *npns-state*) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 120 "CreateNotificationReceiver"
  :out-objects ((out-obj0 "nn::npns::INotificationReceiver"))
  (sysmisc-give out-obj0 "nn::npns::INotificationReceiver"))

;;; ---- mnpp:app [UNVERIFIED] ----------------------------------------------------------------------

(defipc-command "nn::mnpp::detail::ipc::IServiceForApplication" 0 "Initialize"
  :args ((pid pid))
  (setq *mnpp-pid* pid) rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForApplication" 1 "SubmitEvent"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

;;; ---- srepo [UNVERIFIED] -------------------------------------------------------------------------

(defipc-command "nn::srepo::detail::ipc::IAsyncContext" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::srepo::detail::ipc::IAsyncContext" 1 "Cancel"
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::IAsyncContext" 2 "GetResult"
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10100 "SaveReport"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10101 "SaveReportWithUser"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10300 "SendReportWithUser"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x9))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::srepo::detail::ipc::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::srepo::detail::ipc::IAsyncContext"))

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 12000 "RegisterWatchdog"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x8 8)))
  (setq *srepo-wd-id* (+ *srepo-wd-id* 1))
  (out-put out-raw 8 *srepo-wd-id*) rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 12001 "UnregisterWatchdog"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20200 "GetPushEventReadableHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

;;; ---- news [UNVERIFIED] --------------------------------------------------------------------------

(defipc-command "nn::news::detail::ipc::INewsService" 10100 "PostLocalNews"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 20100 "SetPassphrase"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30100 "GetSubscriptionStatus"
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30101 "GetTopicList"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30200 "IsSystemUpdateRequired"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30300 "RequestImmediateReception"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40100 "SetSubscriptionStatus"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40101 "RequestAutoSubscription"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40200 "ClearStorage"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40201 "ClearSubscriptionStatusAll"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 90100 "GetNewsDatabaseDump"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

;;; ---- notif:a / notif:s [UNVERIFIED] -------------------------------------------------------------

(defipc-command "nn::notification::server::INotificationSystemEventAccessor" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::notification::server::INotificationServices" 520 "ListAlarmSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1000 "GetNotificationCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1010 "ListNotifications"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1030 "ClearNotifications"
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1040 "GetNotificationSendingNotifier"
  :out-objects ((out-obj0 "nn::notification::server::INotificationSystemEventAccessor"))
  (sysmisc-give out-obj0 "nn::notification::server::INotificationSystemEventAccessor"))

(defipc-command "nn::notification::server::INotificationServices" 8999 "GetCurrentTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 (time-wall-seconds)) rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 500 "RegisterAlarmSetting"
  :buffers ((buf0 #x15) (buf1 #x5))
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 1) rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 510 "UpdateAlarmSetting"
  :buffers ((buf0 #x15) (buf1 #x5))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 520 "ListAlarmSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 530 "LoadApplicationParameter"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 540 "DeleteAlarmSetting"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServicesForApplication" 1000 "Initialize"
  :args ((pid pid))
  (setq *notifa-pid* pid) rc-ok)

;;; ---- ovln:snd / ovln:rcv [UNVERIFIED] -----------------------------------------------------------

(defipc-command "nn::ovln::ISenderService" 0 "OpenSender"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::ovln::ISender"))
  (sysmisc-give out-obj0 "nn::ovln::ISender"))

(defipc-command "nn::ovln::ISender" 0 "Send"
  :args ((in-raw (bytes #x88 8)))
  rc-ok)

(defipc-command "nn::ovln::ISender" 1 "GetUnreceivedMessageCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::ovln::IReceiverService" 0 "OpenReceiver"
  :out-objects ((out-obj0 "nn::ovln::IReceiver"))
  (sysmisc-give out-obj0 "nn::ovln::IReceiver"))

(defipc-command "nn::ovln::IReceiver" 0 "AddSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ovln::IReceiver" 1 "RemoveSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ovln::IReceiver" 2 "GetReceiveEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

;;; ---- time:m / time:al / time:p [UNVERIFIED] -----------------------------------------------------

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 0 "GetStaticServiceAsUser"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::IStaticService"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::IStaticService" +time-u+))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 5 "GetStaticServiceAsAdmin"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::IStaticService"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::IStaticService"))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 6 "GetStaticServiceAsRepair"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::IStaticService"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::IStaticService"))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 9 "GetStaticServiceAsServiceManager"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::IStaticService"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::IStaticService"))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 20 "GetStandardSteadyClockCurrentTimePoint"
  :outs ((out-raw (bytes #x18 8)))
  (time-put-point out-raw (time-steady)) rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 50 "GetStandardLocalClockOperationEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 51 "GetStandardNetworkClockOperationEventForServiceManager"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 52 "GetEphemeralNetworkClockOperationEventForServiceManager"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 60 "GetStandardUserSystemClockAutomaticCorrectionUpdatedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 100 "SetStandardSteadyClockBaseTime"
  :args ((in-raw (bytes #x8 8)))
  (time-write self))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 200 "GetClosestAlarmUpdatedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 201 "CheckAndSignalAlarms"
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 202 "GetClosestAlarmInfo"
  :outs ((out-raw (bytes #x20 8)))
  (dotimes (i 4) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::timesrv::detail::service::IAlarmService" 0 "CreateWakeupAlarm"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::ISteadyClockAlarm"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::ISteadyClockAlarm"))

(defipc-command "nn::timesrv::detail::service::IAlarmService" 1 "CreateBackgroundTaskAlarm"
  :out-objects ((out-obj0 "nn::timesrv::detail::service::ISteadyClockAlarm"))
  (sysmisc-give out-obj0 "nn::timesrv::detail::service::ISteadyClockAlarm"))

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 0 "GetAlarmEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 1 "Enable"
  :args ((in-raw (bytes #x8 8)))
  (setq *timeal-enabled* 1) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 2 "Disable"
  (setq *timeal-enabled* 0) rc-ok)

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 3 "IsEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *timeal-enabled*) rc-ok)

(defipc-command "nn::timesrv::detail::service::IPowerStateRequestHandler" 0 "GetPowerStateRequestEventReadableHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::timesrv::detail::service::IPowerStateRequestHandler" 1 "GetAndClearPowerStateRequest"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

;;; ---- ldr:pm / ldr:dmnt / ldr:shel [UNVERIFIED] --------------------------------------------------

(defipc-command "nn::ldr::detail::IDebugMonitorInterface" 0 "SetProgramArgument2"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *ldr-arg-size* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ldr::detail::IDebugMonitorInterface" 1 "FlushArguments2"
  (setq *ldr-arg-size* 0) rc-ok)

(defipc-command "nn::ldr::detail::IDebugMonitorInterface" 2 "GetProcessModuleInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 2 "PinProgram"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 1) rc-ok)

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 3 "UnpinProgram"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 4 "SetEnabledProgramVerification"
  :args ((in-raw (bytes #x1 1)))
  (setq *ldrpm-verify* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::ldr::detail::IShellInterface" 0 "SetProgramArgument"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *ldr-arg-size* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ldr::detail::IShellInterface" 1 "FlushArguments"
  (setq *ldr-arg-size* 0) rc-ok)

;;; ---- bt / cec / capmtp / es [UNVERIFIED] --------------------------------------------------------

(defipc-command "nn::bluetooth::IBluetoothDriver" 0 "InitializeBluetoothDriver"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 1 "InitializeBluetooth"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 2 "EnableBluetooth"
  (setq *bt-enabled* 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 3 "DisableBluetooth"
  (setq *bt-enabled* 0) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 4 "FinalizeBluetooth"
  (setq *bt-enabled* 0) rc-ok)

(defipc-command "nn::cec::ICecManager" 0 "RegisterCallback"
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (out-put out-raw 8 1)
  (sysmisc-event out-handle0 0))

(defipc-command "nn::cec::ICecManager" 1 "UnregisterCallback"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::cec::ICecManager" 2 "TriggerSystemEvent"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::capmtp::ICapmtpRootSession" 0 "CreateInterface"
  :out-objects ((out-obj0 "nn::capmtp::ICapmtpInterface"))
  (sysmisc-give out-obj0 "nn::capmtp::ICapmtpInterface"))

(defipc-command "nn::capmtp::ICapmtpInterface" 0 "Initialize"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 1 "Finalize"
  (setq *capmtp-enabled* 0) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 2 "Enable"
  (setq *capmtp-enabled* 1) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 3 "Disable"
  (setq *capmtp-enabled* 0) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 6 "IsConnected"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *capmtp-connected*) rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 7 "GetUpdatedErrorEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::capmtp::ICapmtpInterface" 8 "GetLastError"
  rc-ok)

(defipc-command "nn::es::IETicketService" 9 "CountCommonTicket"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::es::IETicketService" 10 "CountPersonalizedTicket"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::es::IETicketService" 11 "ListCommonTicketRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::es::IETicketService" 12 "ListPersonalizedTicketRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

;;; ---- apm:sys (nn::apm::ISystemManager) [UNVERIFIED] --------------------------------------------

(defipc-command "nn::apm::ISystemManager" 0 "RequestPerformanceMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *apmsys-mode* (wr32 in-raw)) rc-ok)

(defipc-command "nn::apm::ISystemManager" 1 "GetPerformanceEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::apm::ISystemManager" 2 "GetThrottlingState"
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::apm::ISystemManager" 3 "GetLastThrottlingState"
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::apm::ISystemManager" 4 "ClearLastThrottlingState"
  rc-ok)

(defipc-command "nn::apm::ISystemManager" 5 "LoadAndApplySettings"
  rc-ok)

(defipc-command "nn::apm::ISystemManager" 6 "SetCpuBoostMode"
  :args ((in-raw (bytes #x4 4)))
  (apm-cpu-boost (wr32 in-raw)) rc-ok)

(defipc-command "nn::apm::ISystemManager" 7 "GetCurrentPerformanceConfiguration"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (apm-configuration-of *am-docked*)) rc-ok)

(defipc-command "nn::apm::ISystemManager" 8 "GetCurrentPerformanceMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *am-docked*) rc-ok)

;;; ---- aud:a / aud:d / audrec:u / audsnoop [UNVERIFIED] -------------------------------------------

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 0 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 1 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 2 "RequestSuspendAudio"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 3 "RequestResumeAudio"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 4 "GetAudioOutputProcessMasterVolume"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 #x3F800000) rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 5 "SetAudioOutputProcessMasterVolume"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 6 "GetAudioInputProcessMasterVolume"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 #x3F800000) rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 7 "SetAudioInputProcessMasterVolume"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 8 "GetAudioOutputProcessRecordVolume"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 #x3F800000) rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 9 "SetAudioOutputProcessRecordVolume"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForDebugger" 0 "RequestSuspendAudioForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForDebugger" 1 "RequestResumeAudioForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSnoopManager" 0 "GetDspStatistics"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audio::detail::IAudioSnoopManager" 1 "GetAppletStateSummaries"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::audio::detail::IAudioSnoopManager" 2 "SetDspStatisticsParameter"
  :buffers ((buf0 #x15))
  (setq *audsnoop-cnt* (+ *audsnoop-cnt* 1)) rc-ok)

(defipc-command "nn::audio::detail::IAudioSnoopManager" 3 "GetDspStatisticsParameter"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorderManager" 0 "OpenFinalOutputRecorder"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::audio::detail::IFinalOutputRecorder"))
  (setq *audrec-state* 1 *audrec-last-tag* 0)
  (out-put out-raw 4 48000)
  (out-put (+ out-raw 4) 4 2)
  (out-put (+ out-raw 8) 4 2)
  (out-put (+ out-raw 12) 4 *audrec-state*)
  (sysmisc-give out-obj0 "nn::audio::detail::IFinalOutputRecorder"))

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 0 "GetFinalOutputRecorderState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *audrec-state*) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 1 "Start_3"
  (setq *audrec-state* 0) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 2 "Stop_3"
  (setq *audrec-state* 1) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 3 "AppendFinalOutputRecorderBuffer"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *audrec-last-tag* (wr64 in-raw)) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 4 "RegisterBufferEvent_3"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 5 "GetReleasedFinalOutputRecorderBuffers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (let ((n (if (and (/= *audrec-last-tag* 0) (/= buf0 0) (>= buf0-size 8))
               (progn (ww64 buf0 *audrec-last-tag*) (setq *audrec-last-tag* 0) 1)
               0)))
    (declare (type (unsigned-byte 32) n))
    (out-put out-raw 8 n) (out-put (+ out-raw 8) 8 0) rc-ok))

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 6 "ContainsFinalOutputRecorderBuffer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (= (wr64 in-raw) *audrec-last-tag*) 1 0)) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 7 "GetFinalOutputRecorderBufferEndTime"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 8 "AppendFinalOutputRecorderBufferAuto"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  (setq *audrec-last-tag* (wr64 in-raw)) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 9 "GetReleasedFinalOutputRecorderBuffersAuto"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x10 8)))
  (let ((n (if (and (/= *audrec-last-tag* 0) (/= buf0 0) (>= buf0-size 8))
               (progn (ww64 buf0 *audrec-last-tag*) (setq *audrec-last-tag* 0) 1)
               0)))
    (declare (type (unsigned-byte 32) n))
    (out-put out-raw 8 n) (out-put (+ out-raw 8) 8 0) rc-ok))

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 10 "FlushFinalOutputRecorderBuffers"
  :outs ((out-raw (bytes #x1 1)))
  (setq *audrec-last-tag* 0) (out-put out-raw 1 (if (= *audrec-state* 0) 1 0)) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 11 "AttachWorkBuffer"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

;;; ---- clkrst:a / fatal:p / pcv / ro:dmnt / dns:priv / chat:wu shim [UNVERIFIED] -------------------

(defipc-command "nn::clkrst::IArbitrationManager" 0 "ReleaseControl_2"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fatalsrv::IPrivateService" 0 "GetFatalEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::fatalsrv::IPrivateService" 10 "GetFatalContext"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 26 "GetFuseInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::pcv::detail::IPcvService" 27 "GetDramId"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::ro::detail::IDebugMonitorInterface" 0 "GetProcessModuleInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::socket::resolver::IPrivateResolver" 0 "Cmd0"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::socket::resolver::IPrivateResolver" 1 "Cmd1"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::socket::resolver::IPrivateResolver" 2 "Cmd2"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::chat::IWebUserShimScopedObject" 1 "Cmd1"
  :buffers ((buf0 #x32))
  :outs ((out-raw (bytes #x43 1)))
  (dotimes (i #x43) (out-put (+ out-raw i) 1 0)) rc-ok)

(defipc-command "nn::chat::IWebUserShimScopedObject" 2 "Cmd2"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::chat::IWebUserShimScopedObject" 3 "Cmd3"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

;;; ---- i2c / idle:sys / ins:r / ins:s / irs:sys / jit:u [UNVERIFIED] ------------------------------

(defipc-command "nn::i2c::IManager" 0 "OpenSessionForDev_2"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::i2c::ISession"))
  (sysmisc-give out-obj0 "nn::i2c::ISession"))

(defipc-command "nn::i2c::IManager" 1 "OpenSession_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::i2c::ISession"))
  (sysmisc-give out-obj0 "nn::i2c::ISession"))

(defipc-command "nn::i2c::IManager" 4 "OpenSession2_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::i2c::ISession"))
  (sysmisc-give out-obj0 "nn::i2c::ISession"))

(defipc-command "nn::i2c::ISession" 10 "Send"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::i2c::ISession" 11 "Receive"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::i2c::ISession" 12 "ExecuteCommandList"
  :buffers ((buf0 #x22) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::i2c::ISession" 13 "SetRetryPolicy_2"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 0 "GetAutoPowerDownEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 1 "IsAutoPowerDownRequested100302"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 2 "Cmd2"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 3 "SetHandlingContext"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 4 "LoadAndApplySettings"
  rc-ok)

(defipc-command "nn::idle::detail::IPolicyManagerSystem" 5 "ReportUserIsActive"
  rc-ok)

(defipc-command "nn::ins::IReceiverManager" 0 "GetInputSourceState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::ins::IReceiverManager" 1 "GetTriggerTargetEvent"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ins::ISenderManager" 0 "GetNotifyEvent"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::irsensor::IIrSensorSystemServer" 500 "SetAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorSystemServer" 501 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorSystemServer" 502 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorSystemServer" 503 "EnableAppletToGetInput"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::jitsrv::IJitService" 0 "CreateJitEnvironment"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy) (handle1 copy) (handle2 copy))
  :out-objects ((out-obj0 "nn::jitsrv::IJitEnvironment"))
  (sysmisc-give out-obj0 "nn::jitsrv::IJitEnvironment"))

(defipc-command "nn::jitsrv::IJitEnvironment" 0 "GenerateCode"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::jitsrv::IJitEnvironment" 1 "Control"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::jitsrv::IJitEnvironment" 1000 "LoadPlugin"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::jitsrv::IJitEnvironment" 1001 "GetCodeAddress"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

;;; ---- ldn:m / ldn:s / psc:c / psc:l [UNVERIFIED] -------------------------------------------------

(defipc-command "nn::ldn::detail::IMonitorServiceCreator" 0 "CreateMonitorService"
  :out-objects ((out-obj0 "nn::ldn::detail::IMonitorService"))
  (sysmisc-give out-obj0 "nn::ldn::detail::IMonitorService"))

(defipc-command "nn::ldn::detail::IMonitorService" 0 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *ldnm-init*) rc-ok)

(defipc-command "nn::ldn::detail::IMonitorService" 1 "GetNetworkInfo"
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ldn::detail::IMonitorService" 2 "GetIpv4Address"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::ldn::detail::IMonitorService" 3 "GetDisconnectReason"
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 0) rc-ok)

(defipc-command "nn::ldn::detail::IMonitorService" 4 "GetSecurityParameter"
  :outs ((out-raw (bytes #x20 8)))
  (dotimes (i 4) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::ldn::detail::IMonitorService" 5 "GetNetworkConfig"
  :outs ((out-raw (bytes #x20 8)))
  (dotimes (i 4) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::ldn::detail::IMonitorService" 100 "Initialize"
  (setq *ldnm-init* 1) rc-ok)

(defipc-command "nn::ldn::detail::IMonitorService" 101 "Finalize"
  (setq *ldnm-init* 0) rc-ok)

(defipc-command "nn::ldn::detail::ISystemServiceCreator" 1 "CreateClientProcessMonitor"
  :out-objects ((out-obj0 "nn::ldn::detail::IClientProcessMonitor"))
  (sysmisc-give out-obj0 "nn::ldn::detail::IClientProcessMonitor"))

(defipc-command "nn::psc::sf::IPmControl" 0 "Initialize"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::psc::sf::IPmControl" 1 "DispatchRequest"
  :args ((in-raw (bytes #xC 4)))
  (setq *pscc-state* (wr32 in-raw)) rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 2 "GetResult"
  rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 3 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *pscc-state*) rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 4 "Cancel"
  rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 6 "GetModuleInformation"
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x28 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysmisc-zero-buf buf1 buf1-size)
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0))
  rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 7 "SetRandomDelay"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::psc::sf::IPmControl" 10 "GetStateLockUpdateEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::psc::sf::IPmControl" 11 "IsStateLocked"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *pscl-locked*) rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 0 "Initialize_3"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 1 "Lock"
  (setq *pscl-locked* 1) rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 2 "Unlock"
  (setq *pscl-locked* 0) rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 3 "IsLocked"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *pscl-locked*) rc-ok)

(defipc-command "nn::psc::sf::IPmStateLock" 4 "GetRelatedState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *pscc-state*) rc-ok)
