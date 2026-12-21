;;;; nifm.lisp - nifm:u, nifm:a and nifm:s: whether the console is connected, from the network state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/network/nifm.c ([SCARLETNX]),
;;;; whose online half is a port of Eden's src/core/hle/service/nifm/nifm.cpp:
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project, GPL-3.0-or-later
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project, GPL-2.0-or-later
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's nifm.swipc first declared them (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * Online or not: the network state's (src/lib/nethost.lisp, NET-IFACE).
;;;;     On `--net off' and `loop' the console is offline. On `lan' and
;;;;     `host' it is online when the host has an interface up that is not
;;;;     loopback, and nifm reports the one with the default route.
;;;;   * Offline: no request is accepted (its state is Invalid, 1, and its
;;;;     result NoInternetConnection), the state event of a new request is
;;;;     signaled already, and the queries of the connection (the address,
;;;;     the profile, the status) fail with NoInternetConnection.
;;;;   * Online: a request is accepted (3) at its Submit, and its state event
;;;;     is signaled. The address, its mask and gateway, and two DNS servers
;;;;     (the host's that are not on 127.0.0.0/8, else 1.1.1.1 and 1.0.0.1)
;;;;     are the host interface's. The profile has an MTU of 1500, an id of
;;;;     two FNV-1a hashes of the interface's name, the name, and Wi-Fi or
;;;;     Ethernet (the name stands for the SSID). The status is the interface's
;;;;     type, 3 bars and Connected (4).
;;;;   * GetAppletInfo: the network connection applet (0x0F) in the
;;;;     foreground, with an empty list of storages (a u32 of FFFFFFFF), as
;;;;     ScarletNX's: that applet closes at once.
;;;;
;;;; Not ported: the airplane_mode setting (it comes with the console's
;;;; settings), the Tracy zones.
;;;;
;;;; Results: Switchbrew "Error codes", module 110 (rc-nifm-no-internet,
;;;; syscommon.lisp).

(in-package :os.horizon.service)

(defconstant nifm-req-invalid 1)                   ; nn::nifm::RequestState: Invalid (also NotSubmitted)
(defconstant nifm-req-accepted 3)
(defconstant nifm-max 16)                          ; the requests at once
(defconstant nifm-applet-net-connect #x0F)         ; nn::applet::AppletId
(defconstant nifm-profile-size #x17C)              ; nn::nifm::detail::sf::NetworkProfileData

(defconstant nifm-prof-max 8)

(declaim (type (simple-array (unsigned-byte 8) (16)) *nifm-used* *nifm-state* *nifm-confirm-opt*
               *nifm-req-prio* *nifm-req-flags*)
         (type (simple-array (unsigned-byte 16) (16)) *nifm-req-sustain*)
         (type (simple-array (unsigned-byte 32) (16)) *nifm-req-rev* *nifm-req-socks*)
         (type (simple-array (signed-byte 32) (16)) *nifm-req-preset*)
         (type (simple-array (unsigned-byte 32) (32)) *nifm-ev*)
         (type (simple-array (unsigned-byte 8) (380)) *nifm-buf*)
         (type (simple-array (unsigned-byte 8) (8)) *nifm-prof-used* *nifm-prof-temp*)
         (type (simple-array (unsigned-byte 64) (8)) *nifm-prof-id-lo* *nifm-prof-id-hi*)
         (type (simple-array (unsigned-byte 8) (3040)) *nifm-prof-data*)
         (type (simple-array (unsigned-byte 8) (64)) *nifm-def-ip*)
         (type (unsigned-byte 32) *nifm-prof-seq* *nifm-def-ip-len* *nifm-telem-ev*)
         (type (unsigned-byte 8) *nifm-wifi-req* *nifm-eth-req* *nifm-bg-enabled*))
(defparameter *nifm-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nifm-state* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 1))
(defparameter *nifm-confirm-opt* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nifm-req-prio* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nifm-req-flags* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nifm-req-sustain* (make-array 16 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *nifm-req-rev* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nifm-req-socks* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nifm-req-preset* (make-array 16 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *nifm-ev* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)) ; 2 a request
(defparameter *nifm-buf* (make-array 380 :element-type '(unsigned-byte 8) :initial-element 0)) ; the profile
(defparameter *nifm-prof-used* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nifm-prof-temp* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nifm-prof-id-lo* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nifm-prof-id-hi* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nifm-prof-data* (make-array 3040 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nifm-def-ip* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nifm-prof-seq* 1)
(defparameter *nifm-def-ip-len* 0)
(defparameter *nifm-telem-ev* 0)
(defparameter *nifm-wifi-req* 1)
(defparameter *nifm-eth-req* 1)
(defparameter *nifm-bg-enabled* 1)

;; nifm's part of SERVICES-RESET (hooks.lisp)
(defun nifm-reset ()
  (dotimes (s nifm-max)
    (setf (aref *nifm-used* s) 0 (aref *nifm-state* s) nifm-req-invalid
          (aref *nifm-confirm-opt* s) 0 (aref *nifm-req-preset* s) 0
          (aref *nifm-req-prio* s) 0 (aref *nifm-req-flags* s) 0
          (aref *nifm-req-sustain* s) 0 (aref *nifm-req-rev* s) 0
          (aref *nifm-req-socks* s) 0))
  (dotimes (p nifm-prof-max)
    (setf (aref *nifm-prof-used* p) 0 (aref *nifm-prof-temp* p) 0
          (aref *nifm-prof-id-lo* p) 0 (aref *nifm-prof-id-hi* p) 0))
  (setq *nifm-wifi-req* 1 *nifm-eth-req* 1 *nifm-bg-enabled* 1
        *nifm-prof-seq* 1 *nifm-def-ip-len* 0 *nifm-telem-ev* 0)
  nil)

;; the last reference to object O went: a request's slot and its two events, or a temp network profile
(defun nifm-obj-freed (o)
  (declare (type (unsigned-byte 32) o))
  (cond
    ((= (aref *obj-iface* o) (iface-of "nn::nifm::detail::IRequest"))
     (let ((s (aref *obj-data* o)))
       (declare (type (unsigned-byte 32) s))
       (when (< s nifm-max)
         (event-unref (aref *nifm-ev* (* 2 s)))
         (event-unref (aref *nifm-ev* (+ (* 2 s) 1)))
         (setf (aref *nifm-used* s) 0))))
    ((= (aref *obj-iface* o) (iface-of "nn::nifm::detail::INetworkProfile"))
     (let ((p (aref *obj-data* o)))
       (declare (type (unsigned-byte 32) p))
       (when (and (< p nifm-prof-max) (= (aref *nifm-prof-temp* p) 1))
         (setf (aref *nifm-prof-used* p) 0 (aref *nifm-prof-temp* p) 0)))))
  nil)

(defun nifm-online-p ()
  "T when the run is online: the network state has the host's interface, in *NET-IFACE*"
  (= (net-iface) 0))

(defun nifm-ip-config (p)
  "nn::nifm::IpAddressSetting (0xD bytes) then DnsSetting (9) of the host's interface, at P of *NIFM-BUF*"
  (declare (type (unsigned-byte 32) p))
  (dotimes (i #x16) (setf (aref *nifm-buf* (+ p i)) 0))
  (setf (aref *nifm-buf* p) 1)                     ; is_automatic
  (dotimes (i 12) (setf (aref *nifm-buf* (+ p 1 i)) (aref *net-iface* i))) ; the address, mask, gateway
  (setf (aref *nifm-buf* (+ p #xD)) 1)
  ;; a resolver on the host itself (systemd-resolved) means nothing on the console's side: Eden's public ones
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (dotimes (j (min 4 (aref *net-iface* 13)))
      (when (and (< k 2) (/= (aref *net-iface* (+ 16 (* 4 j))) 127))
        (dotimes (i 4) (setf (aref *nifm-buf* (+ p #xE (* 4 k) i)) (aref *net-iface* (+ 16 (* 4 j) i))))
        (setq k (+ k 1))))
    (when (< k 1)
      (dotimes (i 4) (setf (aref *nifm-buf* (+ p #xE i)) 1)))                ; 1.1.1.1
    (when (< k 2)
      (setf (aref *nifm-buf* (+ p #x12)) 1 (aref *nifm-buf* (+ p #x13)) 0
            (aref *nifm-buf* (+ p #x14)) 0 (aref *nifm-buf* (+ p #x15)) 1))) ; 1.0.0.1
  nil)

(defun nifm-name-length ()
  "the bytes of the interface's name, at 32 of *NET-IFACE*"
  (dotimes (i 63 63) (when (= (aref *net-iface* (+ 32 i)) 0) (return i))))

(defun nifm-profile ()
  "nn::nifm::detail::sf::NetworkProfileData of the host's interface, in *NIFM-BUF*"
  (dotimes (i nifm-profile-size) (setf (aref *nifm-buf* i) 0))
  (nifm-ip-config 0)
  (setf (aref *nifm-buf* #xC0) (ldb (byte 8 0) 1500) (aref *nifm-buf* #xC1) (ldb (byte 8 8) 1500)) ; the MTU
  ;; the profile's id: two FNV-1a hashes of the name, as Eden makes it from the SSID
  (let ((n (nifm-name-length)) (h0 #xCBF29CE484222325)
        (h1 (logxor #xCBF29CE484222325 #x9E3779B97F4A7C15)))
    (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) h0 h1))
    (dotimes (i n)
      (let ((c (aref *net-iface* (+ 32 i))))
        (declare (type (unsigned-byte 8) c))
        (setq h0 (wrap 64 (* (logxor h0 c) #x100000001B3))
              h1 (wrap 64 (* (logxor h1 (logxor c #x5A)) #x100000001B3)))))
    (dotimes (i 8)
      (setf (aref *nifm-buf* (+ #xC2 i)) (ldb (byte 8 (* 8 i)) h0)
            (aref *nifm-buf* (+ #xCA i)) (ldb (byte 8 (* 8 i)) h1)))
    (dotimes (i n) (setf (aref *nifm-buf* (+ #xD2 i)) (aref *net-iface* (+ 32 i))))
    (setf (aref *nifm-buf* #x112) 0                                          ; profile type: user
          (aref *nifm-buf* #x113) (if (= (aref *net-iface* 12) 1) 1 2)      ; Wi-Fi or Ethernet
          (aref *nifm-buf* #x114) 1)                                         ; is_auto_connect
    (when (= (aref *net-iface* 12) 1)                                        ; the name stands for the SSID
      (let ((m (min n #x20)))
        (setf (aref *nifm-buf* #x116) m)
        (dotimes (i m) (setf (aref *nifm-buf* (+ #x117 i)) (aref *net-iface* (+ 32 i))))
        (setf (aref *nifm-buf* #x139) 1))))                                  ; is_secured
  nil)

(defun nifm-request-new (name preset)
  "a request object with its two events (the state event signaled already when offline) -> its index + 1,
   or 0"
  (declare (type (unsigned-byte 64) name) (type (signed-byte 32) preset))
  (let ((s (dotimes (i nifm-max nifm-max) (when (= (aref *nifm-used* i) 0) (return i)))))
    (declare (type (unsigned-byte 32) s))
    (if (= s nifm-max)
        (progn (ipc-say 1 "nifm: all " (udec nifm-max) " requests are in use") 0)
        (let ((e0 (event-new (if (nifm-online-p) 0 1))))
          (declare (type (unsigned-byte 32) e0))
          (if (= e0 event-max)
              0
              (let ((e1 (event-new 0)))
                (declare (type (unsigned-byte 32) e1))
                (if (= e1 event-max)
                    (progn (event-unref e0) 0)
                    (let ((o (obj-new (iface-of "nn::nifm::detail::IRequest") name)))
                      (declare (type (unsigned-byte 32) o))
                      (if (= o obj-max)
                          (progn (event-unref e0) (event-unref e1) 0)
                          (progn (setf (aref *obj-data* o) s (aref *nifm-used* s) 1
                                       (aref *nifm-state* s) nifm-req-invalid
                                       (aref *nifm-req-preset* s) preset (aref *nifm-confirm-opt* s) 0
                                       (aref *nifm-req-prio* s) 0 (aref *nifm-req-flags* s) 0
                                       (aref *nifm-req-sustain* s) 0 (aref *nifm-req-rev* s) 0
                                       (aref *nifm-req-socks* s) 0
                                       (aref *nifm-ev* (* 2 s)) e0 (aref *nifm-ev* (+ (* 2 s) 1)) e1)
                                 (+ o 1)))))))))))

(defmacro nifm-give (var iface)
  "an object of IFACE out into VAR -> the result"
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) (aref *obj-name* self))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max) rc-out-of-handles (progn (setq ,var (+ ,o 1)) rc-ok)))))

(defipc-command "nn::nifm::detail::IStaticService" 4 "CreateGeneralServiceOld"
  :out-objects ((service "nn::nifm::detail::IGeneralService"))
  (nifm-give service "nn::nifm::detail::IGeneralService"))

(defipc-command "nn::nifm::detail::IStaticService" 5 "CreateGeneralService"
  :args ((pid pid))
  :out-objects ((service "nn::nifm::detail::IGeneralService"))
  (nifm-give service "nn::nifm::detail::IGeneralService"))

(defipc-command "nn::nifm::detail::IGeneralService" 1 "GetClientId"
  :buffers ((client-id #x1A (bytes 4)))
  (when (and (/= client-id 0) (>= client-id-size 4)) (ww32 client-id 1))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 2 "CreateScanRequest"
  :out-objects ((request "nn::nifm::detail::IScanRequest"))
  (nifm-give request "nn::nifm::detail::IScanRequest"))

(defipc-command "nn::nifm::detail::IGeneralService" 4 "CreateRequest"
  :args ((requirement-preset i32))
  :out-objects ((request "nn::nifm::detail::IRequest"))
  (progn (setq request (nifm-request-new (aref *obj-name* self) requirement-preset))
         (if (= request 0) rc-out-of-handles rc-ok)))

(defipc-command "nn::nifm::detail::IGeneralService" 5 "GetCurrentNetworkProfile"
  :buffers ((profile #x1A (bytes #x17C)))
  (if (not (nifm-online-p))
      rc-nifm-no-internet
      (progn (nifm-profile)
             (when (/= profile 0)
               (dotimes (i (min profile-size nifm-profile-size)) (ww8 (+ profile i) (aref *nifm-buf* i))))
             rc-ok)))

(defipc-command "nn::nifm::detail::IGeneralService" 12 "GetCurrentIpAddress"
  :outs ((address "nn::nifm::IpV4Address"))
  (if (not (nifm-online-p))
      rc-nifm-no-internet
      (progn (dotimes (i 4) (out-put (+ address i) 1 (aref *net-iface* i))) rc-ok)))

(defipc-command "nn::nifm::detail::IGeneralService" 15 "GetCurrentIpConfigInfo"
  :outs ((ip-setting "nn::nifm::IpAddressSetting") (dns-setting "nn::nifm::DnsSetting"))
  (if (not (nifm-online-p))
      rc-nifm-no-internet
      (progn (nifm-ip-config 0)
             (dotimes (i #xD) (out-put (+ ip-setting i) 1 (aref *nifm-buf* i)))
             (dotimes (i 9) (out-put (+ dns-setting i) 1 (aref *nifm-buf* (+ #xD i))))
             rc-ok)))

(defipc-command "nn::nifm::detail::IGeneralService" 16 "SetWirelessCommunicationEnabled"
  :args ((enabled b8))
  (setq *nifm-wifi-req* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 17 "IsWirelessCommunicationEnabled"
  :outs ((enabled b8))
  (setq enabled (if (and (/= *nifm-wifi-req* 0) (nifm-online-p)) 1 0)) rc-ok)

;; the interface's type, the signal bars and the state
(defipc-command "nn::nifm::detail::IGeneralService" 18 "GetInternetConnectionStatus"
  :outs ((interface-type u8) (wifi-strength u8) (status u8))
  (if (not (nifm-online-p))
      rc-nifm-no-internet
      (progn (setq interface-type (if (= (aref *net-iface* 12) 1) 1 2) wifi-strength 3 status 4) rc-ok)))

(defipc-command "nn::nifm::detail::IGeneralService" 19 "SetEthernetCommunicationEnabled"
  :args ((enabled b8))
  (setq *nifm-eth-req* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 20 "IsEthernetCommunicationEnabled"
  :outs ((enabled b8))
  (setq enabled (if (and (/= *nifm-eth-req* 0) (nifm-online-p)) 1 0)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 21 "IsAnyInternetRequestAccepted"
  :buffers ((client-id #x19 (bytes 4)))
  :outs ((accepted b8))
  (setq accepted (if (nifm-online-p) 1 0)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 22 "IsAnyForegroundRequestAccepted"
  :outs ((accepted b8))
  (setq accepted (if (nifm-online-p) 1 0)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 33 "ConfirmSystemAvailability"
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 34 "SetBackgroundRequestEnabled"
  :args ((enabled b8))
  (setq *nifm-bg-enabled* (if (/= enabled 0) 1 0)) rc-ok)

;; a scan that is over at once and found nothing
(defipc-command "nn::nifm::detail::IScanRequest" 0 "Submit"
  rc-ok)

(defipc-command "nn::nifm::detail::IScanRequest" 1 "IsProcessing"
  :outs ((processing b8))
  (setq processing 0) rc-ok)

(defipc-command "nn::nifm::detail::IScanRequest" 2 "GetResult"
  rc-ok)

(defipc-command "nn::nifm::detail::IScanRequest" 3 "GetSystemEventReadableHandle"
  :out-handles ((event copy))
  (progn (setq event (event-give 1)) (if (= event 0) rc-out-of-handles rc-ok)))

(defipc-command "nn::nifm::detail::IRequest" 0 "GetRequestState"
  :outs ((state i32))
  (setq state (if (nifm-online-p) (aref *nifm-state* (aref *obj-data* self)) nifm-req-invalid))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 1 "GetResult"
  (if (and (nifm-online-p) (/= (aref *nifm-state* (aref *obj-data* self)) nifm-req-invalid))
      rc-ok
      rc-nifm-no-internet))

(defipc-command "nn::nifm::detail::IRequest" 2 "GetSystemEventReadableHandles"
  :out-handles ((state-event copy) (other-event copy))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (setq state-event (event-new-handle (aref *nifm-ev* (* 2 s)))
          other-event (event-new-handle (aref *nifm-ev* (+ (* 2 s) 1))))
    (if (or (= state-event 0) (= other-event 0)) rc-out-of-handles rc-ok)))

(defipc-command "nn::nifm::detail::IRequest" 3 "Cancel"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (when (/= (aref *nifm-state* s) nifm-req-invalid)
      (setf (aref *nifm-state* s) nifm-req-invalid)
      (when (/= (aref *nifm-ev* (* 2 s)) event-max)
        (event-signal (aref *nifm-ev* (* 2 s)))))
    rc-ok))

;; the host is connected already, so it is accepted at once; offline it is refused at once. The state event
;; says so either way
(defipc-command "nn::nifm::detail::IRequest" 4 "Submit"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (setf (aref *nifm-state* s) (if (nifm-online-p) nifm-req-accepted nifm-req-invalid))
    (event-signal (aref *nifm-ev* (* 2 s)))
    rc-ok))

(defipc-command "nn::nifm::detail::IRequest" 5 "SetRequirement"
  :args ((requirement "nn::nifm::Requirement"))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 6 "SetRequirementPreset"
  :args ((preset i32))
  (setf (aref *nifm-req-preset* (aref *obj-data* self)) preset)
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 11 "SetConnectionConfirmationOption"
  :args ((option i8))
  (setf (aref *nifm-confirm-opt* (aref *obj-data* self)) (ldb (byte 8 0) option))
  rc-ok)

;; the applet that tells the player why a request was refused: the network connection applet in the
;; foreground, with an empty list of storages, a u32 of FFFFFFFF (a list of none when the buffer cannot hold
;; it, said once)
(defipc-command "nn::nifm::detail::IRequest" 21 "GetAppletInfo"
  :args ((theme-color u32))
  :buffers ((data #x6))
  :outs ((applet-id u32) (library-applet-mode u32) (size u32))
  (progn (setq applet-id nifm-applet-net-connect library-applet-mode 0 size 0)
         (if (or (= data 0) (< data-size 4))
             (when (ipc-say-once #x6E1F0000)
               (ipc-say 1 "nifm: GetAppletInfo's buffer holds " (udec data-size)
                        " bytes, under the 4 of an empty list: the list is 0 bytes"))
             (progn (ww32 data #xFFFFFFFF) (setq size 4)))
         rc-ok))

;;; ---- promoted nifm family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 32) *sh-nifm-emu-def* *sh-nifm-emu-prof* *sh-nifm-net-type*)
  (type (unsigned-byte 8) *sh-nifm-req-prio* *sh-nifm-sleep*)
)

(defparameter *sh-nifm-emu-def* 0)
(defparameter *sh-nifm-emu-prof* 0)
(defparameter *sh-nifm-net-type* 0)
(defparameter *sh-nifm-req-prio* 0)
(defparameter *sh-nifm-sleep* 0)

(defun nifm-extra-reset ()
  "reset nifm batch HLE state at boot (services-reset, hooks.lisp)"
  (when (and (/= *nifm-telem-ev* 0) (< *nifm-telem-ev* event-max))
    (event-unref *nifm-telem-ev*))
  (setq *sh-nifm-emu-def* 0 *sh-nifm-emu-prof* 0 *sh-nifm-net-type* 0 *sh-nifm-req-prio* 0 *sh-nifm-sleep* 0
        *nifm-prof-seq* 1 *nifm-def-ip-len* 0 *nifm-telem-ev* 0)
  (dotimes (p nifm-prof-max)
    (setf (aref *nifm-prof-used* p) 0 (aref *nifm-prof-temp* p) 0
          (aref *nifm-prof-id-lo* p) 0 (aref *nifm-prof-id-hi* p) 0))
  (dotimes (i 3040) (setf (aref *nifm-prof-data* i) 0))
  (dotimes (i 64) (setf (aref *nifm-def-ip* i) 0))
  nil)

(defun nifm-prof-find (lo hi)
  "return profile slot 0..7 matching 128-bit UUID, or nifm-prof-max if absent"
  (declare (type (unsigned-byte 64) lo hi))
  (dotimes (p nifm-prof-max nifm-prof-max)
    (when (and (= (aref *nifm-prof-used* p) 1)
               (= (aref *nifm-prof-id-lo* p) lo)
               (= (aref *nifm-prof-id-hi* p) hi))
      (return p))))

(defun nifm-prof-alloc ()
  "return a free profile slot 0..7, or nifm-prof-max if full"
  (dotimes (p nifm-prof-max nifm-prof-max)
    (when (= (aref *nifm-prof-used* p) 0)
      (return p))))

(defun nifm-prof-write-uuid (out-raw lo hi)
  "write 128-bit UUID (LO, HI) to OUT-RAW"
  (declare (type (unsigned-byte 32) out-raw) (type (unsigned-byte 64) lo hi))
  (out-put out-raw 8 lo)
  (out-put (+ out-raw 8) 8 hi))

(defun nifm-prof-store (p buf buf-size lo hi temp-p)
  "store profile bytes from BUF into slot P with UUID (LO, HI)"
  (declare (type (unsigned-byte 32) p) (type (unsigned-byte 64) buf buf-size lo hi))
  (let ((base (* p nifm-profile-size))
        (n (min buf-size nifm-profile-size)))
    (declare (type (unsigned-byte 32) base n))
    (setf (aref *nifm-prof-used* p) 1
          (aref *nifm-prof-temp* p) (if temp-p 1 0)
          (aref *nifm-prof-id-lo* p) lo
          (aref *nifm-prof-id-hi* p) hi)
    (dotimes (i nifm-profile-size)
      (setf (aref *nifm-prof-data* (+ base i)) 0))
    (dotimes (i n)
      (setf (aref *nifm-prof-data* (+ base i)) (wr8 (+ buf i))))
    ;; Ensure UUID header at offset 0 matches assigned LO/HI
    (dotimes (i 8)
      (setf (aref *nifm-prof-data* (+ base i)) (logand (ash lo (* -8 i)) #xFF)
            (aref *nifm-prof-data* (+ base 8 i)) (logand (ash hi (* -8 i)) #xFF))))
  nil)

(defun nifm-req-flag-set (self bit val)
  "set/clear BIT in per-request flags for IRequest SELF"
  (declare (type (unsigned-byte 32) self bit val))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (when (< s nifm-max)
      (let ((cur (aref *nifm-req-flags* s))
            (mask (ash 1 bit)))
        (declare (type (unsigned-byte 8) cur mask))
        (setf (aref *nifm-req-flags* s)
              (if (/= val 0) (logior cur mask) (logand cur (logxor #xFF mask)))))))
  rc-ok)

(defipc-interface "nn::nifm::detail::INetworkProfile" :prefix "nifm-prof" :fallback "stub_ok")

(defipc-command "nn::nifm::detail::IGeneralService" 6 "EnumerateNetworkInterfaces"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 7 "EnumerateNetworkProfiles"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let ((filter (wr8 in-raw))
        (cap (if (= buf0 0) 0 (min nifm-prof-max (floor buf0-size #x58))))
        (written 0))
    (declare (type (unsigned-byte 32) filter cap written))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (p nifm-prof-max)
      (when (and (= (aref *nifm-prof-used* p) 1)
                 (= (aref *nifm-prof-temp* p) 0)
                 (< written cap))
        (let* ((base (* p nifm-profile-size))
               (dst (+ buf0 (* written #x58)))
               (ptype (aref *nifm-prof-data* (+ base #x50))))
          (declare (type (unsigned-byte 32) base ptype) (type (unsigned-byte 64) dst))
          (when (or (= filter 0) (= filter ptype))
            (dotimes (i #x50)
              (ww8 (+ dst i) (aref *nifm-prof-data* (+ base i))))
            (setq written (+ written 1))))))
    (out-put out-raw 4 written))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 8 "GetNetworkProfile"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1A (bytes #x17C)))
  (let* ((lo (wr64 in-raw))
         (hi (wr64 (+ in-raw 8)))
         (p (nifm-prof-find lo hi)))
    (declare (type (unsigned-byte 64) lo hi) (type (unsigned-byte 32) p))
    (sysmisc-zero-buf buf0 buf0-size)
    (when (and (< p nifm-prof-max) (/= buf0 0))
      (let ((base (* p nifm-profile-size)))
        (declare (type (unsigned-byte 32) base))
        (dotimes (i (min buf0-size nifm-profile-size))
          (ww8 (+ buf0 i) (aref *nifm-prof-data* (+ base i)))))))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 9 "SetNetworkProfile"
  :buffers ((buf0 #x19 u8 #x301))
  :outs ((out-raw (bytes #x10 8)))
  (let* ((in-lo (if (and (/= buf0 0) (>= buf0-size 16)) (wr64 buf0) 0))
         (in-hi (if (and (/= buf0 0) (>= buf0-size 16)) (wr64 (+ buf0 8)) 0))
         (lo (if (and (= in-lo 0) (= in-hi 0))
                 (prog1 *nifm-prof-seq* (setq *nifm-prof-seq* (+ *nifm-prof-seq* 1)))
                 in-lo))
         (hi (if (and (= in-lo 0) (= in-hi 0)) #x4E49464D00000001 in-hi))
         (found (nifm-prof-find lo hi))
         (p (if (< found nifm-prof-max) found (nifm-prof-alloc))))
    (declare (type (unsigned-byte 64) in-lo in-hi lo hi) (type (unsigned-byte 32) found p))
    (sysh-zero-out out-raw 16)
    (if (= p nifm-prof-max)
        rc-out-of-handles
        (progn
          (nifm-prof-store p buf0 buf0-size lo hi nil)
          (nifm-prof-write-uuid out-raw lo hi)
          rc-ok))))

(defipc-command "nn::nifm::detail::IGeneralService" 10 "RemoveNetworkProfile"
  :args ((in-raw (bytes #x10 8)))
  (let ((p (nifm-prof-find (wr64 in-raw) (wr64 (+ in-raw 8)))))
    (declare (type (unsigned-byte 32) p))
    (when (< p nifm-prof-max)
      (setf (aref *nifm-prof-used* p) 0 (aref *nifm-prof-temp* p) 0)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 11 "GetScanDataOld"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 13 "GetCurrentAccessPointOld"
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 14 "CreateTemporaryNetworkProfile"
  :buffers ((buf0 #x19 u8 #x301))
  :outs ((out-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::nifm::detail::INetworkProfile"))
  (let ((p (nifm-prof-alloc)))
    (declare (type (unsigned-byte 32) p))
    (sysh-zero-out out-raw 16)
    (if (= p nifm-prof-max)
        rc-out-of-handles
        (let ((o (obj-new (iface-of "nn::nifm::detail::INetworkProfile") (aref *obj-name* self))))
          (declare (type (unsigned-byte 32) o))
          (if (= o obj-max)
              rc-out-of-handles
              (let ((lo *nifm-prof-seq*)
                    (hi #x54454D5000000001))
                (declare (type (unsigned-byte 64) lo hi))
                (setq *nifm-prof-seq* (+ *nifm-prof-seq* 1))
                (nifm-prof-store p buf0 buf0-size lo hi t)
                (setf (aref *obj-data* o) p)
                (nifm-prof-write-uuid out-raw lo hi)
                (setq out-obj0 (+ o 1))
                rc-ok))))))

(defipc-command "nn::nifm::detail::IGeneralService" 23 "PutToSleep"
  (setq *sh-nifm-sleep* 1) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 24 "WakeUp"
  (setq *sh-nifm-sleep* 0) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 25 "GetSsidListVersion"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 26 "SetExclusiveClient"
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 27 "GetDefaultIpSetting"
  :buffers ((buf0 #x1A (bytes #x40)))
  (sysmisc-zero-buf buf0 buf0-size)
  (dotimes (i (min *nifm-def-ip-len* buf0-size))
    (ww8 (+ buf0 i) (aref *nifm-def-ip* i)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 28 "SetDefaultIpSetting"
  :buffers ((buf0 #x19 u8 #x301))
  (let ((n (min buf0-size 64)))
    (declare (type (unsigned-byte 32) n))
    (setq *nifm-def-ip-len* n)
    (dotimes (i n)
      (setf (aref *nifm-def-ip* i) (wr8 (+ buf0 i)))))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 29 "SetWirelessCommunicationEnabledForTest"
  :args ((in-raw (bytes #x1 1)))
  (setq *nifm-wifi-req* (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 30 "SetEthernetCommunicationEnabledForTest"
  :args ((in-raw (bytes #x1 1)))
  (setq *nifm-eth-req* (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 31 "GetTelemetorySystemEventReadableHandle"
  :out-handles ((out-handle0 copy))
  (when (= *nifm-telem-ev* 0)
    (let ((ev (event-new 0)))
      (declare (type (unsigned-byte 32) ev))
      (when (< ev event-max) (setq *nifm-telem-ev* ev))))
  (let ((h (if (and (/= *nifm-telem-ev* 0) (< *nifm-telem-ev* event-max))
               (event-new-handle *nifm-telem-ev*)
               0)))
    (declare (type (unsigned-byte 32) h))
    (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::nifm::detail::IGeneralService" 32 "GetTelemetryInfo"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 35 "GetScanData"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 36 "GetCurrentAccessPoint"
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 37 "Shutdown"
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 38 "GetAllowedChannels"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 39 "NotifyApplicationSuspended"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 40 "SetAcceptableNetworkTypeFlag"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-nifm-net-type* (wr32 in-raw)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 41 "GetAcceptableNetworkTypeFlag"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nifm-net-type*) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 42 "NotifyConnectionStateChanged"
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 43 "SetWowlDelayedWakeTime"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 44 "IsWiredConnectionAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (nifm-online-p) 1 0)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 45 "IsNetworkEmulationFeatureEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 46 "SelectActiveNetworkEmulationProfileIdForDebug"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-nifm-emu-prof* (wr32 in-raw)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 47 "GetScanData_47"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 48 "ResetActiveNetworkEmulationProfileId"
  (setq *sh-nifm-emu-prof* 0) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 49 "GetActiveNetworkEmulationProfileId"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nifm-emu-prof*) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 50 "IsRewriteFeatureEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 51 "CreateRewriteRule"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 52 "DestroyRewriteRule"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 53 "IsActiveNetworkEmulationProfileIdSelected"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (/= *sh-nifm-emu-prof* 0) 1 0)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 54 "SelectDefaultNetworkEmulationProfileId"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-nifm-emu-def* (wr32 in-raw)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 55 "GetDefaultNetworkEmulationProfileId"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nifm-emu-def*) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 56 "GetNetworkEmulationProfile"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x32))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 57 "SetWowlTcpKeepAliveTimeout"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nifm::detail::INetworkProfile" 0 "Update"
  :buffers ((buf0 #x19 u8 #x301))
  :outs ((out-raw (bytes #x10 8)))
  (let ((p (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) p))
    (sysh-zero-out out-raw 16)
    (when (and (< p nifm-prof-max) (= (aref *nifm-prof-used* p) 1))
      (let ((lo (aref *nifm-prof-id-lo* p))
            (hi (aref *nifm-prof-id-hi* p)))
        (declare (type (unsigned-byte 64) lo hi))
        (nifm-prof-store p buf0 buf0-size lo hi (= (aref *nifm-prof-temp* p) 1))
        (nifm-prof-write-uuid out-raw lo hi))))
  rc-ok)

(defipc-command "nn::nifm::detail::INetworkProfile" 1 "PersistOld"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (let ((p (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) p))
    (sysh-zero-out out-raw 16)
    (when (and (< p nifm-prof-max) (= (aref *nifm-prof-used* p) 1))
      (let ((in-lo (wr64 in-raw))
            (in-hi (wr64 (+ in-raw 8))))
        (declare (type (unsigned-byte 64) in-lo in-hi))
        (when (or (/= in-lo 0) (/= in-hi 0))
          (setf (aref *nifm-prof-id-lo* p) in-lo (aref *nifm-prof-id-hi* p) in-hi))
        (setf (aref *nifm-prof-temp* p) 0)
        (nifm-prof-write-uuid out-raw (aref *nifm-prof-id-lo* p) (aref *nifm-prof-id-hi* p)))))
  rc-ok)

(defipc-command "nn::nifm::detail::INetworkProfile" 2 "Persist"
  :outs ((out-raw (bytes #x10 8)))
  (let ((p (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) p))
    (sysh-zero-out out-raw 16)
    (when (and (< p nifm-prof-max) (= (aref *nifm-prof-used* p) 1))
      (setf (aref *nifm-prof-temp* p) 0)
      (nifm-prof-write-uuid out-raw (aref *nifm-prof-id-lo* p) (aref *nifm-prof-id-hi* p))))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 8 "SetPriority"
  :args ((in-raw (bytes #x1 1)))
  (let ((s (aref *obj-data* self))
        (v (wr8 in-raw)))
    (declare (type (unsigned-byte 32) s v))
    (setq *sh-nifm-req-prio* v)
    (when (< s nifm-max) (setf (aref *nifm-req-prio* s) v)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 9 "SetNetworkProfileId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 10 "SetRejectable"
  :args ((in-raw (bytes #x1 1)))
  (nifm-req-flag-set self 0 (wr8 in-raw)))

(defipc-command "nn::nifm::detail::IRequest" 12 "SetPersistent"
  :args ((in-raw (bytes #x1 1)))
  (nifm-req-flag-set self 1 (wr8 in-raw)))

(defipc-command "nn::nifm::detail::IRequest" 13 "SetInstant"
  :args ((in-raw (bytes #x1 1)))
  (nifm-req-flag-set self 2 (wr8 in-raw)))

(defipc-command "nn::nifm::detail::IRequest" 14 "SetSustainable"
  :args ((in-raw (bytes #x2 2)))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (when (< s nifm-max)
      (setf (aref *nifm-req-sustain* s) (logior (wr8 in-raw) (ash (wr8 (+ in-raw 1)) 8)))))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 15 "SetRawPriority"
  :args ((in-raw (bytes #x1 1)))
  (let ((s (aref *obj-data* self))
        (v (wr8 in-raw)))
    (declare (type (unsigned-byte 32) s v))
    (setq *sh-nifm-req-prio* v)
    (when (< s nifm-max) (setf (aref *nifm-req-prio* s) v)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 16 "SetGreedy"
  :args ((in-raw (bytes #x1 1)))
  (nifm-req-flag-set self 3 (wr8 in-raw)))

(defipc-command "nn::nifm::detail::IRequest" 17 "SetSharable"
  :args ((in-raw (bytes #x1 1)))
  (nifm-req-flag-set self 4 (wr8 in-raw)))

(defipc-command "nn::nifm::detail::IRequest" 18 "SetRequirementByRevision"
  :args ((in-raw (bytes #x4 4)))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (when (< s nifm-max) (setf (aref *nifm-req-rev* s) (wr32 in-raw))))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 19 "GetRequirement"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36)
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (when (< s nifm-max)
      (out-put out-raw 4 (aref *nifm-req-rev* s))
      (out-put (+ out-raw 4) 1 (aref *nifm-req-prio* s))
      (out-put (+ out-raw 5) 1 (aref *nifm-req-flags* s))
      (out-put (+ out-raw 8) 4 (wrap 32 (aref *nifm-req-preset* s)))))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 20 "GetRevision"
  :outs ((out-raw (bytes #x4 4)))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (out-put out-raw 4 (if (< s nifm-max) (aref *nifm-req-rev* s) 0)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 22 "GetAdditionalInfo"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 23 "SetKeptInSleep"
  :args ((in-raw (bytes #x1 1)))
  (nifm-req-flag-set self 5 (wr8 in-raw)))

(defipc-command "nn::nifm::detail::IRequest" 24 "RegisterSocketDescriptor"
  :args ((in-raw (bytes #x4 4)))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (when (< s nifm-max)
      (setf (aref *nifm-req-socks* s) (+ (aref *nifm-req-socks* s) 1))))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 25 "UnregisterSocketDescriptor"
  :args ((in-raw (bytes #x4 4)))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (when (and (< s nifm-max) (> (aref *nifm-req-socks* s) 0))
      (setf (aref *nifm-req-socks* s) (- (aref *nifm-req-socks* s) 1))))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 26 "GetNetworkAccessStatus"
  :buffers ((buf0 #x1A (bytes #x10)))
  (sysmisc-zero-buf buf0 buf0-size)
  (when (>= buf0-size 4)
    (ww32 buf0 (if (nifm-online-p) 1 0)))
  rc-ok)

(defipc-command "nn::nifm::detail::IScanRequest" 4 "SetChannels"
  :buffers ((buf0 #x9))
  rc-ok)
