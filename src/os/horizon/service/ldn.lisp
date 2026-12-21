;;;; ldn.lisp - ldn:u, local wireless, for one console alone: the networks it creates, a scan that finds none.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/network/ldn.c and
;;;; src/common/network/net_ldn.c ([SCARLETNX]). Their state machine follows
;;;; Eden (src/core/hle/service/ldn/lan_discovery.cpp,
;;;; user_local_communication_service.cpp) and Ryujinx
;;;; (Services/Ldn/UserServiceCreator, MIT) for the results the console gives:
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's ldn.swipc first declared them (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * The states (nn::ldn::State): None, Initialized, AccessPointOpened,
;;;;     AccessPointCreated, StationOpened, StationConnected. Each step out of
;;;;     its state is InvalidState; a step that changes the state signals the
;;;;     object's state change event (AttachStateChangeEvent), Initialize and
;;;;     Finalize do not.
;;;;   * The console's address. On `--net loop' and `off' (no LAN): an
;;;;     object at Initialize takes the first 127.0.0.N that no other
;;;;     initialized object has, mask 255.0.0.0. On `lan' and `host' it has
;;;;     a transport (ldnlan.lisp) at the host's interface's address
;;;;     (--ldn-addr iface, the default; *LDN-ADDR-LOOP* 0), or at 127.0.0.N
;;;;     with the first N whose ldn port no other console on this host has
;;;;     (--ldn-addr loop, and on a host with no interface), as ScarletNX's
;;;;     ldn_open; no address is NoIpAddress. A bind of the game's socket
;;;;     to 0.0.0.0 then binds that address (the state's *NET-BIND-A4*,
;;;;     ScarletNX's bsd_set_bind_address): two consoles on one host keep
;;;;     their ports apart. Its MAC and the network's BSSID are 02:00 and the
;;;;     address's octets.
;;;;   * CreateNetwork: the network of the config, this console as node 0
;;;;     (connected, its name and version), a random session id and an SSID
;;;;     of 32 hex digits (the services' sequence, rand.lisp), channel 6 when
;;;;     the config leaves it to the service, link level 3, type Ldn (2),
;;;;     the advertise data set before. GetNetworkInfo, the latest update
;;;;     (each node's connect and disconnect, read once), the security
;;;;     parameter and the config read it back while it is there. On the LAN
;;;;     the other consoles find it and join it (ldnlan.lisp).
;;;;   * Scan: on the LAN, the request waits a second (ScarletNX's
;;;;     LDN_SCAN_MS, with no end at the first reply) for the hosts'
;;;;     answers, then gives the networks that the filter takes (16 at
;;;;     most). With no LAN it finds none at once.
;;;;   * Connect: on the LAN, the request waits until the host syncs its
;;;;     network (StationConnected), refuses this station (ConnectFailure),
;;;;     or 4 seconds pass (ConnectionTimeout, ScarletNX's LDN_CONNECT_MS).
;;;;     A network with no node is InvalidNodeCount. With no LAN it joins
;;;;     none: ConnectFailure, said once. A station whose host goes away
;;;;     is StationOpened again, its reason DestroyedByUser (3);
;;;;     Disconnect's is DisconnectedByUser (1).
;;;;   * The services' tick moves the transports when the state says that a
;;;;     socket changed (LDN-TICK, after bsd's in hooks.lisp), and signals
;;;;     an object's event when its network changed.
;;;;
;;;; Not ported: an Eden room (ScarletNX's ldn=room), the ldn and
;;;; airplane_mode settings (Initialize is never refused here), the
;;;; broadcast companion of a game's datagram socket whose bind the address
;;;; moved (bsd.c's bcast_companion: such a socket does not hear a broadcast
;;;; to the subnet).
;;;;
;;;; Results: Switchbrew "Error codes", module 203.

(in-package :os.horizon.service)

(defconstant rc-ldn-advertise-too-large #x14CB)    ; 203-10 AdvertiseDataTooLarge
(defconstant rc-ldn-invalid-node-count #x3CCB)     ; 203-30 InvalidNodeCount
(defconstant rc-ldn-invalid-state #x40CB)          ; 203-32 InvalidState
(defconstant rc-ldn-no-ip-address #x42CB)          ; 203-33 NoIpAddress
(defconstant rc-ldn-invalid-buffer-count #x64CB)   ; 203-50 InvalidBufferCount
(defconstant rc-ldn-connect-failure #x80CB)        ; 203-64 ConnectFailure
(defconstant rc-ldn-connection-timeout #x84CB)     ; 203-66 ConnectionTimeout
(defconstant rc-ldn-invalid-argument #xC0CB)       ; 203-96 InvalidArgument

(defconstant ldn-none 0)
(defconstant ldn-initialized 1)
(defconstant ldn-ap-opened 2)
(defconstant ldn-ap-created 3)
(defconstant ldn-station-opened 4)
(defconstant ldn-station-connected 5)

;; the configs the program sends (Eden's ldn_types.h)
(defconstant ldn-c-user #x44)                      ; CreateNetworkConfig: SecurityConfig, UserConfig, the network
(defconstant ldn-c-network #x78)
(defconstant ldn-p-user #x64)                      ; CreateNetworkConfigPrivate
(defconstant ldn-p-network #x98)

(defconstant ldn-park-tag 4)                       ; the top byte of a parked request's word (nvdrv 1, vi 2, bsd 3)
(defconstant ldn-scan-us 1000000)                  ; ScarletNX's LDN_SCAN_MS
(defconstant ldn-connect-us 4000000)               ; ScarletNX's LDN_CONNECT_MS (Ryujinx's FailureTimeout)
(defconstant ldn-reason-by-user 1)
(defconstant ldn-reason-destroyed 3)

(declaim (type (simple-array (unsigned-byte 8) (4)) *ldn-used* *ldn-state* *ldn-host* *ldn-connecting*
               *ldn-accept-policy* *ldn-filter-count*)
         (type (simple-array (unsigned-byte 32) (4)) *ldn-ev* *ldn-adv-size* *ldn-ctrl-restrict* *ldn-protocol*)
         (type (simple-array (unsigned-byte 16) (4)) *ldn-reason*)
         (type (simple-array (unsigned-byte 8) (1536)) *ldn-adv*)
         (type (unsigned-byte 8) *ldn-said-connect* *ldn-addr-loop*)
         (type (unsigned-byte 32) *ldn-found*)
         (type (unsigned-byte 64) *ldn-proc-pid*))
(defparameter *ldn-used* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ldn-state* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ldn-host* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)) ; 1: its network is up
(defparameter *ldn-connecting* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)) ; 1: Connect waits
(defparameter *ldn-accept-policy* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ldn-filter-count* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ldn-ev* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ldn-adv-size* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ldn-ctrl-restrict* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ldn-protocol* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ldn-reason* (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *ldn-adv* (make-array 1536 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ldn-said-connect* 0)
(defparameter *ldn-addr-loop* 0)       ; the run's --ldn-addr: 0 iface, 1 loop (src/sys/nx/main.lisp)
(defparameter *ldn-found* 0)           ; the networks the last Scan gave
(defparameter *ldn-proc-pid* 0)

;; ldn's part of SERVICES-RESET (hooks.lisp), after bsd's: the state's reset closed the transports' sockets
(defun ldn-reset ()
  (dotimes (s ldn-max)
    (ldn-forget s)
    (setf (aref *ldn-used* s) 0 (aref *ldn-state* s) ldn-none (aref *ldn-host* s) 0 (aref *ldn-connecting* s) 0
          (aref *ldn-accept-policy* s) 0 (aref *ldn-filter-count* s) 0
          (aref *ldn-ctrl-restrict* s) 0 (aref *ldn-protocol* s) 0
          (aref *ldn-adv-size* s) 0 (aref *ldn-reason* s) 0))
  (setq *ldn-said-connect* 0 *ldn-proc-pid* 0 *ldn-found* 0)
  nil)

(defun ldn-teardown (s)
  "slot S's transport closed, the bind address let go when it was S's"
  (declare (type (unsigned-byte 32) s))
  (when (= (aref *ldn-lan* s) 1)
    (when (= *net-bind-a4* (aref *ldn-a4* s)) (setq *net-bind-a4* 0))
    (ldn-lan-close s))
  (setf (aref *ldn-state* s) ldn-none (aref *ldn-host* s) 0 (aref *ldn-connecting* s) 0)
  nil)

;; the last reference to object O went: an ldn:u object's slot, its transport and its event
(defun ldn-obj-freed (o)
  (declare (type (unsigned-byte 32) o))
  (when (= (aref *obj-iface* o) (iface-of "nn::ldn::detail::IUserLocalCommunicationService"))
    (let ((s (aref *obj-data* o)))
      (declare (type (unsigned-byte 32) s))
      (when (< s ldn-max)
        (event-unref (aref *ldn-ev* s))
        (ldn-teardown s)
        (setf (aref *ldn-used* s) 0))))
  nil)

(defun ldn-set-state (s state)
  (declare (type (unsigned-byte 32) s state))
  (setf (aref *ldn-state* s) state)
  (event-signal (aref *ldn-ev* s))
  nil)

(defun ldn-say-address (s)
  (declare (type (unsigned-byte 32) s))
  (ipc-say 1 "ldn: this console is " (udec (ldn-ip-octet s 0)) "." (udec (ldn-ip-octet s 1)) "."
           (udec (ldn-ip-octet s 2)) "." (udec (ldn-ip-octet s 3)) ", the game's sockets bind there")
  nil)

(defun ldn-lan-init (s)
  "slot S's transport: at the interface's address (--ldn-addr iface, when the host has one), else at 127.0.0.N
   with the first N that no other console on this host has -> 0, or the error of the last address tried"
  (declare (type (unsigned-byte 32) s))
  (let ((a4 0) (mask 0) (r 0))
    (declare (type (unsigned-byte 32) a4 mask r))
    (when (and (= *ldn-addr-loop* 0) (/= (net-iface) +net-fail+))
      (dotimes (i 4)
        (setq a4 (logior (ash a4 8) (aref *net-iface* i)) mask (logior (ash mask 8) (aref *net-iface* (+ 4 i))))))
    (if (/= a4 0)
        (setq r (ldn-lan-open s a4 mask 0))
        (let ((n 1))
          (declare (type (unsigned-byte 32) n))
          (loop (setq r (ldn-lan-open s (+ #x7F000000 n) #xFF000000 1))
                (if (and (= r ldn-eaddrinuse) (< n 254)) (setq n (+ n 1)) (return)))))
    r))

(defun ldn-init (s)
  "Initialize of slot S: from None, its address (the header). Without a LAN, the first 127.0.0.N that no other
   initialized object has, as ScarletNX takes the first free ldn port"
  (declare (type (unsigned-byte 32) s))
  (cond
    ((/= (aref *ldn-state* s) ldn-none) rc-ok)
    ((>= *net-mode* +net-mode-lan+)
     (let ((r (ldn-lan-init s)))
       (declare (type (unsigned-byte 32) r))
       (if (/= r 0)
           (progn (ipc-say 1 "ldn: no address for this console: " (if (= r ldn-eaddrinuse)
                                                                       "each loopback address has a console on port 11452"
                                                                       "the ldn sockets could not be opened")
                           " (errno " (udec r) ")")
                  rc-ldn-no-ip-address)
           (progn (setq *net-bind-a4* (aref *ldn-a4* s))
                  (ldn-say-address s)
                  (setf (aref *ldn-state* s) ldn-initialized (aref *ldn-reason* s) 0)
                  rc-ok))))
    (t
      (let ((n 1))
        (declare (type (unsigned-byte 32) n))
        (loop (let ((taken nil))
                (dotimes (k ldn-max)
                  (when (and (/= k s) (= (aref *ldn-used* k) 1) (/= (aref *ldn-state* k) ldn-none)
                             (= (aref *ldn-a4* k) (+ #x7F000000 n)))
                    (setq taken t)))
                (if taken (setq n (+ n 1)) (return))))
        (setf (aref *ldn-a4* s) (+ #x7F000000 n) (aref *ldn-mask* s) #xFF000000 (aref *ldn-state* s) ldn-initialized
              (aref *ldn-reason* s) 0))
      rc-ok)))

(defun ldn-current-p (s)
  "T when slot S has a network to read: AccessPointCreated with its network up, or StationConnected with the
   host's"
  (declare (type (unsigned-byte 32) s))
  (or (and (= (aref *ldn-state* s) ldn-ap-created) (= (aref *ldn-host* s) 1))
      (and (= (aref *ldn-state* s) ldn-station-connected) (= (aref *ldn-connected* s) 1))))

(defun ldn-create (s config user network)
  "slot S's network from the config at the request's address CONFIG (its user name at USER, its network at
   NETWORK past it), this console as node 0 (net_ldn.c's snx_ldn_node_init and snx_ldn_create_network)"
  (declare (type (unsigned-byte 32) s user network) (type (unsigned-byte 64) config))
  (let ((base (* s ldn-info)) (n (+ config network)))
    (declare (type (unsigned-byte 32) base) (type (unsigned-byte 64) n))
    (dotimes (i ldn-info) (setf (aref *ldn-net* (+ base i)) 0))
    (dotimes (i 16) (setf (aref *ldn-net* (+ base i)) (wr8 (+ n i))))   ; the IntentId as the config gives it
    (ldn-net-put s ldn-i-session 8 (rand64))
    (ldn-net-put s (+ ldn-i-session 8) 8 (rand64))
    (let ((a (rand64)) (b (rand64)))
      (declare (type (unsigned-byte 64) a b))
      (dotimes (i 32)
        (let ((d (if (< i 16) (ldb (byte 4 (* 4 i)) a) (ldb (byte 4 (* 4 (- i 16))) b))))
          (setf (aref *ldn-net* (+ base ldn-i-ssid i)) (if (< d 10) (+ 48 d) (+ 87 d)))))) ; 32 hex digits
    (setf (aref *ldn-net* (+ base ldn-i-ssid-length)) 32)
    (setf (aref *ldn-net* (+ base ldn-i-bssid)) 2 (aref *ldn-net* (+ base ldn-i-bssid 1)) 0)
    (dotimes (i 4) (setf (aref *ldn-net* (+ base ldn-i-bssid 2 i)) (ldn-ip-octet s i)))
    (let ((channel (logior (wr8 (+ n #x10)) (ash (wr8 (+ n #x11)) 8))))
      (ldn-net-put s ldn-i-channel 2 (if (= channel 0) 6 channel)))
    (ldn-net-put s ldn-i-link-level 1 3)                ; Excellent
    (ldn-net-put s ldn-i-network-type 1 2)              ; Ldn
    (ldn-net-put s ldn-i-security-mode 1 (wr8 config))
    (ldn-net-put s (+ ldn-i-security-mode 1) 1 (wr8 (+ config 1)))
    (ldn-net-put s ldn-i-node-count-max 1 (wr8 (+ n #x12)))
    (ldn-net-put s ldn-i-node-count 1 1)
    (dotimes (i ldn-nodes) (ldn-net-put s (+ ldn-i-nodes (* i ldn-node) ldn-n-id) 1 i))
    ;; node 0: the address in host order (the last octet first), the MAC, connected, the name, the version
    (dotimes (i 4) (ldn-net-put s (+ ldn-i-nodes i) 1 (ldn-ip-octet s (- 3 i))))
    (dotimes (i 6) (ldn-net-put s (+ ldn-i-nodes 4 i) 1 (aref *ldn-net* (+ base ldn-i-bssid i))))
    (ldn-net-put s (+ ldn-i-nodes ldn-n-connected) 1 1)
    (dotimes (i (- ldn-user-name 1)) (ldn-net-put s (+ ldn-i-nodes ldn-n-name i) 1 (wr8 (+ config user i))))
    (ldn-net-put s (+ ldn-i-nodes ldn-n-version) 1 (wr8 (+ n #x14)))
    (ldn-net-put s (+ ldn-i-nodes ldn-n-version 1) 1 (wr8 (+ n #x15)))
    ;; the advertise data set before, and node 0's connection to read
    (dotimes (i ldn-advertise-max)
      (setf (aref *ldn-net* (+ base ldn-i-advertise i)) (aref *ldn-adv* (+ (* s ldn-advertise-max) i))))
    (ldn-net-put s ldn-i-advertise-size 2 (aref *ldn-adv-size* s))
    (dotimes (i ldn-nodes) (setf (aref *ldn-upd* (+ (* s ldn-nodes) i)) 0))
    (setf (aref *ldn-upd* (* s ldn-nodes)) ldn-upd-connect)
    (setf (aref *ldn-host* s) 1)
    (ldn-lan-host s))
  rc-ok)

(defun ldn-create-step (s config user network)
  (declare (type (unsigned-byte 32) s user network) (type (unsigned-byte 64) config))
  (if (/= (aref *ldn-state* s) ldn-ap-opened)
      rc-ldn-invalid-state
      (progn (ldn-create s config user network) (ldn-set-state s ldn-ap-created) rc-ok)))

(defun ldn-unhost (s)
  "slot S's network down: its stations' streams closed"
  (declare (type (unsigned-byte 32) s))
  (setf (aref *ldn-host* s) 0)
  (ldn-lan-unhost s)
  nil)

(defun ldn-park-word (s kind)
  "the word a request of slot S waits on: KIND 0 a Connect, 1 a Scan"
  (declare (type (unsigned-byte 32) s kind))
  (logior (ash ldn-park-tag 56) (ash kind 8) s))

(defun ldn-filter-p (s i filter)
  "T when network I that the scan of slot S kept passes the ScanFilter at guest address FILTER (its flags at
   0x5C: 1 the local id, 2 the session, 4 the network type, 0x10 the SSID, 0x20 the scene)"
  (declare (type (unsigned-byte 32) s i) (type (unsigned-byte 64) filter))
  (let ((flag (wr32 (+ filter #x5C))) (at (* (+ (* s ldn-scan-most) i) ldn-info)) (ok t))
    (declare (type (unsigned-byte 32) flag at))
    (when (logbitp 0 flag)
      (dotimes (b 8) (unless (= (wr8 (+ filter b)) (aref *ldn-scan* (+ at b))) (setq ok nil))))
    (when (logbitp 1 flag)
      (dotimes (b 16) (unless (= (wr8 (+ filter #x10 b)) (aref *ldn-scan* (+ at ldn-i-session b))) (setq ok nil))))
    (when (and (logbitp 2 flag) (/= (wr32 (+ filter #x20)) (aref *ldn-scan* (+ at ldn-i-network-type))))
      (setq ok nil))
    (when (logbitp 4 flag)
      (let ((len (wr8 (+ filter #x2A))))
        (declare (type (unsigned-byte 32) len))
        (if (or (/= len (aref *ldn-scan* (+ at ldn-i-ssid-length))) (> len 33))
            (setq ok nil)
            (dotimes (b len) (unless (= (wr8 (+ filter #x2B b)) (aref *ldn-scan* (+ at ldn-i-ssid b))) (setq ok nil))))))
    (when (and (logbitp 5 flag)
               (or (/= (wr8 (+ filter ldn-i-scene)) (aref *ldn-scan* (+ at ldn-i-scene)))
                   (/= (wr8 (+ filter ldn-i-scene 1)) (aref *ldn-scan* (+ at ldn-i-scene 1)))))
      (setq ok nil))
    ok))

(defun ldn-scan-cmd (s filter networks networks-size)
  "a Scan of slot S into NETWORKS -> the result, the count in *LDN-FOUND*. On the LAN the request waits a
   second for the answers, and gives the kept networks that FILTER takes and whose node 0 has a name"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) filter networks networks-size))
  (setq *ldn-found* 0)
  (cond ((or (= networks 0) (< networks-size ldn-info)) rc-ldn-invalid-argument)
        ((= (aref *ldn-state* s) ldn-none) rc-ldn-invalid-state)
        ((= (aref *ldn-lan* s) 0) rc-ok)               ; no LAN: nothing found
        ((= (aref *ldn-scanning* s) 0)
         (setf (aref *ldn-scanning* s) 1 (aref *ldn-nscan* s) 0)
         (setf (aref *ldn-pay* 0) 0)
         (let ((n (ldn-frame ldn-f-scan 0)) (u (aref *ldn-uu* s)))
           (declare (type (unsigned-byte 32) n u))
           (if (= (aref *ldn-sweep* s) 1)
               (dotimes (m ldn-loop-most)
                 (unless (= (+ #x7F000001 m) (aref *ldn-a4* s))
                   (net-addr-v4 (+ #x7F000001 m) ldn-port)
                   (ldn-send u n 1)))
               (progn (net-addr-v4 (logior (aref *ldn-a4* s) (logxor (aref *ldn-mask* s) #xFFFFFFFF)) ldn-port)
                      (ldn-send u n 1))))
         (request-park (ldn-park-word s 1) ldn-scan-us)
         rc-ok)
        (t
          ;; the request again, its second over
          (let ((most (min (floor networks-size ldn-info) ldn-scan-most)) (n 0))
            (declare (type (unsigned-byte 32) most n))
            (setf (aref *ldn-scanning* s) 0)
            (dotimes (i (aref *ldn-nscan* s))
              (when (and (< n most) (ldn-filter-p s i filter)
                         (/= (aref *ldn-scan* (+ (* (+ (* s ldn-scan-most) i) ldn-info) ldn-i-nodes ldn-n-name)) 0))
                (dotimes (b ldn-info)
                  (ww8 (+ networks (* n ldn-info) b) (aref *ldn-scan* (+ (* (+ (* s ldn-scan-most) i) ldn-info) b))))
                (setq n (+ n 1))))
            (setq *ldn-found* n)
            (ipc-say 2 "ldn: the scan found " (udec n) " network" (if (= n 1) "" "s"))
            rc-ok))))

(defun ldn-connect-cmd (s data info)
  "a Connect of station slot S to the network at guest address INFO, as the user and version of the
   ConnectNetworkData at DATA. On the LAN the request waits for the host's answer"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) data info))
  (cond
    ((= (aref *ldn-connecting* s) 1)
     ;; the request again: the host synced, refused, or the time ran out
     (cond ((= (aref *ldn-connected* s) 1)
            (setf (aref *ldn-connecting* s) 0)
            (when (= (aref *ldn-state* s) ldn-station-opened) (ldn-set-state s ldn-station-connected))
            rc-ok)
           ((/= (aref *ldn-role* s) ldn-role-station)
            (setf (aref *ldn-connecting* s) 0)
            (ipc-say 1 "ldn: the host closed the connection: ConnectFailure")
            rc-ldn-connect-failure)
           ((request-late-p)
            (setf (aref *ldn-connecting* s) 0)
            (ldn-lan-disconnect s)
            (ipc-say 1 "ldn: the host did not answer in 4 seconds: ConnectionTimeout")
            rc-ldn-connection-timeout)
           (t (request-park (ldn-park-word s 0) ldn-connect-us) rc-ok)))
    ((/= (aref *ldn-state* s) ldn-station-opened) rc-ldn-invalid-state)
    ((= (wr8 (+ info ldn-i-node-count)) 0) rc-ldn-invalid-node-count)
    ((= (aref *ldn-lan* s) 0)
     (when (= *ldn-said-connect* 0)
       (setq *ldn-said-connect* 1)
       (ipc-say 1 "ldn: the program joins a network, and the kit has no other console: ConnectFailure"))
     rc-ldn-connect-failure)
    (t
      (let ((e (ldn-lan-connect s info (+ data ldn-c-user) (wr32 (+ data #x74)))))
        (declare (type (unsigned-byte 32) e))
        (if (/= e 0)
            (progn (ipc-say 1 "ldn: no connection to the host (errno " (udec e) "): ConnectFailure")
                   rc-ldn-connect-failure)
            (progn (setf (aref *ldn-connecting* s) 1)
                   (ipc-say 1 "ldn: connecting to the host at " (udec (wr8 (+ info ldn-i-nodes 3))) "."
                            (udec (wr8 (+ info ldn-i-nodes 2))) "." (udec (wr8 (+ info ldn-i-nodes 1))) "."
                            (udec (wr8 (+ info ldn-i-nodes))))
                   (request-park (ldn-park-word s 0) ldn-connect-us)
                   rc-ok))))))

(defun ldn-tick (changed)
  "the services' tick: when the state says that a socket changed (CHANGED), each transport takes what came. A
   network that changed signals its object's event; a station whose host went away is StationOpened again;
   a Connect that waits comes again when the host answered"
  (when changed
    (dotimes (s ldn-max)
      (when (and (= (aref *ldn-used* s) 1) (= (aref *ldn-lan* s) 1))
        (let ((bits (ldn-lan-poll s)))
          (declare (type (unsigned-byte 32) bits))
          (cond ((and (logbitp 2 bits) (= (aref *ldn-state* s) ldn-station-connected))
                 (ipc-say 1 "ldn: the host went away")
                 (setf (aref *ldn-reason* s) ldn-reason-destroyed)
                 (ldn-set-state s ldn-station-opened))
                ((logbitp 0 bits) (event-signal (aref *ldn-ev* s))))
          (when (and (= (aref *ldn-connecting* s) 1)
                     (or (= (aref *ldn-connected* s) 1) (/= (aref *ldn-role* s) ldn-role-station)))
            (do-parked-requests (slot w)
              (when (= w (ldn-park-word s 0)) (request-resume slot))))))))
  nil)

(defipc-command "nn::ldn::detail::IUserServiceCreator" 0 "CreateUserLocalCommunicationService"
  :out-objects ((service "nn::ldn::detail::IUserLocalCommunicationService"))
  (let ((s (dotimes (i ldn-max ldn-max) (when (= (aref *ldn-used* i) 0) (return i)))))
    (declare (type (unsigned-byte 32) s))
    (if (= s ldn-max)
        (progn (ipc-say 1 "ldn: all " (udec ldn-max) " ldn:u objects are in use") rc-out-of-handles)
        (let ((e (event-new 0)))
          (declare (type (unsigned-byte 32) e))
          (if (= e event-max)
              rc-out-of-handles
              (let ((o (obj-new (iface-of "nn::ldn::detail::IUserLocalCommunicationService") (aref *obj-name* self))))
                (declare (type (unsigned-byte 32) o))
                (if (= o obj-max)
                    (progn (event-unref e) rc-out-of-handles)
                    (progn (setf (aref *obj-data* o) s (aref *ldn-used* s) 1 (aref *ldn-state* s) ldn-none
                                 (aref *ldn-host* s) 0 (aref *ldn-ev* s) e (aref *ldn-reason* s) 0
                                 (aref *ldn-adv-size* s) 0 (aref *ldn-connecting* s) 0
                                 (aref *ldn-accept-policy* s) 0 (aref *ldn-filter-count* s) 0
                                 (aref *ldn-ctrl-restrict* s) 0 (aref *ldn-protocol* s) 0)
                           (dotimes (i ldn-advertise-max) (setf (aref *ldn-adv* (+ (* s ldn-advertise-max) i)) 0))
                           (setq service (+ o 1))
                           rc-ok))))))))

(defipc-command "nn::ldn::detail::IUserServiceCreator" 1 "CreateClientProcessMonitor"
  :out-objects ((monitor "nn::ldn::detail::IClientProcessMonitor"))
  (let ((o (obj-new (iface-of "nn::ldn::detail::IClientProcessMonitor") (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max) rc-out-of-handles (progn (setq monitor (+ o 1)) rc-ok))))

;; UNVERIFIED: Atmosphere ldn_mitm extension probe; refuse cleanly when ldn_mitm is absent
(defipc-command "nn::ldn::detail::IUserServiceCreator" 65000 "AtmosphereCreateUserLocalCommunicationService"
  #x0001A60B)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 0 "GetState"
  :outs ((state "nn::ldn::State"))
  (setq state (aref *ldn-state* (aref *obj-data* self))) rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 1 "GetNetworkInfo"
  :buffers ((info #x1A (bytes #x480)))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (cond ((not (ldn-current-p s)) rc-ldn-invalid-state)
          ((or (= info 0) (< info-size ldn-info)) rc-ldn-invalid-argument)
          (t (dotimes (i ldn-info) (ww8 (+ info i) (ldn-net-get s i))) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 2 "GetIpv4Address"
  :outs ((address "nn::ldn::Ipv4Address") (subnet-mask "nn::ldn::Ipv4Address"))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *ldn-state* s) ldn-none)
        rc-ldn-no-ip-address
        (progn (setq address (aref *ldn-a4* s) subnet-mask (aref *ldn-mask* s)) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 3 "GetDisconnectReason"
  :outs ((reason "nn::ldn::DisconnectReason"))
  (setq reason (sext 16 (aref *ldn-reason* (aref *obj-data* self)))) rc-ok)

;; the network's security parameter (its 16 bytes, zeros here) and its session id
(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 4 "GetSecurityParameter"
  :outs ((parameter "nn::ldn::SecurityParameter"))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (not (ldn-current-p s))
        rc-ldn-invalid-state
        (progn (dotimes (i 16)
                 (out-put (+ parameter i) 1 (ldn-net-get s (+ ldn-i-security i)))
                 (out-put (+ parameter 16 i) 1 (ldn-net-get s (+ ldn-i-session i))))
               rc-ok))))

;; the IntentId as the network carries it, its channel, its room and node 0's version
(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 5 "GetNetworkConfig"
  :outs ((config "nn::ldn::NetworkConfig"))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (not (ldn-current-p s))
        rc-ldn-invalid-state
        (progn (dotimes (i 16) (out-put (+ config i) 1 (ldn-net-get s i)))
               (out-put (+ config #x10) 1 (ldn-net-get s ldn-i-channel))
               (out-put (+ config #x11) 1 (ldn-net-get s (+ ldn-i-channel 1)))
               (out-put (+ config #x12) 1 (ldn-net-get s ldn-i-node-count-max))
               (out-put (+ config #x14) 1 (ldn-net-get s (+ ldn-i-nodes #x2E)))
               (out-put (+ config #x15) 1 (ldn-net-get s (+ ldn-i-nodes #x2F)))
               rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 100 "AttachStateChangeEvent"
  :out-handles ((event copy))
  (progn (setq event (event-new-handle (aref *ldn-ev* (aref *obj-data* self))))
         (if (= event 0) rc-out-of-handles rc-ok)))

;; the network and each node's changes since the last read (1 connected, 2 disconnected), which the read clears
(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 101 "GetNetworkInfoLatestUpdate"
  :buffers ((info #x1A (bytes #x480)) (updates #xA (bytes 8)))
  (let ((s (aref *obj-data* self)) (count (ash updates-size -3)))
    (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) count))
    (cond ((or (= updates 0) (= count 0)) rc-ldn-invalid-argument)
          ((> count ldn-nodes) rc-ldn-invalid-buffer-count)
          ((or (= info 0) (< info-size ldn-info)) rc-ldn-invalid-argument)
          ((not (ldn-current-p s)) rc-ldn-invalid-state)
          (t (dotimes (i ldn-info) (ww8 (+ info i) (ldn-net-get s i)))
             (dotimes (i count)
               (ww64 (+ updates (* 8 i)) (aref *ldn-upd* (+ (* s ldn-nodes) i))))
             (dotimes (i ldn-nodes) (setf (aref *ldn-upd* (+ (* s ldn-nodes) i)) 0))
             rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 102 "Scan"
  :args ((channel "nn::ldn::WifiChannel") (filter "nn::ldn::ScanFilter"))
  :buffers ((networks #x22 (bytes #x480)))
  :outs ((count i16))
  (let ((rc (ldn-scan-cmd (aref *obj-data* self) filter networks networks-size))) (setq count *ldn-found*) rc))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 103 "ScanPrivate"
  :args ((channel "nn::ldn::WifiChannel") (filter "nn::ldn::ScanFilter"))
  :buffers ((networks #x22 (bytes #x480)))
  :outs ((count i16))
  (let ((rc (ldn-scan-cmd (aref *obj-data* self) filter networks networks-size))) (setq count *ldn-found*) rc))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 104 "SetWirelessControllerRestriction"
  :args ((restriction u32))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *ldn-state* s) ldn-none)
        rc-ldn-invalid-state
        (progn (setf (aref *ldn-ctrl-restrict* s) restriction) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 106 "SetProtocol"
  :args ((protocol u32))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *ldn-state* s) ldn-none)
        rc-ldn-invalid-state
        (progn (setf (aref *ldn-protocol* s) protocol) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 200 "OpenAccessPoint"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (/= (aref *ldn-state* s) ldn-initialized)
        rc-ldn-invalid-state
        (progn (setf (aref *ldn-reason* s) 0) (ldn-set-state s ldn-ap-opened) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 201 "CloseAccessPoint"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (and (/= (aref *ldn-state* s) ldn-ap-opened) (/= (aref *ldn-state* s) ldn-ap-created))
        rc-ldn-invalid-state
        (progn (ldn-unhost s) (ldn-set-state s ldn-initialized) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 202 "CreateNetwork"
  :args ((config "nn::ldn::CreateNetworkConfig"))
  (ldn-create-step (aref *obj-data* self) config ldn-c-user ldn-c-network))

;; the private form carries the same pieces further in, and addresses that the kit has no use for
(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 203 "CreateNetworkPrivate"
  :args ((config "nn::ldn::CreateNetworkConfigPrivate"))
  :buffers ((addresses #x9 (bytes #xC)))
  (ldn-create-step (aref *obj-data* self) config ldn-p-user ldn-p-network))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 204 "DestroyNetwork"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (/= (aref *ldn-state* s) ldn-ap-created)
        rc-ldn-invalid-state
        (progn (ldn-unhost s) (ldn-set-state s ldn-ap-opened) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 206 "SetAdvertiseData"
  :buffers ((data #x21))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (cond ((> data-size ldn-advertise-max) rc-ldn-advertise-too-large)
          ((= (aref *ldn-state* s) ldn-none) rc-ldn-invalid-state)
          (t (let ((sz (if (= data 0) 0 (ldb (byte 32 0) data-size))))
               (declare (type (unsigned-byte 32) sz))
               (dotimes (i ldn-advertise-max)
                 (setf (aref *ldn-adv* (+ (* s ldn-advertise-max) i))
                       (if (< i sz) (wr8 (+ data i)) 0)))
               (setf (aref *ldn-adv-size* s) sz)
               (when (= (aref *ldn-host* s) 1)
                 (dotimes (i ldn-advertise-max)
                   (ldn-net-put s (+ ldn-i-advertise i) 1 (aref *ldn-adv* (+ (* s ldn-advertise-max) i))))
                 (ldn-net-put s ldn-i-advertise-size 2 sz)
                 (ldn-lan-sync s))
               rc-ok)))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 207 "SetStationAcceptPolicy"
  :args ((policy u8))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (cond ((and (/= (aref *ldn-state* s) ldn-ap-opened) (/= (aref *ldn-state* s) ldn-ap-created))
           rc-ldn-invalid-state)
          ((> policy 2) rc-ldn-invalid-argument)
          (t (setf (aref *ldn-accept-policy* s) policy) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 208 "AddAcceptFilterEntry"
  :args ((mac "nn::ldn::MacAddress"))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (and (/= (aref *ldn-state* s) ldn-ap-opened) (/= (aref *ldn-state* s) ldn-ap-created))
        rc-ldn-invalid-state
        (progn
          (when (< (aref *ldn-filter-count* s) 8)
            (setf (aref *ldn-filter-count* s) (+ (aref *ldn-filter-count* s) 1)))
          rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 300 "OpenStation"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (/= (aref *ldn-state* s) ldn-initialized)
        rc-ldn-invalid-state
        (progn (setf (aref *ldn-reason* s) 0) (ldn-set-state s ldn-station-opened) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 301 "CloseStation"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (and (/= (aref *ldn-state* s) ldn-station-opened) (/= (aref *ldn-state* s) ldn-station-connected))
        rc-ldn-invalid-state
        (progn (ldn-lan-disconnect s) (ldn-set-state s ldn-initialized) rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 302 "Connect"
  :args ((data "nn::ldn::ConnectNetworkData"))
  :buffers ((info #x19 (bytes #x480)))
  (if (and (= (aref *ldn-connecting* (aref *obj-data* self)) 0) (or (= info 0) (< info-size ldn-info)))
      rc-ldn-invalid-argument
      (ldn-connect-cmd (aref *obj-data* self) data info)))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 304 "Disconnect"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (/= (aref *ldn-state* s) ldn-station-connected)
        rc-ldn-invalid-state
        (progn (ldn-lan-disconnect s)
               (setf (aref *ldn-reason* s) ldn-reason-by-user)
               (ldn-set-state s ldn-station-opened)
               rc-ok))))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 400 "Initialize"
  :args ((pid pid))
  (ldn-init (aref *obj-data* self)))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 401 "Finalize"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (ldn-teardown s)
    rc-ok))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 402 "InitializeWithVersion"
  :args ((version i32) (pid pid))
  (ldn-init (aref *obj-data* self)))

(defipc-command "nn::ldn::detail::IClientProcessMonitor" 0 "RegisterClient"
  :args ((pid pid))
  (setq *ldn-proc-pid* pid)
  rc-ok)

;;; ---- promoted ldn family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 16) *sh-ldn-chan* *sh-ldn-txpwr*)
  (type (unsigned-byte 32) *sh-ldn-opmode* *sh-ldn-proto* *sh-ldn-state* *ldn-sys-state-ev*)
  (type (unsigned-byte 8) *ldnm-init*)
)

(defparameter *ldnm-init* 0)
(defparameter *sh-ldn-chan* 6)
(defparameter *sh-ldn-opmode* 0)
(defparameter *sh-ldn-proto* 0)
(defparameter *sh-ldn-state* 0)
(defparameter *sh-ldn-txpwr* 0)
(defparameter *ldn-sys-state-ev* event-max)

(defun ldn-extra-reset ()
  "reset ldn batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *ldnm-init* 0 *sh-ldn-chan* 6 *sh-ldn-opmode* 0 *sh-ldn-proto* 0 *sh-ldn-state* 0 *sh-ldn-txpwr* 0
        *ldn-sys-state-ev* event-max)
  nil)

(defipc-interface "nn::ldn::detail::ISystemLocalCommunicationService" :prefix "ldn-syssvc" :fallback "stub_ok")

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

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 0 "GetState_2"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-ldn-state*) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 1 "GetNetworkInfo_2"
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 2 "GetIpv4Address_2"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 3 "GetDisconnectReason_2"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 4 "GetSecurityParameter_2"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 5 "GetNetworkConfig_2"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 100 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *ldn-sys-state-ev* event-max) (setq *ldn-sys-state-ev* (event-new 0)))
  (if (= *ldn-sys-state-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *ldn-sys-state-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 101 "GetNetworkInfoAndHistory"
  :buffers ((buf0 #x1A) (buf1 #xA))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 102 "Scan"
  :args ((in-raw (bytes #x68 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x2 2)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 103 "ScanPrivate"
  :args ((in-raw (bytes #x68 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x2 2)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 104 "SetWirelessControllerPolicy"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 105 "SetWirelessAudioPolicy"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 106 "SetProtocol"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-ldn-proto* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 200 "OpenAccessPoint"
  (setq *sh-ldn-state* 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 201 "CloseAccessPoint"
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 202 "CreateNetwork"
  :args ((in-raw (bytes #x98 8)))
  (setq *sh-ldn-state* 3) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 203 "CreateNetworkPrivate"
  :args ((in-raw (bytes #xB8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 204 "DestroyNetwork"
  (setq *sh-ldn-state* 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 205 "Reject"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 206 "SetAdvertiseData"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 207 "SetStationAcceptPolicy"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 208 "AddAcceptFilterEntry"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 209 "ClearAcceptFilter"
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 300 "OpenStation"
  (setq *sh-ldn-state* 4) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 301 "CloseStation"
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 302 "Connect"
  :args ((in-raw (bytes #x7C 4)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 303 "ConnectPrivate"
  :args ((in-raw (bytes #xC0 8)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 304 "Disconnect"
  (setq *sh-ldn-state* 4) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 400 "Initialize_2"
  :args ((pid pid))
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 401 "Finalize_2"
  (setq *sh-ldn-state* 0) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 402 "SetOperationMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-ldn-opmode* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 403 "InitializeWithVersion"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 404 "InitializeWithPriority"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 500 "EnableActionFrame"
  :args ((in-raw (bytes #x80 8)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 501 "DisableActionFrame"
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 502 "SendActionFrame"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 503 "RecvActionFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 505 "SetHomeChannel"
  :args ((in-raw (bytes #x2 2)))
  (setq *sh-ldn-chan* (wr16 in-raw)) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 600 "SetTxPower"
  :args ((in-raw (bytes #x2 2)))
  (setq *sh-ldn-txpwr* (wr16 in-raw)) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 601 "ResetTxPower"
  (setq *sh-ldn-txpwr* 0) rc-ok)

(defipc-command "nn::ldn::detail::ISystemServiceCreator" 0 "CreateSystemLocalCommunicationService"
  :out-objects ((out-obj0 "nn::ldn::detail::ISystemLocalCommunicationService"))
  (sysmisc-give out-obj0 "nn::ldn::detail::ISystemLocalCommunicationService"))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 105 "SetWirelessAudioPolicy"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 205 "Reject"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 209 "ClearAcceptFilter"
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 303 "ConnectPrivate"
  :args ((in-raw (bytes #xC0 8)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 403 "SetOperationMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 500 "EnableActionFrame"
  :args ((in-raw (bytes #x80 8)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 501 "DisableActionFrame"
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 502 "SendActionFrame"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 503 "RecvActionFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 505 "SetHomeChannel"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 600 "SetTxPower"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 601 "ResetTxPower"
  rc-ok)
