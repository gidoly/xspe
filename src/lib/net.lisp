;;;; net.lisp - the network state: the sockets of a machine, on a backend that knows no machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each machine's socket layer (Horizon's bsd, the 3DS's soc:U, the PS3's
;;;; sys_net, the Vita's SceNet, and later the modem link of the NES) keeps
;;;; its own descriptors, sockaddrs, option numbers and error numbers, and
;;;; calls this state for what the sockets do. The state knows no machine and
;;;; no host. Below it is a backend: `loop', the loopback stack in Lisp
;;;; (loopnet.lisp), `off', which refuses each socket, or the host's sockets
;;;; (nethost.lisp) on `lan' and `host', in a build with net-host.
;;;;
;;;; Numbers are Linux's, as ScarletNX's stack has them (src/common/network/abi/
;;;; of ScarletNX, GPL-3.0-or-later, [SCARLETNX]): the domains (2 inet, 10
;;;; inet6), the socket types (1 stream, 2 dgram, 3 raw), the levels and
;;;; names of the options, the poll bits (IN 1, PRI 2, OUT 4, ERR 8, HUP #x10,
;;;; NVAL #x20) and the error numbers. Each machine maps its guest's numbers
;;;; onto these.
;;;;
;;;; Each call answers a count or a socket id (0 to +NET-SOCKETS+ - 1), or
;;;; +NET-FAIL+ with *NET-ERROR* set. An address goes in and out through the
;;;; call's address, *NET-FAMILY* to *NET-SCOPE*: a caller sets it with
;;;; NET-ADDR-V4 or NET-ADDR-V6 before a bind, a connect or a send to an
;;;; address, and reads it after an accept, a recv or a name. IPv4 addresses
;;;; are in the host's order (127.0.0.1 is #x7F000001), IPv6 addresses are
;;;; two u64 (::1 is 0 and 1).
;;;;
;;;; No backend blocks. A call that would block answers EAGAIN, and the
;;;; machine waits with its own mechanism until *NET-CHANGES* moves or its
;;;; timeout ends: it counts each change that a waiting call can wait for.
;;;;
;;;; The number of sockets is a constant of the build (the machine's
;;;; :net-sockets, cmake/switch.cmake, 32 when the machine names none). The
;;;; loop backend takes a socket's ring from the staging area at its first
;;;; open after a reset.

(in-package :lib)

(defconstant +net-sockets+ (build-value :net-sockets 32))
(defconstant +net-fail+ #xFFFFFFFF)

;; the run's mode (`--net', src/run): which backend a new socket is on
(defconstant +net-mode-off+ 0)
(defconstant +net-mode-loop+ 1)
(defconstant +net-mode-lan+ 2)    ; the host's network, to its loopback and its LAN alone (a build with net-host)
(defconstant +net-mode-host+ 3)   ; the host's network (a build with net-host)
;; a socket's backend
(defconstant +net-off+ 0)
(defconstant +net-loop+ 1)
(defconstant +net-host+ 2)        ; the host's sockets (nethost.lisp), on `lan' and `host' in a build with net-host
(defconstant +net-eventfd+ 3)     ; in-memory eventfd counter (works in every --net mode)
(defconstant +net-efd-max+ #xFFFFFFFFFFFFFFFE)

(defconstant +net-inet+ 2)
(defconstant +net-inet6+ 10)
(defconstant +net-stream+ 1)
(defconstant +net-dgram+ 2)
(defconstant +net-raw+ 3)

;; the option levels and the MSG flags the state reads
(defconstant +net-sol-socket+ 1)
(defconstant +net-sol-ip+ 0)
(defconstant +net-sol-tcp+ 6)
(defconstant +net-sol-ipv6+ 41)
(defconstant +net-msg-peek+ 2)

;; the poll bits
(defconstant +net-pollin+ 1)
(defconstant +net-pollpri+ 2)
(defconstant +net-pollout+ 4)
(defconstant +net-pollerr+ 8)
(defconstant +net-pollhup+ #x10)
(defconstant +net-pollnval+ #x20)

;; Linux's error numbers ([LINUXERRNO]), the ones the state and loopnet give
(defconstant +e-intr+ 4)
(defconstant +e-badf+ 9)
(defconstant +e-again+ 11)
(defconstant +e-nomem+ 12)
(defconstant +e-inval+ 22)
(defconstant +e-mfile+ 24)
(defconstant +e-pipe+ 32)
(defconstant +e-dom+ 33)
(defconstant +e-notsock+ 88)
(defconstant +e-destaddrreq+ 89)
(defconstant +e-msgsize+ 90)
(defconstant +e-noprotoopt+ 92)
(defconstant +e-protonosupport+ 93)
(defconstant +e-socktnosupport+ 94)
(defconstant +e-opnotsupp+ 95)
(defconstant +e-afnosupport+ 97)
(defconstant +e-addrinuse+ 98)
(defconstant +e-addrnotavail+ 99)
(defconstant +e-netdown+ 100)
(defconstant +e-netunreach+ 101)
(defconstant +e-connreset+ 104)
(defconstant +e-nobufs+ 105)
(defconstant +e-isconn+ 106)
(defconstant +e-notconn+ 107)
(defconstant +e-connrefused+ 111)
(defconstant +e-hostunreach+ 113)
(defconstant +e-already+ 114)
(defconstant +e-inprogress+ 115)

;; a socket's state
(defconstant +net-st-open+ 0)
(defconstant +net-st-bound+ 1)
(defconstant +net-st-listening+ 2)
(defconstant +net-st-connected+ 3)

;;; ---- the options -------------------------------------------------------------------------------
;;; Each option the state knows, with its kind (ScarletNX's abi/sockopt.inc, [SCARLETNX]):
;;;   int, addr4      a u32, kept for each socket (and given to a host backend when there is one)
;;;   linger          on and seconds, kept
;;;   mreq, mreq6     a membership: taken, nothing kept (a get is ENOPROTOOPT, as Linux gives)
;;;   rcvtimeo, sndtimeo  microseconds (u64), kept: the machine waits, never a backend
;;;   type, protocol, domain, acceptconn  read only, from the state
;;;   error           the pending error, read and cleared
;;;   noop            taken and ignored (SO_NOSIGPIPE: the state never raises SIGPIPE)

(defconstant +net-opt-unknown+ 0)
(defconstant +net-opt-int+ 1)
(defconstant +net-opt-linger+ 2)
(defconstant +net-opt-addr4+ 3)
(defconstant +net-opt-mreq+ 4)
(defconstant +net-opt-mreq6+ 5)
(defconstant +net-opt-rcvtimeo+ 6)
(defconstant +net-opt-sndtimeo+ 7)
(defconstant +net-opt-type+ 8)
(defconstant +net-opt-protocol+ 9)
(defconstant +net-opt-domain+ 10)
(defconstant +net-opt-acceptconn+ 11)
(defconstant +net-opt-error+ 12)
(defconstant +net-opt-noop+ 13)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (level name kind initial): the initial value of a kept u32 is Linux's ([LINUXSOCK]), except SO_SNDBUF
  ;; and SO_RCVBUF, which are the loop backend's ring
  (defparameter *net-options*
    '((1 1 :int 0) (1 2 :int 0) (1 3 :type 0) (1 4 :error 0) (1 5 :int 0) (1 6 :int 0) (1 7 :int #x10000)
      (1 8 :int #x10000) (1 9 :int 0) (1 10 :int 0) (1 13 :linger 0) (1 15 :int 0) (1 18 :int 1) (1 19 :int 1)
      (1 20 :rcvtimeo 0) (1 21 :sndtimeo 0) (1 30 :acceptconn 0) (1 38 :protocol 0) (1 39 :domain 0)
      (1 #x7F00 :noop 0)
      (0 1 :int 0) (0 2 :int 64) (0 3 :int 0) (0 32 :addr4 0) (0 33 :int 1) (0 34 :int 1) (0 35 :mreq 0)
      (0 36 :mreq 0)
      (41 16 :int 64) (41 17 :int 0) (41 18 :int 1) (41 19 :int 1) (41 20 :mreq6 0) (41 21 :mreq6 0)
      (41 26 :int 0)
      (6 1 :int 0) (6 2 :int 536) (6 4 :int 7200) (6 5 :int 75) (6 6 :int 9)))
  (defun net-kind-code (k)
    (ecase k (:int 1) (:linger 2) (:addr4 3) (:mreq 4) (:mreq6 5) (:rcvtimeo 6) (:sndtimeo 7) (:type 8)
      (:protocol 9) (:domain 10) (:acceptconn 11) (:error 12) (:noop 13)))
  (defun net-kept-options ()
    "the options whose u32 each socket keeps, in slot order"
    (remove-if-not (lambda (o) (member (third o) '(:int :addr4))) *net-options*)))

(defconstant +net-opt-slots+ (length (net-kept-options)))

(defmacro define-net-option-table ()
  `(progn
     (defun net-opt-kind (level name)
       "the kind of option NAME at LEVEL (Linux's numbers), +NET-OPT-UNKNOWN+ for one the state does not know"
       (declare (type u32 level name))
       (cond ,@(mapcar (lambda (o) `((and (= level ,(first o)) (= name ,(second o))) ,(net-kind-code (third o))))
                       *net-options*)
             (t +net-opt-unknown+)))
     (defun net-opt-slot (level name)
       "the slot of a kept u32 option"
       (declare (type u32 level name))
       (cond ,@(let ((i -1))
                 (mapcar (lambda (o) (incf i) `((and (= level ,(first o)) (= name ,(second o))) ,i))
                         (net-kept-options)))
             (t 0)))
     (defun net-opt-defaults (id)
       "socket ID's kept options at their initial values"
       (declare (type u32 id))
       (let ((at (* id +net-opt-slots+)))
         (declare (type u32 at))
         ,@(let ((i -1))
             (mapcar (lambda (o) (incf i) `(setf (aref *net-opt* (+ at ,i)) ,(fourth o))) (net-kept-options))))
       nil)))

;;; ---- the sockets -------------------------------------------------------------------------------

;; each socket's: used; backend and its handle; domain, type, protocol; state; non-blocking; the pending
;; error; reading and sending shut; linger on and its seconds; on the host backend (nethost.lisp), the events
;; the last tick saw and a connect under way
(defmacro define-net-table (type &rest names)
  `(progn (declaim (type (simple-array ,type (,+net-sockets+)) ,@names))
          ,@(mapcar (lambda (n) `(defparameter ,n (make-array ,+net-sockets+ :element-type ',type :initial-element 0)))
                    names)))
(define-net-table u32 *net-used* *net-backend* *net-handle* *net-domain* *net-type* *net-proto* *net-state*
  *net-nonblock* *net-err* *net-shut-rd* *net-shut-wr* *net-linger-on* *net-linger-secs* *net-seen* *net-connecting*
  *net-efd-sem*)
(define-net-table u64 *net-rcvtimeo* *net-sndtimeo* *net-efd-count*)
(defmacro define-net-array (size &rest names)
  ;; SIZE names a constant
  (let ((n (symbol-value size)))
   `(progn (declaim (type (simple-array u32 (,n)) ,@names))
          ,@(mapcar (lambda (x) `(defparameter ,x (make-array ,n :element-type 'u32 :initial-element 0))) names))))
(defconstant +net-opt-cells+ (* +net-sockets+ +net-opt-slots+))
;; each socket's kept options, +NET-OPT-SLOTS+ of them from ID * +NET-OPT-SLOTS+
(define-net-array +net-opt-cells+ *net-opt*)

(declaim (type u32 *net-mode* *net-error* *net-changes* *net-said* *net-opt-value*))
(defparameter *net-mode* +net-mode-loop+)  ; the run's (src/run, `--net'); loop unless the run says
(defparameter *net-error* 0)
(defparameter *net-changes* 0)
(defparameter *net-said* 0)                ; the bits of what was said once
(defparameter *net-opt-value* 0)           ; a get's u32
(declaim (type u64 *net-opt-usec*))
(defparameter *net-opt-usec* 0)            ; a timeout's microseconds, of NET-TIMEVAL and a get
;; the address that a bind of an IPv4 socket to 0.0.0.0 takes instead, 0 for none: a machine's local play that
;; gives the console an address of its own sets it (Horizon's ldn on --net lan and host, ScarletNX's
;; bsd_set_bind_address), so that two consoles on one host keep their ports apart. A reset clears it
(declaim (type u32 *net-bind-a4*))
(defparameter *net-bind-a4* 0)

;; the call's address. *NET-SUB* is a sub-port under the port (0: none): a system whose sockets have one (the
;; Vita's P2P sockets, their virtual port) sets it after NET-ADDR-V4 or -V6. A socket's bind key is its port
;; and its sub-port together, and a datagram carries its sender's sub-port. The other systems keep 0
(declaim (type u32 *net-family* *net-port* *net-sub* *net-a4* *net-flow* *net-scope*))
(declaim (type u64 *net-a6-hi* *net-a6-lo*))
(defparameter *net-family* 0)
(defparameter *net-port* 0)
(defparameter *net-sub* 0)
(defparameter *net-a4* 0)
(defparameter *net-a6-hi* 0)
(defparameter *net-a6-lo* 0)
(defparameter *net-flow* 0)
(defparameter *net-scope* 0)

(define-net-option-table)

(defun net-fail (e)
  (declare (type u32 e))
  (setq *net-error* e)
  +net-fail+)

(defun net-changed () (setq *net-changes* (wrap 32 (+ *net-changes* 1))) nil)

(defun net-say-once (bit)
  "T the first time BIT is asked for after a reset"
  (declare (type u32 bit))
  (if (logbitp bit *net-said*) nil (progn (setq *net-said* (logior *net-said* (ash 1 bit))) t)))

(defun net-socket-p (id)
  "T when ID is an open socket"
  (declare (type u32 id))
  (and (< id +net-sockets+) (= (aref *net-used* id) 1)))

(defun net-domain (id) (declare (type u32 id)) (aref *net-domain* id))
(defun net-type (id) (declare (type u32 id)) (aref *net-type* id))
(defun net-proto (id) (declare (type u32 id)) (aref *net-proto* id))
(defun net-nonblock (id) (declare (type u32 id)) (aref *net-nonblock* id))
(defun net-set-nonblock (id on)
  (declare (type u32 id on))
  (setf (aref *net-nonblock* id) (if (= on 0) 0 1))
  0)
(defun net-rcvtimeo (id) (declare (type u32 id)) (aref *net-rcvtimeo* id))
(defun net-sndtimeo (id) (declare (type u32 id)) (aref *net-sndtimeo* id))

;;; ---- addresses ---------------------------------------------------------------------------------

(defun net-addr-none ()
  (setq *net-family* 0 *net-port* 0 *net-sub* 0 *net-a4* 0 *net-a6-hi* 0 *net-a6-lo* 0 *net-flow* 0 *net-scope* 0)
  nil)

(defun net-addr-v4 (a4 port)
  "the call's address: A4:PORT"
  (declare (type u32 a4 port))
  (net-addr-none)
  (setq *net-family* +net-inet+ *net-a4* a4 *net-port* port)
  nil)

(defun net-addr-v6 (hi lo port flow scope)
  "the call's address: [HI LO]:PORT, with its flow and scope"
  (declare (type u64 hi lo) (type u32 port flow scope))
  (net-addr-none)
  (setq *net-family* +net-inet6+ *net-a6-hi* hi *net-a6-lo* lo *net-port* port *net-flow* flow *net-scope* scope)
  nil)

(defun net-v4-mapped-p ()
  "T when the call's address is an IPv6 address that holds an IPv4 one (::ffff:0:0/96)"
  (and (= *net-family* +net-inet6+) (= *net-a6-hi* 0) (= (ash *net-a6-lo* -32) #xFFFF)))

(defun net-v4 ()
  "the IPv4 address in the call's address (its own, or the one an IPv6 address maps)"
  (if (= *net-family* +net-inet+) *net-a4* (logand *net-a6-lo* #xFFFFFFFF)))

(defun net-v4-p ()
  (or (= *net-family* +net-inet+) (net-v4-mapped-p)))

(defun net-addr-any-p ()
  "T for the any address (0.0.0.0, ::)"
  (if (= *net-family* +net-inet+) (= *net-a4* 0) (and (= *net-a6-hi* 0) (= *net-a6-lo* 0))))

(defun net-addr-loopback-p ()
  "T for a loopback address (127.0.0.0/8, ::1)"
  (if (net-v4-p) (= (ash (net-v4) -24) 127) (and (= *net-a6-hi* 0) (= *net-a6-lo* 1))))

(defun net-addr-multicast-p ()
  "T for a multicast address (224.0.0.0/4, ff00::/8)"
  (if (net-v4-p) (= (ash (net-v4) -28) #xE) (= (ash *net-a6-hi* -56) #xFF)))

(defun net-addr-broadcast-p ()
  "T for the limited broadcast address (255.255.255.255); IPv6 has none"
  (and (net-v4-p) (= (net-v4) #xFFFFFFFF)))

(defun net-addr-lan-p ()
  "T for a private or link-local address: 10/8, 172.16/12, 192.168/16, 169.254/16; fc00::/7 and fe80::/10"
  (if (net-v4-p)
      (let ((a (net-v4)))
        (declare (type u32 a))
        (or (= (ash a -24) 10) (= (ash a -20) #xAC1) (= (ash a -16) #xC0A8) (= (ash a -16) #xA9FE)))
      (or (= (ash *net-a6-hi* -57) #x7E) (= (ash *net-a6-hi* -54) #x3FA))))

;;; ---- the loop backend: loopnet.lisp ------------------------------------------------------------
;;; loopnet has IPv4 alone. An inet6 socket on it has :: as 0.0.0.0, ::1 as 127.0.0.1 and ::ffff:a.b.c.d as
;;; a.b.c.d; the addresses it gives back are those again (127.0.0.1 is ::1).

(defun net-loop-a4 ()
  "the call's address as loopnet's IPv4 address, or #xFFFFFFFF when loopnet has no such address"
  (cond ((net-v4-p) (net-v4))
        ((net-addr-any-p) 0)
        ((net-addr-loopback-p) #x7F000001)
        (t #xFFFFFFFF)))

(defun net-addr-from-loop (domain a4 key)
  "the call's address: loopnet's A4 and KEY (the port, the sub-port in the high half), as a socket of
   DOMAIN sees it"
  (declare (type u32 domain a4 key))
  (let ((port (logand key #xFFFF)))
    (declare (type u32 port))
    (cond ((= domain +net-inet+) (net-addr-v4 a4 port))
          ((= a4 0) (net-addr-v6 0 0 port 0 0))
          ((= a4 #x7F000001) (net-addr-v6 0 1 port 0 0))
          (t (net-addr-v6 0 (logior #xFFFF00000000 a4) port 0 0))))
  (setq *net-sub* (ash key -16))
  nil)

(defun net-loop-key ()
  "the call's port and sub-port as loopnet's key: the port in the low half, the sub-port in the high"
  (logior (logand *net-port* #xFFFF) (ash (logand *net-sub* #xFFFF) 16)))

(defun net-loop-answer (v)
  "loopnet's answer V as the state's"
  (declare (type u32 v))
  (if (= v +loopnet-fail+) (net-fail *loopnet-error*) v))

;;; ---- raw sockets on the loop backend -----------------------------------------------------------
;;; loopnet has streams and datagrams alone. A raw socket (ICMP's, as a console's ping) is the state's own
;;; on the loop backend: it binds and connects to the console's own addresses, what it sends to loopback is
;;; lost (counted in *NET-RAW-LOST*, said once: no echo comes back), and nothing comes in.

(declaim (type u32 *net-raw-lost*))
(defparameter *net-raw-lost* 0)

(defun net-raw-p (id)
  (declare (type u32 id))
  (= (aref *net-type* id) +net-raw+))

(defun net-eventfd-p (id)
  (declare (type u32 id))
  (and (net-socket-p id) (= (aref *net-backend* id) +net-eventfd+)))

(defun net-eventfd-send (id src n)
  "add the little-endian u64 at flat address SRC to eventfd ID -> 8; EINVAL for N < 8 or UINT64_MAX, EAGAIN on overflow"
  (declare (type u32 id src n))
  (if (< n 8)
      (net-fail +e-inval+)
      (let ((v (mem-read 64 src :le)) (c (aref *net-efd-count* id)))
        (declare (type u64 v c))
        (cond ((= v #xFFFFFFFFFFFFFFFF) (net-fail +e-inval+))
              ((= v 0) 8)
              ((> v (- +net-efd-max+ c)) (net-fail +e-again+))
              (t (setf (aref *net-efd-count* id) (+ c v))
                 (net-changed)
                 8)))))

(defun net-eventfd-recv (id dst n)
  "read eventfd ID as a little-endian u64 into flat address DST -> 8; EINVAL for N < 8, EAGAIN when 0"
  (declare (type u32 id dst n))
  (if (< n 8)
      (net-fail +e-inval+)
      (let ((c (aref *net-efd-count* id)))
        (declare (type u64 c))
        (if (= c 0)
            (net-fail +e-again+)
            (let ((v (if (/= (aref *net-efd-sem* id) 0) 1 c)))
              (declare (type u64 v))
              (setf (aref *net-efd-count* id) (- c v))
              (mem-write 64 dst v :le)
              (net-addr-none)
              (net-changed)
              8)))))

(defun net-raw-send (id n to)
  "a raw socket's send of N bytes -> N, lost; ENETUNREACH off the console, EDESTADDRREQ with no peer"
  (declare (type u32 id n to))
  (let ((a (net-loop-a4)))
    (declare (type u32 a))
    (cond ((and (= to 0) (/= (aref *net-state* id) +net-st-connected+)) (net-fail +e-destaddrreq+))
          ((and (= to 1) (not (net-family-ok-p id))) (net-fail +e-afnosupport+))
          ((and (= to 1) (or (= a #xFFFFFFFF) (/= (ash a -24) 127))) (net-fail +e-netunreach+))
          (t (setq *net-raw-lost* (wrap 32 (+ *net-raw-lost* 1)))
             (when (net-say-once 1)
               (say 1 "net: a raw socket's datagram to loopback is lost on the loop backend: no answer comes"))
             n))))

;;; ---- the calls ---------------------------------------------------------------------------------

(defun net-reset ()
  "each socket closed through its backend, the state cleared; the mode stays"
  (dotimes (i +net-sockets+)
    (when (and (= (aref *net-used* i) 1) (= (aref *net-backend* i) +net-loop+) (not (net-raw-p i)))
      (loopnet-close (aref *net-handle* i)))
    (when (and (= (aref *net-used* i) 1) (net-host-p i))
      (net-host-drop i))
    (setf (aref *net-used* i) 0 (aref *net-efd-count* i) 0 (aref *net-efd-sem* i) 0))
  (setq *net-error* 0 *net-changes* 0 *net-said* 0 *net-raw-lost* 0 *net-bind-a4* 0 *net-poll-count* 0)
  (net-addr-none)
  nil)

(defun net-new (domain type proto backend handle)
  "a fresh state id for a socket of BACKEND's HANDLE -> the id, +NET-SOCKETS+ when none is left"
  (declare (type u32 domain type proto backend handle))
  (let ((id +net-sockets+))
    (declare (type u32 id))
    (dotimes (i +net-sockets+) (when (and (= id +net-sockets+) (= (aref *net-used* i) 0)) (setq id i)))
    (unless (= id +net-sockets+)
      (setf (aref *net-used* id) 1 (aref *net-backend* id) backend (aref *net-handle* id) handle
            (aref *net-domain* id) domain (aref *net-type* id) type (aref *net-proto* id) proto
            (aref *net-state* id) +net-st-open+ (aref *net-nonblock* id) 0 (aref *net-err* id) 0
            (aref *net-shut-rd* id) 0 (aref *net-shut-wr* id) 0 (aref *net-linger-on* id) 0
            (aref *net-linger-secs* id) 0 (aref *net-rcvtimeo* id) 0 (aref *net-sndtimeo* id) 0
            (aref *net-efd-count* id) 0 (aref *net-efd-sem* id) 0)
      (net-opt-defaults id))
    id))

(defun net-open (domain type proto)
  "a socket of DOMAIN (2 inet, 10 inet6), TYPE (1 stream, 2 dgram, 3 raw) and PROTO (0 the type's own, 6 TCP,
   17 UDP; a raw socket's is the machine's to check) on the run's backend -> its id. ENETDOWN on `off'; EAFNOSUPPORT for another domain,
   ESOCKTNOSUPPORT for another type, EPROTONOSUPPORT for a protocol the type has not; EMFILE when every id
   is taken"
  (declare (type u32 domain type proto))
  (let ((p (cond ((= type +net-stream+) (if (or (= proto 0) (= proto 6)) 6 0))
                 ((= type +net-dgram+) (if (or (= proto 0) (= proto 17)) 17 0))
                 (t proto))))
    (declare (type u32 p))
    (cond ((= *net-mode* +net-mode-off+) (net-fail +e-netdown+))
          ((not (or (= domain +net-inet+) (= domain +net-inet6+))) (net-fail +e-afnosupport+))
          ((not (or (= type +net-stream+) (= type +net-dgram+) (= type +net-raw+))) (net-fail +e-socktnosupport+))
          ((= type +net-raw+)
           ;; no loopnet socket: see NET-RAW-P. On `lan' and `host' too: the host gives raw sockets to its
           ;; administrator alone
           (when (and (>= *net-mode* +net-mode-lan+) (net-say-once 4))
             (host-write-string "net: a raw socket stays the console's own: nothing it sends leaves the machine")
             (host-newline))
           (let ((id (net-new domain type proto +net-loop+ +loopnet-sockets+)))
             (declare (type u32 id))
             (if (= id +net-sockets+) (net-fail +e-mfile+) id)))
          ((= p 0) (net-fail +e-protonosupport+))
          ((>= *net-mode* +net-mode-lan+) (net-host-open domain type p))
          (t (let ((id (net-new domain type p +net-loop+ 0)))
               (declare (type u32 id))
               (if (= id +net-sockets+)
                   (net-fail +e-mfile+)
                   (let ((h (loopnet-open (if (= type +net-stream+) +loopnet-stream+ +loopnet-dgram+))))
                     (declare (type u32 h))
                     (if (= h +loopnet-fail+)
                         (progn (setf (aref *net-used* id) 0) (net-fail *loopnet-error*))
                         (progn (setf (aref *net-handle* id) h) id)))))))))

(defun net-eventfd (initval semaphore)
  "an in-memory eventfd initialized to INITVAL, semaphore mode when SEMAPHORE /= 0 -> its id.
   Works in every --net mode; EINVAL when INITVAL > #xFFFFFFFFFFFFFFFE, EMFILE when every id is taken"
  (declare (type u64 initval) (type u32 semaphore))
  (if (> initval +net-efd-max+)
      (net-fail +e-inval+)
      (let ((id (net-new 0 0 0 +net-eventfd+ 0)))
        (declare (type u32 id))
        (if (= id +net-sockets+)
            (net-fail +e-mfile+)
            (progn (setf (aref *net-efd-count* id) initval
                         (aref *net-efd-sem* id) (if (= semaphore 0) 0 1))
                   id)))))

(defun net-close (id)
  "socket ID closed -> 0; EBADF when it is not open"
  (declare (type u32 id))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((net-eventfd-p id)
         (setf (aref *net-used* id) 0 (aref *net-efd-count* id) 0 (aref *net-efd-sem* id) 0)
         (net-changed)
         0)
        ((net-host-p id) (net-host-close id))
        (t (unless (net-raw-p id) (loopnet-close (aref *net-handle* id)))
           (setf (aref *net-used* id) 0)
           0)))

(defun net-family-ok-p (id)
  "T when the call's address is of socket ID's domain"
  (declare (type u32 id))
  (= *net-family* (aref *net-domain* id)))

(defun net-bind (id)
  "socket ID at the call's address (port 0: the next free one; 0.0.0.0 of an IPv4 socket: *NET-BIND-A4* when
   it is set) -> 0. EAFNOSUPPORT for another family, EADDRNOTAVAIL for an address the backend has not; the
   backend's refusals (EINVAL when bound, EADDRINUSE)"
  (declare (type u32 id))
  (when (and (/= *net-bind-a4* 0) (= *net-family* +net-inet+) (= *net-a4* 0)) (setq *net-a4* *net-bind-a4*))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((net-eventfd-p id) (net-fail +e-notsock+))
        ((not (net-family-ok-p id)) (net-fail +e-afnosupport+))
        ((net-host-p id) (net-host-bind id))
        (t (let ((a (net-loop-a4)))
             (declare (type u32 a))
             (cond
               ((or (= a #xFFFFFFFF) (and (net-raw-p id) (/= a 0) (/= (ash a -24) 127))) (net-fail +e-addrnotavail+))
               ((net-raw-p id) (setf (aref *net-state* id) +net-st-bound+) 0)
               (t
                 (let ((v (net-loop-answer (loopnet-bind (aref *net-handle* id) a (net-loop-key)))))
                   (declare (type u32 v))
                   (unless (= v +net-fail+) (setf (aref *net-state* id) +net-st-bound+))
                   v)))))))

(defun net-connect (id)
  "socket ID connected to the call's address -> 0. EAFNOSUPPORT for another family, ENETUNREACH for an
   address the backend cannot reach; the backend's refusals (ECONNREFUSED, EISCONN)"
  (declare (type u32 id))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((net-eventfd-p id) (net-fail +e-notsock+))
        ((not (net-family-ok-p id)) (net-fail +e-afnosupport+))
        ((net-host-p id) (net-host-connect id))
        (t (let ((a (net-loop-a4)))
             (declare (type u32 a))
             (cond
               ((or (= a #xFFFFFFFF) (and (net-raw-p id) (/= a 0) (/= (ash a -24) 127))) (net-fail +e-netunreach+))
               ((net-raw-p id) (setf (aref *net-state* id) +net-st-connected+) 0)
               (t
                 (let ((v (net-loop-answer (loopnet-connect (aref *net-handle* id) a (net-loop-key)))))
                   (declare (type u32 v))
                   (unless (= v +net-fail+) (setf (aref *net-state* id) +net-st-connected+))
                   v)))))))

(defun net-listen (id backlog)
  "stream socket ID takes connections, BACKLOG waiting -> 0; EOPNOTSUPP for datagrams"
  (declare (type u32 id backlog))
  (cond
    ((not (net-socket-p id)) (net-fail +e-badf+))
    ((net-eventfd-p id) (net-fail +e-notsock+))
    ((net-raw-p id) (net-fail +e-opnotsupp+))
    ((net-host-p id) (net-host-listen id backlog))
    (t
      (let ((v (net-loop-answer (loopnet-listen (aref *net-handle* id) backlog))))
        (declare (type u32 v))
        (unless (= v +net-fail+) (setf (aref *net-state* id) +net-st-listening+))
        v))))

(defun net-accept (id)
  "the connection that waited longest at listener ID -> its new socket, the peer in the call's address;
   EINVAL when ID does not listen, EAGAIN when none waits, EMFILE when every id is taken (the connection
   then dropped, its client reset)"
  (declare (type u32 id))
  (cond
    ((not (net-socket-p id)) (net-fail +e-badf+))
    ((net-eventfd-p id) (net-fail +e-notsock+))
    ((net-raw-p id) (net-fail +e-opnotsupp+))
    ((net-host-p id) (net-host-accept id))
    (t
      (let ((e (net-loop-answer (loopnet-accept (aref *net-handle* id)))))
        (declare (type u32 e))
        (if (= e +net-fail+)
            e
            (let ((n (net-new (aref *net-domain* id) (aref *net-type* id) (aref *net-proto* id) +net-loop+ e)))
              (declare (type u32 n))
              (if (= n +net-sockets+)
                  (progn (loopnet-close e) (net-fail +e-mfile+))
                  (progn (setf (aref *net-state* n) +net-st-connected+)
                         (net-addr-from-loop (aref *net-domain* id) *loopnet-addr* *loopnet-port*)
                         n))))))))

(defun net-send (id src n flags to)
  "N bytes at guest address SRC from socket ID -> the bytes sent; to the call's address when TO is 1 (a
   datagram's). FLAGS are Linux's MSG flags; none changes what a backend does, which never blocks"
  (declare (type u32 id src n flags to))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((net-eventfd-p id) (net-eventfd-send id src n))
        ((net-raw-p id) (net-raw-send id n to))
        ((and (= to 1) (= (aref *net-type* id) +net-dgram+) (not (net-family-ok-p id))) (net-fail +e-afnosupport+))
        ((net-host-p id) (net-host-send id src n flags to))
        (t (let ((a (if (and (= to 1) (= (aref *net-type* id) +net-dgram+)) (net-loop-a4) 0)))
             (declare (type u32 a))
             (if (= a #xFFFFFFFF)
                 (net-fail +e-netunreach+)
                 (net-loop-answer (loopnet-send (aref *net-handle* id) src n
                                                (if (= (aref *net-type* id) +net-dgram+) to 0) a (net-loop-key))))))))

(defun net-recv (id dst n flags)
  "at most N bytes for socket ID into guest address DST -> the bytes read, the sender in the call's
   address; left there with MSG_PEEK in FLAGS. 0 at a stream's end; EAGAIN when nothing came"
  (declare (type u32 id dst n flags))
  (cond
    ((not (net-socket-p id)) (net-fail +e-badf+))
    ((net-eventfd-p id) (net-eventfd-recv id dst n))
    ((net-raw-p id) (net-fail +e-again+))
    ((net-host-p id) (net-host-recv id dst n flags))
    (t
      (let ((v (net-loop-answer (loopnet-recv (aref *net-handle* id) dst n
                                              (if (= (logand flags +net-msg-peek+) 0) 0 1)))))
        (declare (type u32 v))
        (unless (= v +net-fail+) (net-addr-from-loop (aref *net-domain* id) *loopnet-addr* *loopnet-port*))
        v))))

(defun net-shutdown (id how)
  "socket ID's reading (HOW 0), sending (1) or both (2) shut -> 0; ENOTCONN when it is not connected,
   EINVAL for another HOW"
  (declare (type u32 id how))
  (if (not (net-socket-p id))
      (net-fail +e-badf+)
      (if (net-eventfd-p id)
          (net-fail +e-notsock+)
          (let ((v (cond ((net-host-p id) (net-host-shutdown id how))
                         ((not (net-raw-p id)) (net-loop-answer (loopnet-shutdown (aref *net-handle* id) how)))
                         ((> how 2) (net-fail +e-inval+))
                         ((/= (aref *net-state* id) +net-st-connected+) (net-fail +e-notconn+))
                         (t 0))))
            (declare (type u32 v))
            (unless (= v +net-fail+)
              (unless (= how 1) (setf (aref *net-shut-rd* id) 1))
              (unless (= how 0) (setf (aref *net-shut-wr* id) 1)))
            v))))

(defun net-name (id)
  "socket ID's own address into the call's address -> 0 (the any address and port 0 when it is not bound)"
  (declare (type u32 id))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((net-eventfd-p id) (net-fail +e-notsock+))
        ((net-host-p id) (net-host-name id 0))
        (t (if (net-raw-p id)
               (setq *loopnet-addr* 0 *loopnet-port* 0)
               (loopnet-name (aref *net-handle* id)))
           (net-addr-from-loop (aref *net-domain* id) *loopnet-addr* *loopnet-port*)
           0)))

(defun net-peer-name (id)
  "the address socket ID is connected to, into the call's address -> 0; ENOTCONN when it is not"
  (declare (type u32 id))
  (cond
    ((not (net-socket-p id)) (net-fail +e-badf+))
    ((net-eventfd-p id) (net-fail +e-notsock+))
    ((net-host-p id) (net-host-name id 1))
    (t
      (let ((v (cond ((not (net-raw-p id)) (net-loop-answer (loopnet-peer-name (aref *net-handle* id))))
                     ((= (aref *net-state* id) +net-st-connected+)
                      (setq *loopnet-addr* +loopnet-loopback+ *loopnet-port* 0)
                      0)
                     (t (net-fail +e-notconn+)))))
        (declare (type u32 v))
        (unless (= v +net-fail+) (net-addr-from-loop (aref *net-domain* id) *loopnet-addr* *loopnet-port*))
        v))))

(defun net-pending (id)
  "the bytes a recv of socket ID would read now (FIONREAD): a stream's held bytes, the next datagram's size"
  (declare (type u32 id))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((net-eventfd-p id) (if (> (aref *net-efd-count* id) 0) 8 0))
        ((net-raw-p id) 0)
        ((net-host-p id) (net-host-pending id))
        (t (loopnet-pending (aref *net-handle* id)))))

(defun net-events (id)
  "the poll bits of socket ID now: IN, OUT, ERR (a pending error), HUP; NVAL when it is not open. As Linux
   gives them ([LINUXSOCK]): a stream whose other end is done sending is IN (a read of 0) and OUT (a send
   does not wait: it is EPIPE), and HUP only when this end's sending is shut too; a stream neither
   connected nor listening is OUT and HUP"
  (declare (type u32 id))
  (cond
    ((not (net-socket-p id)) +net-pollnval+)
    ((net-eventfd-p id)
     (let ((c (aref *net-efd-count* id)))
       (declare (type u64 c))
       (logior (if (> c 0) +net-pollin+ 0) (if (< c +net-efd-max+) +net-pollout+ 0))))
    ((net-raw-p id) (logior +net-pollout+ (if (= (aref *net-err* id) 0) 0 +net-pollerr+)))
    ((net-host-p id) (net-host-events id))
    ((and (= (aref *net-type* id) +net-stream+) (<= (aref *net-state* id) +net-st-bound+))
     (logior +net-pollout+ +net-pollhup+ (if (= (aref *net-err* id) 0) 0 +net-pollerr+)))
    (t
      (let ((p (loopnet-poll (aref *net-handle* id))))
        (declare (type u32 p))
        (logior (if (logbitp 0 p) +net-pollin+ 0) (if (or (logbitp 1 p) (logbitp 2 p)) +net-pollout+ 0)
                (if (and (logbitp 2 p) (= (aref *net-shut-wr* id) 1)) +net-pollhup+ 0)
                (if (= (aref *net-err* id) 0) 0 +net-pollerr+))))))

;;; ---- options -----------------------------------------------------------------------------------

(defun net-timeval (len size sec usec)
  "a timeval of LEN bytes, of a guest whose timeval has SIZE, as microseconds in *NET-OPT-USEC* -> 0.
   EINVAL when LEN is short; EDOM for a negative SEC or USEC, or USEC past 999999 (ScarletNX's net.c and
   bsd.c, after FreeBSD's sosetopt, [SCARLETNX])"
  (declare (type u32 len size) (type s64 sec usec))
  (cond ((< len size) (net-fail +e-inval+))
        ((or (< sec 0) (< usec 0) (> usec 999999)) (net-fail +e-dom+))
        (t (setq *net-opt-usec* (if (> sec 18446744073708) #xFFFFFFFFFFFFFFFF (+ (* sec 1000000) usec)))
           0)))

(defun net-setopt (id level name value)
  "option NAME at LEVEL of socket ID, a u32 (int, addr4), or a membership's group (mreq: its IPv4
   address) -> 0. ENOPROTOOPT for an option the state does not know or cannot set (read only, a
   timeout: NET-SET-TIMEO, linger: NET-SET-LINGER); EINVAL for a group that is not multicast"
  (declare (type u32 id level name value))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((net-eventfd-p id) (net-fail +e-notsock+))
        (t (let ((k (net-opt-kind level name)))
             (declare (type u32 k))
             (cond ((or (= k +net-opt-int+) (= k +net-opt-addr4+))
                    (setf (aref *net-opt* (+ (* id +net-opt-slots+) (net-opt-slot level name))) value)
                    (if (net-host-p id) (net-host-setopt id level name value) 0))
                   ((= k +net-opt-mreq+)
                    (cond ((/= (ash value -28) #xE) (net-fail +e-inval+))
                          ((net-host-p id) (net-host-setopt id level name value))
                          (t 0)))
                   ((or (= k +net-opt-mreq6+) (= k +net-opt-noop+)) 0)
                   (t (net-fail +e-noprotoopt+)))))))

(defun net-set-linger (id on secs)
  (declare (type u32 id on secs))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((net-eventfd-p id) (net-fail +e-notsock+))
        (t (setf (aref *net-linger-on* id) (if (= on 0) 0 1) (aref *net-linger-secs* id) secs) 0)))

(defun net-linger-secs (id) (declare (type u32 id)) (aref *net-linger-secs* id))

(defun net-set-timeo (id name usec)
  "socket ID's receive (SO_RCVTIMEO, 20) or send (SO_SNDTIMEO, 21) timeout, USEC microseconds (0: none)"
  (declare (type u32 id name) (type u64 usec))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((= name 20) (setf (aref *net-rcvtimeo* id) usec) 0)
        ((= name 21) (setf (aref *net-sndtimeo* id) usec) 0)
        (t (net-fail +e-noprotoopt+))))

(defun net-getopt (id level name)
  "option NAME at LEVEL of socket ID into *NET-OPT-VALUE* (a u32: int, addr4, type, protocol, domain,
   acceptconn, error, noop and linger's on) or *NET-OPT-USEC* (a timeout) -> 0. The pending error is
   cleared by its read. ENOPROTOOPT for one the state does not know, and for a membership"
  (declare (type u32 id level name))
  (cond ((not (net-socket-p id)) (net-fail +e-badf+))
        ((net-eventfd-p id) (net-fail +e-notsock+))
        (t (let ((k (net-opt-kind level name)))
             (declare (type u32 k))
             (setq *net-opt-value* 0)
             (cond ((or (= k +net-opt-int+) (= k +net-opt-addr4+))
                    (setq *net-opt-value* (aref *net-opt* (+ (* id +net-opt-slots+) (net-opt-slot level name)))) 0)
                   ((= k +net-opt-linger+) (setq *net-opt-value* (aref *net-linger-on* id)) 0)
                   ((= k +net-opt-rcvtimeo+) (setq *net-opt-usec* (aref *net-rcvtimeo* id)) 0)
                   ((= k +net-opt-sndtimeo+) (setq *net-opt-usec* (aref *net-sndtimeo* id)) 0)
                   ((= k +net-opt-type+) (setq *net-opt-value* (aref *net-type* id)) 0)
                   ((= k +net-opt-protocol+) (setq *net-opt-value* (aref *net-proto* id)) 0)
                   ((= k +net-opt-domain+) (setq *net-opt-value* (aref *net-domain* id)) 0)
                   ((= k +net-opt-acceptconn+)
                    (setq *net-opt-value* (if (= (aref *net-state* id) +net-st-listening+) 1 0)) 0)
                   ((= k +net-opt-error+)
                    (setq *net-opt-value* (aref *net-err* id))
                    (setf (aref *net-err* id) 0)
                    (when (and (= *net-opt-value* 0) (net-host-p id)) (setq *net-opt-value* (net-host-error id)))
                    0)
                   ((= k +net-opt-noop+) 0)
                   (t (net-fail +e-noprotoopt+)))))))

;;; ---- the poll set ------------------------------------------------------------------------------
;;; A machine fills the set from its pollfd array or its fd_set words (NET-POLL-CLEAR, NET-POLL-ADD), asks
;;; NET-POLL, and reads what came in *NET-POLL-GOT*. NET-POLL never waits: when nothing came and the
;;; timeout is not over, the machine waits for *NET-CHANGES*.

(defconstant +net-poll-most+ +net-sockets+)
(define-net-array +net-poll-most+ *net-poll-id* *net-poll-want* *net-poll-got*)
(declaim (type u32 *net-poll-count*))
(defparameter *net-poll-count* 0)

(defun net-poll-clear () (setq *net-poll-count* 0) nil)

(defun net-poll-add (id want)
  "an entry for socket ID (any number: one that is not open comes back NVAL) waiting for the bits WANT ->
   its index; EINVAL when the set is full"
  (declare (type u32 id want))
  (if (>= *net-poll-count* +net-poll-most+)
      (net-fail +e-inval+)
      (let ((i *net-poll-count*))
        (declare (type u32 i))
        (setf (aref *net-poll-id* i) id (aref *net-poll-want* i) want (aref *net-poll-got* i) 0)
        (setq *net-poll-count* (+ i 1))
        i)))

(defun net-poll ()
  "each entry's bits that came: those of WANT, and ERR, HUP and NVAL always -> the entries with any"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i *net-poll-count*)
      (let ((got (logand (net-events (aref *net-poll-id* i))
                         (logior (aref *net-poll-want* i) +net-pollerr+ +net-pollhup+ +net-pollnval+))))
        (declare (type u32 got))
        (setf (aref *net-poll-got* i) got)
        (unless (= got 0) (setq n (+ n 1)))))
    n))
